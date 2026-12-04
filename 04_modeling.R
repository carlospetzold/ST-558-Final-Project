#Modeling file for Precious Metals Prediction - ST 558 Final Project
#Author: Carlos Petzold
#Date: 11/28/2026

library(tidymodels)
library(tidyverse)
library(lubridate)
library(rpart.plot)

tidymodels_prefer()

# Read modeling data

model_data <- read_csv(
  "data/processed/precious_metals.csv",
  show_col_types = FALSE
) |>
  mutate(
    month = as.Date(month),
    metal = factor(metal, levels = c("Gold", "Silver")),
    outperform_next_month = factor(
      outperform_next_month,
      levels = c("Yes", "No")
    )
  ) |>
  arrange(month, metal)


# Set a 70/30 training split 

all_months <- sort(unique(model_data$month))

n_train_months <- floor(length(all_months) * 0.70)

training_months <- all_months[
  seq_len(n_train_months)
]

train_data <- model_data |>
  filter(month %in% training_months)

test_data <- model_data |>
  filter(!month %in% training_months)

# Check for overlapping months
stopifnot(
  !any(train_data$month %in% test_data$month)
)

cat("Training observations:", nrow(train_data), "\n")
cat("Testing observations:", nrow(test_data), "\n")


# Define our predictor recipe

metal_recipe <- recipe(
  outperform_next_month ~ .,
  data = train_data
) |>
  update_role(month, new_role = "id") |>
  step_dummy(all_nominal_predictors())


# Month is retained for reference but excluded from modeling, and metal is converted to a dummy predictor

# Create 5 expanding-window folds:
# 40 initial months, 25 assessment months per fold

# Get the unique months in the training dataset
train_months <- sort(unique(train_data$month))

initial_months <- 40
assessment_months <- 25
n_folds <- 5

cv_splits <- purrr::map(
  seq_len(n_folds),
  function(i) {
    
    train_end <- initial_months +
      (i - 1) * assessment_months
    
    validation_end <- train_end + assessment_months
    
    # Exclude the final training month.
    # Its response uses next month's returns.
    analysis_months <- train_months[
      seq_len(train_end - 1)
    ]
    
    assessment_months_i <- train_months[
      (train_end + 1):validation_end
    ]
    
    analysis_idx <- which(
      train_data$month %in% analysis_months
    )
    
    assessment_idx <- which(
      train_data$month %in% assessment_months_i
    )
    
    rsample::make_splits(
      list(
        analysis = analysis_idx,
        assessment = assessment_idx
      ),
      data = train_data
    )
  }
)

metal_folds <- rsample::manual_rset(
  splits = cv_splits,
  ids = paste0("Fold", seq_len(n_folds))
)

# Inspect revised folds
fold_summary <- purrr::map_dfr(
  seq_along(metal_folds$splits),
  function(i) {
    
    split <- metal_folds$splits[[i]]
    
    analysis_data <- rsample::analysis(split)
    assessment_data <- rsample::assessment(split)
    
    tibble(
      fold = i,
      training_months = n_distinct(analysis_data$month),
      validation_months = n_distinct(assessment_data$month),
      training_end = max(analysis_data$month),
      validation_start = min(assessment_data$month),
      validation_end = max(assessment_data$month)
    )
  }
)

print(fold_summary)

# Also exclude the boundary month before the test set
last_training_month <- max(train_data$month)

model_train_data <- train_data |>
  filter(month < last_training_month)

cat(
  "Model training observations:",
  nrow(model_train_data), "\n"
)


# Inspect folds
fold_summary <- map_dfr(
  seq_along(metal_folds$splits),
  function(i) {
    
    split <- metal_folds$splits[[i]]
    
    analysis_data <- analysis(split)
    assessment_data <- assessment(split)
    
    tibble(
      fold = i,
      training_months = n_distinct(analysis_data$month),
      validation_months = n_distinct(assessment_data$month),
      training_end = max(analysis_data$month),
      validation_start = min(assessment_data$month),
      validation_end = max(assessment_data$month)
    )
  }
)

print(fold_summary)


# Define our modeling recipe

metal_recipe <- recipe(
  outperform_next_month ~
    metal +
    fed_funds_rate +
    treasury_2y +
    treasury_10y +
    real_yield_10y +
    yield_spread +
    vix +
    spy_return +
    metal_return,
  data = model_train_data
) |>
  step_dummy(all_nominal_predictors())


# Specify our decision tree
tree_spec <- decision_tree(
  cost_complexity = tune(),
  tree_depth = tune(),
  min_n = 10
) |>
  set_engine("rpart") |>
  set_mode("classification")

tree_workflow <- workflow() |>
  add_recipe(metal_recipe) |>
  add_model(tree_spec)

# Define our own grid of tuning parameters
tree_grid <- tidyr::crossing(
  cost_complexity = c(0.0001, 0.001, 0.01),
  tree_depth = c(2L, 4L, 6L, 8L)
)

print(tree_grid)


# Cross-validation

set.seed(123)

model_metrics <- metric_set(
  roc_auc,
  accuracy,
  bal_accuracy
)

tree_results <- tune_grid(
  tree_workflow,
  resamples = metal_folds,
  grid = tree_grid,
  metrics = model_metrics,
  control = control_grid(
    save_pred = TRUE
  )
)

# Check for fitting or tuning errors
show_notes(tree_results)

# Compare cross-validation results
collect_metrics(tree_results) |>
  filter(.metric == "roc_auc") |>
  arrange(desc(mean))

# Select best hyperparameters
best_tree <- select_best(
  tree_results,
  metric = "roc_auc"
)

print(best_tree)


# Specify and tune random forest

rf_spec <- rand_forest(
  mtry = tune(),
  trees = 500,
  min_n = tune()
) |>
  set_engine(
    "ranger",
    importance = "permutation"
  ) |>
  set_mode("classification")

rf_workflow <- workflow() |>
  add_recipe(metal_recipe) |>
  add_model(rf_spec)

# Custom grid
rf_grid <- tidyr::crossing(
  mtry = c(2L, 4L, 6L, 8L),
  min_n = c(5L, 15L)
)

print(rf_grid)

set.seed(123)

rf_results <- tune_grid(
  rf_workflow,
  resamples = metal_folds,
  grid = rf_grid,
  metrics = model_metrics,
  control = control_grid(
    save_pred = TRUE
  )
)

show_notes(rf_results)

collect_metrics(rf_results) |>
  filter(.metric == "roc_auc") |>
  arrange(desc(mean))

best_rf <- select_best(
  rf_results,
  metric = "roc_auc"
)

print(best_rf)

# Compare cross-validation performance

cv_comparison <- bind_rows(
  show_best(
    tree_results,
    metric = "roc_auc",
    n = 1
  ) |>
    mutate(model = "Decision Tree"),
  
  show_best(
    rf_results,
    metric = "roc_auc",
    n = 1
  ) |>
    mutate(model = "Random Forest")
) |>
  select(model, mean, std_err, everything())

print(cv_comparison)


# Finalize and fit

final_tree_workflow <- finalize_workflow(
  tree_workflow,
  best_tree
)

final_rf_workflow <- finalize_workflow(
  rf_workflow,
  best_rf
)

# Use training data with the boundary month excluded
tree_fit <- fit(
  final_tree_workflow,
  data = model_train_data
)

rf_fit <- fit(
  final_rf_workflow,
  data = model_train_data
)


# Test set predictions

tree_predictions <- bind_cols(
  test_data |>
    select(month, metal, outperform_next_month),
  
  predict(tree_fit, new_data = test_data),
  
  predict(tree_fit, new_data = test_data, type = "prob")
)

rf_predictions <- bind_cols(
  test_data |>
    select(month, metal, outperform_next_month),
  
  predict(rf_fit, new_data = test_data),
  
  predict(rf_fit, new_data = test_data, type = "prob")
)


# Classification performance

tree_test_metrics <- model_metrics(
  tree_predictions,
  truth = outperform_next_month,
  estimate = .pred_class,
  .pred_Yes
) |>
  mutate(model = "Decision Tree")

rf_test_metrics <- model_metrics(
  rf_predictions,
  truth = outperform_next_month,
  estimate = .pred_class,
  .pred_Yes
) |>
  mutate(model = "Random Forest")

test_comparison <- bind_rows(
  tree_test_metrics,
  rf_test_metrics
) |>
  select(model, .metric, .estimate) |>
  pivot_wider(
    names_from = .metric,
    values_from = .estimate
  ) |>
  arrange(desc(roc_auc))

print(test_comparison)


# Confusion matrices

conf_mat(
  tree_predictions,
  truth = outperform_next_month,
  estimate = .pred_class
)

conf_mat(
  rf_predictions,
  truth = outperform_next_month,
  estimate = .pred_class
)

# Results by metal

metal_comparison <- bind_rows(
  tree_predictions |>
    mutate(model = "Decision Tree"),
  
  rf_predictions |>
    mutate(model = "Random Forest")
) |>
  group_by(model, metal) |>
  summarise(
    accuracy = mean(
      .pred_class == outperform_next_month
    ),
    roc_auc = yardstick::roc_auc_vec(
      truth = outperform_next_month,
      estimate = .pred_Yes
    ),
    .groups = "drop"
  )

print(metal_comparison)


# Save results

dir.create(
  "data/summaries",
  recursive = TRUE,
  showWarnings = FALSE
)

write_csv(
  test_comparison,
  "data/summaries/model_test_comparison.csv"
)

write_csv(
  metal_comparison,
  "data/summaries/model_comparison_by_metal.csv"
)

saveRDS(
  list(
    tree_fit = tree_fit,
    rf_fit = rf_fit,
    best_tree = best_tree,
    best_rf = best_rf
  ),
  "data/summaries/model_candidates.rds"
)


# Determine majority baseline

# Determine majority class from training data
majority_class <- model_train_data |>
  count(outperform_next_month, sort = TRUE) |>
  slice(1) |>
  pull(outperform_next_month) |>
  as.character()

print(majority_class)

# Construct baseline predictions
baseline_predictions <- test_data |>
  mutate(
    .pred_class = factor(
      majority_class,
      levels = levels(outperform_next_month)
    )
  )

# Baseline test-set accuracy
baseline_accuracy <- baseline_predictions |>
  accuracy(
    truth = outperform_next_month,
    estimate = .pred_class
  )

print(baseline_accuracy)

# Baseline balanced accuracy
baseline_bal_accuracy <- baseline_predictions |>
  bal_accuracy(
    truth = outperform_next_month,
    estimate = .pred_class
  )

print(baseline_bal_accuracy)

# Response distribution in test data
test_data |>
  count(metal, outperform_next_month) |>
  group_by(metal) |>
  mutate(proportion = n / sum(n)) |>
  ungroup()

# Compare baseline and fitted models
test_comparison |>
  select(model, accuracy, bal_accuracy) |>
  bind_rows(
    tibble(
      model = "Majority-Class Baseline",
      accuracy = baseline_accuracy$.estimate,
      bal_accuracy = baseline_bal_accuracy$.estimate
    )
  )


# Visualize our decision tree

# Extract underlying rpart model
tree_model <- extract_fit_engine(tree_fit)

# Display tree
rpart.plot(
  tree_model,
  type = 2,
  extra = 104,
  fallen.leaves = TRUE,
  cex = 0.7,
  main = "Classification Tree: Precious Metal Outperformance"
)

# Inspect the splitting variables
tree_model$variable.importance


# Refit selected model to the entire dataset

final_model <- fit(
  final_tree_workflow,
  data = model_data
)

# Save model for the Plumber API
dir.create(
  "models",
  showWarnings = FALSE
)

saveRDS(
  final_model,
  "models/precious_metals_model.rds"
)

# Test prediction using example observations
example_data <- model_data |>
  select(-outperform_next_month) |>
  slice(1:2)

predict(
  final_model,
  new_data = example_data,
  type = "class"
)

predict(
  final_model,
  new_data = example_data,
  type = "prob"
)

