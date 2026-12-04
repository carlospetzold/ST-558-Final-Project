#API file for Precious Metals Prediction - ST 558 Final Project
#Author: Carlos Petzold
#Date: 11/29/2026

library(plumber)
library(tidyverse)
library(tidymodels)


# Load final model and dataset

final_model <- readRDS(
  "models/precious_metals_model.rds"
)

model_data <- read_csv(
  "data/processed/precious_metals.csv",
  show_col_types = FALSE
)


# Default Predictor values

numeric_predictors <- c(
  "fed_funds_rate",
  "treasury_2y",
  "treasury_10y",
  "real_yield_10y",
  "yield_spread",
  "vix",
  "spy_return",
  "metal_return"
)

defaults <- model_data |>
  summarise(
    across(
      all_of(numeric_predictors),
      ~ mean(.x, na.rm = TRUE)
    )
  )

# Both metals have equal counts in our dataset.
# Use alphabetical order to break the tie.
default_metal <- model_data |>
  count(metal, sort = TRUE) |>
  arrange(desc(n), metal) |>
  slice(1) |>
  pull(metal) |>
  as.character()

#* Predict whether a precious metal will outperform SPY
#* @description Predicts next-month relative performance
#* using the selected decision tree.
#* @param metal Precious metal: Gold or Silver
#* @param fed_funds_rate Effective federal funds rate
#* @param treasury_2y 2-year Treasury yield
#* @param treasury_10y 10-year Treasury yield
#* @param real_yield_10y 10-year real Treasury yield
#* @param yield_spread 10-year minus 2-year yield
#* @param vix VIX volatility index
#* @param spy_return Previous monthly SPY return (decimal)
#* @param metal_return Previous monthly metal return (decimal)
#* @get /pred
function(
    metal = default_metal,
    fed_funds_rate = defaults$fed_funds_rate,
    treasury_2y = defaults$treasury_2y,
    treasury_10y = defaults$treasury_10y,
    real_yield_10y = defaults$real_yield_10y,
    yield_spread = defaults$yield_spread,
    vix = defaults$vix,
    spy_return = defaults$spy_return,
    metal_return = defaults$metal_return,
    res
) {
  
  # Validate metal selection
  metal <- as.character(metal)
  
  if (!metal %in% c("Gold", "Silver")) {
    res$status <- 400
    return(list(
      error = "metal must be Gold or Silver"
    ))
  }
  
  # Convert numeric inputs to numeric values
  numeric_values <- c(
    fed_funds_rate = as.character(fed_funds_rate),
    treasury_2y = as.character(treasury_2y),
    treasury_10y = as.character(treasury_10y),
    real_yield_10y = as.character(real_yield_10y),
    yield_spread = as.character(yield_spread),
    vix = as.character(vix),
    spy_return = as.character(spy_return),
    metal_return = as.character(metal_return)
  )
  
  numeric_values <- suppressWarnings(
    as.numeric(numeric_values)
  )
  
  names(numeric_values) <- numeric_predictors
  
  # Reject invalid numeric inputs
  if (any(!is.finite(numeric_values))) {
    res$status <- 400
    return(list(
      error = "All numeric predictors must be valid numbers."
    ))
  }
  
  # Create one-row prediction dataset
  new_data <- tibble(
    metal = factor(
      metal,
      levels = c("Gold", "Silver")
    ),
    fed_funds_rate = numeric_values["fed_funds_rate"],
    treasury_2y = numeric_values["treasury_2y"],
    treasury_10y = numeric_values["treasury_10y"],
    real_yield_10y = numeric_values["real_yield_10y"],
    yield_spread = numeric_values["yield_spread"],
    vix = numeric_values["vix"],
    spy_return = numeric_values["spy_return"],
    metal_return = numeric_values["metal_return"]
  )
  
  # Obtain predicted classification
  predicted_class <- predict(
    final_model,
    new_data = new_data,
    type = "class"
  )
  
  # Obtain predicted probabilities
  predicted_prob <- predict(
    final_model,
    new_data = new_data,
    type = "prob"
  )
  
  # Return JSON-compatible prediction results
  list(
    metal = metal,
    
    prediction = as.character(
      predicted_class$.pred_class[1]
    ),
    
    probability_outperform = as.numeric(
      predicted_prob$.pred_Yes[1]
    ),
    
    probability_not_outperform = as.numeric(
      predicted_prob$.pred_No[1]
    ),
    
    interpretation = paste(
      "Probabilities are estimates from a",
      "classification tree fitted to historical data.",
      "Values of 0 or 1 reflect the composition",
      "of terminal nodes, not certainty about",
      "future market performance."
    )
  )
  
}


#* Information about the final project
#* @get /info
function() {
  
  list(
    author = "Carlos Petzold",
    project = paste(
      "Predicting Precious Metal Outperformance",
      "Using Financial Market Indicators"
    ),
    github_pages = paste0(
      "https://carlospetzold.github.io/",
      "precious-metals-prediction/"
    )
  )
}

# Three example API calls

# Example 1: All default predictor values
# http://127.0.0.1:8000/pred

# Example 2: Predict for gold with modified inputs
# http://127.0.0.1:8000/pred?metal=Gold&fed_funds_rate=4.0&treasury_10y=4.3&vix=18

# Example 3: Predict for silver with modified inputs
# http://127.0.0.1:8000/pred?metal=Silver&spy_return=-0.02&metal_return=0.03&vix=25

# Information endpoint
# http://127.0.0.1:8000/info