
# Base image with R and tidyverse
FROM rocker/tidyverse:4.5.2

# Install system libraries required by R packages
RUN apt-get update && \
    apt-get install -y --no-install-recommends \
      libsodium-dev \
      libssl-dev \
      libcurl4-openssl-dev \
      libxml2-dev \
      pkg-config && \
    rm -rf /var/lib/apt/lists/*

# Install R packages and verify installation
RUN Rscript -e "install.packages(c('plumber', 'tidymodels', 'rpart', 'ranger'), repos='https://cloud.r-project.org'); required <- c('plumber', 'tidymodels', 'rpart', 'ranger'); missing <- required[!vapply(required, requireNamespace, logical(1), quietly=TRUE)]; if(length(missing) > 0) stop('Missing packages: ', paste(missing, collapse=', '))"

# Set working directory
WORKDIR /app

# Copy API, trained model, and processed dataset
COPY 05_api.R /app/05_api.R
COPY models/precious_metals_model.rds /app/models/precious_metals_model.rds
COPY data/processed/precious_metals.csv /app/data/processed/precious_metals.csv

# API port
EXPOSE 8000

# Start Plumber API
CMD ["Rscript", "-e", "pr <- plumber::plumb('05_api.R'); pr$run(host='0.0.0.0', port=8000)"]
