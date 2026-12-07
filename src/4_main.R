# Automatically install and load required packages
options(repos = c(CRAN = "https://cloud.r-project.org"))
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")

pacman::p_load(dplyr, MASS, ggplot2)

# Pull custom made functions from production scripts
source("1_data_cleaning.R")
source("2_scoring.R")
source("3_visuals.R")

# Run custom functions
data <- clean_pipeline_data()
scores <- run_model(data)
visuals <- create_visuals(scores)

# Create the file names to be dropped in output
visual_name <- paste0("output/predicted_against_features_", Sys.Date(), ".png")
predictions_name <- paste0("output/predictions_", Sys.Date(), ".csv")
metrics_name <- paste0("output/metrics_", Sys.Date(), ".csv")
feature_importance_name <- paste0("output/feature_importance_", Sys.Date(), ".csv")

# Drop files into output
ggplot2::ggsave(visual_name, visuals)
write.csv(scores$predictions, predictions_name)
write.csv(scores$metrics, metrics_name)
write.csv(scores$features, feature_importance_name)