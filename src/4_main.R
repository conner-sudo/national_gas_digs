source("1_data_cleaning.R")
source("2_scoring.R")
source("3_visuals.R")

data <- clean_pipeline_data()
scores <- run_model(data)
visuals <- create_visuals(scores)

visual_name <- paste0("output/predicted_against_features_", Sys.Date(), ".png")
predictions_name <- paste0("output/predictions_", Sys.Date(), ".csv")
metrics_name <- paste0("output/metrics_", Sys.Date(), ".csv")
feature_importance_name <- paste0("output/feature_importance_", Sys.Date(), ".csv")

ggplot2::ggsave(visual_name, visuals)
write.csv(scores$predictions, predictions_name)
write.csv(scores$metrics, metrics_name)
write.csv(scores$features, feature_importance_name)