library(ggplot2)
library(dplyr)

create_visuals <- function(scores){
  
  scores$predictions <- scores$predictions %>% 
    # Remove any NAs from predicted digs
    filter(!is.na(predicted_digs)) %>%
    mutate(
      # Convert back into corrosion features
      corrosion_features = expm1(log_corrosion_rate)*segement_length
    )
  
  predicted_v_features <-
    ggplot(scores$predictions) +
    theme_bw() +
    geom_linerange(
      aes(x = corrosion_features, ymin = ci_lower, ymax = ci_upper),
      linewidth = 0.6,
      alpha = 0.35
    ) +
    geom_point(
      aes(corrosion_features,
          predicted_digs,
          col = coating,
          size = design_factor
          )
      ) +
    labs(
      title    = "Predicted Pipeline Digs by Corrosion, Coating & Design Factor",
      subtitle = paste0(
        "Scored segments with Coal Tar or FBE coating ",
        "(Total Predicted Digs = ",
        ceiling(sum(scores$predictions$predicted_digs)),
        ")"
        ),
      x        = "Corrosion Features",
      y        = "Predicted Digs",
      color    = "Coating Type",
      size     = "Design Factor"
    )
  
  return(predicted_v_features)
}


  
  