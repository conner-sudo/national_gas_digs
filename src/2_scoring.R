library(dplyr)
library(MASS)

run_model <- function(df_clean, model_path = "negative_binomial_digs.rds"){
  
  if (nrow(df_clean) == 0) {stop("No data to score, make sure the data has blank entries for digs you want to predict")}
  
  model <- readRDS(model_path)
  
  # Predict on log-link to compute confidence intervals
  link_predicted <- predict(model, df_clean, type = "link", se.fit = TRUE)
  
  inv_link <- family(model)$linkinv
  
  theta <- model$theta
  
  # Generate table of feature importance, metrics, and predictions
  feature_impact <- broom::tidy(model, conf.int = TRUE, exponentiate = TRUE) %>%
    
    filter(term != "(Intercept)") %>%
    
    mutate(
      
      percent_change = round((estimate-1)*100, 2),
      
      impact = case_when(
        p.value >= 0.05 ~ "Not statistically significant",
        estimate > 1 ~ "Increases digs",
        estimate < 1 ~ "Decreases digs"
      )
      
    ) %>%
    
    dplyr::select(
      term,
      
      incidence_rate_ratio = estimate,
      
      percent_change,
      
      ci_lower = conf.low,
      
      ci_upper = conf.high,
      
      p_value = p.value,
      
      impact
      
    )
  
  df_score <- df_clean %>%
    
    mutate(
      
      predicted_digs = inv_link(link_predicted$fit),
      
      ci_lower = inv_link(link_predicted$fit-1.96*link_predicted$se.fit),
      
      ci_upper = inv_link(link_predicted$fit+1.96*link_predicted$se.fit),
      
      predicted_lower = qnbinom(0.025, mu = predicted_digs, size = theta),
      
      pred_upper = qnbinom(0.975, mu = predicted_digs, size = theta),
      
      digs_per_run = NULL
      
    )
  
  df_metrics <- tibble(
    
    segments_scored = nrow(df_score),
    
    total_pred_digs = round(sum(df_score$predicted_digs, na.rm = TRUE), 1),
    
    mean_pred_digs  = round(mean(df_score$predicted_digs, na.rm = TRUE), 3),
    
    median_pred_digs = round(median(df_score$predicted_digs, na.rm = TRUE), 3),
    
    max_pred_digs = round(max(df_score$predicted_digs, na.rm = TRUE), 3),
    
    mean_95_ci_width = round(mean(df_score$ci_upper - df_score$ci_lower, na.rm = TRUE), 3)
    
  )
  
  # Output a named list so we can call either data frame
  return(
    list(
      predictions = df_score,
      metrics = df_metrics,
      features = feature_impact
    )
  )
}