library(dplyr)

clean_pipeline_data <- function(file_path = "input/nts_digs_data.xlsx"){
  
  # Ingest the file
  df_raw <- readxl::read_excel(file_path) %>% janitor::clean_names()
  
  # Clean entire data set
  df_initiate <- df_raw %>%
    
    # Remove entries that already have a dig logged
    filter(is.na(digs_per_run)) %>%
    
    mutate(
      
      # Convert coating into a factor, convert anything that isnt coal tar or FBE into an NA
      # This stops our model throwing an error or trying to make baseless predictions
      coating = factor(coating, levels = c("Coal Tar", "FBE")),
      
      # Convert steel_grade into a numeric
      steel_grade = readr::parse_number(steel_grade)
      
    )
  
  # Impute missing pipe features
  pipe_feature_imputer <- readRDS("pipe_imputer.rds")
  
  # Note: Imputed features introduce upstream estimation error that propagates
  # into downstream calculations (e.g., hoop_stress, design_factor). And thus my model's own error.
  
  df_impute <- recipes::bake(pipe_feature_imputer, new_data = df_initiate)
  
  df_clean <- df_impute %>%
    # Now that our data has no more NAs for our pipe features, we can start feature engineering
    mutate(

      hoop_stress = (operating_pressure*actual_diameter)/(2*wall_thickness),

      design_factor = (hoop_stress*0.1)/(steel_grade*6.89476),

      log_corrosion_rate = log1p(corrosion_features/segement_length)
      
    ) %>%
    
    # MASS has an identical function, call the package to enforce the correct function
    dplyr::select(digs_per_run,
                  segement_length,
                  log_corrosion_rate,
                  coating,
                  design_factor,
                  year_of_ili_run,
                  reference
                  )
  
  return(df_clean)
  
}