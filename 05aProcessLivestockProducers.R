# Process Kenya and Tanzania livestock producers from admin data to farming systems
# Last modified by John Mutua on 19/12/2025

# Kenya=National Bureau of Statistics, National Agriculture Production report, 2024
# Nigeria=National Bureau of Statistics, National Agricultural Sample Census (NASC) report, 2022
# Tanzania=National Bureau of Statistics, Annual Agricultural Sample Survey, 2023/2024

library(readxl)
library(dplyr)
library(tidyr)
library(sf)
library(terra)
library(exactextractr)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"

# Country configurations
countries <- list(
  Kenya = list(
    file = "Kenya_Livestock population+Livestock farming households by county.xlsx",
    admin_file = "gadm40_KEN_1.shp",
    farmsy_file = "farmsys_KEN.tif",
    admin_col = "County",
    data_col = "Livestock Farming Households"
  ),
  Tanzania = list(
    file = "Tanzania_Livestock population+Livestock farming households by county.xlsx",
    admin_file = "gadm40_TZA_1.shp", 
    farmsy_file = "farmsys_TZA.tif",
    admin_col = "Region",
    data_col = "Livestock Farming Households"
  ),
  Nigeria = list(
    file = "Nigeria_Livestock population+Livestock farming households by county.xlsx",
    admin_file = "gadm40_NGA_1.shp",
    farmsy_file = "farmsys_NGA.tif", 
    admin_col = "State",
    data_col = "Agricultural households",
    livestock_proportion = 0.48
  )
)

for(country_name in names(countries)) {
  config <- countries[[country_name]]
  
  # Load data
  country_data <- read_xlsx(file.path(root, "Inputs/Raw_data/Household_surveys", config$file))
  admin_bounds <- st_read(file.path(root, "Inputs/Raw_data/AdminBound", config$admin_file), quiet = TRUE)
  farmsy <- rast(file.path(root, "Inputs/Clean_data/Farmsy", config$farmsy_file))
  
  # Apply livestock proportion for Nigeria (53% of agricultural households are livestock producers)
  if(country_name == "Nigeria") {
    country_data[[config$data_col]] <- round(country_data[[config$data_col]] * config$livestock_proportion)
  }
  
  # Merge and calculate proportions
  admin_data <- admin_bounds %>% left_join(country_data, by = c("NAME_1" = config$admin_col))
  system_props <- exact_extract(farmsy, admin_data, "frac", append_cols = "NAME_1") %>%
    select(NAME_1, starts_with("frac_")) %>%
    pivot_longer(cols = starts_with("frac_"), names_to = "system", values_to = "proportion") %>%
    mutate(system = as.numeric(gsub("frac_", "", system))) %>%
    filter(!is.na(system) & system %in% 1:5 & proportion > 0)
  
  # Transform to farming systems
  livestock_by_system <- system_props %>%
    left_join(st_drop_geometry(admin_data), by = "NAME_1") %>%
    mutate(livestock_households = !!sym(config$data_col) * proportion) %>%
    group_by(system) %>%
    summarise(total_households = sum(livestock_households, na.rm = TRUE), .groups = "drop") %>%
    mutate(system_name = c("Pastoral", "Agro-pastoral", "Mixed-small scale", "Mixed-medium scale", "Urban and periurban")[system])
  
  # Add commercial and scale to original total
  original_total <- sum(country_data[[config$data_col]], na.rm = TRUE)
  commercial_producers <- round(original_total * 0.0001)
  
  livestock_by_system <- bind_rows(
    livestock_by_system %>% mutate(total_households = round(total_households * (original_total - commercial_producers) / sum(total_households))),
    data.frame(system = 6, total_households = commercial_producers, system_name = "Large-scale commercial")
  )
  
  # Adjust to match exact total (Tanzania only needs this)
  if(country_name == "Tanzania") {
    current_total <- sum(livestock_by_system$total_households)
    if(current_total != original_total) {
      diff <- original_total - current_total
      livestock_by_system$total_households[1] <- livestock_by_system$total_households[1] + diff
    }
  }
  
  # Save and display
  write.csv(livestock_by_system, file.path(root, paste0("Outputs/", country_name, "_livestock_producers_by_system.csv")), row.names = FALSE)
  cat(country_name, "livestock producers transformed to farming systems\n")
  print(livestock_by_system)
}

# Verification against official statistics
cat("\n=== VERIFICATION AGAINST OFFICIAL STATISTICS ===\n")
for(country_name in names(countries)) {
  config <- countries[[country_name]]
  country_data <- read_xlsx(file.path(root, "Inputs/Raw_data/Household_surveys", config$file))
  processed_data <- read.csv(file.path(root, paste0("Outputs/", country_name, "_livestock_producers_by_system.csv")))
  
  original_total <- sum(country_data[[config$data_col]], na.rm = TRUE)
  processed_total <- sum(processed_data$total_households)
  
  if(country_name == "Nigeria") {
    expected_total <- round(original_total * config$livestock_proportion)
    cat(sprintf("%s: Agricultural HH = %s, Expected livestock (48%%) = %s, Processed = %s, Match = %s\n", 
                country_name, format(original_total, big.mark=","), 
                format(expected_total, big.mark=","), format(processed_total, big.mark=","),
                abs(processed_total - expected_total) <= 10))
  } else {
    cat(sprintf("%s: Official = %s, Processed = %s, Match = %s\n", 
                country_name, format(original_total, big.mark=","), 
                format(processed_total, big.mark=","),
                abs(processed_total - original_total) <= 10))
  }
}
