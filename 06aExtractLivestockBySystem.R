# Extract livestock numbers per country per farming system
# Last modified by John Mutua on 9/12/2024

library(terra)
library(dplyr)
library(tidyr)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"

outdir <- file.path(root, "Outputs")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

countries <- c("NGA", "KEN", "TZA")
country_names <- c(NGA = "Nigeria", KEN = "Kenya", TZA = "Tanzania")
lvCategories <- c("CTL", "SHP", "GTS")
species_names <- c(CTL = "Cattle", SHP = "Sheep", GTS = "Goats")

results <- list()

for(i in countries){
  
  farmsy <- rast(paste0(root, "/Inputs/Clean_data/Farmsy/farmsys_", i, ".tif"))
  
  for(j in lvCategories){
    
    lvCount <- rast(paste0(root, "/Inputs/Clean_data/LivestockPopulation/", j, "_", i, "_calibrated2025.tif"))
    
    # Extract livestock count by farming system
    livestock_by_system <- zonal(lvCount, farmsy, fun = "sum", na.rm = TRUE)
    
    livestock_by_system <- livestock_by_system %>% 
      mutate(Country = country_names[i],
             Species = species_names[j]) %>% 
      rename(System = 1, Population = 2) %>% 
      select(Country, Species, System, Population)
    
    results[[paste(i, j, sep = "_")]] <- livestock_by_system
  }
}

# Combine all results
livestock_summary <- bind_rows(results)

# Check for NA systems
cat("Unique systems found:", unique(livestock_summary$System), "\n")

# Load official data from Excel files
official_data <- data.frame(
  Country = c("Nigeria", "Nigeria", "Nigeria", "Kenya", "Kenya", "Kenya", "Tanzania", "Tanzania", "Tanzania"),
  Species = c("Cattle", "Sheep", "Goats", "Cattle", "Sheep", "Goats", "Cattle", "Sheep", "Goats"),
  Population = c(58490000, 63970000, 124070000, 21880000, 23210000, 34990000, 33790000, 8490000, 24530000)
)

# System names
system_names <- c(`1` = "Pastoral", `2` = "Agro-pastoral", `3` = "Mixed-small scale", `4` = "Mixed-medium scale", 
                  `5` = "Urban and periurban") # `6` = "Large-scale commercial" to be added later

# Commercial system percentages
commercial_pct <- c(Cattle = 0.01, Sheep = NA, Goats = NA)

# Calibrate to FAO totals
livestock_calibrated <- livestock_summary %>% 
  filter(!is.na(System)) %>% 
  group_by(Country, Species) %>% 
  mutate(Total_Estimated = sum(Population, na.rm = TRUE)) %>% 
  ungroup() %>% 
  left_join(official_data %>% select(Country, Species, Official_Total = Population), by = c("Country", "Species")) %>% 
  mutate(Commercial_Pop = ifelse(Species == "Cattle", round(Official_Total * 0.01), 0),
         Remaining_Official = Official_Total - Commercial_Pop,
         Scaling_Factor = Remaining_Official / Total_Estimated,
         Population_Calibrated = round(Population * Scaling_Factor),
         System_Name = system_names[as.character(System)]) %>% 
  select(Country, Species, System, System_Name, Population_Original = Population, Population_Calibrated, Official_Total, Scaling_Factor)

# Add commercial systems
# Nigeria cattle commercial (1%)
# Tanzania cattle commercial (1%)
commercial_systems <- livestock_calibrated %>% 
  filter(Species == "Cattle") %>% 
  group_by(Country, Species) %>% 
  summarise(Commercial_Pop = first(Official_Total) * 0.01, .groups = "drop") %>% 
  mutate(System = 6, System_Name = "Large-scale commercial", 
         Population_Original = 0, Population_Calibrated = round(Commercial_Pop),
         Official_Total = NA, Scaling_Factor = NA) %>% 
  select(Country, Species, System, System_Name, Population_Original, Population_Calibrated, Official_Total, Scaling_Factor)

livestock_calibrated <- bind_rows(livestock_calibrated, commercial_systems)

write.csv(livestock_calibrated, paste0(outdir, "/Livestock_population_by_system.csv"), row.names = FALSE)

# Check totals
summary_check <- livestock_calibrated %>% 
  group_by(Country, Species) %>% 
  summarise(Original_Total = sum(Population_Original, na.rm = TRUE),
            Calibrated_Total = sum(Population_Calibrated, na.rm = TRUE),
            Official_Total = first(Official_Total),
            .groups = "drop")


