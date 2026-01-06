# Allocate total livestock producers by system using processed data
# Last modified by John Mutua on 19/12/2025

library(dplyr)

options(scipen = 999)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"
outdir <- file.path(root, "Outputs")

# Read processed data for all countries
kenya_data <- read.csv(file.path(outdir, "Kenya_livestock_producers_by_system.csv")) %>%
  mutate(Country = "Kenya") %>%
  select(Country, System = system_name, Total_livestock_Producers = total_households)

tanzania_data <- read.csv(file.path(outdir, "Tanzania_livestock_producers_by_system.csv")) %>%
  mutate(Country = "Tanzania") %>%
  select(Country, System = system_name, Total_livestock_Producers = total_households)

nigeria_data <- read.csv(file.path(outdir, "Nigeria_livestock_producers_by_system.csv")) %>%
  mutate(Country = "Nigeria") %>%
  select(Country, System = system_name, Total_livestock_Producers = total_households)

# Combine all countries
livestock_producers_by_system <- bind_rows(kenya_data, tanzania_data, nigeria_data)

# Save results
write.csv(livestock_producers_by_system, file.path(outdir, "Livestock_producers_by_system.csv"), row.names = FALSE)

cat("Livestock producers by system compiled for all countries\n")
print(livestock_producers_by_system)
