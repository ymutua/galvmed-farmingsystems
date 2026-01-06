# Get national livestock population from FAO

library(FAOSTAT)
library(readr)
library(dplyr)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"
outdir <- file.path(root, "Inputs/Raw_data/Livestock_population")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

outdir_final <- file.path(root, "Inputs/Clean_data/LivestockPopulation")
dir.create(outdir_final, showWarnings = FALSE, recursive = TRUE)

# Download FAO data if not exists
zip_file <- file.path(outdir, "Production_Crops_Livestock_E_All_Data_(Normalized).zip")
if(!file.exists(zip_file)){
  get_faostat_bulk(code = "QCL", data_folder = outdir)
} else {
  cat("File already exists, skipping download\n")
}

# Unzip
file_name <- sub("\\.zip$", "", basename(zip_file))
unzip(zip_file, exdir = file.path(outdir, file_name))

# Process livestock data
read_csv(file.path(outdir, file_name, "Production_Crops_Livestock_E_All_Data_(Normalized).csv"), show_col_types = FALSE) %>% 
  filter(Item %in% c("Cattle", "Goats", "Sheep"), 
         Area %in% c("Nigeria", "Kenya", "United Republic of Tanzania"), 
         Year == 2023) %>% 
  mutate(Area = if_else(Area == "United Republic of Tanzania", "Tanzania", Area)) %>% 
  select(Country = Area, Species = Item, Year, Population = Value) %>% 
  write_csv(file.path(outdir_final, "FAOSTAT_livestock_data.csv"))
