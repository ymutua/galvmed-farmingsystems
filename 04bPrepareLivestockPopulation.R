# Prepare livestock density layer
# Last modified by John Mutua on 8/12/2025

# Kenya=National Bureau of Statistics, National Agriculture Production report, 2024
# Nigeria=National Bureau of Statistics, National Agricultural Sample Census (NASC) report, 2022
# Tanzania=National Bureau of Statistics, Annual Agricultural Sample Survey, 2023/2024

library(terra)
library(dplyr)
library(tidyr)
library(readr)
library(sf)
library(stars)
library(exactextractr)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"
outdir <- file.path(root, "Inputs/Clean_data/LivestockPopulation")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

# Country configurations
countries_config <- list(
  KEN = list(
    file = "Kenya_Livestock population+Livestock farming households by county.xlsx",
    admin_col = "County"
  ),
  TZA = list(
    file = "Tanzania_Livestock population+Livestock farming households by county.xlsx",
    admin_col = "Region"
  ),
  NGA = list(
    file = "Nigeria_Livestock population+Livestock farming households by county.xlsx",
    admin_col = "State"
  )
)

countries <- c("NGA", "KEN", "TZA")
lvCategories <- c("CTL", "SHP", "GTS")

for(i in countries){
  
  refRas <- rast(paste0(root, "/Inputs/Clean_data/Farmsy/farmsys_", i, ".tif"))
  aoi <- vect(paste0(root, "/Inputs/Raw_data/AdminBound/gadm40_", i, "_0.shp"))
  
  # Initialize total livestock raster
  total_livestock <- NULL
  
  for(j in lvCategories){
    
    lvDensity <- rast(paste0(root, "/Inputs/Raw_data/Livestock_population/GLW4-2020.D-DA.", j, ".tif")) |>  
      crop(aoi, mask = TRUE)
    
    lvCount <- lvDensity * cellSize(lvDensity, unit = "km")
    
    res_ratio <- (res(lvCount)[1] / res(refRas)[1])^2
    lvCount <- resample(lvCount, refRas) / res_ratio
    
    # Add to total livestock count
    if(is.null(total_livestock)) {
      total_livestock <- lvCount
    } else {
      total_livestock <- total_livestock + lvCount
    }
    
    # Use configuration-based approach for all countries
    config <- countries_config[[i]]
    official_data <- readxl::read_xlsx(paste0(root, "/Inputs/Raw_data/Household_surveys/", config$file))
    
    aoi1 <- st_read(paste0(root, "/Inputs/Raw_data/AdminBound/gadm40_",i,"_1.shp"))
    
    species_col <- case_when(
      j == "CTL" ~ "Cattle",
      j == "SHP" ~ "Sheep", 
      j == "GTS" ~ "Goats"
    )
    
    officialLvPop <- official_data %>% 
      dplyr::select(all_of(c(config$admin_col, species_col))) %>%
      rename(NAME_1 = !!config$admin_col, officialPop = !!species_col)
    
    glwPop <- exact_extract(lvCount, aoi1, "sum")
    glwPop <- data.frame(NAME_1 = aoi1$NAME_1, glwPop = round(glwPop, 0))
      
    glwPop <- glwPop %>% 
      left_join(officialLvPop, by="NAME_1") %>% 
      mutate(PcChange = (officialPop - glwPop) / glwPop)
    
    aoi1lvPop <- aoi1 %>% left_join(glwPop, by="NAME_1")
    
    glwPopPopOut <- st_rasterize(sf = aoi1lvPop[, "PcChange"]) %>% 
      rast() %>% 
      crop(., ext(lvCount)) %>% 
      resample(., lvCount) %>% 
      mask(., mask = lvCount)
    
    writeRaster(glwPopPopOut, paste0(outdir, "/pcChange_",j,"_",i,".tif"), overwrite=TRUE)
    
    lvCountNew <- lvCount + lvCount*glwPopPopOut
    
    # Apply final scaling to match exact total
    target_total <- sum(officialLvPop$officialPop, na.rm=TRUE)
    current_total <- global(lvCountNew, "sum", na.rm=TRUE)[[1]]
    final_scaling <- target_total / current_total
    lvCountNew <- lvCountNew * final_scaling
    
    writeRaster(lvCountNew, paste0(outdir, "/", j, "_", i, "_calibrated2025.tif"), overwrite = TRUE)
    
    final_totals <- exact_extract(lvCountNew, aoi1, "sum")
    verification <- data.frame(NAME_1 = aoi1$NAME_1, 
                             official = glwPop$officialPop, 
                             calibrated = round(final_totals, 0))
    
    write.csv(verification, paste0(outdir, "/verification_", j, "_", i, ".csv"), row.names = FALSE)
    
  }
  
}

