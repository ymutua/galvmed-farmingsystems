# Create crop and urban masks from global datasets
# Last modified by John Mutua on 19/12/2025

library(terra)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"

# Load reference raster and input data
refRas <- rast(file.path(root, "Inputs/Raw_data/LPS/glps_gleam_61113_10km.tif"))
crops <- rast(file.path(root, "Inputs/Raw_data/Global Cropland Map/ifpri_cropland_global.tif"))
urban <- rast(file.path(root, "Inputs/Raw_data/Global_Urban_Areas/Zhao_etal2021_annual_urbanMap_global/annual_urbanMap_global_2020.tif"))

# Create output directories
crop_outdir <- file.path(root, "Inputs/Clean_data/CropMask")
urban_outdir <- file.path(root, "Inputs/Clean_data/UrbanAreaMask")
dir.create(crop_outdir, showWarnings = FALSE, recursive = TRUE)
dir.create(urban_outdir, showWarnings = FALSE, recursive = TRUE)

countries <- c("NGA", "KEN", "TZA")

for(i in countries) {
  aoi <- vect(paste0(root, "/Inputs/Raw_data/AdminBound/gadm40_", i, "_0.shp"))
  countryRefRas <- crop(refRas, aoi, mask = TRUE)
  
  # Create crop mask
  crop_mask <- crops %>% 
    crop(aoi, mask = TRUE) %>% 
    resample(countryRefRas, method = "bilinear") %>% 
    (\(x) ifel(x >= 10, 1, 0))()
  
  writeRaster(crop_mask, paste0(crop_outdir, "/CropMask_", i, ".tif"), overwrite = TRUE)
  
  # Create urban mask
  urban_mask <- urban %>% 
    crop(aoi, mask = TRUE) %>%  
    resample(countryRefRas, method = "near") %>% 
    (\(x) ifel(x == 1, 1, 0))()
  
  writeRaster(urban_mask, paste0(urban_outdir, "/UrbanMask_", i, ".tif"), overwrite = TRUE)
  
  cat("Processed masks for", i, "\n")
}