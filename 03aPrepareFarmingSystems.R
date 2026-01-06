# Prepare production systems
# Last modified by John Mutua on 9/12/2024

#Libraries
library(terra)

# root folder
root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"

outdir <- file.path(root, "Inputs/Clean_data/Farmsy")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

# Load production systems and convert to numeric 1-15
lps_orig <- terra::rast(paste0(root, "/Inputs/Raw_data/LPS/glps_gleam_61113_10km.tif"))

countries <- c("NGA", "KEN", "TZA")

for(i in countries){
  
  # read AOI
  aoi <- vect(paste0(root, "/Inputs/Raw_data/AdminBound/gadm40_", i ,"_0.shp"))
  
  lps <- crop(lps_orig, aoi, mask=TRUE)
  
  #1=Pastoral, 2=Agro-pastoral, 3=Mixed-small scale, 4=Mixed-medium scale, 5=Periurban, NA=Other
  # LGY=1, LGA=2, LGH=3, LGT=4, MRY=5, MRA=6, MRH=7, MRT=8, MIY=9, MIA=10, MIH=11, MIT=12, Urban=13, Other=14, Unsuitable=15
  rcl <- matrix(c(1,1, 2,1, 3,1, 4,1, 5,2, 6,2, 7,3, 8,3, 9,3, 10,3, 11,3, 12,3, 13,5, 14,NA, 15,NA), ncol=2, byrow=TRUE)
  farmsy <- classify(lps, rcl)
  
  # Load field size and overlay with mixed systems
  field_size <- rast(paste0(root, "/Inputs/Clean_data/FieldSize/field_size_admin2_", i, ".tif"))
  
  # Split mixed systems by field size, keep original system if field size is NA
  farmsy <- ifel(farmsy == 3 & field_size == 1, 3,
                ifel(farmsy == 3 & field_size == 2, 4, farmsy))
  
  # Load crop mask and overlay
  crop_mask <- rast(paste0(root, "/Inputs/Clean_data/CropMask/CropMask_", i, ".tif"))
  farmsy <- ifel(farmsy == 1 & crop_mask == 1, 2, farmsy)
  
  # Load urban mask and overlay
  urban_mask <- rast(paste0(root, "/Inputs/Clean_data/UrbanAreaMask/UrbanMask_", i, ".tif"))
  farmsy <- ifel(urban_mask == 1, 5, farmsy)
  
  writeRaster(farmsy, paste0(outdir, "/farmsys_", i, ".tif"), overwrite=TRUE)
    
}
