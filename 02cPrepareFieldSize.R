# Process field sizes - global raster and admin-level analysis
# Last modified by John Mutua on 19/12/2025

library(sf)
library(dplyr)
library(terra)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"
outdir <- file.path(root, "Inputs/Clean_data/FieldSize")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

# Part 1: Reclassify global field size raster
cat("Processing global field size raster...\n")

field_size <- rast(paste0(root, "/Inputs/Raw_data/Global Field Sizes/dominant_field_size_categories.tif"))

# Reclassification matrix
# 0 - no fields; 3502 - Very large (>100 ha); 3503 - Large (16-100 ha)
# 3504 - Medium (2.56-16 ha); 3505 - Small (0.64-2.56 ha); 3506 - Very small (<0.64 ha)
rcl_matrix <- matrix(c(
  0, NA,
  3506, 1,  # Very small -> Small
  3505, 1,  # Small -> Small  
  3504, 2,  # Medium -> Medium
  3503, NA, # Large -> NA
  3502, NA  # Very large -> NA
), ncol = 2, byrow = TRUE)

field_size_recl <- classify(field_size, rcl_matrix)
writeRaster(field_size_recl, paste0(outdir, "/field_size_small_medium.tif"), overwrite = TRUE)

# Part 2: Calculate dominant field size by admin boundaries
cat("Processing admin-level field sizes...\n")

field_data <- read.csv(paste0(root, "/Inputs/Raw_data/Global Field Sizes/estimated_dominant_field_sizes.csv"))

# Remove rows with missing coordinates, no fields, or NA
field_data <- field_data[complete.cases(field_data[c("x", "y", "field_size")]) & 
                        field_data$field_size != 3507, ]

field_points <- st_as_sf(field_data, coords = c("x", "y"), crs = 4326)

countries <- c("NGA", "KEN", "TZA")

for(country in countries) {
  cat("Processing", country, "...\n")
  
  # Clip field points to country boundary
  admin0 <- st_read(paste0(root, "/Inputs/Raw_data/AdminBound/gadm40_", country, "_0.shp"), quiet = TRUE)
  country_points <- st_intersection(field_points, admin0)
  
  # Read admin boundaries
  admin2 <- st_read(paste0(root, "/Inputs/Raw_data/AdminBound/gadm40_", country, "_2.shp"), quiet = TRUE)
  
  # Spatial join and calculate dominant field size
  admin_fields <- st_intersection(country_points, admin2)
  
  country_field <- admin_fields %>%
    st_drop_geometry() %>%
    group_by(NAME_2, field_size) %>%
    summarise(count = n(), .groups = "drop") %>%
    group_by(NAME_2) %>%
    slice_max(count, n = 1) %>%
    select(NAME_2, field_size) %>%
    rename(dominant_size = field_size)
  
  # Join with admin boundaries and rasterize
  admin2_field <- admin2 %>%
    left_join(country_field, by = "NAME_2") %>%
    select(NAME_2, dominant_size)
  
  ref_raster <- rast(paste0(root, "/Inputs/Clean_data/Farmsy/farmsys_", country, ".tif"))
  field_raster <- rasterize(admin2_field, ref_raster, field = "dominant_size")
  
  # Reclassify and gap fill
  field_raster <- ifel(field_raster %in% c(3505, 3506), 1, 
                      ifel(field_raster %in% c(3502, 3503, 3504), 2, NA))
  
  cropMask <- rast(paste0(root, "/Inputs/Clean_data/CropMask/CropMask_", country, ".tif"))
  field_raster <- focal(field_raster, w = matrix(1, 3, 3), fun = "modal", na.policy = "only", na.rm = TRUE)
  field_raster <- mask(field_raster, cropMask, maskvalue = 0)
  
  writeRaster(field_raster, paste0(outdir, "/field_size_admin2_", country, ".tif"), overwrite = TRUE)
}

cat("Field size processing complete\n")
cat("1 = Small fields (<2.56 ha)\n")
cat("2 = Medium fields (2.56-16 ha)\n")