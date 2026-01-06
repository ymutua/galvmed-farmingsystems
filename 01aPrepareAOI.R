# Get area of interest
# Author: John Mutua
# Last modified: 6/12/2025

library(geodata)
library(sf)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"
countries <- c("NGA", "KEN", "TZA")
admin_levels <- c(0, 1, 2, 3)

outdir <- file.path(root, "Inputs/Raw_data/AdminBound")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

for(i in countries){
  for(j in admin_levels){
    outfile <- file.path(outdir, paste0("gadm40_", i, "_", j, ".shp"))
    if(file.exists(outfile)) next
    
    aoi <- gadm(country = i, level = j, path = outdir, version = "latest") %>%  st_as_sf()
    write_sf(aoi, outfile, append = FALSE)
  }
}
