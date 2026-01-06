# Download Copernicus land use data

library(terra)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"
outdir <- file.path(root, "Inputs/Raw_data/CGLS")
dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

land_use_classes <- c("Crops", "BuiltUp")

for(luc in land_use_classes){
  filename <- paste0("PROBAV_LC100_global_v3.0.1_2019-nrt_", luc, "-CoverFraction-layer_EPSG-4326.tif")
  destfile <- file.path(outdir, filename)
  
  if(file.exists(destfile)){
    cat("File already exists:", luc, "\n")
  } else {
    cat("Downloading:", luc, "\n")
    download.file(paste0("https://zenodo.org/records/3939050/files/", filename), destfile, quiet = TRUE)
  }
}
