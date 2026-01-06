# Read DHS data and search for livestock questions
# Last modified by John Mutua on 18/12/2025

library(haven)
library(dplyr)
library(sf)
library(terra)
library(rlang)

root <- "/Users/s2255815/Library/CloudStorage/OneDrive-UniversityofEdinburgh/Work/Projects/GALVmed/Analysis"
dhs_dir <- file.path(root, "Inputs/Raw_data/Household_surveys/DHS")

# Note: DHS data must be downloaded manually from dhsprogram.com
# Save files to the dhs_dir path above before running this script

countries <- c("KE", "NG", "TZ")
country_codes <- c(KE = "KEN", NG = "NGA", TZ = "TZA")
system_names <- c("1" = "Pastoral", "2" = "Agro-pastoral", "3" = "Mixed-small scale", 
                  "4" = "Mixed-medium scale", "5" = "Urban and periurban")
# DHS standard livestock variables
livestock_vars_dhs <- c("hv246", "hv247", "hv248", "hv249", "hv246a", "hv247a", "hv248a")
livestock_keywords <- c("cattle", "cow", "camel", "goat", "sheep", "livestock", "animal", "herd")

# Function to search for livestock variables
search_livestock <- function(data, dataset_name) {
  var_names <- names(data)
  
  # First check for standard DHS livestock variables
  found_dhs_vars <- intersect(livestock_vars_dhs, var_names)
  
  # Then search by keywords
  var_labels <- sapply(data, function(x) attr(x, "label"))
  keyword_vars <- c()
  for(keyword in livestock_keywords) {
    matches <- grep(keyword, c(var_names, var_labels), ignore.case = TRUE)
    if(length(matches) > 0) {
      keyword_vars <- c(keyword_vars, var_names[matches[matches <= length(var_names)]])
    }
  }
  
  livestock_vars <- unique(c(found_dhs_vars, keyword_vars))
  
  if(length(livestock_vars) > 0) {
    cat("\n", dataset_name, "- Livestock variables found:\n")
    for(var in livestock_vars) {
      cat("  ", var, ":", attr(data[[var]], "label"), "\n")
    }
    return(livestock_vars)
  }
  return(NULL)
}

# Search through household datasets and merge with GPS data
for(country in countries) {
  cat("\n=== COUNTRY:", country, "===\n")
  
  country_dir <- list.dirs(dhs_dir, recursive = FALSE)[grep(country, list.dirs(dhs_dir, recursive = FALSE))]
  
  if(length(country_dir) > 0) {
    # Read GPS data
    gps_dir <- list.dirs(country_dir, recursive = FALSE)[grep("GE", list.dirs(country_dir, recursive = FALSE))]
    cat("GPS directories found:", length(gps_dir), "\n")
    gps_data <- NULL
    
    if(length(gps_dir) > 0) {
      shp_file <- list.files(gps_dir, pattern = ".shp$", full.names = TRUE)
      cat("Shapefile found:", length(shp_file) > 0, "\n")
      if(length(shp_file) > 0) {
        gps_data <- st_read(shp_file[1], quiet = TRUE)
        cat("GPS data loaded:", nrow(gps_data), "clusters\n")
        cat("GPS columns:", paste(names(gps_data)[1:5], collapse = ", "), "...\n")
      }
    }
    
    # Read household data
    hr_dirs <- list.dirs(country_dir, recursive = FALSE)[grep("HR", list.dirs(country_dir, recursive = FALSE))]
    
    for(hr_dir in hr_dirs) {
      dta_files <- list.files(hr_dir, pattern = ".dta$|.DTA$", full.names = TRUE)
      
      for(dta_file in dta_files) {
        cat("\nReading:", basename(dta_file), "\n")
        tryCatch({
          data <- read_dta(dta_file)
          livestock_vars <- search_livestock(data, basename(dta_file))
          cat("  Data columns:", paste(names(data)[1:10], collapse = ", "), "...\n")
          cat("  Livestock vars found:", length(livestock_vars), "\n")
          
          # Merge with GPS if available and livestock variables found
          if(!is.null(gps_data) && !is.null(livestock_vars)) {
            # Common cluster ID variables: hv001, v001, or similar
            cluster_var <- intersect(c("hv001", "v001", "cluster"), names(data))[1]
            gps_cluster_var <- intersect(c("DHSCLUST", "hv001", "v001"), names(gps_data))[1]
            cat("  Cluster variable:", cluster_var, "GPS cluster var:", gps_cluster_var, "\n")
            
            if(!is.na(cluster_var) && !is.na(gps_cluster_var)) {
              gps_df <- st_drop_geometry(gps_data)
              merged_data <- data %>% 
                left_join(gps_df, by = setNames(gps_cluster_var, cluster_var))
              cat("  Merged with GPS data using", cluster_var, "=", gps_cluster_var, "\n")
              
              # Save merged dataset with livestock and GPS for each country
              outdir <- file.path(root, "Outputs")
              dir.create(outdir, showWarnings = FALSE, recursive = TRUE)
              
              outfile <- file.path(outdir, paste0(country, "_", gsub(".dta$|.DTA$", "", basename(dta_file)), "_livestock_producers.csv"))
              
              # Select specific livestock variables and coordinates
              livestock_keep <- intersect(c("hv246", "hv246a"), names(merged_data))
              coord_cols <- names(merged_data)[grepl("LAT|LON|URBAN|REGION", names(merged_data), ignore.case = TRUE)]
              
              final_data <- merged_data %>% 
                select(all_of(c(cluster_var, livestock_keep, coord_cols)))
              
              # Extract farming systems using coordinates
              if(any(grepl("LAT|LON", names(final_data), ignore.case = TRUE))) {
                lat_col <- names(final_data)[grepl("LAT", names(final_data), ignore.case = TRUE)][1]
                lon_col <- names(final_data)[grepl("LON", names(final_data), ignore.case = TRUE)][1]
                
                if(!is.na(lat_col) && !is.na(lon_col)) {
                  # Load farming system raster
                  farmsy_file <- file.path(root, "Inputs/Clean_data/Farmsy", paste0("farmsys_", country_codes[country], ".tif"))
                  
                  if(!file.exists(farmsy_file)) {
                    cat("  Farming system file not found, checking available files...\n")
                    available_files <- list.files(file.path(root, "Inputs/Clean_data/Farmsy"), pattern = ".tif$")
                    cat("  Available files:", paste(available_files, collapse = ", "), "\n")
                    return()
                  }
                  
                  farmsy_raster <- rast(farmsy_file)
                  
                  # Create spatial points
                  coords <- final_data[, c(lon_col, lat_col)]
                  coords <- coords[complete.cases(coords), ]
                  
                  if(nrow(coords) > 0) {
                    points <- vect(coords, geom = c(lon_col, lat_col), crs = "EPSG:4326")
                    
                    # Extract farming system values
                    farming_systems <- extract(farmsy_raster, points)
                    
                    # Add farming system to data
                    final_data$farming_system <- NA
                    final_data$farming_system[complete.cases(final_data[, c(lon_col, lat_col)])] <- farming_systems[, 2]
                    
                    # Add farming system names
                    final_data$system_name <- system_names[as.character(final_data$farming_system)]
                    
                    cat("  Added farming systems and names\n")
                  }
                }
              }
              
              write.csv(final_data, outfile, row.names = FALSE)
              cat("  Saved:", basename(outfile), "with", nrow(final_data), "rows\n")
              
              # Calculate proportions by farming system
              if(!is.null(livestock_keep) && length(livestock_keep) > 0 && "system_name" %in% names(final_data)) {
                livestock_col <- livestock_keep[1]
                proportions <- final_data %>%
                  filter(!is.na(system_name) & !is.na(!!sym(livestock_col))) %>%
                  mutate(has_livestock = ifelse(!!sym(livestock_col) > 0, "Livestock producer", "Non-livestock producer")) %>%
                  group_by(system_name, has_livestock) %>%
                  summarise(count = n(), .groups = "drop") %>%
                  group_by(system_name) %>%
                  mutate(proportion = count / sum(count))
                
                # Filter producers only and normalize to sum to 1
                producers_only <- proportions %>%
                  filter(has_livestock == "Livestock producer") %>%
                  ungroup() %>%
                  mutate(normalized_proportion = count / sum(count))
                
                # Add large-scale commercial system with 0.01% proportion
                commercial_row <- data.frame(
                  system_name = "Large-scale commercial",
                  has_livestock = "Livestock producer",
                  count = 1,
                  proportion = 0.0001,
                  normalized_proportion = 0.0001
                )
                
                producers_only <- bind_rows(producers_only, commercial_row) %>%
                  mutate(normalized_proportion = normalized_proportion / sum(normalized_proportion))
                
                prop_file <- file.path(outdir, paste0(country, "_livestock_producers_proportions_by_system.csv"))
                write.csv(producers_only, prop_file, row.names = FALSE)
                cat("  Saved proportions:", basename(prop_file), "\n")
              }
            }
          }
        }, error = function(e) {
          cat("Error reading file:", e$message, "\n")
        })
      }
    }
  }
}
