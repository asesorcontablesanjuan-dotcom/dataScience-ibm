#!/usr/bin/env Rscript
options(encoding = "UTF-8")

# 3D forest type maps with R - Gilgit-Baltistan
# Modified for Pakistan's Northern Areas

# First, ensure all packages are installed
install_if_missing <- function(packages) {
  new_packages <- packages[!(packages %in% installed.packages()[,"Package"])]
  if(length(new_packages)) install.packages(new_packages, repos="https://cran.rstudio.com/")
}

libs <- c(
    "giscoR", "terra", "elevatr",
    "png", "rayshader", "magick",
    "sf", "geodata"
)

install_if_missing(libs)

# Load all required libraries
for(lib in libs) {
    library(lib, character.only = TRUE)
}

# Rest of your code...
tryCatch({
    # 1. PAKISTAN BOUNDARIES
    pakistan_sf <- giscoR::gisco_get_countries(
        country = "PK",
        resolution = "1"
    )
    
    # Create bounding box for Gilgit-Baltistan
    gb_bounds <- data.frame(
        longitude = c(73.5, 77.8, 77.8, 73.5, 73.5),
        latitude = c(34.5, 34.5, 37.1, 37.1, 34.5)
    )
    
    # Convert to sf polygon
    gb_polygon <- gb_bounds %>%
        sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326) %>%
        sf::st_combine() %>%
        sf::st_cast("POLYGON") %>%
        sf::st_sf()
    
    print("Step 1 completed: Created Pakistan boundaries")
    
    # 2. FOREST TYPE RASTER
    url <- "https://s3-eu-west-1.amazonaws.com/vito.landcover.global/v3.0.1/2019/E060N40/E060N40_PROBAV_LC100_global_v3.0.1_2019-nrt_Forest-Type-layer_EPSG-4326.tif"
    
    if(!file.exists(basename(url))) {
        download.file(url = url, destfile = basename(url), mode = "wb")
    }
    
    forest_type <- terra::rast(basename(url))
    print("Step 2 completed: Downloaded forest type data")
    
    # Continue with the rest of your processing...
    print("Processing complete!")
    
}, error = function(e) {
    print(paste("Error occurred:", e))
    quit(status = 1)
})
