# 3D forest type maps with R - Gilgit-Baltistan
# Modified for Pakistan's Northern Areas

# Required libraries
libs <- c(
    "giscoR", "terra", "elevatr",
    "png", "rayshader", "magick",
    "sf", "geodata"
)

installed_libs <- libs %in% rownames(
    installed.packages()
)

if(any(installed_libs == F)){
    install.packages(
        libs[!installed_libs]
    )
}

invisible(lapply(
    libs, library,
    character.only = T
))

# 1. PAKISTAN BOUNDARIES
pakistan_sf <- giscoR::gisco_get_countries(
    country = "PK",
    resolution = "1"
)

# Create bounding box for Gilgit-Baltistan region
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

# 2. FOREST TYPE RASTER
url <- "https://s3-eu-west-1.amazonaws.com/vito.landcover.global/v3.0.1/2019/E060N40/E060N40_PROBAV_LC100_global_v3.0.1_2019-nrt_Forest-Type-layer_EPSG-4326.tif"

if(!file.exists(basename(url))) {
    download.file(
        url = url,
        destfile = basename(url),
        mode = "wb"
    )
}

forest_type <- terra::rast(basename(url))

# Print forest type values
vals <- terra::values(forest_type, dataframe = T)
names(vals)[1] <- "value"
print("Forest type values found:")
print(unique(vals$value))

# 3. CROP FOREST TYPE RASTER
crs_utm43n <- "+proj=utm +zone=43 +datum=WGS84 +units=m +no_defs"

gb_forest_type <- terra::crop(
    forest_type,
    terra::vect(gb_polygon),
    snap = "in",
    mask = T
) %>%
terra::project(crs_utm43n)

# Rest of your script...
# I've removed the rest to test if this basic part works first
