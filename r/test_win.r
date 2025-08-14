libs <- c(
    "giscoR", "terra", "elevatr",
    "png", "rayshader", "magick",
    "sf", "geodata"
)

for(package in libs) {
    if(!require(package, character.only = TRUE)) {
        install.packages(package, repos="https://cloud.r-project.org/")
    }
}

invisible(lapply(
    libs, library,
    character.only = T
))

# 1. PAKISTAN BOUNDARIES
#-----------------------

# Get Pakistan country boundary
pakistan_sf <- giscoR::gisco_get_countries(
    country = "PK",
    resolution = "1"
)

# Since giscoR doesn't have provincial boundaries for Pakistan,
# we'll create a bounding box for Gilgit-Baltistan region
# Approximate coordinates for Gilgit-Baltistan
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

# Alternative: Use approximate Gilgit-Baltistan boundary
# You can also manually draw or get precise boundary from other sources

# 2. FOREST TYPE RASTER (Central Asia region)
#--------------------------------------------

# For Central/South Asia, we need different tile
# This covers the region including northern Pakistan
url <- "https://s3-eu-west-1.amazonaws.com/vito.landcover.global/v3.0.1/2019/E060N40/E060N40_PROBAV_LC100_global_v3.0.1_2019-nrt_Forest-Type-layer_EPSG-4326.tif"

# Check if file already exists
if(!file.exists(basename(url))) {
    download.file(
        url = url,
        destfile = basename(url),
        mode = "wb"
    )
}

forest_type <- terra::rast(
    basename(url)
)

vals <- terra::values(
    forest_type,
    dataframe = T
)

names(vals)[1] <- "value"
print("Forest type values found:")
print(unique(vals$value))

# 3. CROP FOREST TYPE RASTER FOR GILGIT-BALTISTAN
#------------------------------------------------

# Use UTM Zone 43N for Pakistan (better for northern areas)
crs_utm43n <- "+proj=utm +zone=43 +datum=WGS84 +units=m +no_defs"

# Crop forest type to Gilgit-Baltistan region
gb_forest_type <- terra::crop(
    forest_type,
    terra::vect(gb_polygon),
    snap = "in",
    mask = T
) %>%
terra::project(crs_utm43n)

# Plot to check
terra::plot(gb_forest_type, main = "Forest Types - Gilgit-Baltistan")

# 4. FOREST TYPE RASTER TO IMAGE
#-------------------------------

# Colors for different forest types (adapted for mountain regions)
cols <- c(
    "#2c3e50", # Dark blue-gray (Unknown/Non-forest)
    "#27ae60", # Green (Evergreen needle leaf - common in GB)
    "#f39c12", # Orange (Deciduous broad leaf)
    "#8e44ad", # Purple (Mixed forests)
    "#34495e"  # Dark gray (Additional category if needed)
)

# Check what values we actually have in our cropped data
actual_values <- unique(terra::values(gb_forest_type, na.rm = TRUE))
print("Actual forest values in Gilgit-Baltistan:")
print(actual_values)

# Map colors to actual values found
from <- actual_values[!is.na(actual_values)]
to <- t(col2rgb(cols[1:length(from)]))

forest_terra <- na.omit(gb_forest_type)

forest_type_image <- terra::subst(
    forest_terra,
    from,
    to,
    names = cols[1:length(from)]
)

terra::plotRGB(forest_type_image, main = "RGB Forest Map")

# Save forest image
img_file <- "gilgit-baltistan-forest-image.png"
terra::writeRaster(
    forest_type_image,
    img_file,
    overwrite = T,
    NAflag = 255
)

img <- png::readPNG(img_file)

# 5. ELEVATION RASTER FOR GILGIT-BALTISTAN
#-----------------------------------------

print("Downloading elevation data for Gilgit-Baltistan...")

# Get elevation data (this might take some time due to mountainous terrain)
tryCatch({
    elev <- elevatr::get_elev_raster(
        locations = gb_polygon,
        z = 9,  # Good resolution for large mountainous area
        clip = "locations"
    )
}, error = function(e) {
    print("Error downloading elevation data. Please check your internet connection.")
    print(e)
    stop("Failed to download elevation data")
})

# Project to UTM
elev_utm <- elev %>%
    terra::rast() %>%
    terra::project(crs_utm43n)

# Convert to matrix for rayshader
elmat <- rayshader::raster_to_matrix(elev_utm)

print(paste("Elevation range:", min(elmat, na.rm=T), "to", max(elmat, na.rm=T), "meters"))

# 6. RENDER 3D SCENE
#------------------

h <- nrow(elev_utm)
w <- ncol(elev_utm)

print("Rendering 3D scene...")

elmat %>%
    rayshader::height_shade(
        texture = colorRampPalette(
            c("#f7f7f7", "#cccccc")  # Light gray to white for snow-capped peaks
        )(512)
    ) %>%
    rayshader::add_overlay(
        img,
        alphalayer = .8,  # Slightly more transparent for mountain terrain
        alphacolor = "white"
    ) %>%
    rayshader::add_shadow(
        rayshader::lamb_shade(
            elmat,
            zscale = 30,  # Adjusted for high elevation terrain
            sunaltitude = 45,  # Lower sun angle for dramatic shadows
            sunangle = 315
        ), max_darken = .3
    ) %>%
    rayshader::add_shadow(
        rayshader::texture_shade(
            elmat,
            detail = .8,
            brightness = 80,
            contrast = 70
        ), max_darken = .2
    ) %>%
    rayshader::plot_3d(
        elmat,
        zscale = 3,  # Less vertical exaggeration for already high mountains
        solid = F,
        shadow = T,
        shadow_darkness = 1,
        background = "white",
        windowsize = c(w / 4, h / 4),
        zoom = .6,
        phi = 75,    # Slightly lower viewing angle
        theta = 0
    )

# 7. RENDER HIGH-QUALITY IMAGE
#----------------------------

print("Rendering high-quality image...")

rayshader::render_highquality(
    filename = "forest-type-gilgit-baltistan-3d.png",
    preview = T,
    light = T,  # Changed to true since we might not have the HDR file
    intensity_env = 1.5,  # Slightly lower intensity for mountain lighting
    interactive = F,
    parallel = T,
    width = w * 2, height = h * 2  # Higher resolution
)

# 8. MAKE LEGEND
#---------------

# Create legend based on actual forest types found
forest_labels <- c(
    "Non-forest/Unknown",
    "Coniferous Forest", 
    "Deciduous Forest",
    "Mixed Forest",
    "Alpine Vegetation"
)

# Use only as many labels as we have forest types
legend_labels <- forest_labels[1:length(from)]
legend_colors <- cols[1:length(from)]

png("gilgit_baltistan_legend.png", width = 400, height = 300)
par(family = "sans")
plot(
    NULL, xaxt = "n",
    yaxt = "n", bty = "n",
    ylab = "", xlab = "",
    xlim = 0:1, ylim = 0:1,
    xaxs = "i", yaxs = "i"
)

legend(
    "center",
    legend = legend_labels,
    pch = 16,
    pt.cex = 2.5,
    cex = 1.2,
    bty = "n",
    col = legend_colors,
    title = "Forest Types - Gilgit-Baltistan",
    title.cex = 1.3
)

text(0.5, 0.1, "Northern Pakistan", cex = 1.1, font = 3, col = "gray50")
dev.off()

# 9. FINAL MAP COMPOSITION
#------------------------

print("Creating final composite map...")

forest_img <- magick::image_read(
    "forest-type-gilgit-baltistan-3d.png"
)

my_legend <- magick::image_read(
    "gilgit_baltistan_legend.png"
)

# Scale legend and make background transparent
my_legend_scaled <- magick::image_scale(
    magick::image_background(my_legend, "none"), 
    "1500"
) %>%
magick::image_transparent("white")

# Add title
title_img <- magick::image_blank(
    width = 1000, height = 100, color = "white"
) %>%
magick::image_annotate(
    text = "3D Forest Types - Gilgit-Baltistan, Pakistan",
    size = 40,
    color = "black",
    location = "+50+50",
    font = "Arial"
)

# Composite final image
p <- magick::image_composite(
    magick::image_scale(forest_img, "x3000"),
    my_legend_scaled,
    offset = "+100+100"
) %>%
magick::image_composite(
    title_img,
    offset = "+0+0"
)

# Save final map
magick::image_write(
    p,
    "final-gilgit-baltistan-forest-map.png"
)

print("3D Forest map for Gilgit-Baltistan completed!")
print("Files created:")
print("- gilgit-baltistan-forest-image.png")
print("- forest-type-gilgit-baltistan-3d.png") 
print("- gilgit_baltistan_legend.png")
print("- final-gilgit-baltistan-forest-map.png")
