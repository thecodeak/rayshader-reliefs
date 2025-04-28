# Complete code for Metropolitan France population density map
# Clear environment and set up
rm(list = ls())
gc()

# Create fresh directory
dir.create("france_metro_map", showWarnings = FALSE)
setwd("france_metro_map")

# Load libraries
library(rayshader)
library(tidyverse)
library(sf)
library(stars)
library(magick)
library(httr)
library(R.utils)
library(rgl)

# Delete any existing files
unlink("france_pop_data_new.gpkg*", force = TRUE)
unlink("france_population_*.png", force = TRUE)

# Helper function to check and fix matrix issues
check_and_fix_matrix <- function(mat) {
  cat("Checking matrix...\n")
  cat("Original dimensions:", dim(mat), "\n")
  cat("Original range:", range(mat, na.rm = TRUE), "\n")
  cat("NAs:", sum(is.na(mat)), "\n")
  cat("Inf values:", sum(is.infinite(mat)), "\n")
  
  # Replace NAs with 0
  if(sum(is.na(mat)) > 0) {
    cat("Fixing NA values...\n")
    mat[is.na(mat)] <- 0
  }
  
  # Replace Inf values with max finite value
  if(any(is.infinite(mat))) {
    cat("Fixing Inf values...\n")
    max_finite <- max(mat[is.finite(mat)])
    mat[is.infinite(mat)] <- max_finite
  }
  
  # Ensure it's a proper matrix
  mat <- matrix(as.numeric(mat), nrow = nrow(mat), ncol = ncol(mat))
  
  cat("Fixed dimensions:", dim(mat), "\n")
  cat("Fixed range:", range(mat, na.rm = TRUE), "\n")
  cat("Fixed NAs:", sum(is.na(mat)), "\n")
  
  return(mat)
}

# 1. DOWNLOAD DATA
cat("Downloading French population data...\n")
french_url <- "https://geodata-eu-central-1-kontur-public.s3.amazonaws.com/kontur_datasets/kontur_population_FR_20220630.gpkg.gz"
french_file <- "france_pop_data_new.gpkg.gz"

download_french_data <- function() {
  httr::GET(
    french_url,
    httr::write_disk(french_file),
    httr::progress()
  )
  
  R.utils::gunzip(french_file, remove = FALSE)
}

# Download the data
tryCatch({
  download_french_data()
  cat("Download complete.\n")
}, error = function(e) {
  cat("Error downloading data:", e$message, "\n")
  stop("Download failed. Please check your internet connection.")
})

# 2. LOAD DATA
load_file_name <- gsub(".gz", "", french_file)
cat("Loading data from", load_file_name, "...\n")

# Load the data and filter for metropolitan France only
tryCatch({
  france_raw <- sf::st_read(load_file_name)
  cat("Data loaded successfully.\n")
  
  # Define a bounding box that includes continental France and Corsica
  metro_france_bbox <- st_bbox(c(
    xmin = -5.5,  # Western edge (includes Brittany)
    ymin = 41.0,  # Southern edge (includes Corsica)
    xmax = 10.0,  # Eastern edge (includes Nice and eastern border)
    ymax = 51.5   # Northern edge (includes northernmost parts)
  ), crs = 4326)
  
  # Convert bbox to polygon
  metro_france_bbox_poly <- st_as_sfc(metro_france_bbox)
  
  # Filter the data to include only points within this bbox
  france_metro <- france_raw[st_intersects(france_raw, metro_france_bbox_poly, sparse = FALSE), ]
  
  # Check the result
  png("france_metro_outline_check.png", width = 800, height = 600)
  plot(st_geometry(france_metro), main = "Metropolitan France")
  dev.off()
  cat("Created verification plot: france_metro_outline_check.png\n")
  
}, error = function(e) {
  cat("Error loading or filtering data:", e$message, "\n")
  stop("Failed to process data. Please check if the file exists.")
})

# 3. TRANSFORM DATA
cat("Transforming to Lambert projection...\n")
# Lambert projection specifically for France
crsLAEA <- "+proj=laea +lat_0=46.5 +lon_0=3 +x_0=4321000 +y_0=3210000 +datum=WGS84 +units=m +no_defs"

france_sf <- france_metro %>%
  sf::st_transform(crs = crsLAEA)

# 4. PREPARE RASTER
cat("Preparing raster...\n")
bb <- sf::st_bbox(france_sf)

# Calculate aspect ratio
get_raster_size <- function() {
  height <- sf::st_distance(
    sf::st_point(c(bb[["xmin"]], bb[["ymin"]])),
    sf::st_point(c(bb[["xmin"]], bb[["ymax"]]))
  )
  width <- sf::st_distance(
    sf::st_point(c(bb[["xmin"]], bb[["ymin"]])),
    sf::st_point(c(bb[["xmax"]], bb[["ymin"]]))
  )
  
  if (height > width) {
    height_ratio <- 1
    width_ratio <- width / height
  } else {
    width_ratio <- 1
    height_ratio <- height / width
  }
  
  return(list(width_ratio, height_ratio))
}

width_ratio <- get_raster_size()[[1]]
height_ratio <- get_raster_size()[[2]]

# Start with lower resolution for testing
cat("Creating raster with test resolution...\n")
test_size <- 500
test_width <- round((test_size * width_ratio), 0)
test_height <- round((test_size * height_ratio), 0)

# Create test raster
france_test_rast <- stars::st_rasterize(
  france_sf %>%
    dplyr::select(population, geom),
  nx = test_width, ny = test_height
)

# Convert to matrix and check
france_test_mat <- france_test_rast %>%
  as("Raster") %>%
  rayshader::raster_to_matrix() %>%
  check_and_fix_matrix()

# Test basic visualization
cat("Testing basic visualization...\n")
png("france_metro_test_2d.png", width = 800, height = 600)
image(france_test_mat, main = "Metropolitan France Population Test")
dev.off()
cat("Created test image: france_metro_test_2d.png\n")

# If test is successful, create higher resolution raster
cat("Creating high-resolution raster...\n")
size <- 2000  # Reduced from 5000 for better reliability
width <- round((size * width_ratio), 0)
height <- round((size * height_ratio), 0)

# Create high-res raster
france_rast <- stars::st_rasterize(
  france_sf %>%
    dplyr::select(population, geom),
  nx = width, ny = height
)

# Convert to matrix and check
france_mat <- france_rast %>%
  as("Raster") %>%
  rayshader::raster_to_matrix() %>%
  check_and_fix_matrix()

# 5. CREATE VISUALIZATION
cat("Creating 3D visualization...\n")
# Soft lavender palette
france_palette <- colorRampPalette(c("#f8f4ff", "#e8e0f8", "#d8c8f0", "#c8b0e8", "#b898e0"))(256)

# Clear any existing 3D rendering
if(rgl::rgl.cur() > 0) rgl::rgl.close()

# First try a simple 3D visualization
tryCatch({
  cat("Creating simple 3D test...\n")
  france_mat %>%
    rayshader::height_shade() %>%
    rayshader::plot_3d(
      heightmap = france_mat,
      zscale = 10,
      phi = 45,
      theta = 0,
      windowsize = c(800, 600)
    )
  
  # Take a test snapshot
  rayshader::render_snapshot(filename = "france_metro_3d_test.png")
  cat("Created test 3D image: france_metro_3d_test.png\n")
  
  # Close the window
  rgl::rgl.close()
  
}, error = function(e) {
  cat("Error in test 3D visualization:", e$message, "\n")
  if(rgl::rgl.cur() > 0) rgl::rgl.close()
})

# Now try the full visualization
tryCatch({
  cat("Creating full 3D visualization...\n")
  france_mat %>%
    rayshader::height_shade(texture = france_palette) %>%
    rayshader::plot_3d(
      heightmap = france_mat,
      solid = FALSE,
      soliddepth = 0,
      zscale = 30,
      shadowdepth = 0,
      shadow_darkness = 0.8,
      windowsize = c(1200, 1200),
      phi = 70,
      zoom = 0.65,
      theta = 0,
      background = "white"
    )
  
  # Adjust the view
  rayshader::render_camera(phi = 70, zoom = 0.7, theta = 0)
  
  # Take a snapshot before adding labels
  rayshader::render_snapshot(filename = "france_metro_3d_prelabel.png")
  cat("Created pre-label image: france_metro_3d_prelabel.png\n")
  
}, error = function(e) {
  cat("Error in full 3D visualization:", e$message, "\n")
  if(rgl::rgl.cur() > 0) rgl::rgl.close()
  stop("3D visualization failed. Try with lower resolution or different parameters.")
})

# 6. ADD CITY LABELS
cat("Adding city labels...\n")
# Define major French cities
cities <- data.frame(
  name = c("PARIS", "LYON", "MARSEILLE", "TOULOUSE", "NICE", "NANTES", 
           "BORDEAUX", "MONTPELLIER", "MONACO", "BASTIA", "AJACCIO"),
  lon = c(2.3522, 4.8357, 5.3698, 1.4442, 7.2620, -1.5534, 
          -0.5792, 3.8767, 7.4246, 9.4372, 8.7380),
  lat = c(48.8566, 45.7640, 43.2965, 43.6047, 43.7102, 47.2184, 
          44.8378, 43.6108, 43.7384, 42.7030, 41.9192)
)

# Convert city coordinates
cities_sf <- st_as_sf(cities, coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(crs = crsLAEA)

# Extract coordinates
cities_coords <- st_coordinates(cities_sf)
cities$x <- cities_coords[, "X"]
cities$y <- cities_coords[, "Y"]

# Convert to raster coordinates
raster_extent <- c(bb$xmin, bb$xmax, bb$ymin, bb$ymax)
for (i in 1:nrow(cities)) {
  cities$raster_x[i] <- (cities$x[i] - raster_extent[1]) / (raster_extent[2] - raster_extent[1]) * ncol(france_mat)
  cities$raster_y[i] <- (cities$y[i] - raster_extent[3]) / (raster_extent[4] - raster_extent[3]) * nrow(france_mat)
}

# Add city labels safely
tryCatch({
  for (i in 1:nrow(cities)) {
    # Check if coordinates are valid
    x_coord <- cities$raster_x[i]
    y_coord <- cities$raster_y[i]
    
    if(is.na(x_coord) || is.na(y_coord)) {
      cat("Warning: Invalid coordinates for", cities$name[i], "\n")
      next
    }
    
    # Ensure coordinates are within matrix bounds
    x_coord <- min(max(1, round(x_coord)), ncol(france_mat))
    y_coord <- min(max(1, round(y_coord)), nrow(france_mat))
    
    # Get height at this position
    height_at_city <- france_mat[y_coord, x_coord]
    if(is.na(height_at_city)) height_at_city <- 0
    
    # Add label
    rayshader::render_label(
      cities$name[i],
      x = x_coord,
      y = y_coord,
      z = height_at_city + 10,
      textsize = 2,
      textcolor = "black",
      linecolor = NULL
    )
    cat("Added label for", cities$name[i], "\n")
  }
  
  # Take a snapshot after adding labels
  rayshader::render_snapshot(filename = "france_metro_3d_withlabels.png")
  cat("Created labeled image: france_metro_3d_withlabels.png\n")
  
}, error = function(e) {
  cat("Error adding city labels:", e$message, "\n")
})

# 7. RENDER HIGH QUALITY IMAGE
cat("Rendering high-quality image...\n")
tryCatch({
  rayshader::render_highquality(
    filename = "france_metro_population_final.png",
    preview = TRUE,
    light = TRUE,
    lightdirection = 45,
    lightaltitude = 35,
    lightintensity = 600,
    interactive = FALSE,
    width = width, 
    height = height,
    samples = 128,  # Reduced from 256 for faster rendering
    backgroundcolor = "white"
  )
  cat("High-quality render complete: france_metro_population_final.png\n")
}, error = function(e) {
  cat("Error in high-quality rendering:", e$message, "\n")
  # Try a simpler render as fallback
  rayshader::render_snapshot(filename = "france_metro_population_fallback.png")
  cat("Created fallback image: france_metro_population_fallback.png\n")
})

# Close the 3D window
if(rgl::rgl.cur() > 0) rgl::rgl.close()

# 8. ADD TEXT USING MAGICK
cat("Adding text and finalizing image...\n")
tryCatch({
  # Check if the high-quality render exists
  if(file.exists("france_metro_population_final.png")) {
    img_file <- "france_metro_population_final.png"
  } else if(file.exists("france_metro_population_fallback.png")) {
    img_file <- "france_metro_population_fallback.png"
  } else if(file.exists("france_metro_3d_withlabels.png")) {
    img_file <- "france_metro_3d_withlabels.png"
  } else if(file.exists("france_metro_3d_prelabel.png")) {
    img_file <- "france_metro_3d_prelabel.png"
  } else {
    stop("No rendered image found to add text to")
  }
  
  img <- magick::image_read(img_file)
  
  # Add title
  img <- magick::image_annotate(
    img, 
    "POPULATION DENSITY MAP\nMETROPOLITAN FRANCE", 
    font = "Arial", 
    size = 80, 
    gravity = "north",
    color = "black",
    location = "+0+100"
  )
  
  # Add attribution
  img <- magick::image_annotate(
    img, 
    "VISUALISED BY @RESEARCHREMORA IN #RSTATS\nWITH RAYSHADER (@TYLERMORGANWALL)", 
    font = "Arial", 
    size = 30, 
    gravity = "southwest",
    color = "black",
    location = "+50+100"
  )
  
  # Add footer
  img <- magick::image_annotate(
    img, 
    "KONTUR POPULATION 2022", 
    font = "Arial", 
    size = 30, 
    gravity = "south",
    color = "black",
    location = "+0+50"
  )
  
  # Add Mediterranean Sea label
  img <- magick::image_annotate(
    img, 
    "MEDITERRANEAN SEA", 
    font = "Arial", 
    size = 30, 
    gravity = "southeast",
    color = "black",
    location = "+100+200"
  )
  
  # Add Corsica label
  img <- magick::image_annotate(
    img, 
    "CORSICA", 
    font = "Arial", 
    size = 30, 
    gravity = "southeast",
    color = "black",
    location = "+100+150"
  )
  
  # Save the final image
  magick::image_write(img, "france_metro_population_final_complete.png")
  cat("Final image created: france_metro_population_final_complete.png\n")
  
}, error = function(e) {
  cat("Error adding text:", e$message, "\n")
})

cat("Process complete. Check the output files in the france_metro_map directory.\n")