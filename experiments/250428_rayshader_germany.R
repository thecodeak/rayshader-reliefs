# Complete code to create population density maps like the examples

# Install required packages if needed
# install.packages(c("rayshader", "tidyverse", "sf", "stars", "magick"))

library(rayshader)
library(tidyverse)
library(sf)
library(stars)
install.packages("magick")
library(magick)

# 1. DOWNLOAD DATA
# For this example, we'll use German population data
url <- "https://geodata-eu-central-1-kontur-public.s3.amazonaws.com/kontur_datasets/kontur_population_DE_20220630.gpkg.gz"
file_name <- "germany-population.gpkg.gz"

get_population_data <- function() {
  httr::GET(
    url,
    httr::write_disk(file_name),
    httr::progress()
  )
  
  R.utils::gunzip(file_name, remove = FALSE)
}

get_population_data()

# 2. LOAD DATA
load_file_name <- gsub(".gz", "", file_name)

# Lambert projection for European countries
crsLAEA <- "+proj=laea +lat_0=52 +lon_0=10 +x_0=4321000 +y_0=3210000 +datum=WGS84 +units=m +no_defs"

pop_sf <- sf::st_read(load_file_name) %>%
  sf::st_transform(crs = crsLAEA)

# 3. PREPARE RASTER
bb <- sf::st_bbox(pop_sf)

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

# Set resolution (higher for better quality)
size <- 5000
width <- round((size * width_ratio), 0)
height <- round((size * height_ratio), 0)

# Create raster
pop_rast <- stars::st_rasterize(
  pop_sf %>%
    dplyr::select(population, geom),
  nx = width, ny = height
)

# Convert to matrix for rayshader
pop_mat <- pop_rast %>%
  as("Raster") %>%
  rayshader::raster_to_matrix()

# 4. CREATE VISUALIZATION
# Color palette similar to the examples
# For world map (pink/red)
world_palette <- colorRampPalette(c("#f8e0e0", "#f0b0b0", "#e88080", "#e05050"))(256)
# For France map (lavender/purple)
france_palette <- colorRampPalette(c("#f0f0ff", "#d8d8ff", "#c0c0ff", "#a8a8ff"))(256)

# Choose which palette to use
texture <- world_palette  # or france_palette

# Create temporary directory for rendering
if (!dir.exists("temp")) dir.create("temp")

# Create the 3D visualization
pop_mat %>%
  rayshader::height_shade(texture = texture) %>%
  rayshader::ambient_shade(ambient = 0.7) %>%
  rayshader::add_shadow(rayshader::ray_shade(pop_mat, zscale = 35, lambert = FALSE), 0.3) %>%
  rayshader::plot_3d(
    heightmap = pop_mat,
    solid = FALSE,
    soliddepth = 0,
    zscale = 35,           # Adjust for spike height
    shadowdepth = 0,
    shadow_darkness = 0.8,
    windowsize = c(1200, 1200),
    phi = 70,              # Camera angle from horizontal
    zoom = 0.65,
    theta = 0,             # Camera rotation
    background = "white"
  )

# Adjust the view
rayshader::render_camera(phi = 70, zoom = 0.7, theta = 0)

# Render high quality image
rayshader::render_highquality(
  filename = "germany_population_2022.png",
  preview = TRUE,
  light = TRUE,
  lightdirection = 45,     # Light angle
  lightaltitude = 35,      # Light height
  lightintensity = 600,    # Light brightness
  interactive = FALSE,
  width = width, height = height,
  samples = 256,           # Higher for better quality (but slower)
  backgroundcolor = "white"
)

# 5. ADD TEXT AND FINALIZE (optional)
# Add title and attribution text using magick
img <- magick::image_read("germany_population_2022.png")

# Add title
img <- magick::image_annotate(
  img, 
  "POPULATION DENSITY MAP\nGERMANY", 
  font = "Arial", 
  size = 80, 
  gravity = "north",
  color = "black",
  location = "+0+100"
)

# Add attribution
img <- magick::image_annotate(
  img, 
  "BY @YOURUSERNAME\nIN #RSTATS WITH RAYSHADER", 
  font = "Arial", 
  size = 30, 
  gravity = "north",
  color = "black",
  location = "+0+300"
)

# Add footer
img <- magick::image_annotate(
  img, 
  "GRIDDED POPULATION OF GERMANY, VERSION 1", 
  font = "Arial", 
  size = 30, 
  gravity = "south",
  color = "black",
  location = "+0+50"
)

# Save the final image
magick::image_write(img, "germany_population_final.png")