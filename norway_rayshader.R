############################################################
# Norway Brand Awareness Survey Spike Map
# Based on 1000 survey respondents across Norwegian cities
# Creates density-based spike visualization
# Author: Demo Script
# Date: 2025-10-13
############################################################

### 0) LIBRARIES -------------------------------------------------------------
libs <- c("tidyverse", "sf", "stars", "rayshader", "rnaturalearth")
installed_libs <- libs %in% rownames(installed.packages())
if (any(!installed_libs)) install.packages(libs[!installed_libs])
invisible(lapply(libs, library, character.only = TRUE))

### 1) CREATE REALISTIC SURVEY DATA -----------------------------------------
# Simulate 1000 survey respondents across Norwegian cities

set.seed(123)
n_respondents <- 1000

# Major Norwegian cities with realistic population proportions
cities <- data.frame(
  city = c("Oslo", "Bergen", "Trondheim", "Stavanger", "Drammen", 
           "Fredrikstad", "Kristiansand", "Tromsø", "Sandnes", "Asker",
           "Sarpsborg", "Skien", "Ålesund", "Sandefjord", "Haugesund",
           "Tønsberg", "Moss", "Porsgrunn", "Bodø", "Arendal"),
  lat = c(59.91, 60.39, 63.43, 58.97, 59.74,
          59.21, 58.15, 69.65, 58.85, 59.83,
          59.28, 59.21, 62.47, 59.13, 59.41,
          59.27, 59.43, 59.14, 67.28, 58.46),
  lon = c(10.75, 5.32, 10.39, 5.73, 10.20,
          10.93, 8.00, 18.96, 5.73, 10.44,
          11.11, 9.61, 6.15, 10.22, 5.27,
          10.41, 10.67, 9.65, 14.40, 8.77),
  pop_weight = c(35, 15, 10, 8, 5,
                 4, 4, 4, 3, 3,
                 2, 2, 2, 2, 2,
                 1, 1, 1, 1, 1)  # Percentage of total sample
)

# Distribute respondents across cities based on population
cities$n_respondents <- round(cities$pop_weight * n_respondents / 100)
# Adjust to ensure exactly 1000
cities$n_respondents[1] <- cities$n_respondents[1] + (1000 - sum(cities$n_respondents))

# Generate individual respondent data
respondent_data <- data.frame()

for(i in 1:nrow(cities)) {
  n <- cities$n_respondents[i]

  # Add some spatial scatter around each city (people live in suburbs too)
  city_data <- data.frame(
    respondent_id = paste0("R", nrow(respondent_data) + 1:n),
    city = cities$city[i],
    # Add random offset to simulate suburban/rural respondents
    lat = cities$lat[i] + rnorm(n, 0, 0.1),
    lon = cities$lon[i] + rnorm(n, 0, 0.15),
    # Brand awareness score (0-100)
    # Higher in Oslo/Bergen, with variation
    awareness = rnorm(n, 
                     mean = 60 + cities$pop_weight[i]/2, 
                     sd = 15) %>% 
                pmin(100) %>% pmax(0)
  )

  respondent_data <- rbind(respondent_data, city_data)
}

message(paste("Created", nrow(respondent_data), "survey respondents"))

### 2) CONVERT TO SPATIAL DATA -----------------------------------------------
# Convert to sf object and project
respondents_sf <- st_as_sf(respondent_data, 
                           coords = c("lon", "lat"), 
                           crs = 4326)

# Get Norway boundary
norway <- ne_countries(country = "Norway", scale = 50, returnclass = "sf")

# Project to Lambert Equal Area
crsLAEA <- "+proj=laea +lat_0=65 +lon_0=10 +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"
respondents_sf <- st_transform(respondents_sf, crsLAEA)
norway <- st_transform(norway, crsLAEA)

# Focus on mainland (largest polygon)
norway_parts <- st_cast(norway, "POLYGON")
areas <- st_area(norway_parts)
mainland <- norway_parts[which.max(areas)]

# Keep only respondents within mainland
respondents_mainland <- st_intersection(respondents_sf, mainland)

### 3) CREATE DENSITY SURFACE FROM SURVEY DATA ------------------------------
# This is the key step - converting point data to a continuous surface

# Get bounding box
bb <- st_bbox(mainland)

# Calculate dimensions
height <- as.numeric(bb["ymax"] - bb["ymin"])
width <- as.numeric(bb["xmax"] - bb["xmin"])

if (height > width) {
  height_ratio <- 1
  width_ratio <- width / height
} else {
  width_ratio <- 1
  height_ratio <- height / width
}

# Resolution for raster
size <- 2500
nx <- round(size * width_ratio)
ny <- round(size * height_ratio)

message(paste("Creating raster:", nx, "x", ny))

# Method 1: Create weighted kernel density
# Extract coordinates and weights
coords <- st_coordinates(respondents_mainland)
weights <- respondents_mainland$awareness

# Create density estimate weighted by awareness scores
library(MASS)
kde <- kde2d(
  x = coords[,1],
  y = coords[,2],
  n = c(nx, ny),
  lims = c(bb["xmin"], bb["xmax"], bb["ymin"], bb["ymax"]),
  h = c(50000, 50000)  # Bandwidth - adjust for smoothness
)

# Weight the density by average awareness in each area
# This creates the "spikes" where high awareness clusters exist
density_mat <- kde$z

# Scale by awareness values
# Create a second KDE for the awareness values themselves
awareness_kde <- kde2d(
  x = rep(coords[,1], round(weights/10)),  # Repeat points by awareness
  y = rep(coords[,2], round(weights/10)),
  n = c(nx, ny),
  lims = c(bb["xmin"], bb["xmax"], bb["ymin"], bb["ymax"]),
  h = c(50000, 50000)
)

# Combine density and awareness
final_mat <- awareness_kde$z

# Mask to Norway boundary
norway_raster <- st_rasterize(
  mainland %>% mutate(val = 1),
  nx = nx, ny = ny
)
mask <- as.matrix(norway_raster[[1]])
final_mat[is.na(mask)] <- NA

# Clean and enhance
final_mat[is.na(final_mat)] <- 0
final_mat <- final_mat^1.3  # Power transform for more dramatic spikes

# Normalize to reasonable range
max_val <- quantile(final_mat[final_mat > 0], 0.99, na.rm = TRUE)
final_mat <- (final_mat / max_val) * 100
final_mat[final_mat > 100] <- 100

message("Density surface created from survey data")

### 4) RENDER THE SPIKE MAP --------------------------------------------------
# Milos's color palette
cols <- rev(c("#0b1354", "#283680", "#6853a9", "#c863b3"))
texture <- grDevices::colorRampPalette(cols, bias = 1)(256)

# Create 3D visualization
final_mat %>%
  rayshader::height_shade(texture = texture) %>%
  rayshader::plot_3d(
    heightmap = final_mat,
    solid = FALSE,
    soliddepth = 0,
    zscale = 12,  # Adjust for spike height
    shadowdepth = 0,
    shadow_darkness = 0.95,
    windowsize = c(800, 800),
    phi = 65,
    zoom = 0.65,
    theta = -30,
    background = "white"
  )

# Adjust camera
rayshader::render_camera(phi = 75, zoom = 0.7, theta = 0)

# High-quality render
rayshader::render_highquality(
  filename = "norway_survey_awareness_spikes.png",
  preview = TRUE,
  light = TRUE,
  lightdirection = 225,
  lightaltitude = 60,
  lightintensity = 400,
  interactive = FALSE,
  width = nx,
  height = ny
)

### 5) ALTERNATIVE: HEXBIN AGGREGATION ---------------------------------------
# For a cleaner, more structured visualization

# Create hexagonal bins
library(hexbin)

# Create hexbin from survey data
hb <- hexbin(
  x = coords[,1],
  y = coords[,2],
  xbins = 40,  # Number of hexagons across
  IDs = TRUE
)

# Aggregate awareness by hex cell
hex_data <- data.frame(
  cell = hb@cID,
  x = coords[,1],
  y = coords[,2],
  awareness = weights
)

hex_summary <- hex_data %>%
  group_by(cell) %>%
  summarise(
    n = n(),
    avg_awareness = mean(awareness),
    total_awareness = sum(awareness),
    .groups = "drop"
  )

# Get hex centers
hex_centers <- hcell2xy(hb)
hex_df <- data.frame(
  x = hex_centers$x,
  y = hex_centers$y,
  cell = hb@cell
) %>%
  left_join(hex_summary, by = "cell")

# Create sf object from hexagons
hex_sf <- hex_df %>%
  filter(!is.na(avg_awareness)) %>%
  st_as_sf(coords = c("x", "y"), crs = crsLAEA)

# Buffer to create actual hexagon shapes
hex_buff <- st_buffer(hex_sf, dist = 25000)

# Rasterize
hex_raster <- st_rasterize(
  hex_buff %>% select(avg_awareness),
  nx = nx, ny = ny
)

hex_mat <- as.matrix(hex_raster[[1]])
hex_mat[is.na(hex_mat)] <- 0

# Mask to Norway
hex_mat[is.na(mask)] <- 0

# Enhance for visualization
hex_mat <- hex_mat^1.2
hex_mat <- (hex_mat / max(hex_mat, na.rm = TRUE)) * 100

# Render hexbin version
hex_mat %>%
  rayshader::height_shade(texture = texture) %>%
  rayshader::plot_3d(
    heightmap = hex_mat,
    solid = FALSE,
    soliddepth = 0,
    zscale = 15,
    shadowdepth = 0,
    shadow_darkness = 0.95,
    windowsize = c(800, 800),
    phi = 65,
    zoom = 0.65,
    theta = -30,
    background = "white"
  )

rayshader::render_camera(phi = 75, zoom = 0.7, theta = 0)

rayshader::render_highquality(
  filename = "norway_survey_awareness_hexbin.png",
  preview = TRUE,
  light = TRUE,
  lightdirection = 225,
  lightaltitude = 60,
  lightintensity = 400,
  interactive = FALSE,
  width = nx,
  height = ny
)

message("Complete! Two versions saved:")
message("1. norway_survey_awareness_spikes.png (smooth KDE)")
message("2. norway_survey_awareness_hexbin.png (hexagonal aggregation)")

### 6) SUMMARY STATISTICS ----------------------------------------------------
# Show what the data looks like
summary_stats <- respondent_data %>%
  group_by(city) %>%
  summarise(
    n = n(),
    avg_awareness = mean(awareness),
    sd_awareness = sd(awareness),
    .groups = "drop"
  ) %>%
  arrange(desc(n))

print("Survey Summary by City:")
print(summary_stats)

print(paste("\nTotal respondents:", nrow(respondent_data)))
print(paste("Overall average awareness:", round(mean(respondent_data$awareness), 1)))
print(paste("Standard deviation:", round(sd(respondent_data$awareness), 1)))