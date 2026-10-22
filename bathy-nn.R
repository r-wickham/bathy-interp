# Title: R Script for Kriging Interpolation of a Digital Elevation Model (DEM)
# Description: This script loads a terrain file (raster), sets elevation values
#              within a specific range to NA, and then uses ordinary kriging
#              to interpolate these missing values. The final interpolated
#              raster is then saved to a new file.

# --- 1. Load Required Libraries ---
library(raster)
library(tripack)
library(sp)
library(akima)
library(tidyverse)

# --- 2. Set User-Defined Parameters ---
# Replace these placeholder values with your actual file paths and parameters.

# Path to your input terrain file (e.g., GeoTIFF, IMG)
input_terrain_file <- "C:\\gitrepo\\bathy-interp\\data\\r5_clipped.tif"

# Path where the new, interpolated terrain file will be saved
output_terrain_file <- "C:\\gitrepo\\bathy-interp\\data\\r5_clipped_krig.tif"

# The central elevation value around which data will be removed for interpolation
INTERP_ELEV <- 332.5 # Example: 1500 meters

# The tolerance above and below INTERP_ELEV. Values within this range will be set to NA.
ELEV_TOLERANCE <- 0.5

# --- 3. Load the Terrain File and Prepare Data ---
cat("Step 1: Loading terrain file and preparing data...\n")

# Load the raster file
tryCatch({
  terrain_raster <- raster(input_terrain_file)
}, error = function(e) {
  stop("Error: Could not load the input terrain file. Please check the file path: ", input_terrain_file)
})


# Create a copy of the raster to work with
terrain_with_na <- terrain_raster

# Define the elevation range to be set to NA
lower_bound <- INTERP_ELEV - ELEV_TOLERANCE
upper_bound <- INTERP_ELEV + ELEV_TOLERANCE

# Set values within the specified elevation range to NA
# This creates the "holes" in the data that we need to interpolate
cat("Step 2: Setting values within the tolerance to NA...\n")
terrain_with_na[terrain_with_na >= lower_bound & terrain_with_na <= upper_bound] <- NA
# --- 4. Prepare Data for Kriging ---
# Kriging requires point data, so we convert the raster cells to points.

# Create a SpatialPointsDataFrame from the raster data that has known values.
# This data will be used to build the variogram and perform the interpolation.
# We take a sample to make the process computationally feasible for large rasters.
known_points <- rasterToPoints(terrain_with_na, spatial = TRUE) %>%
  as.data.frame()
names(known_points)[1] <- "elevation"

# Create a SpatialPoints object for the locations where we have NA values.
# These are the points where we want to predict the elevation.
na_points <- rasterToPoints(is.na(terrain_with_na),
                            fun = function(x) x == 1, spatial = TRUE) %>%
  as.data.frame()

# Check if there are points to interpolate
if (length(na_points) == 0) {
  stop("No values were found within the specified elevation tolerance. No interpolation needed.")
}


# --- 3. Run Akima Interpolation ---
cat("Interpolating using Akima spline methodology...\n")
interpolated_values <- interp(
  x = known_points$x,          # X coordinates
  y = known_points$y,          # Y coordinates
  z = known_points$elevation,          # Elevation values
  xo = na_points$x,            # Target X coordinates
  yo = na_points$y,            # Target Y coordinates
  linear = FALSE,                 # FALSE uses a smooth Akima spline
  extrap = FALSE                  # Do not extrapolate past boundary limits
)

# --- 4. Reconstruct Raster ---
interpolated_raster <- terrain_with_na
cell_indices <- cellFromXY(interpolated_raster, na_points[, 1:2])
interpolated_raster[cell_indices] <- interpolated_values$z

# --- 5. Nearest Neighbor Estimation ---

# Convert your bathymetry points to coordinates and depth
x <- known_points@coords[,1]
y <- known_points@coords[,2]
z <- known_points$elevation  # Depth values

# Generate the Delaunay triangulation
tri <- tri.mesh(x, y)

# Predict target coordinates (NA locations) using Sibson's Natural Neighbor
na_coords <- coordinates(na_locations)
predicted_z <- sibson(tri, x, y, z, na_coords[,1], na_coords[,2])

# Map back to your destination raster
interpolated_raster <- terrain_with_na
cell_indices <- cellFromXY(interpolated_raster, na_coords)
interpolated_raster[cell_indices] <- predicted_z

# --- 6. View Results ---

library(rgl)
xyz <- rasterToPoints(terrain_raster) %>%
  as.data.frame() 
xyz <- xyz[xyz$r5_clipped < 360,]

xyz_interp <- rasterToPoints(interpolated_raster) %>%
  as.data.frame() 
xyz_interp <- xyz_interp[xyz_interp$r5_clipped < 360,]

plot3d(xyz, col = "red")
plot3d(xyz_interp, add=T)
