# Title: R Script for Kriging Interpolation of a Digital Elevation Model (DEM)
# Description: This script loads a terrain file (raster), sets elevation values
#              within a specific range to NA, and then uses ordinary kriging
#              to interpolate these missing values. The final interpolated
#              raster is then saved to a new file.

# --- 1. Load Required Libraries ---
# Ensure you have these packages installed: install.packages(c("raster", "sp", "gstat"))
library(sp)
library(raster)
library(gstat)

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
known_points <- rasterToPoints(terrain_with_na, spatial = TRUE)

# Create a SpatialPoints object for the locations where we have NA values.
# These are the points where we want to predict the elevation.
na_locations <- rasterToPoints(is.na(terrain_with_na), fun = function(x) x == 1, spatial = TRUE)

# Check if there are points to interpolate
if (length(na_locations) == 0) {
  stop("No values were found within the specified elevation tolerance. No interpolation needed.")
}

# --- 5. Perform Kriging Interpolation ---
cat("Step 3: Performing kriging interpolation...\n")

# a. Create a sample variogram from the known elevation points
#    This describes the spatial autocorrelation of the data.
#    The formula "*~1" indicates ordinary kriging.
# Note: "r5_clipped" is a hard-coded entry, "rasterToPoints" names the
#   data.frame column after the tif's basename (I think).
# THIS TAKES A LONG TIME
vgm_sample <- variogram(r5_clipped ~ 1, data = known_points)

# b. Fit a theoretical variogram model to the sample variogram
#    Common models include "Sph" (Spherical), "Exp" (Exponential), and "Gau" (Gaussian).
#    The 'fit.variogram' function automatically finds good starting parameters.
vgm_fit <- fit.variogram(vgm_sample, model = vgm("Sph"))

# c. Perform the kriging prediction
#    This uses the fitted variogram model and the known data to predict values
#    at the locations where the data was set to NA.
# THIS ALSO TAKES A LOOONG TIME!
krige_result <- krige(formula = r5_clipped ~ 1,
                      locations = known_points,
                      newdata = na_locations,
                      nmax = 40,
                      nmin = 5,
                      model = vgm_fit)

# --- 6. Create and Write the New Terrain File ---
cat("Step 4: Writing the new interpolated terrain file...\n")

# Create a new, empty raster with the same extent and resolution as the original
interpolated_raster <- terrain_with_na

# Fill the NA values in our working raster with the kriged predictions
# The kriging output is in a SpatialPointsDataFrame; we extract the predicted values.
interpolated_raster[cellFromXY(interpolated_raster, krige_result)] <- krige_result$var1.pred

# Save the final, interpolated raster to the specified output file
# It will have the same projection and format as the original.
writeRaster(interpolated_raster, filename = output_terrain_file, format = "GTiff", overwrite = TRUE)

cat("Processing complete.\n")
cat("Interpolated terrain file saved to:", output_terrain_file, "\n")

# Optional: Plot the results for a visual check
# par(mfrow=c(1,3))
# plot(terrain_raster, main="Original Terrain")
# plot(terrain_with_na, main="Terrain with NA Values")
# plot(interpolated_raster, main="Final Interpolated Terrain")
library(rgl)
xyz <- rasterToPoints(terrain_raster) %>%
  as.data.frame() 
xyz <- xyz[xyz$r5_clipped < 360,]

xyz_interp <- rasterToPoints(interpolated_raster) %>%
  as.data.frame() 
xyz_interp <- xyz_interp[xyz_interp$r5_clipped < 360,]

plot3d(xyz, col = "red")
plot3d(xyz_interp, add=T)
