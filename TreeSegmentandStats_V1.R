# ==============================================================================
# Individual Tree Segmentation & Statistics Workflow
# EPSG: 26915 (NAD83 / UTM Zone 15N)
# Optimized for: Un-normalized LiDAR, Low RAM usage, Minimal hard drive usage
# ==============================================================================

# Clear environment to maximize available memory
rm(list = ls(globalenv()))

# Load required spatial packages
library(lidR)
library(sf)
library(terra)

# Custom crown metrics function: core height/point stats + width & ratios
crown_metrics_custom <- function(X, Y, Z) {
  # Core height and point metrics
  z_max <- max(Z)
  z_mean <- mean(Z)
  z_sd <- sd(Z)
  n_points <- length(Z)
  
  # Planar bounding-box dimensions of the segmented crown points
  dx <- max(X) - min(X)
  dy <- max(Y) - min(Y)
  bbox_mean_width <- (dx + dy) / 2
  
  # Approximate crown area from convex hull of X, Y coordinates
  pts <- cbind(X, Y)
  if (nrow(pts) >= 3) {
    hull_idx <- chull(pts)
    hull_pts <- pts[c(hull_idx, hull_idx[1]), , drop = FALSE]
    # Shoelace formula for polygon area (m^2 in UTM meters)
    area_m2 <- 0.5 * abs(sum(
      hull_pts[-nrow(hull_pts), 1] * hull_pts[-1, 2] -
        hull_pts[-1, 1] * hull_pts[-nrow(hull_pts), 2]
    ))
  } else {
    area_m2 <- 0
  }
  
  # Diameter of a circle with the same area as the crown hull (meters)
  equiv_diameter_m <- 2 * sqrt(area_m2 / pi)
  
  # Ratios comparing crown size to tree height (z_max)
  area_to_height <- if (!is.na(z_max) && z_max > 0) area_m2 / z_max else NA_real_
  width_to_height <- if (!is.na(z_max) && z_max > 0) equiv_diameter_m / z_max else NA_real_
  
  list(
    Zmax = z_max,
    Zmean = z_mean,
    Zsd = z_sd,
    npoints = n_points,
    crown_area_m2 = area_m2,
    equiv_crown_width_m = equiv_diameter_m,
    bbox_mean_width_m = bbox_mean_width,
    area_to_height_ratio = area_to_height,
    width_to_height_ratio = width_to_height
  )
}

# Variable window function for lmf(): scales window width with tree height
ws_fn <- function(x) {
  y <- 1.5 + 0.12 * x
  y[y < 1.5] <- 1.5
  y[y > 8.0] <- 8.0
  return(y)
}

# ------------------------------------------------------------------------------
# 1. Define Extent Bounding Box (NAD83 / UTM Zone 15N)
# ------------------------------------------------------------------------------
xmin <- 475500.00   # Left
xmax <- 477500.00   # Right
ymin <- 4977000.00  # Bottom
ymax <- 4978999.99  # Top
epsg_crs <- 26915   # NAD83 / UTM Zone 15N

# ------------------------------------------------------------------------------
# 2. Configure LAScatalog Engine (Memory Optimization & Progress Tracking)
# ------------------------------------------------------------------------------
laz_dir <- "C:/Users/your/las/path/"
ctg <- readLAScatalog(laz_dir, pattern = "\\.las$")
st_crs(ctg) <- epsg_crs

# Enable progress monitoring bar in the console
opt_progress(ctg) <- TRUE

# RAM Optimization: Read only spatial coordinates and key attributes
opt_select(ctg) <- "xyz Classification ReturnNumber NumberOfReturns"

# ------------------------------------------------------------------------------ |> 
# 3. Clip Region of Interest (ROI) First
# ------------------------------------------------------------------------------
message("Step 1/5: Clipping LiDAR region of interest...")
las_roi <- clip_rectangle(ctg, xleft = xmin, ybottom = ymin, xright = xmax, ytop = ymax)

# ------------------------------------------------------------------------------
# 4. On-the-Fly Height Normalization (Un-normalized LiDAR)
# ------------------------------------------------------------------------------
message("Step 2/5: Generating Digital Terrain Model (DTM)...")
dtm <- rasterize_terrain(las_roi, res = 1, algorithm = tin())

message("Step 3/5: Normalizing heights to ground level...")
las_norm <- normalize_height(las_roi, dtm)

# Safe memory cleanup: remove raw un-normalized point cloud and DTM if present
rm(list = intersect(c("las_roi", "dtm"), ls()))
gc()

# ------------------------------------------------------------------------------
# 5. Filter Vegetation Points & Run Tree Segmentation / Statistics
# ------------------------------------------------------------------------------
message("Step 4/5: Filtering vegetation points, locating treetops, and segmenting crowns...")

# Inspect classification values present in normalized point cloud
print(table(las_norm$Classification))

# Restrict to vegetation classes (adjust codes if your dataset uses a different scheme)
las_veg <- filter_poi(las_norm, Classification %in% c(3L, 4L, 5L))

# Remove full normalized cloud once vegetation subset is extracted to save RAM
rm(list = intersect("las_norm", ls()))
gc()

# Generate Canopy Height Model (CHM) and lightly smooth to reduce over-segmentation
chm <- rasterize_canopy(las_veg, res = 0.5, algorithm = p2r())
chm_smooth <- terra::focal(chm, w = matrix(1, 3, 3), fun = mean, na.rm = TRUE)

ttops <- locate_trees(chm_smooth, lmf(ws = ws_fn))
las_segmented <- segment_trees(
  las_veg,
  dalponte2016(
    chm = chm_smooth,
    treetops = ttops,
    th_seed = 0.45,
    th_cr = 0.65,
    th_tree = 2
  )
)

rm(list = intersect(c("chm", "chm_smooth", "ttops", "las_veg"), ls()))
gc()

message("Step 5/5: Calculating tree statistics...")
tree_metrics <- crown_metrics(las_segmented, func = ~crown_metrics_custom(X, Y, Z), geom = "convex")

output_file <- "individual_tree_statistics.gpkg"
st_write(tree_metrics, output_file, delete_dsn = TRUE)

rm(list = intersect("las_segmented", ls()))
gc()

message("Workflow complete! Tree statistics saved to: ", normalizePath(output_file, mustWork = FALSE))
