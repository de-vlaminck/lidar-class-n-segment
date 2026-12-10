# ==============================================================================
# Full-Area Script: Tiled LAS UserData (0-255) + Per-Tile & Master Lookup CSVs
# EPSG: 26915 (NAD83 / UTM Zone 15N)
# ==============================================================================

rm(list = ls(globalenv()))

library(lidR)
library(sf)
library(dplyr)
library(data.table)

# ------------------------------------------------------------------------------
# 1. Configuration — Full Area ROI & Tile Grid
# ------------------------------------------------------------------------------
epsg_crs <- 26915

# Full area bounding box (EPSG: 26915) — update to your full ROI extent (e.g. 2000m x 2000m = 4 km2)
roi_xmin <- 476200.00
roi_xmax <- 478200.00
roi_ymin <- 4977800.00
roi_ymax <- 4979800.00

base_tile_size <- 250.0 # Initial tile width/height (m); auto-splits if > 255 parcels in a tile
buffer_m       <- 2.5   # Parcel buffer (m) for edge/boulevard canopy

laz_dir     <- "C:/Users/your/las/path/"
parcel_path <- "C:/Users/your/parcel-layer/path/"
addr_col    <- NULL # e.g. "SITE_ADDR", or NULL to auto-detect
pid_col     <- NULL # e.g. "PIN", or NULL to auto-detect

out_dir <- "C:/Users/your/output-dir/path/"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
master_lookup_path <- file.path(out_dir, "master_address_lookup.csv")

# ------------------------------------------------------------------------------
# 2. Load Parcels Once & Build Adaptive Tile Grid (<= 255 Parcels per Tile)
# ------------------------------------------------------------------------------
parcels <- st_read(parcel_path, quiet = TRUE)
if (is.na(st_crs(parcels)) || st_crs(parcels)$epsg != epsg_crs) {
  parcels <- st_transform(parcels, epsg_crs)
}
parcels <- st_make_valid(parcels)

if (is.null(addr_col)) {
  hit_col <- intersect(c("SITE_ADDR", "ADDR", "ADDRESS", "FULL_ADDR", "SITUS_ADDR", "STREET_ADD"), names(parcels))
  addr_col <- if (length(hit_col) > 0) hit_col[1] else NULL
}
if (is.null(pid_col)) {
  hit_pid <- intersect(c("PIN", "PARCEL_ID", "PID", "OBJECTID", "FID"), names(parcels))
  pid_col <- if (length(hit_pid) > 0) hit_pid[1] else NULL
}

parcels_base <- parcels |>
  mutate(
    parcel_id = if (!is.null(pid_col) && pid_col %in% names(parcels)) as.character(.data[[pid_col]]) else as.character(seq_len(n())),
    address   = if (!is.null(addr_col) && addr_col %in% names(parcels)) as.character(.data[[addr_col]]) else paste0("Parcel_", parcel_id),
    address   = ifelse(is.na(address) | trimws(address) == "", paste0("Parcel_", parcel_id), trimws(address))
  ) |>
  select(parcel_id, address)

# Build initial tile boxes across full ROI
xs <- seq(roi_xmin, roi_xmax - 1e-6, by = base_tile_size)
ys <- seq(roi_ymin, roi_ymax - 1e-6, by = base_tile_size)

tile_queue <- list()
idx <- 1L
for (ix in seq_along(xs)) {
  for (iy in seq_along(ys)) {
    tile_queue[[idx]] <- list(
      xmin = xs[ix],
      xmax = min(xs[ix] + base_tile_size, roi_xmax),
      ymin = ys[iy],
      ymax = min(ys[iy] + base_tile_size, roi_ymax)
    )
    idx <- idx + 1L
  }
}

# Subdivide any tile that contains > 255 parcels so UserData never overflows
final_tiles <- list()
while (length(tile_queue) > 0L) {
  tb <- tile_queue[[1L]]
  tile_queue <- tile_queue[-1L]
  
  t_box <- st_as_sfc(st_bbox(c(xmin = tb$xmin, ymin = tb$ymin, xmax = tb$xmax, ymax = tb$ymax), crs = epsg_crs))
  n_p   <- sum(lengths(st_intersects(parcels_base, st_buffer(t_box, buffer_m + 5))) > 0L)
  
  w <- tb$xmax - tb$xmin
  h <- tb$ymax - tb$ymin
  
  if (n_p > 255L && (w > 25 || h > 25)) {
    mx <- tb$xmin + w / 2
    my <- tb$ymin + h / 2
    tile_queue <- c(
      list(
        list(xmin = tb$xmin, xmax = mx, ymin = tb$ymin, ymax = my),
        list(xmin = mx, xmax = tb$xmax, ymin = tb$ymin, ymax = my),
        list(xmin = tb$xmin, xmax = mx, ymin = my, ymax = tb$ymax),
        list(xmin = mx, xmax = tb$xmax, ymin = my, ymax = tb$ymax)
      ),
      tile_queue
    )
  } else {
    if (n_p > 255L) {
      warning(sprintf("Tile [%.0f, %.0f] still has %d parcels (>255); IDs >255 cannot fit in UserData.", tb$xmin, tb$ymin, n_p))
    }
    final_tiles[[length(final_tiles) + 1L]] <- tb
  }
}

message("Created ", length(final_tiles), " tiles for full ROI.")

# ------------------------------------------------------------------------------
# 3. Configure LAScatalog & Process Each Tile
# ------------------------------------------------------------------------------
ctg <- readLAScatalog(laz_dir, pattern = "\\.las$")
st_crs(ctg) <- epsg_crs
opt_progress(ctg) <- FALSE
opt_select(ctg) <- "xyz Classification ReturnNumber NumberOfReturns Intensity"

master_lookup_list <- list()

for (t_idx in seq_along(final_tiles)) {
  tb      <- final_tiles[[t_idx]]
  tile_id <- sprintf("tile_%03d_x%.0f_y%.0f", t_idx, tb$xmin, tb$ymin)
  
  out_las    <- file.path(out_dir, paste0(tile_id, "_veg_userdata.las"))
  out_lookup <- file.path(out_dir, paste0(tile_id, "_lookup.csv"))
  
  t_box <- st_as_sfc(st_bbox(c(xmin = tb$xmin, ymin = tb$ymin, xmax = tb$xmax, ymax = tb$ymax), crs = epsg_crs))
  t_parcels <- parcels_base[lengths(st_intersects(parcels_base, st_buffer(t_box, buffer_m + 10))) > 0L, ]
  
  if (nrow(t_parcels) == 0L) {
    message("[", t_idx, "/", length(final_tiles), "] ", tile_id, ": 0 parcels — skipping.")
    next
  }
  
  # Local addr_id (1..N) per tile for UserData
  parcels_clean <- t_parcels |>
    mutate(addr_id = as.integer(seq_len(n()))) |>
    select(addr_id, parcel_id, address)
  
  # Cap UserData safely at 255 if an extreme dense block ever exceeds 255
  parcels_clean$addr_id[parcels_clean$addr_id > 255L] <- 0L
  
  parcels_orig <- parcels_clean
  parcels_buf  <- parcels_clean |>
    mutate(geometry = st_buffer(st_geometry(parcels_clean), dist = buffer_m)) |>
    st_make_valid()
  
  las_roi <- tryCatch(
    clip_rectangle(ctg, xleft = tb$xmin, ybottom = tb$ymin, xright = tb$xmax, ytop = tb$ymax),
    error = function(e) NULL
  )
  if (is.null(las_roi) || is.empty(las_roi) || npoints(las_roi) == 0L) {
    message("[", t_idx, "/", length(final_tiles), "] ", tile_id, ": 0 LAS points — skipping.")
    next
  }
  
  dtm      <- rasterize_terrain(las_roi, res = 1, algorithm = tin())
  las_norm <- normalize_height(las_roi, dtm)
  las_veg  <- filter_poi(las_norm, Classification %in% c(3L, 4L, 5L) & Z >= 2)
  rm(list = intersect(c("las_roi", "dtm", "las_norm"), ls()))
  
  if (is.empty(las_veg) || npoints(las_veg) == 0L) {
    message("[", t_idx, "/", length(final_tiles), "] ", tile_id, ": 0 veg points >= 2m — skipping.")
    next
  }
  
  pts_sf    <- st_as_sf(data.table(X = las_veg@data$X, Y = las_veg@data$Y), coords = c("X", "Y"), crs = epsg_crs)
  buf_hits  <- st_intersects(pts_sf, parcels_buf)
  orig_hits <- st_intersects(pts_sf, parcels_orig)
  
  addr_ids  <- rep(0L, nrow(pts_sf))
  has_hits  <- which(lengths(buf_hits) > 0L)
  p_centers <- st_centroid(st_geometry(parcels_buf))
  
  if (length(has_hits) > 0L) {
    for (r in has_hits) {
      cand <- buf_hits[[r]]
      if (length(cand) == 1L) {
        addr_ids[r] <- parcels_buf$addr_id[cand[1L]]
      } else {
        inside_cand <- intersect(cand, orig_hits[[r]])
        pool <- if (length(inside_cand) > 0L) inside_cand else cand
        if (length(pool) == 1L) {
          addr_ids[r] <- parcels_buf$addr_id[pool[1L]]
        } else {
          dists <- as.numeric(st_distance(pts_sf[r, ], p_centers[pool]))
          addr_ids[r] <- parcels_buf$addr_id[pool[which.min(dists)]]
        }
      }
    }
  }
  
  las_veg$UserData <- as.integer(addr_ids)
  writeLAS(las_veg, out_las)
  
  lookup_df <- st_drop_geometry(parcels_clean)
  lookup_df$tile_id <- tile_id
  lookup_df <- lookup_df[, c("tile_id", "addr_id", "parcel_id", "address")]
  write.csv(lookup_df, out_lookup, row.names = FALSE)
  master_lookup_list[[length(master_lookup_list) + 1L]] <- lookup_df
  
  message("[", t_idx, "/", length(final_tiles), "] ", tile_id, ": wrote ", npoints(las_veg), " pts (", nrow(lookup_df), " parcels).")
  rm(las_veg, pts_sf, buf_hits, orig_hits, addr_ids)
  gc()
}

# ------------------------------------------------------------------------------
# 4. Write Combined Master Lookup Table
# ------------------------------------------------------------------------------
if (length(master_lookup_list) > 0L) {
  master_lookup <- rbindlist(master_lookup_list)
  fwrite(master_lookup, master_lookup_path)
  message("Done! Master lookup written to: ", master_lookup_path, " (", nrow(master_lookup), " tile-parcel rows).")
} else {
  warning("No tile outputs were generated. Check ROI coordinates and LAS catalog path.")
}
