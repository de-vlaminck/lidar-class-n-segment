# ==============================================================================
# Visualize lidar point cloud in R after addresses have been appended. Code will use LAS files and .csv lookup table to reference PID and user data value from 0-255.
# ==============================================================================


library(lidR)
library(data.table)
library(rgl)

base_dir <- "C:/Users/your/las/path/"

tiles <- data.table(
  tile_id     = c("tile_003_x476200_y4978550", "tile_004_x476200_y4978550"),
  las_path    = file.path(base_dir, c(
    "tile_003_x476200_y4978550_veg_userdata.las",
    "tile_004_x476200_y4978550_veg_userdata.las"
  )),
  lookup_path = file.path(base_dir, c(
    "tile_003_x476200_y4978550_lookup.csv",
    "tile_004_x476200_y4978550_lookup.csv"
  ))
)

# Test parcels PIDs to visualize
target_pids <- c(
  "3302924210063",
  "3302924210061",
  "3302924210064",
  "3302924210060",
  "3302924210062"
)

# Generate distinct colors for every label (parcel/address)
make_distinct_palette <- function(labels) {
  labs <- sort(unique(labels[!is.na(labels) & nzchar(labels)]))
  n_l  <- length(labs)
  if (n_l == 0L) return(character(0))
  
  base_cols <- c(
    "#e41a1c", "#377eb8", "#4daf4a", "#984ea3",
    "#ff7f00", "#a65628", "#f781bf", "#1b9e77",
    "#7570b3", "#e6ab02", "#66a61e", "#e7298a"
  )
  
  if (n_l <= length(base_cols)) {
    cols <- base_cols[seq_len(n_l)]
  } else {
    hues <- seq(0, 1, length.out = n_l + 1L)[seq_len(n_l)]
    cols <- hsv(h = hues, s = 0.85, v = 0.9)
  }
  
  setNames(cols, labs)
}

# Plot in rgl (black background, no axes) + 2D overhead plot
plot_rgl_and_2d <- function(las_obj, label_vec, pal, title_txt, pt_size_3d = 3, clear_scene = TRUE) {
  if (is.null(las_obj) || is.empty(las_obj) || npoints(las_obj) == 0L) {
    message("No points to plot for: ", title_txt)
    return(invisible(NULL))
  }
  
  pts     <- as.data.table(las_obj@data)
  pt_cols <- ifelse(
    !is.na(label_vec) & nzchar(label_vec) & label_vec %in% names(pal),
    pal[label_vec],
    "#bdbdbd"
  )
  
  cx <- mean(pts$X, na.rm = TRUE)
  cy <- mean(pts$Y, na.rm = TRUE)
  cz <- min(pts$Z, na.rm = TRUE)
  
  if (clear_scene && rgl::cur3d() > 0L) {
    rgl::clear3d()
  } else if (rgl::cur3d() == 0L) {
    rgl::open3d()
  }
  
  rgl::bg3d("black")
  rgl::points3d(
    x    = pts$X - cx,
    y    = pts$Y - cy,
    z    = pts$Z - cz,
    col  = pt_cols,
    size = pt_size_3d
  )
  
  # 2D overhead plot colored by the same parcel/address palette
  present_labs <- intersect(names(pal), unique(label_vec))
  old_par <- par(mar = c(4.5, 4.5, 3.5, 14), xpd = TRUE)
  on.exit(par(old_par), add = TRUE)
  
  plot(
    pts$X, pts$Y,
    col  = pt_cols,
    pch  = 16,
    cex  = 0.45,
    asp  = 1,
    xlab = "Easting (m)",
    ylab = "Northing (m)",
    main = title_txt
  )
  
  if (length(present_labs) > 0L) {
    legend(
      "topright",
      inset  = c(-0.42, 0),
      legend = present_labs,
      col    = pal[present_labs],
      pch    = 15,
      pt.cex = 1.2,
      cex    = 0.8,
      bty    = "n",
      title  = "Parcel / Address"
    )
  }
}

matched_rows <- list()
sub_records  <- list()

for (i in seq_len(nrow(tiles))) {
  tid    <- tiles$tile_id[i]
  l_path <- tiles$las_path[i]
  c_path <- tiles$lookup_path[i]
  
  if (!file.exists(l_path) || !file.exists(c_path)) {
    warning("Missing file for ", tid)
    next
  }
  
  las_pt <- readLAS(l_path)
  lookup <- fread(c_path, colClasses = list(character = c("tile_id", "parcel_id", "address")))
  lookup[, `:=`(parcel_id = trimws(parcel_id), address = trimws(address))]
  if (!"tile_id" %in% names(lookup)) lookup[, tile_id := tid]
  
  lookup[, parcel_label := ifelse(
    !is.na(address) & nzchar(address) & address != paste0("Parcel_", parcel_id),
    paste0(address, " (", parcel_id, ")"),
    paste0("Parcel_", parcel_id)
  )]
  
  id_col <- if ("UserData" %in% names(las_pt@data)) "UserData" else "addr_id"
  id_vec <- as.integer(las_pt@data[[id_col]])
  
  pt_counts <- data.table(addr_id = id_vec)[addr_id > 0L, .N, by = addr_id]
  loc_match <- merge(
    lookup[parcel_id %in% target_pids],
    pt_counts,
    by = "addr_id",
    all.x = TRUE
  )[is.na(N), N := 0L]
  
  matched_rows[[length(matched_rows) + 1L]] <- loc_match
  
  if (nrow(loc_match) > 0L && any(loc_match$addr_id > 0L)) {
    valid_ids <- unique(loc_match[addr_id > 0L, addr_id])
    las_sub   <- filter_poi(las_pt, id_vec %in% valid_ids)
    
    if (!is.empty(las_sub) && npoints(las_sub) > 0L) {
      sub_ids   <- as.integer(las_sub@data[[id_col]])
      id_to_lbl <- setNames(loc_match$parcel_label, as.character(loc_match$addr_id))
      pt_labels <- unname(id_to_lbl[as.character(sub_ids)])
      pt_labels[is.na(pt_labels) | !nzchar(pt_labels)] <- paste0("ID_", sub_ids[is.na(pt_labels) | !nzchar(pt_labels)])
      
      sub_records[[length(sub_records) + 1L]] <- list(
        tile_id = tid,
        las     = las_sub,
        label   = pt_labels
      )
    }
  }
}

matched_dt <- rbindlist(matched_rows, fill = TRUE)
cat("\n--- Matched Parcels Across Tiles ---\n")
print(matched_dt[order(parcel_id, tile_id)])

missing_pids <- setdiff(target_pids, matched_dt$parcel_id)
if (length(missing_pids) > 0L) {
  cat("\nParcel IDs not found in provided tile lookups:\n")
  print(missing_pids)
}

if (length(sub_records) > 0L) {
  all_labels <- unlist(lapply(sub_records, `[[`, "label"), use.names = FALSE)
  pal        <- make_distinct_palette(all_labels)
  
  las_all <- if (length(sub_records) == 1L) {
    sub_records[[1L]]$las
  } else {
    do.call(rbind, lapply(sub_records, `[[`, "las"))
  }
  
  cat("\nTotal combined matched points:", npoints(las_all), "\n")
  print(table(Parcel = all_labels))
  
  plot_rgl_and_2d(
    las_obj     = las_all,
    label_vec   = all_labels,
    pal         = pal,
    title_txt   = sprintf("All Matched Parcels (%d pts)", npoints(las_all)),
    pt_size_3d  = 3,
    clear_scene = TRUE
  )
} else {
  cat("No matching points found for the requested parcel IDs.\n")
}
