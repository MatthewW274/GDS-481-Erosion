# GEOG 481 | Model May-to-June elevation change inside mapped gullies.
# "notebook" and "notebook_stacks" use June-derived predictors: retrospective only.
# "may_dem" and "rf_stacks" use May-only predictors for a forecast.
# RStudio: set "stage" and click Source. Run "prepare", then "fit".
# "fit" writes comparison metrics; "score" reruns evaluation; "map" is optional.
# Install once: install.packages(c("terra", "e1071"))  # add "ranger" for RF

stage <- "fit"             # "prepare", "fit", "score", or "map"
split_mode <- "notebook_70_30"  # "notebook_70_30" compares SVR; "whole_gully" is the original workflow
# "auto" prefers original notebook exports, then falls back to existing rebuilt stacks.
# Use "exports" to require the original exports rather than allowing the fallback.
comparison_input <- "auto"     # "auto", "exports", or "rebuilt"
model_type <- "SVR"             # "SVR" or "RF"; only used in fit/map
data_dir <- "C:/Users/thomas/OneDrive/Desktop/481 project/Data/Data"
polygon_file <- file.path(data_dir, "GullyPolygon.shp")  # or your .gpkg
polygon_layer <- NULL           # set to layer name if a .gpkg has multiple layers

# "notebook": reproduce the RF notebook predictors from the source DEMs and lengths.
# "notebook_stacks": read the two original, native-resolution RF notebook exports.
# "may_dem": build forecast inputs from the two May DEMs and two DoDs.
# "rf_stacks": use the matching pair of named May-only stacks from the earlier RF code.
predictor_source <- "notebook"
notebook_stack_files <- setNames(
  file.path(data_dir, c("raster_stack_2022.tif", "raster_stack_2023.tif")), c("2022", "2023")
)
# Set this to the folder containing the original notebook's four flowpath TIFFs.
# Look in the data root as a fallback if they are not in DEMs/.
notebook_flow_dir <- file.path(data_dir, "DEMs")
rf_stack_files <- setNames(
  file.path(data_dir, c("rf_stack_2022.tif", "rf_stack_2023.tif")), c("2022", "2023")
)
# Optional with "may_dem": ONLY set TRUE if both precomputed flow-length rasters
# use the same method and were generated before masking to gullies.
use_flow_length <- FALSE
flow_files <- setNames(
  file.path(data_dir, "DEMs", c("slopelength_052022.tif", "slopelength_052023.tif")),
  c("2022", "2023")
)

# Set this to a whole mapped gully ID (by source polygon row order), before fitting.
holdout_gully_id <- 3L
# Prepare a reusable set of cells for both models. These are caps, not guarantees.
sample_caps <- c(train_2022 = 50000L, holdout_2022 = 10000L, test_2023 = 10000L)
# Whole-gully runs use train_n; notebook comparison uses comparison_train_n.
train_n <- 10000L
comparison_train_n <- 100000L  # Inf uses all 70% of 2022 (may be very slow for radial SVR)
run_id <- "10k"                # used only for whole-gully runs
comparison_run_id <- if (is.infinite(comparison_train_n)) "full70" else as.character(comparison_train_n)
overwrite_prep <- FALSE
rf_threads <- 4L
svr_cost <- 1
svr_gamma <- NULL              # NULL uses 1 / number of usable predictors
svr_epsilon <- 0.1            # scaled response units
set.seed(123)

if (!stage %in% c("prepare", "fit", "score", "map")) stop("Invalid stage.")
if (!split_mode %in% c("notebook_70_30", "whole_gully")) stop("Invalid split_mode.")
if (!comparison_input %in% c("auto", "exports", "rebuilt")) stop("Invalid comparison_input.")
compare_notebook <- split_mode == "notebook_70_30"
if (compare_notebook && model_type != "SVR") stop("Notebook comparison mode runs SVR only.")
if (compare_notebook && (length(comparison_train_n) != 1L || is.na(comparison_train_n) ||
    comparison_train_n < 2 || (is.finite(comparison_train_n) &&
    comparison_train_n != floor(comparison_train_n)))) stop("Invalid comparison_train_n.")
if (!compare_notebook && stage == "score") stop("The score stage is for notebook comparison mode.")
if (!model_type %in% c("SVR", "RF")) stop("Invalid model_type.")
notebook_mode <- predictor_source %in% c("notebook", "notebook_stacks")
output_subdir <- switch(predictor_source,
  notebook = "Gully_Notebook",
  notebook_stacks = "Gully_Notebook_Stacks",
  may_dem = "Gully_Forecast",
  rf_stacks = "Gully_Forecast",
  stop("Invalid predictor_source.")
)
output_dir <- file.path(data_dir, if (compare_notebook) "Gully_Notebook_Comparison" else output_subdir)
if (length(train_n) != 1L || !is.finite(train_n) || train_n < 2L) stop("Invalid train_n.")
if (!dir.exists(data_dir)) stop("Check data_dir: ", data_dir)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
prep_dir <- file.path(output_dir, "preprocessed")
model_dir <- file.path(output_dir, paste(model_type,
  if (compare_notebook) comparison_run_id else run_id, sep = "_"))
years <- c("2022", "2023")
grid_files <- setNames(file.path(prep_dir, paste0("gully_stack_", years, ".tif")), years)
samples_file <- file.path(prep_dir, "gully_samples.rds")
fit_file <- file.path(model_dir, "model.rds")
rebuilt_compare_files <- setNames(
  file.path(data_dir, "Gully_Notebook", "preprocessed", paste0("gully_stack_", years, ".tif")),
  years
)
target <- "elevation_change"
geo_opts <- list(datatype = "FLT4S", gdal = c("COMPRESS=LZW", "TILED=YES", "BIGTIFF=IF_SAFER"))

need_package <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Install first in RStudio: install.packages(\"", pkg, "\")")
  }
}
need_files <- function(paths) {
  missing <- paths[!file.exists(paths)]
  if (length(missing)) stop("Files not found:\n", paste(missing, collapse = "\n"))
}
need_model_package <- function(kind) {
  need_package(if (kind == "SVR") "e1071" else "ranger")
}
canonical <- c(
  "slope", "TRI", "TPI", "roughness", "elev_sd", "DEV", "slope_sd",
  "slopelength", "aspect_east", "aspect_north", "flow_east", "flow_north"
)

# Exact stack band order from FullAnalysisRF.ipynb (cells 28 and 45).
# Band 12 of the stack is May slope SD, even though the notebook named it
# "focal_sd_diff". Band 13 is the corresponding year's May flowpath length.
notebook_predictors <- c(
  "slope_deg", "slope_diff", "aspect", "TRI", "TRI_diff", "TPI", "TPI_diff",
  "roughness", "flowdir", "focal_sd", "slope_sd_may", "slopelength_may",
  "slopelength_diff"
)

prepare <- function() {
  need_package("terra")
  dod_files <- setNames(
    file.path(data_dir, "DEMOD", paste0(years, "_June-minus-", years, "_May.tif")), years
  )
  dem_files <- setNames(file.path(data_dir, "DEMs", paste0(years, "_May_DEM.tif")), years)
  june_files <- setNames(file.path(data_dir, "DEMs", paste0(years, "_June_DEM.tif")), years)
  flow_path <- function(month, yr) {
    filename <- paste0("slopelength_", month, yr, ".tif")
    primary <- file.path(notebook_flow_dir, filename)
    fallback <- file.path(data_dir, filename)
    if (!file.exists(primary) && file.exists(fallback)) fallback else primary
  }
  need_files(polygon_file)
  if (predictor_source != "notebook_stacks") need_files(dod_files)
  if (tolower(tools::file_ext(polygon_file)) == "shp") {
    stem <- tools::file_path_sans_ext(polygon_file)
    need_files(paste0(stem, c(".shx", ".dbf", ".prj")))
  }
  g <- if (is.null(polygon_layer)) terra::vect(polygon_file) else
    terra::vect(polygon_file, layer = polygon_layer)
  if (terra::geomtype(g) != "polygons" || nrow(g) < 2L) {
    stop("Provide at least two distinct polygon features, one per gully.")
  }
  if (!nzchar(terra::crs(g))) stop("Gully polygon CRS is missing.")
  if (!holdout_gully_id %in% seq_len(nrow(g))) stop("Invalid holdout_gully_id.")
  g$gully_id <- seq_len(nrow(g))
  if (predictor_source == "notebook_stacks") {
    need_files(notebook_stack_files)
  } else if (predictor_source == "rf_stacks") {
    need_files(rf_stack_files)
  } else if (predictor_source == "notebook") {
    need_files(c(dem_files, june_files,
                 vapply(years, function(yr) flow_path("05", yr), character(1)),
                 vapply(years, function(yr) flow_path("06", yr), character(1))))
  } else {
    need_files(dem_files)
    if (use_flow_length) need_files(flow_files)
  }
  paths_to_write <- c(grid_files, samples_file, file.path(prep_dir, "gully_split.csv"))
  if (!overwrite_prep && any(file.exists(paths_to_write))) {
    stop("Preprocessing outputs already exist. Use stage='fit', or set overwrite_prep=TRUE to rebuild.")
  }
  dir.create(prep_dir, recursive = TRUE, showWarnings = FALSE)

  read_one <- function(path) {
    r <- terra::rast(path)
    if (terra::nlyr(r) != 1L || !nzchar(terra::crs(r))) {
      stop("Expected one raster layer with a defined CRS: ", path)
    }
    r
  }
  on_grid <- function(r, template) {
    if (!terra::same.crs(r, template)) {
      stop("Raster CRS differs from its DoD. Verify the CRS/datum and align it first.")
    }
    if (terra::compareGeom(r, template, stopOnError = FALSE, messages = FALSE)) return(r)
    terra::resample(r, template, method = "bilinear")
  }
  notebook_layers <- function(yr, template, g_proj) {
    # In the notebook, the masked DoD supplies the grid and the NoData mask
    # for both monthly DEMs and all four flowpath lengths.
    masked_dod <- terra::mask(template, g_proj, touches = TRUE)
    masked_input <- function(path) {
      r <- read_one(path)
      if (!terra::same.crs(r, template)) {
        stop("Raster does not share the DoD CRS: ", path)
      }
      aligned <- terra::resample(terra::crop(r, template), template, method = "bilinear")
      terra::mask(aligned, masked_dod)
    }
    may <- masked_input(dem_files[[yr]])
    june <- masked_input(june_files[[yr]])
    may_slope <- terra::terrain(may, v = "slope", unit = "degrees")
    june_slope <- terra::terrain(june, v = "slope", unit = "degrees")
    may_aspect <- terra::terrain(may, v = "aspect", unit = "degrees")
    may_tri <- terra::terrain(may, v = "TRI", neighbors = 8)
    june_tri <- terra::terrain(june, v = "TRI", neighbors = 8)
    may_tpi <- terra::terrain(may, v = "TPI", neighbors = 8)
    june_tpi <- terra::terrain(june, v = "TPI", neighbors = 8)
    may_rough <- terra::terrain(may, v = "roughness", neighbors = 8)
    may_flow <- terra::terrain(may, v = "flowdir")
    may_sd <- terra::focal(may, w = 3, fun = stats::sd, na.rm = TRUE)
    may_slope_sd <- terra::focal(may_slope, w = 3, fun = stats::sd, na.rm = TRUE)
    may_length <- masked_input(flow_path("05", yr))
    june_length <- masked_input(flow_path("06", yr))
    p <- c(may_slope, june_slope - may_slope, may_aspect, may_tri, june_tri - may_tri,
           may_tpi, june_tpi - may_tpi, may_rough, may_flow, may_sd, may_slope_sd,
           may_length, june_length - may_length)
    names(p) <- notebook_predictors
    p
  }
  terrain_layers <- function(yr, template) {
    if (predictor_source == "rf_stacks") {
      r <- terra::rast(rf_stack_files[[yr]])
      missing <- setdiff(canonical, names(r))
      if (length(missing)) stop("RF stack ", yr, " is missing ", paste(missing, collapse = ", "))
      if (!terra::same.crs(r, template) ||
          !isTRUE(all.equal(terra::res(r), terra::res(template), tolerance = 1e-6))) {
        stop("RF stack must already be on the DoD CRS and grid resolution.")
      }
      clipped <- terra::crop(r[[canonical]], template, snap = "near")
      if (!terra::compareGeom(clipped, template, stopOnError = FALSE, messages = FALSE)) {
        stop("RF stack does not cover or align to the cropped DoD grid for ", yr)
      }
      return(clipped)
    }

    may <- on_grid(read_one(dem_files[[yr]]), template)
    topo <- terra::terrain(
      may, v = c("slope", "aspect", "TRI", "TPI", "roughness", "flowdir"),
      unit = "degrees", neighbors = 8
    )
    elev_sd <- terra::focal(may, w = 3, fun = "sd", na.rm = TRUE, na.policy = "omit")
    slope_sd <- terra::focal(topo[["slope"]], w = 3, fun = "sd", na.rm = TRUE, na.policy = "omit")
    dev <- terra::ifel(
      elev_sd == 0 & topo[["TPI"]] == 0, 0,
      topo[["TPI"]] / terra::ifel(elev_sd > 0, elev_sd, NA_real_)
    )
    angle <- topo[["aspect"]] * pi / 180
    aspect_east <- terra::ifel(topo[["slope"]] == 0, 0, sin(angle))
    aspect_north <- terra::ifel(topo[["slope"]] == 0, 0, cos(angle))

    # terra D8 code 1 is east, then powers of two go clockwise through NE.
    # Code 0 has no downslope direction; treat both components as zero.
    theta <- (0:7) * pi / 4
    codes <- c(0, 2^(0:7))
    flow_east <- terra::classify(topo[["flowdir"]], cbind(codes, c(0, cos(theta))), others = NA)
    flow_north <- terra::classify(topo[["flowdir"]], cbind(codes, c(0, -sin(theta))), others = NA)
    p <- c(topo[[c("slope", "TRI", "TPI", "roughness")]], elev_sd, dev, slope_sd,
           aspect_east, aspect_north, flow_east, flow_north)
    names(p) <- setdiff(canonical, "slopelength")
    if (use_flow_length) {
      path_length <- on_grid(read_one(flow_files[[yr]]), template)
      names(path_length) <- "slopelength"
      p <- c(p, path_length)[[canonical]]
    }
    p
  }

  sample_grid <- function(r, cap, label) {
    # Oversample candidates to allow gaps and non-finite values. Keep cell IDs.
    d <- terra::spatSample(
      r, size = min(2L * cap, terra::ncell(r)), method = "random",
      as.df = TRUE, cells = TRUE, xy = TRUE, na.rm = TRUE, exp = 8
    )
    good <- Reduce(`&`, lapply(d, is.finite))
    d <- d[good, , drop = FALSE]
    if (nrow(d) < 2L) stop("Too few valid rows for ", label, ". Check gully coverage and input grids.")
    if (nrow(d) > cap) d <- d[sample.int(nrow(d), cap), , drop = FALSE]
    message(label, ": ", nrow(d), " usable cells.")
    d
  }

  bundle <- list(holdout_gully_id = holdout_gully_id, predictor_source = predictor_source)
  reference <- NULL
  for (yr in years) {
    message("Preparing ", predictor_source, " inputs and DoD for ", yr, " ...")
    if (predictor_source == "notebook_stacks") {
      raw_stack <- terra::rast(notebook_stack_files[[yr]])
      if (terra::nlyr(raw_stack) != 14L || !nzchar(terra::crs(raw_stack))) {
        stop("Use the original 14-band notebook export with a defined CRS: ",
             notebook_stack_files[[yr]])
      }
      # The exports are written before renaming in the notebook and may have
      # duplicate names. Read by documented band order, not by original labels.
      dod <- raw_stack[[1L]]
    } else {
      dod <- read_one(dod_files[[yr]])
    }
    if (terra::is.lonlat(dod)) stop("Use a projected metre-based DoD CRS.")
    if (!is.null(reference) &&
        (!terra::same.crs(reference, dod) ||
         !isTRUE(all.equal(terra::res(reference), terra::res(dod), tolerance = 1e-6)))) {
      stop("2022 and 2023 DoDs must have the same projected CRS and cell resolution.")
    }
    reference <- dod
    g_proj <- if (terra::same.crs(g, dod)) g else terra::project(g, terra::crs(dod))
    e <- as.vector(terra::ext(g_proj))
    delta <- 3 * terra::res(dod)
    buffered_extent <- terra::ext(e + c(-delta[1], delta[1], -delta[2], delta[2]))
    # Use a small halo to limit memory while retaining the neighbourhood of
    # the gully cells. The notebook mode masks this grid before deriving metrics.
    work <- terra::crop(dod, buffered_extent, snap = "out")
    p <- if (predictor_source == "notebook_stacks") {
      raster_layers <- terra::crop(raw_stack[[2:14]], work, snap = "near")
      names(raster_layers) <- notebook_predictors
      raster_layers
    } else if (predictor_source == "notebook") {
      notebook_layers(yr, work, g_proj)
    } else {
      terrain_layers(yr, work)
    }
    core <- terra::crop(work, terra::ext(g_proj), snap = "out")
    g_id <- terra::rasterize(g_proj, core, field = "gully_id", touches = notebook_mode)
    names(g_id) <- "gully_id"
    names(core) <- target
    p <- terra::crop(p, core, snap = "near")
    common <- terra::mask(c(core, p), g_id)
    stack <- terra::writeRaster(
      c(common, g_id), grid_files[[yr]], overwrite = overwrite_prep, wopt = geo_opts
    )
    if (yr == "2022") {
      bundle$predictors <- names(p)
      training_gullies <- terra::ifel(g_id != holdout_gully_id, 1, NA_real_)
      held <- terra::ifel(g_id == holdout_gully_id, 1, NA_real_)
      bundle$train_2022 <- sample_grid(terra::mask(stack, training_gullies), sample_caps[["train_2022"]], "Train 2022")
      bundle$holdout_2022 <- sample_grid(terra::mask(stack, held), sample_caps[["holdout_2022"]], "Held-out gully 2022")
      stopifnot(all(bundle$train_2022$gully_id != holdout_gully_id),
                all(bundle$holdout_2022$gully_id == holdout_gully_id))
    } else {
      stopifnot(identical(bundle$predictors, names(p)))
      bundle$test_2023 <- sample_grid(stack, sample_caps[["test_2023"]], "Test 2023")
    }
  }
  tally <- do.call(rbind, lapply(names(sample_caps), function(key) {
    counts <- table(factor(bundle[[key]]$gully_id, levels = seq_len(nrow(g))))
    data.frame(split = key, gully_id = seq_len(nrow(g)), cells = as.integer(counts))
  }))
  print(tally, row.names = FALSE)
  write.csv(tally, file.path(prep_dir, "gully_split.csv"), row.names = FALSE)
  saveRDS(bundle, samples_file)
  message("Preparation complete: ", prep_dir)
  message("Review gully_id in the stack and gully_split.csv, then set stage='fit'.")
}

comparison_raster <- function(path, kind) {
  r <- terra::rast(path)
  if (kind == "notebook_exports") {
    if (terra::nlyr(r) != 14L) stop("Expected the original 14-band notebook export: ", path)
    names(r) <- c(target, notebook_predictors)
  } else {
    needed <- c(target, notebook_predictors)
    if (!all(needed %in% names(r))) stop("Missing notebook layers in rebuilt stack: ", path)
    r <- r[[needed]]
  }
  r
}

complete_notebook_rows <- function(r) {
  # Read rectangular chunks in regular raster cell order, like the notebook's
  # as.data.frame(..., na.rm = TRUE), without loading the full NoData extent.
  terra::readStart(r)
  on.exit(terra::readStop(r))
  n_rows <- nrow(r)
  step <- max(1L, floor(250000 / ncol(r)))
  starts <- seq.int(1L, n_rows, by = step)
  chunks <- vector("list", length(starts))
  for (i in seq_along(starts)) {
    row <- starts[i]
    m <- terra::readValues(r, row = row, nrows = min(step, n_rows - row + 1L), mat = TRUE)
    m <- m[stats::complete.cases(m), , drop = FALSE]
    if (nrow(m)) {
      if (any(!is.finite(m))) stop("Infinite value in complete notebook cells.")
      chunks[[i]] <- m
    }
  }
  values <- do.call(rbind, chunks)
  if (is.null(values) || nrow(values) < 3L) stop("Too few complete cells in notebook stack.")
  colnames(values) <- names(r)
  as.data.frame(values)
}

prepare_notebook_comparison <- function() {
  need_package("terra")
  if (file.exists(samples_file) && !overwrite_prep) {
    stop("Comparison data already prepared. Set stage='fit', or set overwrite_prep=TRUE to rebuild.")
  }
  use_exports <- comparison_input == "exports" ||
    (comparison_input == "auto" && all(file.exists(notebook_stack_files)))
  kind <- if (use_exports) "notebook_exports" else "rebuilt_stacks"
  files <- if (use_exports) notebook_stack_files else rebuilt_compare_files
  if (!use_exports && !all(file.exists(files))) {
    stop("Provide both original notebook exports under notebook_stack_files, or first run ",
         "stage='prepare', split_mode='whole_gully', predictor_source='notebook' to build a pair.")
  }
  need_files(files)
  files <- normalizePath(files, winslash = "/", mustWork = TRUE)
  names(files) <- years
  if (!use_exports) {
    message("Using rebuilt stacks. The split rule matches the notebook, ",
            "but the eligible cells and predictor values may differ from its exports.")
  }

  message("Reading complete 2022 cells from ", files[["2022"]], " ...")
  all_2022 <- complete_notebook_rows(comparison_raster(files[["2022"]], kind))
  # Match the notebook's R 4.4 sampling algorithm and exact sampling call.
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(123)
  train_idx <- sample(nrow(all_2022), size = floor(0.7 * nrow(all_2022)))
  b <- list(
    train_2022 = all_2022[train_idx, , drop = FALSE],
    holdout_2022 = all_2022[-train_idx, , drop = FALSE],
    predictors = notebook_predictors, predictor_source = kind,
    raster_2023 = files[["2023"]]
  )
  rm(all_2022, train_idx)
  message("Reading all complete 2023 cells from ", files[["2023"]], " ...")
  b$test_2023 <- complete_notebook_rows(comparison_raster(files[["2023"]], kind))
  counts <- data.frame(split = c("train_2022", "holdout_2022", "test_2023"),
    eligible_cells = c(nrow(b$train_2022), nrow(b$holdout_2022), nrow(b$test_2023)),
    input = kind)
  print(counts, row.names = FALSE)
  dir.create(prep_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(b, samples_file, compress = FALSE)
  write.csv(counts, file.path(prep_dir, "comparison_counts.csv"), row.names = FALSE)
  message("Notebook comparison data saved: ", prep_dir, ". Set stage='fit'.")
}

score <- function(observed, predicted, split) {
  if (length(predicted) != length(observed) || any(!is.finite(predicted))) {
    stop("Invalid predictions for ", split)
  }
  error <- observed - predicted
  sst <- sum((observed - mean(observed))^2)
  data.frame(
    split = split, cells = length(error), MAE = mean(abs(error)),
    RMSE = sqrt(mean(error^2)), R2 = if (sst > 0) 1 - sum(error^2) / sst else NA_real_,
    zero_change_RMSE = sqrt(mean(observed^2))
  )
}

predict_change <- function(model, data, progress = FALSE) {
  if (inherits(model, "ranger")) {
    return(as.numeric(stats::predict(model, data = data, num.threads = rf_threads)$predictions))
  }
  # Cap prediction batch size for radial SVR, including during raster prediction.
  out <- numeric(nrow(data))
  if (nrow(data) == 0L) return(out)
  next_update <- proc.time()[["elapsed"]] + 15
  for (start in seq.int(1L, nrow(data), by = 2048L)) {
    i <- start:min(start + 2047L, nrow(data))
    out[i] <- as.numeric(stats::predict(model, newdata = data[i, , drop = FALSE]))
    now <- proc.time()[["elapsed"]]
    if (progress && now >= next_update) {
      message("  Predicted ", max(i), " / ", nrow(data), " cells.")
      next_update <- now + 15
    }
  }
  out
}

score_notebook_comparison <- function(b = NULL, f = NULL) {
  need_model_package("SVR")
  need_files(c(fit_file, samples_file))
  if (is.null(b)) b <- readRDS(samples_file)
  if (is.null(f)) f <- readRDS(fit_file)
  if (!identical(f$prep_md5, unname(tools::md5sum(samples_file)))) {
    stop("Prepared data changed after training. Use a new comparison_run_id and refit.")
  }
  results <- lapply(c("holdout_2022", "test_2023"), function(split) {
    d <- b[[split]]
    message("Scoring ", split, " on all ", nrow(d), " eligible cells ...")
    start <- proc.time()[["elapsed"]]
    p <- predict_change(f$model, d[, f$predictors, drop = FALSE], progress = TRUE)
    result <- score(d[[target]], p, split)
    result$MSE <- mean((d[[target]] - p)^2)
    result$bias <- mean(p - d[[target]])
    result$training_cells <- f$training_cells
    result$training_pool <- nrow(b$train_2022)
    result$fit_seconds <- f$fit_seconds
    result$prediction_seconds <- proc.time()[["elapsed"]] - start
    result$model <- "SVR"
    result$input <- b$predictor_source
    result
  })
  metrics <- do.call(rbind, results)
  print(metrics, row.names = FALSE)
  write.csv(metrics, file.path(model_dir, "notebook_comparison_metrics.csv"), row.names = FALSE)
  message("Comparison metrics saved: ", model_dir)
}

fit <- function() {
  need_model_package(model_type)
  need_files(samples_file)
  if (file.exists(fit_file)) {
    if (compare_notebook) stop("Fit already saved. Use stage='score' or change comparison_train_n for another size.")
    stop("Fit already saved. Change run_id to make a new run.")
  }
  b <- readRDS(samples_file)
  if (!compare_notebook && b$holdout_gully_id != holdout_gully_id) {
    stop("Reprepare after changing holdout_gully_id.")
  }
  train <- b$train_2022
  if (compare_notebook) {
    # The notebook's sampled training rows are already randomly ordered.
    # Use a prefix for nested subsets; Inf keeps the entire notebook 70% split.
    if (nrow(train) > comparison_train_n) {
      train <- train[seq_len(comparison_train_n), , drop = FALSE]
    }
  } else {
    if (nrow(train) > train_n) train <- train[sample.int(nrow(train), train_n), , drop = FALSE]
    if (nrow(train) < train_n) message("Only ", nrow(train), " eligible training cells were prepared.")
  }
  used <- b$predictors[vapply(train[b$predictors], function(x) min(x) < max(x), logical(1))]
  if (!length(used)) stop("All training predictors are constant.")
  if (stats::sd(train[[target]]) == 0) stop("Training response is constant.")
  model_data <- train[, c(target, used), drop = FALSE]
  message("Fitting ", model_type, " on ", nrow(model_data), " cells ...")
  start <- proc.time()[["elapsed"]]
  if (model_type == "SVR") {
    # Fixed starter settings. epsilon is in scaled response units.
    model <- e1071::svm(
      stats::reformulate(used, response = target), data = model_data, scale = TRUE,
      type = "eps-regression", kernel = "radial", cost = svr_cost,
      gamma = if (is.null(svr_gamma)) 1 / length(used) else svr_gamma,
      epsilon = svr_epsilon
    )
  } else {
    model <- ranger::ranger(
      stats::reformulate(used, response = target), data = model_data,
      num.trees = 100L, mtry = max(1L, floor(length(used) / 3)),
      min.node.size = 5L, num.threads = rf_threads, seed = 123L
    )
  }
  elapsed <- proc.time()[["elapsed"]] - start
  if (compare_notebook) {
    dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
    f <- list(model = model, predictors = used, model_type = model_type,
      predictor_source = b$predictor_source, training_cells = nrow(train),
      fit_seconds = elapsed, raster_2023 = b$raster_2023,
      prep_md5 = unname(tools::md5sum(samples_file)))
    saveRDS(f, fit_file)
    message("Fit saved after ", round(elapsed, 2), " seconds. If scoring is interrupted, ",
            "set stage='score' to resume without retraining.")
    return(invisible(score_notebook_comparison(b, f)))
  }
  results <- lapply(c("holdout_2022", "test_2023"), function(split) {
    d <- b[[split]]
    prediction <- predict_change(model, d[, used, drop = FALSE])
    out <- score(d[[target]], prediction, split)
    out$model <- model_type
    out$training_cells <- nrow(train)
    out$fit_seconds <- elapsed
    out
  })
  metrics <- do.call(rbind, results)
  print(metrics, row.names = FALSE)
  dir.create(model_dir, recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(model = model, predictors = used, model_type = model_type,
               holdout_gully_id = holdout_gully_id, predictor_source = b$predictor_source,
               prep_md5 = unname(tools::md5sum(samples_file))), fit_file)
  write.csv(metrics, file.path(model_dir, "sample_metrics.csv"), row.names = FALSE)
  message("Fit complete: ", model_dir, ". Set stage='map' to map all valid 2023 gully cells.")
}

map <- function() {
  need_package("terra")
  need_model_package(model_type)
  need_files(c(fit_file, samples_file))
  f <- readRDS(fit_file)
  if (!identical(f$prep_md5, unname(tools::md5sum(samples_file)))) {
    stop("Prepared data changed after this fit. Create a new fit with a new run_id first.")
  }
  raster_path <- if (compare_notebook) f$raster_2023 else grid_files[["2023"]]
  need_files(raster_path)
  r <- if (compare_notebook) comparison_raster(raster_path, f$predictor_source) else terra::rast(raster_path)
  prediction_file <- file.path(model_dir, "predicted_2023.tif")
  residual_file <- file.path(model_dir, "residual_observed_minus_predicted_2023.tif")
  message("Predicting all 2023 gully cells with a complete set of model predictors ...")
  pred <- terra::predict(
    r[[f$predictors]], f$model, fun = predict_change, na.rm = TRUE,
    filename = prediction_file, overwrite = TRUE, wopt = geo_opts
  )
  obs <- r[[target]]
  err <- terra::writeRaster(obs - pred, residual_file, overwrite = TRUE, wopt = geo_opts)
  # Score the full area where BOTH prediction and observation are valid.
  g <- function(x, stat) as.numeric(terra::global(x, stat, na.rm = TRUE)[1, 1])
  n <- g(err, "notNA")
  if (!is.finite(n) || n < 2L) stop("Fewer than two cells with both observation and prediction.")
  paired <- terra::mask(obs, err)
  sst <- g((paired - g(paired, "mean"))^2, "sum")
  sse <- g(err^2, "sum")
  metrics <- data.frame(
    model = f$model_type, split = "all_valid_2023_gully_cells", cells = n,
    MAE = g(abs(err), "mean"), RMSE = sqrt(sse / n),
    R2 = if (sst > 0) 1 - sse / sst else NA_real_,
    zero_change_RMSE = sqrt(g(paired^2, "mean"))
  )
  print(metrics, row.names = FALSE)
  write.csv(metrics, file.path(model_dir, "full_map_metrics_2023.csv"), row.names = FALSE)
  message("Maps complete: ", model_dir)
}

switch(stage,
  prepare = if (compare_notebook) prepare_notebook_comparison() else prepare(),
  fit = fit(), score = score_notebook_comparison(), map = map()
)
