# GEOG 481 | Run the RF notebook's statistics and landscape metrics on saved SVR outputs.
# Install once if needed: install.packages(c("terra", "e1071", "landscapemetrics"))
# This script predicts from model.rds if a map is missing. It never refits the SVR.

data_dir <- "C:/Users/thomas/OneDrive/Desktop/481 project/Data/Data"
comparison_dir <- file.path(data_dir, "Gully_Notebook_Comparison")
model_dir <- file.path(comparison_dir, "SVR_100000")
output_dir <- file.path(model_dir, "Statistics_Landscape")
model_path <- file.path(model_dir, "model.rds")
prepared_path <- file.path(comparison_dir, "preprocessed", "gully_samples.rds")
include_2022 <- TRUE           # FALSE skips the 2022 holdout regression and plot.
build_missing_map <- TRUE      # FALSE requires a prediction map from stage="map".
footprint_mode <- "notebook"   # "notebook" uses the full observed DoD; "common" uses paired cells.
plot_sample_n <- 30000L        # Only displayed scatter points are sampled; statistics use all pairs.

for (pkg in c("terra", "e1071", "landscapemetrics")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package missing: ", pkg, ". Run install.packages() for it in RStudio.")
  }
}
if (!footprint_mode %in% c("notebook", "common")) stop("Invalid footprint_mode.")
if (footprint_mode == "common") output_dir <- paste0(output_dir, "_Common")
if (!file.exists(model_path)) stop("Saved SVR model not found: ", model_path)
f <- readRDS(model_path)
if (!inherits(f$model, "svm") || !length(f$predictors)) stop("Expected the saved comparison SVR.")
if (is.null(f$raster_2023) || !file.exists(f$raster_2023)) {
  stop("Cannot find the 2023 stack recorded in model.rds: ", f$raster_2023)
}
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
terra::terraOptions(progress = 1)

stack <- terra::rast(f$raster_2023)
target <- "elevation_change"
if (identical(f$predictor_source, "notebook_exports")) {
  # Original notebook exports have repeated names; assign its exact band order.
  nb_names <- c(target, "slope_deg", "slope_diff", "aspect", "TRI", "TRI_diff",
                "TPI", "TPI_diff", "roughness", "flowdir", "focal_sd",
                "slope_sd_may", "slopelength_may", "slopelength_diff")
  if (terra::nlyr(stack) != length(nb_names)) stop("Expected a 14-band notebook export.")
  names(stack) <- nb_names
}
analysis_layers <- setdiff(names(stack), "gully_id")
missing <- setdiff(c(target, "slope_deg", f$predictors), analysis_layers)
if (length(missing)) stop("Missing layers in the 2023 stack: ", paste(missing, collapse = ", "))
obs <- terra::trim(stack[[target]])
if (!nzchar(terra::crs(obs)) || terra::is.lonlat(obs)) {
  stop("A projected raster in metres is required for area and edge metrics.")
}
stack <- terra::crop(stack, obs, snap = "near")
if (!terra::compareGeom(stack, obs, stopOnError = FALSE, messages = FALSE)) {
  stop("Cropped stack and observed DoD do not align.")
}

# Match the notebook's complete-case test footprint. The observed map can
# include extra DoD cells, depending on footprint_mode.
n_complete_layers <- terra::app(is.finite(stack[[analysis_layers]]), fun = "sum")
paired_mask <- terra::ifel(n_complete_layers == length(analysis_layers), 1, NA_real_)
opts <- list(datatype = "FLT4S", gdal = c("COMPRESS=LZW", "TILED=YES", "BIGTIFF=IF_SAFER"))
class_opts <- list(datatype = "INT1U", gdal = c("COMPRESS=LZW", "TILED=YES", "BIGTIFF=IF_SAFER"))

svr_predict <- function(model, data, report_progress = FALSE) {
  result <- numeric(nrow(data))
  if (!length(result)) return(result)
  next_update <- proc.time()[["elapsed"]] + 30
  for (first in seq.int(1L, nrow(data), by = 2048L)) {
    i <- first:min(first + 2047L, nrow(data))
    result[i] <- as.numeric(stats::predict(model, newdata = data[i, , drop = FALSE]))
    now <- proc.time()[["elapsed"]]
    if (report_progress && now >= next_update) {
      message("  Predicted ", max(i), " / ", nrow(data), " cells.")
      next_update <- now + 30
    }
  }
  result
}

existing_map <- file.path(model_dir, "predicted_2023.tif")
built_map <- file.path(output_dir, "svr_prediction_2023.tif")
map_stamp <- file.path(output_dir, "prediction_model_stamp.rds")
stamp <- list(
  model_md5 = unname(tools::md5sum(model_path)),
  raster_path = normalizePath(f$raster_2023, winslash = "/", mustWork = TRUE),
  raster_size = file.info(f$raster_2023)$size,
  raster_mtime = file.info(f$raster_2023)$mtime
)
if (file.exists(existing_map)) {
  message("Reusing prediction raster: ", existing_map)
  pred <- terra::crop(terra::rast(existing_map), obs, snap = "near")
} else if (file.exists(built_map) && file.exists(map_stamp) && identical(stamp, readRDS(map_stamp))) {
  message("Reusing prediction raster: ", built_map)
  pred <- terra::rast(built_map)
} else {
  if (!build_missing_map) stop("No reusable map. Set build_missing_map=TRUE or run stage='map' first.")
  message("Predicting 2023 with the saved SVR. Full 2023 scoring previously took about 75 minutes.")
  unlink(map_stamp) # An interrupted write cannot be mistaken for a complete raster.
  pred <- terra::predict(
    terra::mask(stack[[f$predictors]], paired_mask), f$model, fun = svr_predict,
    na.rm = TRUE, filename = built_map, overwrite = TRUE, wopt = opts
  )
  saveRDS(stamp, map_stamp)
}
if (terra::nlyr(pred) != 1L || !terra::compareGeom(pred, obs, stopOnError = FALSE, messages = FALSE)) {
  stop("The 2023 prediction is not on the observed DoD grid.")
}
pred <- terra::mask(pred, paired_mask)
# The RF notebook also intends observed minus predicted. Construct it directly.
res <- terra::writeRaster(obs - pred, file.path(output_dir, "svr_residual_2023.tif"),
                         overwrite = TRUE, wopt = opts)
paired_obs <- terra::mask(obs, res)
land_obs <- if (footprint_mode == "common") paired_obs else obs

extract_pairs <- function(r) {
  terra::readStart(r)
  on.exit(terra::readStop(r))
  step <- max(1L, floor(250000 / ncol(r)))
  starts <- seq.int(1L, nrow(r), by = step)
  chunks <- lapply(starts, function(row) {
    m <- terra::readValues(r, row = row, nrows = min(step, nrow(r) - row + 1L), mat = TRUE)
    m[stats::complete.cases(m), , drop = FALSE]
  })
  m <- do.call(rbind, chunks)
  colnames(m) <- names(r)
  if (nrow(m) < 3L || any(!is.finite(m))) stop("Insufficient finite observations and predictions.")
  as.data.frame(m)
}

agreement <- function(d, year) {
  e <- d$predicted - d$observed
  sst <- sum((d$observed - mean(d$observed))^2)
  data.frame(year = year, cells = nrow(d), MAE_m = mean(abs(e)), MSE_m2 = mean(e^2),
    RMSE_m = sqrt(mean(e^2)), predictive_R2 = if (sst > 0) 1 - sum(e^2) / sst else NA_real_,
    bias_predicted_minus_observed_m = mean(e), zero_change_RMSE_m = sqrt(mean(d$observed^2)))
}

png_plot <- function(name, fn, width = 1400, height = 1100) {
  grDevices::png(file.path(output_dir, name), width = width, height = height, res = 150)
  on.exit(grDevices::dev.off())
  fn()
}
regression_tables <- list()
coefficient_tables <- list()
anova_tables <- list()
performance <- list()

run_regression <- function(d, x, y, name, xlab, ylab, identity = FALSE) {
  fit <- stats::lm(stats::reformulate(x, response = y), data = d)
  sm <- summary(fit)
  fs <- sm$fstatistic
  regression_tables[[name]] <<- data.frame(
    analysis = name, cells = nrow(d), intercept = unname(stats::coef(fit)[1]),
    slope = unname(stats::coef(fit)[2]), regression_R2 = sm$r.squared,
    F_statistic = if (length(fs)) unname(fs[1]) else NA_real_,
    df_num = if (length(fs)) unname(fs[2]) else NA_real_,
    df_den = if (length(fs)) unname(fs[3]) else NA_real_,
    p_value = if (length(fs)) stats::pf(fs[1], fs[2], fs[3], lower.tail = FALSE) else NA_real_
  )
  ct <- as.data.frame(stats::coef(sm))
  names(ct) <- c("estimate", "std_error", "t_statistic", "p_value")
  coefficient_tables[[name]] <<- data.frame(analysis = name, term = rownames(ct), ct)
  at <- as.data.frame(stats::anova(fit))
  names(at) <- c("df", "sum_sq", "mean_sq", "F_statistic", "p_value")
  anova_tables[[name]] <<- data.frame(analysis = name, term = rownames(at), at)

  set.seed(123)
  shown <- if (nrow(d) > plot_sample_n) sample.int(nrow(d), plot_sample_n) else seq_len(nrow(d))
  png_plot(paste0(name, ".png"), function() {
    dot <- grDevices::adjustcolor("steelblue", alpha.f = 0.25)
    if (identity) {
      lim <- range(d[[x]][shown], d[[y]][shown])
      graphics::plot(d[[x]][shown], d[[y]][shown], xlab = xlab, ylab = ylab,
                     xlim = lim, ylim = lim, asp = 1, pch = 16, cex = 0.34, col = dot)
      graphics::abline(0, 1, lty = 2, col = "firebrick", lwd = 2)
    } else {
      graphics::plot(d[[x]][shown], d[[y]][shown], xlab = xlab, ylab = ylab,
                     pch = 16, cex = 0.34, col = dot)
    }
    graphics::abline(fit, col = "navy", lwd = 2)
    graphics::title(main = gsub("_", " ", name), sub = "Regression fitted to all paired cells")
  })
}

message("Running 2023 statistics ...")
pairs <- c(paired_obs, pred, stack[["slope_deg"]])
names(pairs) <- c("observed", "predicted", "slope")
d23 <- extract_pairs(pairs)
d23$residual <- d23$observed - d23$predicted
performance[["2023"]] <- agreement(d23, 2023)
run_regression(d23, "observed", "predicted", "predicted_vs_observed_2023",
               "Observed change (m)", "Predicted change (m)", identity = TRUE)
run_regression(d23, "slope", "predicted", "predicted_vs_slope_2023",
               "May slope (degrees)", "Predicted change (m)")
run_regression(d23, "slope", "residual", "residual_vs_slope_2023",
               "May slope (degrees)", "Observed minus predicted (m)")
metrics_csv <- file.path(output_dir, "regression_summary.csv")
write_statistics <- function() {
  utils::write.csv(do.call(rbind, performance), file.path(output_dir, "agreement_metrics.csv"), row.names = FALSE)
  utils::write.csv(do.call(rbind, regression_tables), metrics_csv, row.names = FALSE)
  utils::write.csv(do.call(rbind, coefficient_tables), file.path(output_dir, "regression_coefficients.csv"), row.names = FALSE)
  utils::write.csv(do.call(rbind, anova_tables), file.path(output_dir, "anova_tables.csv"), row.names = FALSE)
}
write_statistics()
rm(d23)

surfaces <- list(predicted = pred, residual = res, observed = land_obs)
surface_titles <- c(predicted = "Predicted elevation change", residual = "Observed minus predicted",
                    observed = "Observed elevation change")
lsm_names <- c(pland = "PLAND_percent", lpi = "LPI_percent", np = "NP", area_mn = "MPS_ha", ed = "ED_m_per_ha")
metric_tables <- list()
cutoffs <- list()
raster_summary <- list()
for (kind in names(surfaces)) {
  message("Classifying ", kind, " raster and calculating patch metrics ...")
  x <- surfaces[[kind]]
  ss <- function(stat) as.numeric(terra::global(x, stat, na.rm = TRUE)[1, 1])
  mu <- ss("mean")
  sd_val <- ss("sd")
  if (!is.finite(mu) || !is.finite(sd_val)) stop("Too few valid cells in ", kind)
  lower <- mu - 0.5 * sd_val
  upper <- mu + 0.5 * sd_val
  cutoffs[[kind]] <- data.frame(surface = kind, mean_m = mu, sd_m = sd_val,
                                lower_m = lower, upper_m = upper, footprint = footprint_mode)
  raster_summary[[kind]] <- data.frame(surface = kind, cells = ss("notNA"), mean_m = mu,
                                        sd_m = sd_val, min_m = ss("min"), max_m = ss("max"))
  labels <- if (kind == "residual") {
    c("Lower signed residual", "Middle signed residual", "Higher signed residual")
  } else {
    c("Lower elevation change", "Middle elevation change", "Higher elevation change")
  }
  class_file <- file.path(output_dir, paste0("classes_", kind, "_2023.tif"))
  if (sd_val > 0) {
    rcl <- matrix(c(-Inf, lower, 1, lower, upper, 2, upper, Inf, 3), ncol = 3, byrow = TRUE)
    cls <- terra::classify(x, rcl, right = TRUE, filename = class_file, overwrite = TRUE, wopt = class_opts)
  } else {
    cls <- terra::ifel(is.na(x), NA_real_, 2, filename = class_file, overwrite = TRUE, wopt = class_opts)
  }
  print(landscapemetrics::check_landscape(cls))
  raw <- as.data.frame(landscapemetrics::calculate_lsm(
    cls, what = paste0("lsm_c_", names(lsm_names)), directions = 8L,
    count_boundary = FALSE, progress = TRUE
  ))
  tab <- data.frame(surface = kind, class = 1:3, label = labels)
  for (metric in names(lsm_names)) {
    m <- raw[raw$metric == metric, , drop = FALSE]
    tab[[lsm_names[[metric]]]] <- m$value[match(tab$class, m$class)]
  }
  metric_tables[[kind]] <- tab
  utils::write.csv(tab, file.path(output_dir, paste0("landscape_", kind, "_2023.csv")), row.names = FALSE)
  utils::write.csv(raw, file.path(output_dir, paste0("landscape_", kind, "_long_2023.csv")), row.names = FALSE)

  png_plot(paste0("hist_", kind, "_2023.png"), function() {
    terra::hist(x, main = surface_titles[[kind]], xlab = "Metres", col = "steelblue", border = "white")
  })
  png_plot(paste0("map_", kind, "_classes_2023.png"), function() {
    colours <- c("#B9583A", "#EFE2AE", "#367BA3")
    terra::plot(cls, col = colours, breaks = c(0.5, 1.5, 2.5, 3.5),
                legend = FALSE, main = surface_titles[[kind]])
    graphics::legend("topright", legend = labels, fill = colours, bg = "white", cex = 0.77)
  })
}
utils::write.csv(do.call(rbind, metric_tables), file.path(output_dir, "landscape_metrics_2023.csv"), row.names = FALSE)
utils::write.csv(do.call(rbind, cutoffs), file.path(output_dir, "classification_thresholds_2023.csv"), row.names = FALSE)
utils::write.csv(do.call(rbind, raster_summary), file.path(output_dir, "raster_summary_2023.csv"), row.names = FALSE)

if (include_2022) {
  message("Running 2022 holdout statistics ...")
  cache_2022 <- file.path(output_dir, "holdout_predictions_2022.rds")
  cached <- if (file.exists(cache_2022)) readRDS(cache_2022) else NULL
  if (!is.null(cached) && identical(cached$stamp, stamp$model_md5)) {
    d22 <- cached$pairs
  } else {
    if (!file.exists(prepared_path)) stop("Prepared 2022 holdout file not found: ", prepared_path)
    if (!identical(f$prep_md5, unname(tools::md5sum(prepared_path)))) {
      stop("Prepared file changed after training. Use the original preparation to score 2022.")
    }
    b <- readRDS(prepared_path)
    held <- b$holdout_2022
    rm(b)
    d22 <- data.frame(observed = held[[target]],
      predicted = svr_predict(f$model, held[, f$predictors, drop = FALSE], report_progress = TRUE))
    saveRDS(list(stamp = stamp$model_md5, pairs = d22), cache_2022)
  }
  performance[["2022"]] <- agreement(d22, 2022)
  run_regression(d22, "observed", "predicted", "predicted_vs_observed_2022",
                 "Observed change (m)", "Predicted change (m)", identity = TRUE)
  write_statistics()
}
writeLines(c(
  "OLS F tests and p-values are descriptive: adjacent raster cells are spatially dependent.",
  "Regression R2 measures linear association. Predictive R2 measures agreement with the original predictions.",
  "Residual rasters use observed minus predicted; agreement bias uses predicted minus observed.",
  "Each surface has its own mean +/- 0.5 SD class breaks, as in the RF notebook.",
  "Relative classes do not imply erosion/deposition or absolute error magnitude.",
  "Patch settings: eight neighbours; landscape boundary excluded from edge density.",
  paste("Observed landscape footprint:", footprint_mode)
), file.path(output_dir, "analysis_notes.txt"))
print(do.call(rbind, performance), row.names = FALSE)
message("Statistics and landscape outputs saved: ", output_dir)
