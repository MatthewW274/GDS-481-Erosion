# Classify and plot the 2022 and 2023 DEMs of difference using a +/- 2 cm detection threshold.
# Medium/high boundaries are derived from 2022 and shared across both years.
# No landscape metrics are calculated; original TIFFs are not overwritten.

library(terra)

# 1. Load the two DoDs
data_dir <- "C:/Users/thomas/OneDrive/Desktop/481 project/Data/Data/DEMOD"
setwd(data_dir)

input_files <- file.path(
  data_dir,
  c("2022_June-minus-2022_May.tif",
    "2023_June-minus-2023_May.tif")
)
stopifnot(all(file.exists(input_files)))

dod_2022 <- rast(input_files[1])
dod_2023 <- rast(input_files[2])
stopifnot(nlyr(dod_2022) == 1, nlyr(dod_2023) == 1)

# 2. Align coverage and retain cells valid in both years
compareGeom(
  dod_2022, dod_2023,
  ext = FALSE, rowcol = FALSE, res = TRUE
)

dod_2022_crop <- crop(dod_2022, dod_2023, snap = "near")
dod_2023_crop <- crop(dod_2023, dod_2022_crop, snap = "near")
compareGeom(dod_2022_crop, dod_2023_crop, res = TRUE)

dod_2022_common <- mask(dod_2022_crop, dod_2023_crop)
dod_2023_common <- mask(dod_2023_crop, dod_2022_common)

# 3. Set the detection threshold (metres)
detection_limit <- 0.02

# 4. Calculate ONE pair of relative erosion-magnitude boundaries using a sample of 2022 lowering >2 cm.
# Calculate the 33rd and 67th percentiles of those lowering magnitudes.
# Reuse these boundaries in both years for direct comparison.
set.seed(481)

sample_2022 <- spatSample(
  dod_2022_common,
  size = 500000,
  method = "random",
  na.rm = TRUE,
  as.df = TRUE
)

sample_values <- sample_2022[[1]]
reference_limit <- detection_limit
lowering <- -sample_values[
  is.finite(sample_values) & sample_values < -reference_limit
]

if (length(lowering) < 2L) {
  stop("Not enough sampled 2022 lowering above 2 cm to calculate boundaries.")
}

erosion_breaks <- quantile(
  lowering, probs = c(1/3, 2/3), names = FALSE
)

medium_boundary <- erosion_breaks[1]
high_boundary <- erosion_breaks[2]

stopifnot(
  is.finite(medium_boundary),
  is.finite(high_boundary),
  medium_boundary > reference_limit,
  high_boundary > medium_boundary
)

# Show the shared boundaries in centimetres
print(data.frame(
  boundary = c("Medium erosion begins", "High erosion begins"),
  magnitude_cm = 100 * c(medium_boundary, high_boundary)
))

# 5. Classification function
# No detectable change: -limit <= DoD <= limit, inclusive.
# Low erosion: limit < lowering magnitude < medium boundary.
# Medium erosion: medium boundary <= lowering magnitude < high boundary.
# High erosion: lowering magnitude >= high boundary.
# Surface raising: DoD > limit.
# Original NoData cells remain NA.
classify_erosion <- function(dod, limit, medium, high) {
  ifel(dod <= -high, 4,
       ifel(dod <= -medium, 3,
            ifel(dod < -limit, 2,
                 ifel(dod > limit, 5, 1))))
}

# 6. Create both classified rasters using the 2 cm threshold
classes_2022_2cm <- classify_erosion(
  dod_2022_common, detection_limit, medium_boundary, high_boundary
)
classes_2023_2cm <- classify_erosion(
  dod_2023_common, detection_limit, medium_boundary, high_boundary
)

# 7. Define labels and consistent colours
class_labels <- data.frame(
  value = 1:5,
  label = c(
    "No detectable change",
    "Low erosion (relative)",
    "Medium erosion (relative)",
    "High erosion (relative)",
    "Surface raising"
  )
)

class_colours <- c(
  "#BDBDBD",  # Within detection threshold
  "#FEE8C8",  # Low erosion
  "#FDBB84",  # Medium erosion
  "#D7301F",  # High erosion
  "#2C7FB8"   # Surface raising
)

# 8. Plot each map with the same legend and colours
# Labels are attached to plotting copies; classified objects stay numeric.
plot_classification <- function(x, title) {
  levels(x) <- class_labels
  plot(
    x,
    main = title,
    col = class_colours,
    all_levels = TRUE,
    colNA = "white",
    mar = c(3, 3, 3, 12),
    plg = list(cex = 0.8)
  )
}

plot_classification(classes_2022_2cm, "2022: 2 cm detection threshold")
plot_classification(classes_2023_2cm, "2023: 2 cm detection threshold")

# 9. Calculate landscape metrics for 2023
library(landscapemetrics)

check_landscape(classes_2023_2cm)

selected_metrics <- c(
  "lsm_c_pland",    # Percentage of landscape
  "lsm_c_lpi",      # Largest patch index
  "lsm_c_np",       # Number of patches
  "lsm_c_area_mn",  # Mean patch size
  "lsm_c_ed"        # Edge density
)

metrics_2023 <- calculate_lsm(
  classes_2023_2cm,
  what = selected_metrics,
  directions = 8,
  count_boundary = FALSE,
  progress = TRUE
)

# 10. Arrange results into one row per class
metrics_wide_2023 <- reshape(
  as.data.frame(
    metrics_2023[, c("class", "metric", "value")]
  ),
  idvar = "class",
  timevar = "metric",
  direction = "wide"
)

# Attach readable class labels
metrics_table_2023 <- merge(
  class_labels,
  metrics_wide_2023,
  by.x = "value",
  by.y = "class",
  all.x = TRUE,
  sort = TRUE
)

# Select and name the table columns
metrics_table_2023 <- metrics_table_2023[, c(
  "value", "label", "value.pland", "value.lpi",
  "value.np", "value.area_mn", "value.ed"
)]

names(metrics_table_2023) <- c(
  "Class", "Label", "PLAND_percent", "LPI_percent",
  "NP", "MPS_ha", "ED_m_per_ha"
)

# Display the results
print(metrics_table_2023, row.names = FALSE)
View(metrics_table_2023)

