library(terra)
library(whitebox)
setwd("C:/GDS 481 Data")

###-----------Calculate Elevation Parameters----------------------------------###
DEM_052022 <- rast("DEMs/2022_May_DEM.tif")
DEM_062022 <- rast("DEMs/2022_June_DEM.tif")
DEM_052023 <- rast("DEMs/2023_May_DEM.tif")
DEM_062023 <- rast("DEMs/2023_June_DEM.tif")

plot(DEM_052022)

DEMOD_2022 <- rast("DEMOD/2022_June-minus-2022_May.tif")
DEMOD_2023 <- rast("DEMOD/2023_June-minus-2023_May.tif")

plot(DEMOD_2022)

DEM_052022_Crop <- crop(DEM_052022, DEMOD_2022)
DEM_062022_Crop <- crop(DEM_062022, DEMOD_2022)
DEM_052023_Crop <- crop(DEM_052023, DEMOD_2023)
DEM_062023_Crop <- crop(DEM_062023, DEMOD_2023)

plot(DEM_052022_Crop)

DEM_052022_Resamp <- resample(DEM_052022_Crop, DEMOD_2022, method = "bilinear")
DEM_062022_Resamp <- resample(DEM_062022_Crop, DEMOD_2022, method = "bilinear")
DEM_052023_Resamp <- resample(DEM_052023_Crop, DEMOD_2023, method = "bilinear")
DEM_062023_Resamp <- resample(DEM_062023_Crop, DEMOD_2023, method = "bilinear")

plot(DEM_052022_Resamp)

slope_052022 <- terrain(DEM_052022_Resamp, v = "slope", unit = "degrees")
slope_062022 <- terrain(DEM_062022_Resamp, v = "slope", unit = "degrees")
slope_052023 <- terrain(DEM_052023_Resamp, v = "slope", unit = "degrees")
slope_062023 <- terrain(DEM_062023_Resamp, v = "slope", unit = "degrees")

plot(slope_052022)

aspect_052022 <- terrain(DEM_052022_Resamp, v = "aspect", unit = "degrees")
aspect_062022 <- terrain(DEM_062022_Resamp, v = "aspect", unit = "degrees")
aspect_052023 <- terrain(DEM_052023_Resamp, v = "aspect", unit = "degrees")
aspect_062023 <- terrain(DEM_062023_Resamp, v = "aspect", unit = "degrees")

plot(aspect_052022)

TRI_052022 <- terrain(DEM_052022_Resamp, v = "TRI", neighbors = 8)
TRI_062022 <- terrain(DEM_062022_Resamp, v = "TRI", neighbors = 8)
TRI_052023 <- terrain(DEM_052023_Resamp, v = "TRI", neighbors = 8)
TRI_062023 <- terrain(DEM_062023_Resamp, v = "TRI", neighbors = 8)

plot(TRI_052022)

TPI_052022 <- terrain(DEM_052022_Resamp, v = "TPI", neighbors = 8)
TPI_062022 <- terrain(DEM_062022_Resamp, v = "TPI", neighbors = 8)
TPI_052023 <- terrain(DEM_052023_Resamp, v = "TPI", neighbors = 8)
TPI_062023 <- terrain(DEM_062023_Resamp, v = "TPI", neighbors = 8)

plot(TPI_052022)

roughness_052022 <- terrain(DEM_052022_Resamp, v = "roughness", neighbors = 8)
roughness_062022 <- terrain(DEM_062022_Resamp, v = "roughness", neighbors = 8)
roughness_052023 <- terrain(DEM_052023_Resamp, v = "roughness", neighbors = 8)
roughness_062023 <- terrain(DEM_062023_Resamp, v = "roughness", neighbors = 8)

plot(roughness_052022)

flowdir_052022 <- terrain(DEM_052022_Resamp, v = "flowdir")
flowdir_062022 <- terrain(DEM_062022_Resamp, v = "flowdir")
flowdir_052023 <- terrain(DEM_052023_Resamp, v = "flowdir")
flowdir_062023 <- terrain(DEM_062023_Resamp, v = "flowdir")

plot(flowdir_052022)

sd_052022 <- focal(DEM_052022_Resamp, w = 3, fun = sd, na.rm = TRUE)
sd_062022 <- focal(DEM_062022_Resamp, w = 3, fun = sd, na.rm = TRUE)
sd_052023 <- focal(DEM_052023_Resamp, w = 3, fun = sd, na.rm = TRUE)
sd_062023 <- focal(DEM_062023_Resamp, w = 3, fun = sd, na.rm = TRUE)

plot(sd_052022)

Dev_052022 <- TPI_052022/sd_052022
Dev_062022 <- TPI_062022/sd_062022
Dev_052023 <- TPI_052023/sd_052023
Dev_062023 <- TPI_062023/sd_062023

plot(Dev_052022)

sdslope_052022 <- focal(slope_052022, w = 3, fun = sd, na.rm = TRUE)
sdslope_062022 <- focal(slope_062022, w = 3, fun = sd, na.rm = TRUE)
sdslope_052023 <- focal(slope_052023, w = 3, fun = sd, na.rm = TRUE)
sdslope_062023 <- focal(slope_062023, w = 3, fun = sd, na.rm = TRUE)

plot(sdslope_052022)

wbt_downslope_flowpath_length(
  dem = "DEMs/2022_May_DEM.tif", 
  output = "C:/GDS 481 Data/DEMs/slopelength_052022.tif"
)

slopelength_052022 <- rast("DEMs/slopelength_052022.tif")

plot(slopelength_052022)

wbt_downslope_flowpath_length(
  dem = "DEMs/2022_June_DEM.tif", 
  output = "C:/GDS 481 Data/DEMs/slopelength_062022.tif"
)

slopelength_062022 <- rast("DEMs/slopelength_062022.tif")

wbt_downslope_flowpath_length(
  dem = "DEMs/2023_May_DEM.tif", 
  output = "C:/GDS 481 Data/DEMs/slopelength_052023.tif"
)

slopelength_052023 <- rast("DEMs/slopelength_052023.tif")

wbt_downslope_flowpath_length(
  dem = "DEMs/2023_June_DEM.tif", 
  output = "C:/GDS 481 Data/DEMs/slopelength_062023.tif"
)

slopelength_062023 <- rast("DEMs/slopelength_062023.tif")

###-----------Correlate Elev Indicators to DEMOD--------------------------###

raster_stack_2022 <- c(DEMOD_2022, slope_052022, aspect_052022, TRI_052022, TPI_052022, roughness_052022, flowdir_052022, sd_052022, Dev_052022, sdslope_052022, slopelength_052022)


