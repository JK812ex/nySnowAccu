## This script extracts New York State (NYS) snowfall accumulation and plots
## the daily accumulation and the mean/max county snowfall for a set range
##
# Data from:
# NOAA National Operational Hydrologic Remote Sensing Center (Raster)
# NYS GIS Clearinghouse (Vector)
#
# Author: JK812ex
# Version: 3.0 (Enhanced by Copilot)


# Required packages
if (!requireNamespace("httr", quietly = TRUE)) install.packages("httr")
if (!requireNamespace("glue", quietly = TRUE))  install.packages("glue")
if (!requireNamespace("terra", quietly = TRUE)) install.packages("terra")
if (!requireNamespace("sf", quietly = TRUE))  install.packages("sf")
if (!requireNamespace("ggplot2", quietly = TRUE)) install.packages("ggplot2")
if (!requireNamespace("ggspatial", quietly = TRUE)) install.packages("ggspatial")
if (!requireNamespace("prettymapr", quietly = TRUE)) install.packages("prettymapr")

library(httr)
library(glue)
library(terra)
library(sf)
library(ggplot2)
library(ggspatial)
library(prettymapr)

## Batch Download NOAA Rasters ----
# NOAA data does not extend before 2008-10-01

# Start date
startDate <- as.Date("2010-11-01")
nDays <- 120

# Convert start date to string for folder title
dateLabel <- format(startDate, "%Y-%m-%d")

# Creates output directory for the batch download
outputDir <- file.path("datasets", "NOAA", "Batch", paste0("snowfall_24h_", dateLabel))
dir.create(outputDir, recursive = TRUE, showWarnings = FALSE)


# Download loop
for (i in 0:(nDays - 1)) {
  
  # Compute the date
  currentDate <- startDate + i
  
  # Format parts for URL
  yyyy <- format(currentDate, "%Y")
  mm   <- format(currentDate, "%m")
  dd   <- format(currentDate, "%d")
  
  # Build URL using observed pattern
  url <- glue(
    "https://www.nohrsc.noaa.gov/snowfall/data/",
    yyyy, mm, "/",
    "sfav2_CONUS_24h_",
    yyyy, mm, dd,
    "12.tif"
  )
  
  # Create local file name
  destFile <- file.path(outputDir, glue("{yyyy}{mm}{dd}_24h.tif"))
  
  message("Downloading ", url, " → ", destFile)
  
  # Save file locally
  resp <- GET(url, write_disk(destFile, overwrite = TRUE), timeout(60))
  
  # Check result
  if (resp$status_code == 200) {
    message("  ✔ Success")
  } else {
    message("  ✖ Failed (HTTP ", resp$status_code, ")")
  }
}


## Clip NOAA Raster to NYS Vector ----

# Access NYS shapefile from directory
shoreline <- st_read("datasets/NYS_GIS_Ch/civilBoundries/State_Shoreline.shp")

# Grab all raster files
snowAccu <- list.files(outputDir, pattern = "\\.tif$", full.names = TRUE)

# Align State Shoreline CRS
sampleRaster <- rast(snowAccu[1])
alignedSL <- st_transform(shoreline, crs(sampleRaster))

# Create output directory for cropped rasters
outputDirCrop <- file.path("cropped", paste0("snowfall_24h_", startDate, "_", nDays))
dir.create(outputDirCrop, recursive = TRUE, showWarnings = FALSE)


# Loop through each raster, perform clipping and visualization
for (file in snowAccu) {
  
  # Import raster
  nysRast <- rast(file)
  
  # Crop to shapefile extent
  nysRastCrop <- crop(nysRast, alignedSL)
  nysRastMask  <- mask(nysRastCrop, alignedSL)
  
  # Create new filename
  newName <- paste0(
    tools::file_path_sans_ext(basename(file)), 
    "_cropped_State_Shoreline.tif"
  )
  
  # Export cropped raster
  writeRaster(nysRastMask, 
              filename = file.path(outputDirCrop, newName), 
              filetype = "GTiff", 
              overwrite = TRUE)
  
  # Strip extension
  fileName <- tools::file_path_sans_ext(basename(file))
  
  # Extract YYYYMMDD from the filename (first 8 characters)
  dateString <- substr(fileName, 1, 8)
  
  # Convert file name to legible date
  dateFormat <- format(as.Date(dateString, "%Y%m%d"), "%B %d, %Y")
  
  # Plots the cropped raster data
  plot(nysRastMask, 
       main = paste0("\nNew York State","\n24-hr Snowfall: ", dateFormat),
       col = hcl.colors(50, "Blues"),
       zlim = c(0,25))
}

## Stack Rasters ---- 

# Build stack of all cropped rasters
croppedFiles <- list.files(outputDirCrop, pattern = "_cropped_State_Shoreline\\.tif$", full.names = TRUE)
snowStack <- rast(croppedFiles)

# Compute mean and max snowfall across all days
meanSnowRaster <- mean(snowStack, na.rm = TRUE)
maxSnowRaster <- max(snowStack, na.rm = TRUE)

# Load counties and align
counties <- st_read("datasets/NYS_GIS_Ch/civilBoundries/Counties_Shoreline.shp")
countiesAligned <- st_transform(counties, crs(meanSnowRaster))

# Extract mean snow by county
countyStatsMean <- extract(meanSnowRaster, countiesAligned, fun = mean, na.rm = TRUE)
names(countyStatsMean)[2] <- "meanSnow"
countiesAligned$meanSnow <- countyStatsMean$meanSnow

# Extract max snow by county
countyStatsMax <- extract(maxSnowRaster, countiesAligned, fun = max, na.rm = TRUE)
names(countyStatsMax)[2] <- "maxSnow"
countiesAligned$maxSnow <- countyStatsMax$maxSnow

# Display the mean and max values ----

# output directory for plots
plotDir <- file.path("rPlots")
dir.create(plotDir, recursive = TRUE, showWarnings = FALSE)


# Plot titles
meanTitle <- paste0("\nDaily Mean Snowfall by County (inches)\n", nDays, " days from ", startDate)
maxTitle <- paste0("\nDaily Maximum Snowfall by County (inches)\n", nDays, " days from ", startDate)

# Plot and download mean snowfall
png(file.path(plotDir, glue("MeanSnowfall_{startDate}_{nDays}days.png")), width = 900, height = 900, res = 150)
ggplot() +
  annotation_map_tile(type = "cartolight", zoomin = -1) +
  geom_sf(data = countiesAligned, aes(fill = meanSnow), color = "black", size = 0.3) +
  scale_fill_viridis_c(option = "G", direction = -1, name = "Mean Snowfall (inches)") +
  ggtitle(meanTitle) +
  labs(caption = "Source: NOAA NOHRSC") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "bottom",
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  )
dev.off()

# Plot and download max snowfall
png(file.path(plotDir, glue("MaxSnowfall_{startDate}_{nDays}days.png")), width = 900, height = 900, res = 150)
ggplot() +
  annotation_map_tile(type = "cartolight", zoomin = -1) +
  geom_sf(data = countiesAligned, aes(fill = maxSnow), color = "black", size = 0.3) +
  scale_fill_viridis_c(option = "G", direction = -1, name = "Max Snowfall (inches)") +
  ggtitle(maxTitle) +
  labs(caption = "Source: NOAA NOHRSC") +
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5, size = 14),
    plot.subtitle = element_text(hjust = 0.5, size = 12),
    legend.position = "bottom",
    axis.text = element_blank(),
    axis.ticks = element_blank(),
    panel.grid = element_blank()
  )
dev.off()
