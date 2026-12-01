library(sf)
library(maptiles)
library(terra)

# 1. Load or create a spatial object (sf, sfc, bbox, SpatRaster, or SpatVector)
nc <- st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)

tumamoc_boundaries_2 <- st_read("data/Boundaries.shp")


# 2. Download satellite tiles as a SpatRaster
sat_raster <- get_tiles(
  x = tumamoc_boundaries_2,
  provider = "Esri.WorldImagery",
  crop = TRUE,       # Crop the raster to the exact boundary of x
  # Zoom levels: https://wiki.openstreetmap.org/wiki/Zoom_levels
  zoom = 16          # Optional: higher numbers = higher resolution
)

plot(sat_raster)
