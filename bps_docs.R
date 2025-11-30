
## BpS docs

library(sf)
library(tmap)

tmap_mode("view")


# Replace 'path_to_map_zones_shapefile' and 'path_to_additional_shapefile' with the actual paths to your shapefiles
map_zones <- st_read("inputs/conus_mapzones_102611.shp", quiet = TRUE)
additional_shape <- shp


map_zones <- st_transform(map_zones, crs = 4326)
additional_shape <- st_transform(additional_shape, crs = 4326)


# Create the tmap


tm_shape(map_zones) +
  tm_borders(col = "black", lwd = 2) +
  tm_text("ZONE_NUM", size = 1, col = "black", fontface = "bold") +
  tm_shape(additional_shape) +
  tm_borders(col = "green", lwd = 2) +
  tm_fill(fill = "green", fill_alpha = 0.5) +
  tm_view(bbox = st_bbox(additional_shape)) +
  tm_layout(legend.show = FALSE)