

# Notes ----
# Code by Randy Swaty
# Oct 7, 2025
# Makes hegrid map, summarizes majority BpS or EVT per hexagon
# Please see https://landfire-tnc.github.io/r_demos/make_hex_map.html for more information

# Set up ----


# Libraries ----
library(jsonlite)
library(leaflet)
library(leaflet.providers)
library(RColorBrewer)
library(sf)
library(terra)
library(tidyverse)
library(lwgeom)          # for st_make_valid()
library(exactextractr)

# 0) Choose/ensure a projected CRS in meters (adjust if you prefer a local UTM)
#    EPSG:5070 = NAD83 / Conus Albers Equal Area
target_crs <- 5070

# 1) Make study area valid and in projected CRS ----
shp <- st_make_valid(shp)
shp <- st_transform(shp, target_crs)

# 2) Compute hex side length for ~25,000 acres (correcting previous 10,930 m) ----
acres_target <- 25000
A_m2 <- acres_target * 4046.86
hex_side <- sqrt(2 * A_m2 / (3 * sqrt(3)))     # ≈ 6240 m

# 3) Build hex grid with the correct cellsize for pointy-topped hexes ----
#    For st_make_grid(square = FALSE), use c(dx, dy) = c(√3 * s, 1.5 * s)
cellsize <- c(sqrt(3) * hex_side, 1.5 * hex_side)

hex_grid <- st_make_grid(
  shp,
  cellsize = cellsize,
  square = FALSE,
  what = "polygons"
) %>%
  st_sf()

# (Optional diagnostics)
# st_geometry_type(shp) |> table()
# st_geometry_type(hex_grid) |> table()

# 4) Make hex grid valid, intersect, and enforce polygon-only, 2D, non-empty ----
hex_grid <- st_make_valid(hex_grid)

hex_grid_intersect <- st_intersection(hex_grid, shp)

hex_grid_clipped <- hex_grid_intersect %>%
  st_collection_extract("POLYGON") %>%              # pull polygon parts from collections
  suppressWarnings(st_cast("MULTIPOLYGON")) %>%     # enforce consistent polygonal type
  st_zm(drop = TRUE, what = "ZM") %>%               # ensure 2D
  filter(!st_is_empty(geometry)) %>%
  mutate(index = dplyr::row_number())

# (Optional diagnostics)
# st_geometry_type(hex_grid_clipped) |> table()

# 5) Plot (sanity check)
plot(st_geometry(hex_grid_clipped))

# 6) Area sanity-check (unclipped hex grid) ----
hex_grid_size <- hex_grid %>%
  mutate(
    area_m2    = as.numeric(st_area(.)),
    area_acres = area_m2 / 4046.86
  )

summary(hex_grid_size$area_acres)  # should be ~25,000 ac per full hex

# 7) Align rasters to the same projected CRS ----
US_200BPS <- terra::project(US_200BPS, paste0("EPSG:", target_crs))
US_250EVT <- terra::project(US_250EVT, paste0("EPSG:", target_crs))

# 8) Majority BpS and EVT per hexagon (area-weighted for robustness) ----
bps_majority_hex <- exact_extract(
  US_200BPS,
  hex_grid_clipped,
  fun = "majority",
  coverage_area = TRUE,             # weights by area in this CRS
  append_cols = "index"
) %>%
  left_join(
    dplyr::select(bps_conus_atts, VALUE, BPS_MODEL, BPS_NAME, FRI_ALLFIR),
    by = c("majority" = "VALUE")
  )

evt_majority_hex <- exact_extract(
  US_250EVT,
  hex_grid_clipped,
  fun = "majority",
  coverage_area = TRUE,
  append_cols = "index"
) %>%
  left_join(
    dplyr::select(evt_conus_atts, VALUE, EVT_NAME, EVT_PHYS),
    by = c("majority" = "VALUE")
  )

# 9) Join attributes back to hex polygons ----
hexs_bps_evt <- hex_grid_clipped %>%
  left_join(bps_majority_hex, by = "index") %>%
  left_join(evt_majority_hex, by = "index")

# 10) Save output (ensure directory exists) ----
if (!dir.exists("outputs")) dir.create("outputs", recursive = TRUE)
st_write(hexs_bps_evt, "outputs/bps_evt_hexs.shp", delete_layer = TRUE)









# Make clickable leaflet map of hexagons


hexs_bps_evt <- st_read("outputs/bps_evt_hexs.shp") 

hexs_bps_evt <- st_transform(hexs_bps_evt , crs = 4326)

# create a dynamic color palette
bps_names <- unique(hexs_bps_evt$BPS_NAME)
evt_names <- unique(hexs_bps_evt$EVT_NAME)

# use a colorblind-friendly base palette and expand it
base_palette <- RColorBrewer::brewer.pal(8, "Set2")  # Set2 is colorblind-friendly
bps_colors <- colorRampPalette(base_palette)(length(bps_names))

pal_bps <- colorFactor(
  palette = bps_colors,
  domain = bps_names
)

# repeat for EVT
evt_colors <- colorRampPalette(base_palette)(length(evt_names))

pal_evt <- colorFactor(
  palette = evt_colors,
  domain = evt_names)

# get the bounding box of the shapefile
bbox <- st_bbox(hexs_bps_evt)

# convert bounding box to named list
bbox_list <- as.list(bbox)

# convert named list to JSON
json_output <- toJSON(bbox_list, keep_vec_names = TRUE)


# make the map 
leaflet(hexs_bps_evt) %>%
  addTiles() %>%
  
  fitBounds(lng1 = bbox_list$xmin, lat1 = bbox_list$ymin, lng2 = bbox_list$xmax, lat2 = bbox_list$ymax) %>%
  
  addPolygons(
    fillColor = ~pal_bps(BPS_NAME),
    color = "#BDBDC3",
    weight = 1,
    opacity = 1,
    fillOpacity = 1.0,
    highlightOptions = highlightOptions(
      weight = 2,
      color = "#666",
      fillOpacity = 1.0,
      bringToFront = TRUE
    ),
    label = ~BPS_NAME,
    labelOptions = labelOptions(
      style = list("font-weight" = "normal", padding = "3px 8px"),
      textsize = "15px",
      direction = "auto"),
    group = "Biophysical Settings") %>%
  addPolygons(
    fillColor = ~pal_evt(EVT_NAME),
    color = "#BDBDC3",
    weight = 1,
    opacity = 1,
    fillOpacity = 1.0,
    highlightOptions = highlightOptions(
      weight = 2,
      color = "#666",
      fillOpacity = 1.0,
      bringToFront = TRUE ),
    label = ~EVT_NAME,
    labelOptions = labelOptions(
      style = list("font-weight" = "normal", padding = "3px 8px"),
      textsize = "15px",
      direction = "auto"),
    group = "Existing Vegetation Types") %>%
  addLayersControl(
    overlayGroups = c("Biophysical Settings", "Existing Vegetation Types"),
    options = layersControlOptions(collapsed = FALSE) ) %>%
  hideGroup("Existing Vegetation Types") %>% # Hide this group initially
  addScaleBar(position = "bottomleft", options = scaleBarOptions(metric = TRUE, imperial = FALSE))










