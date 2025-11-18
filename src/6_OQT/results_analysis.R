#Head ---------------------------------
# purpose: 

# 0.1 Libraries ---------------------------------
suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(tictoc)
  library(jsonlite) # manage JSON format
  library(foreach)
  library(ggplot2)
  library(stars)
  library(raster)
  library(exactextractr)
})
sf_use_s2(FALSE)


# 0.2 - User defined parameters ---------------
country <- "MOZ" # use the ISO code alpha 3 of the country of interest

# 0.3 - Repository creation ---------
dir.create("data")
dir.create("data/results")
dir.create("data/results/OQT")





# 1 - OQT polygon creation----------------


## 1.1 Input definition ---------

## Read input files (robust)
safe_read <- function(...) tryCatch(st_read(..., quiet = TRUE), error = function(e) NULL)
boundary <- safe_read(dsn = paste0("data/download/boundary/",country,"_adm0_boundary.gpkg"))
impact_area <- safe_read(dsn = "data/download/impact_area/impact_area.gpkg", layer = "impact_area")

hex_path <- "data/results/OQT/hex20.geojson"
OQT_path <- "data/results/OQT/results_hex20.gpkg"
# ghs_smod_moz <- read_stars("data/results/OQT/urban_extent/MOZ_GHS_SMOD_2015.tif") %>%
#   st_warp(crs = st_crs(boundary))
# ghs_smod_moz <- ghs_smod_moz[boundary]
# write_stars(ghs_smod_moz, "data/results/OQT/urban_extent/MOZ_GHS_SMOD_2015_crop.tif")
urban_raster <- NULL
try({
  ghs_smod_moz <- raster("data/results/OQT/urban_extent/MOZ_GHS_SMOD_2015_crop.tif")
  reclass <- matrix(c(0,15,0,16,40,1), nrow = 2, byrow = TRUE)
  urban_raster <- reclassify(ghs_smod_moz, reclass)
}, silent = TRUE)

if (!file.exists(hex_path)) {
  if (is.null(boundary)) {
    stop("Missing hex grid and boundary. Expected ", hex_path, " and boundary gpkg. Cannot auto-generate hex.")
  }
  message("Hex grid not found — generating ~20km hexagons over boundary…")
  # Build a ~20 km hex grid using an appropriate projected CRS (UTM zone based on centroid)
  # Mozambique centroid long ~ 35E falls in UTM zone 36S (EPSG:32736)
  b_proj <- tryCatch(st_transform(boundary, 32736), error = function(e) NULL)
  if (is.null(b_proj)) b_proj <- st_transform(boundary, 3857)
  hex <- st_make_grid(b_proj, cellsize = 20000, square = FALSE) %>% st_as_sf()
  # keep only cells intersecting the boundary
  hex <- hex[st_intersects(hex, b_proj, sparse = FALSE)[,1], , drop = FALSE]
  hex <- st_transform(hex, 4326)
  hex$shapeID <- seq_len(nrow(hex))
  hex$shapeName <- paste0("hex20_", hex$shapeID)
  hex$ogc_fid <- hex$shapeID
  dir.create(dirname(hex_path), recursive = TRUE, showWarnings = FALSE)
  suppressWarnings({ st_write(hex, hex_path, delete_dsn = TRUE, quiet = TRUE) })
  message("Wrote hex grid to ", hex_path)
}
results <- st_read(hex_path, quiet = TRUE)
keep_cols <- intersect(c("shapeName","shapeID","ogc_fid"), names(results))
if (!length(keep_cols)) keep_cols <- names(results)
results <- subset(results, select = keep_cols)
if (!"ogc_fid" %in% names(results)) {
  results$ogc_fid <- seq_len(nrow(results))
}

## flooded ----------
buf_impact_surf <- NULL
if (!is.null(impact_area)) {
  ia <- tryCatch(st_make_valid(impact_area) %>% st_union(), error = function(e) impact_area)
  buf_impact_surf <- tryCatch(st_intersection(results, ia), error = function(e) NULL)
}
                      
if (!is.null(buf_impact_surf) && nrow(buf_impact_surf)) {
  buf_impact_surf$flood_area <- st_area(buf_impact_surf)
  buf_impact_surf$geometry <- NULL
  join_cols <- intersect(c("ogc_fid","shapeID"), names(buf_impact_surf))
  results <- left_join(results, buf_impact_surf, by = join_cols)
} else {
  results$flood_area <- 0
}
if (!"hex_area" %in% names(results)) results$hex_area <- st_area(results)
results$flood_area[is.na(results$flood_area)] <- 0
results$flood_percent <- as.numeric(results$flood_area / results$hex_area)

foreach(i=1:nrow(results)) %do% {
  if(results$flood_percent[i]==0){
    results$flooded[i] <- "no"
  } else {
    results$flooded[i]<- "yes"
  }
}

## urban -------
if (!is.null(urban_raster)) {
  foreach(i= 1:nrow(results)) %do% {
    results$urban_count[i] <- exact_extract(urban_raster, results$geometry[i],'sum')
  }
  foreach(i=1:nrow(results)) %do% {
    if(is.na(results$urban_count[i]) || results$urban_count[i] == 0){
      results$urban[i] <- "rural"
    } else {
      results$urban[i] <- "urban"
    }
  }
} else {
  results$urban_count <- NA_real_
  results$urban <- NA_character_
}

## oqt results
if (file.exists(OQT_path)) {
  # WpopCompBuild
  oqt_WpopCompBuild <- tryCatch({
    st_read(OQT_path, layer = "WpopCompBuild", quiet = TRUE) %>%
      subset(select = c(result.value, data.pop_count_per_sqkm, data.feature_count_per_sqkm, ogc_fid, geom))
  }, error = function(e) NULL)
  if (!is.null(oqt_WpopCompBuild)) {
    oqt_WpopCompBuild$geom <- NULL
    colnames(oqt_WpopCompBuild) <- c("WpopCompBuild","pop_density","building_count", "ogc_fid")
    results <- left_join(results, oqt_WpopCompBuild, by= "ogc_fid")
  }

  # WpopCompRoad
  oqt_WpopCompRoad <- tryCatch({
    st_read(OQT_path, layer = "WpopCompRoad", quiet = TRUE) %>%
      subset(select = c(result.value, data.feature_length_per_sqkm, ogc_fid, geom))
  }, error = function(e) NULL)
  if (!is.null(oqt_WpopCompRoad)) {
    oqt_WpopCompRoad$geom <- NULL
    colnames(oqt_WpopCompRoad) <- c("WpopCompRoad","road_density","ogc_fid")
    results <- left_join(results, oqt_WpopCompRoad, by= "ogc_fid")
  }
}
if (!"WpopCompBuild" %in% names(results)) results$WpopCompBuild <- 0
if (!"pop_density" %in% names(results)) results$pop_density <- NA_real_
if (!"building_count" %in% names(results)) results$building_count <- NA_real_
if (!"WpopCompRoad" %in% names(results)) results$WpopCompRoad <- 0
if (!"road_density" %in% names(results)) results$road_density <- NA_real_

## plot
ggplot(results, aes( flood_percent, WpopCompBuild)) +
  # geom_bin2d(binwidth = 0.2) + 
  # scale_fill_continuous(low="lavenderblush", high="red")
  geom_jitter() 

ggplot(results, aes( pop_density, building_count)) +
  # geom_bin2d(binwidth = 0.2) + 
  # scale_fill_continuous(low="lavenderblush", high="red")
  geom_jitter() 

ggplot(results, aes( flooded , WpopCompBuild)) +
  geom_boxplot() 

ggplot(results, aes( urban, WpopCompBuild)) +
  geom_boxplot()

ggplot(results, aes(urban_count, WpopCompBuild)) +
  geom_point()


ggplot(results, aes( pop_density, road_density)) +
  # geom_bin2d(binwidth = 0.2) + 
  # scale_fill_continuous(low="lavenderblush", high="red")
  geom_jitter() 

ggplot(results, aes( pop_density, road_density)) +
  # geom_bin2d(binwidth = 0.2) + 
  # scale_fill_continuous(low="lavenderblush", high="red")
  geom_jitter()

# 2 - Export results, plots and map ----------------

# ensure output folder exists
dir.create("data/results/OQT", recursive = TRUE, showWarnings = FALSE)

# write vector outputs
tryCatch({
  sf::st_write(results, "data/results/OQT/results_hex20_with_metrics.gpkg", delete_dsn = TRUE, quiet = TRUE)
  readr::write_csv(sf::st_drop_geometry(results), "data/results/OQT/results_hex20_with_metrics.csv")
  message("Wrote GeoPackage and CSV to data/results/OQT/")
}, error = function(e) message("Failed to write results: ", conditionMessage(e)))

# generate and save plots
tryCatch({
  p1 <- ggplot(results, aes(flood_percent, WpopCompBuild)) + geom_jitter(alpha = 0.6) + theme_minimal() + ggtitle("Flood % vs WpopCompBuild")
  p2 <- ggplot(results, aes(pop_density, building_count)) + geom_jitter(alpha = 0.6) + theme_minimal() + ggtitle("Pop density vs Building count")
  p3 <- ggplot(results, aes(flooded, WpopCompBuild)) + geom_boxplot() + theme_minimal() + ggtitle("Flooded vs WpopCompBuild")
  p4 <- ggplot(results, aes(urban, WpopCompBuild)) + geom_boxplot() + theme_minimal() + ggtitle("Urban vs WpopCompBuild")
  p5 <- ggplot(results, aes(pop_density, road_density)) + geom_jitter(alpha = 0.6) + theme_minimal() + ggtitle("Pop density vs Road density")

  ggplot2::ggsave("data/results/OQT/plot_flood_vs_WpopCompBuild.png", p1, width = 7, height = 5, dpi = 150)
  ggplot2::ggsave("data/results/OQT/plot_pop_vs_buildings.png", p2, width = 7, height = 5, dpi = 150)
  ggplot2::ggsave("data/results/OQT/plot_flooded_box_WpopCompBuild.png", p3, width = 6, height = 4, dpi = 150)
  ggplot2::ggsave("data/results/OQT/plot_urban_box_WpopCompBuild.png", p4, width = 6, height = 4, dpi = 150)
  ggplot2::ggsave("data/results/OQT/plot_pop_vs_road.png", p5, width = 7, height = 5, dpi = 150)

  message("Saved plots to data/results/OQT/")
}, error = function(e) message("Failed to create/save plots: ", conditionMessage(e)))

# create a simple interactive map (hex polygons colored by WpopCompBuild)
tryCatch({
  library(leaflet)
  library(htmlwidgets)
  pal <- colorNumeric("YlOrRd", domain = results$WpopCompBuild, na.color = "gray")
  popup_fields <- function(r) {
    paste0(
      "hex: ", as.character(r$shapeID), "<br/>",
      "WpopCompBuild: ", round(as.numeric(r$WpopCompBuild), 3), "<br/>",
      "pop_density: ", round(as.numeric(r$pop_density), 2), "<br/>",
      "building_count: ", as.character(r$building_count)
    )
  }
  popup_vals <- sapply(seq_len(nrow(results)), function(i) popup_fields(results[i, , drop = TRUE]))
  m <- leaflet::leaflet(results) %>%
    leaflet::addProviderTiles("CartoDB.Positron") %>%
    leaflet::addPolygons(fillColor = ~pal(WpopCompBuild),
                         fillOpacity = 0.7,
                         color = "#333333",
                         weight = 0.2,
                         popup = popup_vals) %>%
    leaflet::addLegend("bottomright", pal = pal, values = results$WpopCompBuild, title = "WpopCompBuild")

  htmlwidgets::saveWidget(m,
                          file = "data/results/OQT/map_results_hex20.html",
                          selfcontained = FALSE,
                          libdir = "data/results/OQT/map_libs_hex")
  message("Saved interactive map to data/results/OQT/map_results_hex20.html (assets in map_libs_hex/)")
}, error = function(e) message("Failed to build/save map: ", conditionMessage(e)))

# end of appended code

