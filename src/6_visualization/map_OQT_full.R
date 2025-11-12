library(sf)
library(leaflet)
library(htmlwidgets)

safe_read <- function(path, quiet = TRUE) {
  if (file.exists(path)) {
    tryCatch(st_read(path, quiet = quiet),
             error = function(e) { message("Failed to read: ", path, " — ", conditionMessage(e)); NULL })
  } else {
    message("File not found: ", path); NULL
  }
}

boundary_path <- "data/download/boundary/MOZ_adm0_boundary.gpkg"
hex_path      <- "data/results/OQT/results_hex20_with_metrics.gpkg"
hf_path       <- "data/download/health_facilities.gpkg"

boundary <- safe_read(boundary_path)
hex <- safe_read(hex_path)
hf  <- safe_read(hf_path)

if (is.null(boundary) && is.null(hex) && is.null(hf)) stop("No layers available to map.")

choropleth_field <- "WpopCompBuild"

if (!is.null(hex)) {
  popup_vals_hex <- vapply(seq_len(nrow(hex)), function(i) {
    df <- sf::st_drop_geometry(hex[i, , drop = TRUE])
    fields <- intersect(c("shapeID","WpopCompBuild","pop_density","building_count","flood_percent"), names(df))
    if (length(fields)==0) fields <- names(df)[1:min(6,length(names(df)))]
    paste(vapply(fields, function(f) paste0(f, ": ", as.character(df[[f]])), ""), collapse = "<br/>")
  }, FUN.VALUE = character(1))
  if (!is.null(choropleth_field)) {
    vals <- hex[[choropleth_field]]
    pal <- colorNumeric("YlOrRd", domain = vals, na.color = "gray")
    hex$.__fill_col <- pal(vals)
  }
}

if (!is.null(hf)) {
  popup_vals_hf <- vapply(seq_len(nrow(hf)), function(i) {
    df <- sf::st_drop_geometry(hf[i, , drop = TRUE])
    fields <- intersect(c("name","amenity","service","operator","osm_id"), names(df))
    if (length(fields)==0) fields <- names(df)[1:min(6,length(names(df)))]
    paste(vapply(fields, function(f) paste0(f, ": ", as.character(df[[f]])), ""), collapse = "<br/>")
  }, FUN.VALUE = character(1))
}

m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
  addProviderTiles("CartoDB.Positron")

if (!is.null(boundary)) {
  label_val <- if ("shapeGroup" %in% names(boundary)) as.character(boundary$shapeGroup[1]) else "Boundary"
  m <- m %>% addPolygons(data = boundary, color = "#444444", weight = 1,
                         fill = FALSE, group = "Boundary", label = label_val)
}

if (!is.null(hex)) {
  if (!is.null(choropleth_field) && ".__fill_col" %in% names(hex)) {
    m <- m %>% addPolygons(data = hex,
                           fillColor = ~as.character(.__fill_col),
                           fillOpacity = 0.75, color = "#222222", weight = 0.2,
                           popup = popup_vals_hex, group = "Hex cells")
    m <- m %>% addLegend("bottomright",
                         pal = colorNumeric("YlOrRd", domain = hex[[choropleth_field]]),
                         values = hex[[choropleth_field]], title = choropleth_field, opacity = 0.9)
  } else {
    m <- m %>% addPolygons(data = hex, fill = FALSE, color = "#666666", weight = 0.4,
                           popup = popup_vals_hex, group = "Hex cells")
  }
}

if (!is.null(hf)) {
  m <- m %>% addCircleMarkers(data = hf, radius = 4, color = "#13678A",
                              fill = TRUE, fillOpacity = 0.9, stroke = FALSE,
                              popup = popup_vals_hf, group = "Health facilities")
}

bboxes <- list()
if (!is.null(boundary)) bboxes <- c(bboxes, list(sf::st_bbox(boundary)))
if (!is.null(hex))      bboxes <- c(bboxes, list(sf::st_bbox(hex)))
if (!is.null(hf))       bboxes <- c(bboxes, list(sf::st_bbox(hf)))
if (length(bboxes)>0) {
  xs <- unlist(lapply(bboxes, function(bb) c(bb["xmin"], bb["xmax"])))
  ys <- unlist(lapply(bboxes, function(bb) c(bb["ymin"], bb["ymax"])))
  m <- m %>% fitBounds(min(xs), min(ys), max(xs), max(ys))
}

m <- m %>% addLayersControl(
  overlayGroups = c("Boundary","Hex cells","Health facilities"),
  options = layersControlOptions(collapsed = FALSE)
)

dir.create("data/results/OQT", recursive = TRUE, showWarnings = FALSE)
out_file <- "data/results/OQT/map_results_full.html"
htmlwidgets::saveWidget(m, file = out_file, selfcontained = TRUE)
cat("Saved full map to:", out_file, "\n")