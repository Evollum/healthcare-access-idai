library(sf)
library(leaflet)
library(htmlwidgets)

safe_read <- function(path, quiet = TRUE) {
  if (!file.exists(path)) stop("File not found: ", path)
  tryCatch(st_read(path, quiet = quiet),
           error = function(e) stop("Failed to read: ", path, " — ", conditionMessage(e)))
}

hf_path <- "data/download/health_facilities.gpkg"
hf <- safe_read(hf_path)

df <- sf::st_drop_geometry(hf)
cols <- names(df)
prefer <- intersect(c("name","amenity","healthcare","operator","osm_id"), cols)
usecols <- if (length(prefer) > 0) prefer else cols[1:min(6, length(cols))]

popup <- apply(as.data.frame(df[, usecols, drop = FALSE]), 1, function(r) {
  paste(paste(usecols, as.character(r), sep = ": "), collapse = "<br/>")
})

m <- leaflet(hf) %>%
  addProviderTiles("CartoDB.Positron") %>%
  addCircleMarkers(radius = 4, popup = popup, color = "#13678A",
                   fill = TRUE, fillOpacity = 0.9, stroke = FALSE)

bb <- sf::st_bbox(hf)
m <- m %>% fitBounds(bb["xmin"], bb["ymin"], bb["xmax"], bb["ymax"])

dir.create("data/results", recursive = TRUE, showWarnings = FALSE)
out <- "data/results/health_facilities_map.html"
htmlwidgets::saveWidget(m, file = out, selfcontained = TRUE)
cat("Saved map to:", out, "\n")
