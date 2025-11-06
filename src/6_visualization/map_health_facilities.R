library(sf)
library(leaflet)
library(htmlwidgets)

hf <- st_read('data/download/health_facilities.gpkg', quiet = TRUE)
df <- sf::st_drop_geometry(hf)
cols <- names(df)
usecols <- if (length(cols) > 0) cols[1:min(6, length(cols))] else character(0)

if (length(usecols) > 0) {
  popup <- apply(as.data.frame(df[, usecols, drop = FALSE]), 1, function(r) {
    paste(paste(usecols, as.character(r), sep = ": "), collapse = "<br/>")
  })
} else {
  popup <- rep("", nrow(df))
}

m <- leaflet(hf) %>% addProviderTiles("CartoDB.Positron") %>% addCircleMarkers(radius = 4, popup = popup)
dir.create("data/results", recursive = TRUE, showWarnings = FALSE)
saveWidget(m, file = "data/results/health_facilities_map.html", selfcontained = TRUE)
cat("Saved map to data/results/health_facilities_map.html\n")
