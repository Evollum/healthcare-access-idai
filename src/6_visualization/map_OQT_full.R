library(sf)
library(leaflet)
library(htmlwidgets)
library(htmltools)
library(raster)

safe_read <- function(path, quiet = TRUE) {
  if (file.exists(path)) {
    tryCatch(st_read(path, quiet = quiet),
             error = function(e) { message("Failed to read: ", path, " — ", conditionMessage(e)); NULL })
  } else { NULL }
}
safe_read_layer <- function(dsn, layer) {
  if (!file.exists(dsn)) return(NULL)
  tryCatch(st_read(dsn = dsn, layer = layer, quiet = TRUE),
           error = function(e) { message("Layer read failed: ", layer, " — ", conditionMessage(e)); NULL })
}

boundary_path <- "data/download/boundary/MOZ_adm0_boundary.gpkg"
hex_path      <- "data/results/OQT/results_hex20_with_metrics.gpkg"
hf_path       <- "data/download/health_facilities.gpkg"
impact_dsn    <- "data/download/impact_area/impact_area.gpkg"

boundary <- safe_read(boundary_path)
hex      <- safe_read(hex_path)
hf       <- safe_read(hf_path)
impact   <- safe_read_layer(impact_dsn, "impact_area")

# Optional population raster
pop <- NULL
if (dir.exists("data/download/population")) {
  tif <- list.files("data/download/population", pattern="\\.tif$", full.names=TRUE)
  if (length(tif)) {
    pop <- try(raster(tif[1]), silent = TRUE)
    if (inherits(pop,"try-error")) pop <- NULL
  }
}

if (is.null(boundary) && is.null(hex) && is.null(hf) && is.null(impact) && is.null(pop))
  stop("No layers to map.")

choropleth_field <- NULL
if (!is.null(hex)) {
  attrs <- st_drop_geometry(hex)
  num_cols <- names(attrs)[sapply(attrs, is.numeric)]
  if (length(num_cols)) {
    pref <- intersect(c("WpopCompBuild","wpop_comp_build","wpop_comp","pop_density"), num_cols)
    choropleth_field <- if (length(pref)) pref[1] else num_cols[1]
  }
}

popup_vals_hex <- NULL
if (!is.null(hex)) {
  popup_vals_hex <- vapply(seq_len(nrow(hex)), function(i) {
    df <- st_drop_geometry(hex[i, , drop=TRUE])
    fields <- intersect(c("shapeID","WpopCompBuild","pop_density","building_count","flood_percent"), names(df))
    if (!length(fields)) fields <- names(df)[1:min(6,length(names(df)))]
    paste(vapply(fields, function(f) paste0(f, ": ", as.character(df[[f]])), ""), collapse="<br/>")
  }, FUN.VALUE=character(1))
}

popup_vals_hf <- NULL
if (!is.null(hf)) {
  popup_vals_hf <- vapply(seq_len(nrow(hf)), function(i) {
    df <- st_drop_geometry(hf[i, , drop=TRUE])
    fields <- intersect(c("name","amenity","healthcare","operator","osm_id"), names(df))
    if (!length(fields)) fields <- names(df)[1:min(6,length(names(df)))]
    paste(vapply(fields, function(f) paste0(f, ": ", as.character(df[[f]])), ""), collapse="<br/>")
  }, FUN.VALUE=character(1))
}

m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) %>%
  addProviderTiles("CartoDB.Positron") %>%
  addScaleBar(position="bottomleft")

if (!is.null(boundary)) {
  label_val <- if ("shapeGroup" %in% names(boundary)) as.character(boundary$shapeGroup[1]) else "Boundary"
  m <- m %>% addPolygons(data=boundary, color="#444444", weight=1, fill=FALSE,
                         group="Boundary", label=label_val)
}

if (!is.null(impact)) {
  m <- m %>% addPolygons(data=impact,
                         fillColor="#3182bd", fillOpacity=0.35,
                         color="#08519c", weight=0.7,
                         popup="Flooded extent (merged)",
                         group="Flood extent") %>%
    addLegend("bottomleft", colors="#3182bd", labels="Flood extent",
              title="Overlays", opacity=0.35)
}

if (!is.null(hex)) {
  if (!is.null(choropleth_field)) {
    pal_hex <- colorNumeric("YlOrRd", domain = hex[[choropleth_field]], na.color="gray")
    m <- m %>% addPolygons(data=hex,
                           fillColor=~pal_hex(hex[[choropleth_field]]),
                           fillOpacity=0.75, color="#222222", weight=0.2,
                           popup=popup_vals_hex, group="Hex cells") %>%
      addLegend("bottomright", pal=pal_hex,
                values=hex[[choropleth_field]], title=choropleth_field, opacity=0.9)
  } else {
    m <- m %>% addPolygons(data=hex, fill=FALSE, color="#666666",
                           weight=0.4, popup=popup_vals_hex, group="Hex cells")
  }
}

if (!is.null(hf)) {
  m <- m %>% addCircleMarkers(data=hf, radius=4, color="#13678A",
                              fill=TRUE, fillOpacity=0.9, stroke=FALSE,
                              popup=popup_vals_hf, group="Health facilities")
}

if (!is.null(pop)) {
  pop_vals <- raster::values(pop)
  pop_vals <- pop_vals[is.finite(pop_vals)]
  if (length(pop_vals)) {
    # Use a widely available palette name to avoid extra dependencies
    pal_pop <- colorNumeric("YlGnBu", domain=pop_vals, na.color=NA)
    m <- m %>% addRasterImage(pop, colors=pal_pop, opacity=0.6,
                              project=TRUE, group="Population") %>%
      addLegend("bottomleft", pal=pal_pop, values=pop_vals,
                title="Population", opacity=0.6)
  }
}

# Fit bounds to any available layers
bboxes <- list()
for (lay in list(boundary, impact, hex, hf)) if (!is.null(lay)) bboxes <- c(bboxes, list(st_bbox(lay)))
if (length(bboxes)) {
  xs <- unlist(lapply(bboxes, function(bb) c(bb["xmin"], bb["xmax"])))
  ys <- unlist(lapply(bboxes, function(bb) c(bb["ymin"], bb["ymax"])))
  m <- m %>% fitBounds(min(xs), min(ys), max(xs), max(ys))
}

m <- m %>% addLayersControl(
  overlayGroups = c("Boundary","Flood extent","Hex cells","Health facilities","Population"),
  options = layersControlOptions(collapsed = FALSE)
)

desc <- HTML('
<div style="background:rgba(255,255,255,0.95);padding:10px;border-radius:6px;max-width:360px;font-size:12px;line-height:1.35;">
  <div style="font-weight:700;margin-bottom:6px;font-size:14px;">Cyclone Idai — Impact & Accessibility</div>
  <ul style="padding-left:18px;margin:6px 0;">
    <li><b>Flood extent</b>: merged (UNOSAT + WFP).</li>
    <li><b>Hex cells</b>: accessibility / exposure metric.</li>
    <li><b>Health facilities</b>: OSM points.</li>
    <li><b>Population</b>: raster (first .tif in population folder).</li>
    <li><b>Boundary</b>: national outline.</li>
  </ul>
  Toggle layers; click features for attributes.
</div>')
m <- m %>% addControl(desc, position="topright")

dir.create("data/results/OQT", recursive = TRUE, showWarnings = FALSE)
out_file <- "data/results/OQT/map_results_full.html"
saveWidget(m, file=out_file, selfcontained=FALSE, libdir="data/results/OQT/map_libs")
cat("Saved full map to:", out_file, "\n")