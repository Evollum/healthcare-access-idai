#!/usr/bin/env Rscript
# Build flood (impact) area ONLY from local ZIPs (no remote downloads).
# Requires that you place the following archives locally:
# - data/download/impact_area/MOZ_floods_20190312.zip (UNOSAT)
# - data/download/impact_area/MOZ_TotalFloodExtent.zip (WFP/Humdata)

suppressPackageStartupMessages({
  library(sf)
  library(stars)
})

impact_dir <- "data/download/impact_area"
if (!dir.exists(impact_dir)) dir.create(impact_dir, recursive = TRUE, showWarnings = FALSE)

unosat_zip <- file.path(impact_dir, "MOZ_floods_20190312.zip")
wfp_zip    <- file.path(impact_dir, "MOZ_TotalFloodExtent.zip")
out_gpkg   <- file.path(impact_dir, "impact_area.gpkg")

# temp unzip dirs (clean each run)
unz_unosat <- file.path(impact_dir, "unz_tmp_unosat")
unz_wfp    <- file.path(impact_dir, "unz_tmp_wfp")
unlink(c(unz_unosat, unz_wfp), recursive = TRUE)
dir.create(unz_unosat, showWarnings = FALSE)
dir.create(unz_wfp, showWarnings = FALSE)

# start fresh GPKG on each run
if (file.exists(out_gpkg)) unlink(out_gpkg)

unosat_sf <- NULL
wfp_sf    <- NULL

# --- UNOSAT (SHPs) ---
if (file.exists(unosat_zip)) {
  message("Unzipping UNOSAT: ", basename(unosat_zip))
  unzip(unosat_zip, exdir = unz_unosat)
  u_shp <- list.files(unz_unosat, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)
  u_pref <- u_shp[grepl("water|flood|extent|inund", basename(u_shp), ignore.case = TRUE)]
  if (length(u_pref)) u_shp <- u_pref
  if (length(u_shp)) {
    message("Reading UNOSAT SHPs: ", length(u_shp))
    parts <- lapply(u_shp, function(f) {
      tryCatch(st_read(f, quiet = TRUE) |> st_transform(4326) |> st_make_valid(),
               error = function(e) NULL)
    })
    parts <- parts[!vapply(parts, is.null, logical(1))]
    if (length(parts)) {
      unosat_sf <- do.call(rbind, parts) |> dplyr::summarise() # dissolve
      st_write(unosat_sf, out_gpkg, layer = "unosat", append = FALSE, quiet = TRUE)
    } else message("UNOSAT: no readable SHP parts.")
  } else message("UNOSAT: no .shp files found inside ZIP.")
} else {
  message("UNOSAT ZIP missing at: ", unosat_zip)
}

# --- WFP (prefer TIF -> polygon; else SHP) ---
if (file.exists(wfp_zip)) {
  message("Unzipping WFP: ", basename(wfp_zip))
  unzip(wfp_zip, exdir = unz_wfp)
  w_tif <- list.files(unz_wfp, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)
  if (length(w_tif)) {
    message("Polygonizing WFP raster: ", basename(w_tif[1]))
  wfp_sf <- st_as_sf(read_stars(w_tif[1])) |> st_transform(4326) |> st_make_valid() |> dplyr::summarise()
  } else {
    w_shp <- list.files(unz_wfp, pattern = "\\.shp$", full.names = TRUE, recursive = TRUE)
    if (length(w_shp)) {
      message("Reading WFP SHPs: ", length(w_shp))
      parts <- lapply(w_shp, function(f) {
        tryCatch(st_read(f, quiet = TRUE) |> st_transform(4326) |> st_make_valid(),
                 error = function(e) NULL)
      })
      parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts)) wfp_sf <- do.call(rbind, parts) |> dplyr::summarise()
    } else message("WFP: no .tif or .shp found inside ZIP.")
  }
  if (!is.null(wfp_sf)) st_write(wfp_sf, out_gpkg, layer = "wfp", append = !is.null(unosat_sf), quiet = TRUE)
} else {
  message("WFP ZIP missing at: ", wfp_zip)
}

# --- Union (impact_area) ---
parts <- list(unosat_sf, wfp_sf)
parts <- parts[!vapply(parts, is.null, logical(1))]
if (!length(parts)) stop("No flood geometries produced. Ensure both ZIPs are present in data/download/impact_area/")

impact_union <- Reduce(st_union, parts) |> st_make_valid()
impact_union <- tryCatch(st_collection_extract(impact_union, "POLYGON"), error = function(e) impact_union)
st_write(impact_union, out_gpkg, layer = "impact_area", append = TRUE, quiet = TRUE)

# cleanup temp dirs
unlink(c(unz_unosat, unz_wfp), recursive = TRUE)

print(st_layers(out_gpkg))
message("Built: ", out_gpkg)

