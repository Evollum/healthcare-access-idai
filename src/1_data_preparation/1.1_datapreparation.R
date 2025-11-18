# Head ---------------------------------
# Author: Sami Petricola
# purpose: Function to retrieve the different datasets required to perform the accessibility analysis:
# healthcare (or other facilities) from OSM via ohsome endpoint
# populations estimations from worldpop


# 1 Libraries ---------------------------------
# Try rgeoboundaries, otherwise fall back to rnaturalearth
use_rgeoboundaries <- FALSE
if (requireNamespace("rgeoboundaries", quietly = TRUE)) {
  library(rgeoboundaries) # get border data
  use_rgeoboundaries <- TRUE
} else {
  message("rgeoboundaries not available — falling back to rnaturalearth for country boundaries")
  if (!requireNamespace("rnaturalearth", quietly = TRUE)) {
    message("Please install rnaturalearth: install.packages('rnaturalearth')")
  } else {
    library(rnaturalearth)
  }
}
library(tidyverse) # get data wrangling functions
library(sf) # spatial stuff
library(raster)

# ensure tictoc is available for timing (safe load)
if (!requireNamespace("tictoc", quietly = TRUE)) {
  message("tictoc not installed — attempting to install now...")
  tryCatch(install.packages("tictoc", repos = "https://cloud.r-project.org"), error = function(e) {
    message("  Could not install tictoc automatically: ", conditionMessage(e))
  })
}
if (requireNamespace("tictoc", quietly = TRUE)) {
  library(tictoc)
} else {
  # provide no-op replacements so the script continues
  tic <- function(...) invisible(NULL)
  toc <- function(..., log = FALSE, quiet = FALSE) invisible(NULL)
  tic.log <- function(...) NULL
  tic.clearlog <- function(...) invisible(NULL)
  message("Warning: tictoc not available — timing calls will be no-ops.")
}
# helper: safe downloader used below
safe_download <- function(url, dest, mode = "wb", quiet = FALSE, extra = list()) {
  message("Downloading: ", url, " -> ", dest)
  try_res <- tryCatch({
    if (requireNamespace("curl", quietly = TRUE)) {
      h <- curl::curl_fetch_disk(url, destfile = dest)
      if (!is.null(h$status) && h$status >= 400) stop("HTTP status ", h$status)
    } else {
      res <- download.file(url, destfile = dest, mode = mode, quiet = quiet)
      if (is.numeric(res) && res != 0) stop("download.file returned ", res)
    }
    TRUE
  }, error = function(e) {
    message("  Download failed: ", conditionMessage(e))
    FALSE
  })
  if (!try_res && file.exists(dest)) {
    message("  Removing incomplete file: ", dest)
    try(file.remove(dest), silent = TRUE)
  }
  invisible(try_res)
}

source("src/1_data_preparation/1.0_download_ohsome.R") # get ohsome data

                # ---
                # start timestamp forthe full script
                tic("Total")
                Sys.sleep(1)
                # ---

# 2 Parameters ---------------------------------

                # ---
                ## start timestamp for the section
                tic("step 2 - Parameters")
                Sys.sleep(2)
                # ---

## 2.1 Create the directory to store output datasets ---------
dir.create("data")
dir.create("data/download")

## 2.2 Define the analysis scope  ---------------------------------
country <- "MOZ" # use the ISO code alpha 3 of the country of interest
# scope <- "all"  # choose between "primary", "non_primary" or "all"

                # ---
                ## stop timestamp for the section
                toc(log = TRUE, quiet = TRUE)
                # ---

    # 3 Download country borders ---------------------------------
  
                # ---
                ## start timestamp for the section
                tic("step 3 - Download country borders ")
                Sys.sleep(2)
                # ---
  
    # Set the directory to store the files
    dir.create("data/download/boundary")
    # Set the name of the output file
    boundary_name <- paste0(country, "_adm0_boundary")
    # Download the boundary from geoboundaries
    if (use_rgeoboundaries) {
      boundary <- gb_adm0(country = country, type = "SSCGS")
    } else {
      # rnaturalearth fallback: robust matching by multiple fields (ISO3/ISO2/names/partial)
      rn <- rnaturalearth::ne_countries(returnclass = "sf")
      match_idx <- integer(0)
      # try common ISO fields
      if ("iso_a3" %in% names(rn)) match_idx <- which(toupper(rn$iso_a3) == toupper(country))
      if (length(match_idx) == 0 && "iso_a2" %in% names(rn)) match_idx <- which(toupper(rn$iso_a2) == toupper(country))
      if (length(match_idx) == 0 && "adm0_a3" %in% names(rn)) match_idx <- which(toupper(rn$adm0_a3) == toupper(country))
      # try exact match on common name fields
      if (length(match_idx) == 0) {
        name_fields <- intersect(c("name","name_long","admin","sovereignt","formal_en"), names(rn))
        for (f in name_fields) {
          if (length(match_idx) == 0) match_idx <- which(tolower(as.character(rn[[f]])) == tolower(country))
        }
      }
      # fallback: partial / regex match on admin/name
      if (length(match_idx) == 0) {
        for (f in c("admin","name")) {
          if (f %in% names(rn) && length(match_idx) == 0) {
            match_idx <- grep(country, rn[[f]], ignore.case = TRUE)
          }
        }
      }
      if (length(match_idx) == 0) stop("Country not found in rnaturalearth: ", country)
      boundary <- rn[match_idx, , drop = FALSE]
      if (is.null(boundary$shapeGroup)) boundary$shapeGroup <- country
    }
# write to gpkg
    st_write(boundary,
             dsn = paste0("data/download/boundary/", boundary_name, ".gpkg"),
             layer = boundary_name,
             append=F
            )
    
                  # ---
                  ## stop timestamp for the section
                  toc(log = TRUE, quiet = TRUE)
                  # ---
    
    # 4 Retrieve OSM health_facilities ---------------------------------
    
                  # ---
                  ## start timestamp for the section
                  tic("step 4 - Retrieve OSM source points ")
                  Sys.sleep(2)
                  # ---

    # if (scope == "primary"){
    # osm_filter  = "amenity=clinic or
    #                amenity=health_post or
    #                amenity=doctors or
    #                healthcare=doctors or
    #                healthcare=clinic or
    #                healthcare=health_post or
    #                healthcare=midwife or
    #                healthcare=nurse or
    #                healthcare=center"
    # } else if (scope == "non-primary"){
    #   osm_filter = "amenity=hospital or
    #                 healthcare=hospital or
    #                 building=hospital"
    # } else if (scope == "all"){
    #   osm_filter = "amenity=clinic or
    #                 amenity=health_post or
    #                 amenity=doctors or
    #                 amenity=hospital or
    #                 healthcare=doctors or
    #                 healthcare=clinic or
    #                 healthcare=health_post or
    #                 healthcare=midwife or
    #                 healthcare=nurse or
    #                 healthcare=center or
    #                 healthcare=hospital or
    #                 building=hospital"
    # }

   osm_filter = "amenity=clinic or
                 amenity=health_post or
                 amenity=doctors or
                 amenity=hospital or
                 healthcare=doctors or
                 healthcare=clinic or
                 healthcare=health_post or
                 healthcare=midwife or
                 healthcare=nurse or
                 healthcare=center or
                 healthcare=hospital or
                 building=hospital"
                                
    health_facilities <- getOhsomeObjects(sf_boundary = boundary,
                                          filter_char = osm_filter,
                                          internal = FALSE,
                                          #to_time = "2021-04-01",
                                          to_time = "2021-07-01",
                                          props = "tags")
                                    

    # write to geopackage
    # st_write(health_facilities[,1:20], dsn = "data/download/source_points.gpkg", layer = scope, append = F)
    st_write(health_facilities[,1:20], dsn = "data/download/health_facilities.gpkg", layer = "health_facilities", append = F)
            # ---
            # stop timestamp for the section
            toc(log = TRUE, quiet = TRUE)
            # ---
    
    # 5 Preparation of the population estimation ---------------------------------
    
            # ---
            # start timestamp for the section
            tic("step 5 - Retrieve population data ")
            Sys.sleep(2)
            # ---
            
    # Create a folder to store the downloaded files
    dir.create("data/download/population")
    # extract the three letter country code from the boundary file
    country <- boundary$shapeGroup
    
    # set the url according to the country of interest
    worldpop <-paste0(
                  "https://data.worldpop.org/GIS/Population/Global_2000_2020_Constrained/2020/maxar_v1/",
                  country,
                  "/",
                  tolower(country),
                  "_ppp_2020_UNadj_constrained.tif"
                )
    ### download the population data as a .tif file in the data folder
    download_pop_path <-paste0("data/download/population/population_2020_const_",
                               country,
                               ".tif") # first we set the path to download the file
    if (!file.exists(download_pop_path)) {
      success <- safe_download(worldpop, download_pop_path)
      if (!success) message("Population download failed or not available: ", worldpop)
    } else {
      message("Population file already exists: ", download_pop_path)
    }

              ## stop timestamp for the section
              toc(log = TRUE, quiet = TRUE)
    
    # 6 Output messages --------------------------------
    
    ## 6.1 Running time ------------------------
    
    ## stop timestamp fof the script
    toc(log = TRUE, quiet = TRUE)
    
    ## print timestamps results
    log.txt <- tic.log(format = TRUE)
    print(log.txt)
    tic.clearlog() # clear the logs of timestamps
    
    
    
    
    ## 6.2 Results ------------------------
    
    message("step 4 - Retrieve OSM source points:")
    message( paste0("Country: ", country))
    message(length(health_facilities$geometry), " OSM entities downloaded")
    
    message( "step 5 - Download population data: ")
    message( paste0("Country: ", country))
    message( "Population file downloaded")

