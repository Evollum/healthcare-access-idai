# Robust installer: install CRAN packages if missing; warn (not stop) on failures.
cran_pkgs <- c(
  "remotes", "sf", "stars", "osmextract", "sfnetworks",
  "dplyr", "readr", "leaflet", "htmlwidgets", "ggplot2"
)

install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message("Installing ", pkg, " from CRAN...")
    tryCatch({
      install.packages(pkg, repos = "https://cloud.r-project.org")
    }, error = function(e) {
      message("  Failed to install ", pkg, ": ", conditionMessage(e))
    })
  } else {
    message(pkg, " already installed.")
  }
}

for (p in cran_pkgs) install_if_missing(p)

# Optional / non-CRAN packages that the original pipeline referenced.
optional_github <- list(
  # candidate repos to try (name = "owner/repo")
  "ropensci/rgeoboundaries"   # keep as candidate but don't fail if missing
)

safe_install_github <- function(repo) {
  if (!requireNamespace("remotes", quietly = TRUE)) {
    message("remotes not installed; attempting to install remotes...")
    tryCatch(install.packages("remotes", repos = "https://cloud.r-project.org"), error = function(e) {
      message("  Failed to install remotes: ", conditionMessage(e)); return(FALSE)
    })
  }
  message("Attempting GitHub install of ", repo, " (optional)...")
  tryCatch({
    remotes::install_github(repo, upgrade = "never", quiet = TRUE)
    message("  Installed ", repo)
    TRUE
  }, error = function(e) {
    msg <- conditionMessage(e)
    if (grepl("404|Not Found", msg, ignore.case = TRUE)) {
      message("  Repo not found on GitHub: ", repo, " — skipping.")
    } else {
      message("  GitHub install failed for ", repo, ": ", msg)
    }
    FALSE
  })
}

for (repo in optional_github) {
  safe_install_github(repo)
}

# Helpful note about system libraries for sf/stars
message("\nIf 'sf' or 'stars' failed to install, ensure system libraries are present (macOS):")
message("  brew install gdal proj geos sqlite")
message("Then re-run this script or install 'sf' via: install.packages('sf')\n")

# create expected output directories if missing
dir.create("data/results/completeness", recursive = TRUE, showWarnings = FALSE)
message("Installer finished. If some optional packages failed, see messages above.")



