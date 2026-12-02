# block5_sites.R — your five towers, shared by all Block 5 scripts

# Environmental Monitoring and Data Analysis · Block 5 · University of Freiburg
#
# Every Block 5 script starts with source("scripts/block5/block5_sites.R").
# Set your student number ONCE here (or pass it on the command line:
#   Rscript scripts/block5/04_soilgrids.R 07).
# Run all scripts from your project folder (the one with data/ and scripts/).



# Project root: datascience_env_monit/
library(here)



# ---- Your settings ------------------------------------------------------------
my_student <- "02"     # your student number from tower_sets_block4.csv
my_sites   <- NULL     # or pick sites yourself, e.g. c("DE-Hai", "FR-Hes")
tower_csv  <- "tower_sets_block4.csv"   # from ILIAS (folder DATA), same file as Block 4

# Define the five Flux Tower sites



# A student number on the command line wins
cl_args <- commandArgs(trailingOnly = TRUE)
if (length(cl_args) >= 1 && grepl("^[0-9]+$", cl_args[1])) my_student <- cl_args[1]

# ---- Read the tower set -------------------------------------------------------
get_my_sites <- function() {
  if (!file.exists(tower_csv)) {
    stop(tower_csv, " not found in ", getwd(), ".\n",
         "Download it from ILIAS (folder DATA) into your project folder.", call. = FALSE)
  }
  towers <- read.csv(tower_csv, colClasses = "character", encoding = "UTF-8")
  if (!is.null(my_sites)) {
    sites <- towers[towers$site_id %in% my_sites, ]
    missing <- setdiff(my_sites, sites$site_id)
    if (length(missing) > 0) stop("Not in ", tower_csv, ": ", paste(missing, collapse = ", "), call. = FALSE)
  } else {
    number <- sprintf("%02d", as.integer(my_student))
    sites  <- towers[sprintf("%02d", as.integer(towers$student_no)) == number, ]
  }
  if (nrow(sites) == 0) stop("No towers found for student ", my_student, call. = FALSE)
  keep  <- c("site_id", "site_name", "country", "continent", "igbp", "lat", "lon",
             "first_year", "last_year")
  sites <- sites[!duplicated(sites$site_id), keep]
  sites$lat        <- as.numeric(sites$lat)
  sites$lon        <- as.numeric(sites$lon)
  sites$first_year <- as.integer(sites$first_year)
  sites$last_year  <- as.integer(sites$last_year)
  rownames(sites) <- NULL
  sites
}

# Folder for one dataset: data/external/<name>  (data/ is in your .gitignore)
out_dir <- function(name) {
  d <- file.path("data", "external", name)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

# Folder for one dataset: data/external/<name>
out_dir <- function(name) {
  d <- here::here("data", "external", name)
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}


say <- function(...) cat("\n==> ", ..., "\n", sep = "")

# ---- Define your five Flux Tower sites ----------------------------------------

sites <- data.frame(
  site_id = c("CZ-Lnz", "CA-LP1", "JP-Tmd", "DE-RuS", "AU-DaS"),
  
  site_name = c(
    "Lanzhot",
    "British Columbia - Mountain pine beetle-attacked lodgepole pine stand",
    "Tomakomai Flux Research Site Disturbed",
    "Selhausen Juelich",
    "Daly Uncleared"
  ),
  
  country = c("CZ", "CA", "JP", "DE", "AU"),
  
  continent = c(
    "Europe",
    "North America",
    "Asia",
    "Europe",
    "Oceania"
  ),
  
  igbp = c("DBF", "ENF", "GRA", "CRO", "WSA"),
  
  lat = c(48.68155, 55.1119, 42.735912, 50.865906, -14.1592),
  
  lon = c(16.946331, -122.8414, 141.52315, 6.4471445, 131.3881),
  
  first_year = c(2015, 2007, 2005, 2011, 2007),
  
  last_year = c(2026, 2024, 2023, 2025, 2025)
)

say("Your selected towers:")
print(sites[, c("site_id", "igbp", "country", "lat", "lon",
                "first_year", "last_year")],
      row.names = FALSE)
