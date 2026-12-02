# =========================================================
# Block 5: Load and prepare FluxNet data
# =========================================================

# Set working directory to repository root

# Project paths
library(here)


# ---------------------------------------------------------
# 1. Load packages
# ---------------------------------------------------------

library(readr)
library(dplyr)
library(stringr)
library(purrr)
library(lubridate)


# ---------------------------------------------------------
# 2. Define directories
# ---------------------------------------------------------


raw_dir <- here::here("data", "raw")
processed_dir <- here::here("data", "processed")

# Create directories if they do not exist
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)




# ---------------------------------------------------------
# 3. Define variables to retain
# ---------------------------------------------------------

keep <- c(
  
  # Timestamps
  "TIMESTAMP_START",
  "TIMESTAMP_END",
  
  # Meteorological variables
  "TA_F",
  "SW_IN_F",
  "VPD_F",
  "P_F",
  
  # Radiation and soil heat flux
  "NETRAD",
  "G_F_MDS",
  
  # Sensible and latent heat flux
  "H_F_MDS",
  "H_F_MDS_QC",
  "LE_F_MDS",
  "LE_F_MDS_QC",
  
  # Net ecosystem exchange (VUT and CUT)
  "NEE_VUT_REF",
  "NEE_VUT_REF_QC",
  "NEE_CUT_REF",
  "NEE_CUT_REF_QC",
  
  # Gross primary production (VUT and CUT)
  "GPP_NT_VUT_REF",
  "GPP_NT_CUT_REF",
  
  # Ecosystem respiration (VUT and CUT)
  "RECO_NT_VUT_REF",
  "RECO_NT_CUT_REF"
)


# ---------------------------------------------------------
# 4. Identify downloaded ZIP files
# ---------------------------------------------------------

zip_files <- list.files(
  raw_dir,
  pattern = "\\.zip$",
  full.names = TRUE
)

if (length(zip_files) == 0) {
  stop(
    "No ZIP files found in data/raw/. ",
    "Please download the FluxNet tower ZIP files first."
  )
}

message(length(zip_files), " ZIP files found.")


# ---------------------------------------------------------
# 5. Define function to read one tower
# ---------------------------------------------------------

read_hh <- function(zip_file) {
  
  message("\nProcessing: ", basename(zip_file))
  
  # Extract site ID from ZIP filename
  site <- basename(zip_file) |>
    str_extract("[A-Z]{2}-[A-Za-z0-9]+")
  
  # List files inside ZIP
  zip_contents <- unzip(zip_file, list = TRUE)$Name
  
  # Find half-hourly FLUXMET CSV
  hh_name <- grep(
    "FLUXMET_HH",
    zip_contents,
    value = TRUE
  )
  
  if (length(hh_name) == 0) {
    warning("No FLUXMET_HH file found: ", basename(zip_file))
    return(NULL)
  }
  
  if (length(hh_name) > 1) {
    warning("Multiple FLUXMET_HH files found: ", basename(zip_file))
    return(NULL)
  }
  
  # Read CSV directly from ZIP
  hh <- read_csv(
    unz(zip_file, hh_name),
    na = c("-9999", ""),
    col_select = any_of(keep),
    col_types = cols(
      TIMESTAMP_START = col_character(),
      TIMESTAMP_END = col_character(),
      .default = col_double()
    ),
    show_col_types = FALSE
  )
  
  # Convert timestamps and add site identifier
  hh <- hh |>
    mutate(
      time = as.POSIXct(
        TIMESTAMP_START,
        format = "%Y%m%d%H%M",
        tz = "UTC"
      ),
      site = site
    )
  
  message(
    "Loaded ", nrow(hh),
    " observations for site ", site
  )
  
  return(hh)
}


# ---------------------------------------------------------
# 6. Read and combine all towers
# ---------------------------------------------------------

hh_all <- map_dfr(
  zip_files,
  read_hh
)

if (nrow(hh_all) == 0) {
  stop("No half-hourly data could be loaded.")
}

message("\nAll tower datasets successfully combined.")


# ---------------------------------------------------------
# 7. Check available and missing variables
# ---------------------------------------------------------

available_variables <- intersect(
  keep,
  names(hh_all)
)

missing_variables <- setdiff(
  keep,
  names(hh_all)
)

cat("\n====================================\n")
cat("VARIABLE CHECK\n")
cat("====================================\n")

cat("\nAvailable variables:\n")
print(available_variables)

cat("\nMissing variables:\n")

if (length(missing_variables) == 0) {
  
  cat("All requested variables are available.\n")
  
} else {
  
  print(missing_variables)
  
}

# Specifically check VUT and CUT variables

cat("\nVUT and CUT variable check:\n")

vut_cut_variables <- keep[
  grepl("VUT|CUT", keep)
]

for (variable in vut_cut_variables) {
  
  if (variable %in% names(hh_all)) {
    
    cat(variable, ": AVAILABLE\n")
    
  } else {
    
    cat(variable, ": MISSING\n")
    
  }
}


# ---------------------------------------------------------
# 8. Save processed dataset
# ---------------------------------------------------------

output_file <- file.path(
  processed_dir,
  "hh_all.csv"
)

write_csv(
  hh_all,
  output_file
)

message("\nProcessed dataset saved to: ", output_file)


# ---------------------------------------------------------
# 9. Final summary
# ---------------------------------------------------------

cat("\n====================================\n")
cat("FINAL DATA SUMMARY\n")
cat("====================================\n")

cat("Number of ZIP files:", length(zip_files), "\n")
cat("Number of sites:", n_distinct(hh_all$site), "\n")
cat("Number of observations:", nrow(hh_all), "\n")
cat("Number of variables:", ncol(hh_all), "\n")

cat("\nDataset structure:\n")
glimpse(hh_all)

cat("\nFluxNet data preparation completed.\n")


