# La Societe Nouvelle

# Local paths.
download_dir <- "data_raw"
output_dir <- "data_output"
figaro_data_dir <- "data_figaro"

# Default pipeline scope.
default_years <- 2010:2030

default_indics <- c(
  "ART", "ECO", "GEQ", "GHG", "HAZ", "IDR",
  "KNW", "MAT", "NRG", "SOC", "WAS", "WAT"
)

# Observed years published as provisional (flag "p"), in accounts and footprints.
provisional_years <- 2025

default_tgt_indics <- c(
  "GEQ", "GHG", "KNW", "MAT", "NRG", "SOC", "WAS", "WAT"
)

# Default execution options.
install_missing_packages <- FALSE
# Write local result CSVs. PostgreSQL exports use explicit upload_*() calls.
# Keep TRUE for the full pipeline: downstream steps read these CSVs.
write_output <- TRUE
# Clean projected trend values with FBI imputation.
do_clean_outliers <- TRUE
# Seed of the Monte Carlo trend simulations (reproducible trends).
# Applied at the start of each indicator; NULL keeps the current random state.
random_seed <- 2026L
# Timestral-5M (Mistral AI) as an additional trend model, next to Monte Carlo and
# regressions. Requires the Python environment installed by the setup.
do_use_timestral <- TRUE
# Folder of this Python environment (about 1 GB, excluded from Git).
timestral_dir <- "timestral"
verbose <- TRUE
