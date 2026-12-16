# La Societe Nouvelle

# =============================================================================
# Main pipeline
# =============================================================================
#
# This script runs the main workflow:
#   1. Load setup and configuration
#   2. Build accounts data: observed, trend and target
#   3. Build footprint data from the generated account series

# -----------------------------------------------------------------------------
# 1. Project setup
# -----------------------------------------------------------------------------

# Resolve the project root from this file location, then switch the working
# directory to the repository root so relative paths remain stable.
# Find the innermost source() frame, including when called from a function.
main_path <- vapply(sys.frames(), function(frame) {
  if (is.null(frame$ofile)) "" else frame$ofile
}, character(1))
main_path <- normalizePath(tail(main_path[nzchar(main_path)], 1L), winslash = "/", mustWork = TRUE)
project_root <- normalizePath(file.path(dirname(main_path), ".."), winslash = "/", mustWork = TRUE)
setwd(project_root)

# Load packages, configuration and project functions.
source(file.path(project_root, "scripts/setup.R"), encoding = "UTF-8")

# Ensure local data directories exist before running builders.
dir.create(download_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(figaro_data_dir, showWarnings = FALSE, recursive = TRUE)
dir.create("data_temp", showWarnings = FALSE, recursive = TRUE)

# Use the default execution scope defined in config/config.R.
indics <- default_indics
tgt_indics <- default_tgt_indics

# -----------------------------------------------------------------------------
# 2. Accounts data
# -----------------------------------------------------------------------------

# Observed accounts: historical direct impacts by country, industry and year.
if (verbose) message("Building observed accounts")
update_obs_accounts(
  indics = indics,
  write_output = write_output,
  verbose = verbose
)

# Trend accounts: forecasts extending observed series.
if (verbose) message("Building trend accounts")
update_trd_accounts(
  indics = indics,
  write_output = write_output,
  do_clean_outliers = do_clean_outliers,
  seed = random_seed,
  use_timestral = do_use_timestral,
  verbose = verbose
)

# Target accounts: target trajectories for indicators with explicit targets.
if (verbose) message("Building target accounts")
update_tgt_accounts(
  indics = tgt_indics,
  write_output = write_output,
  verbose = verbose
)

# -----------------------------------------------------------------------------
# 3. Footprint data
# -----------------------------------------------------------------------------

if (verbose) message("Building footprint data")
update_footprints(
  indics = indics,
  write_output = write_output,
  verbose = verbose
)

# -----------------------------------------------------------------------------
# 4. End
# -----------------------------------------------------------------------------

if (verbose) message("Pipeline complete")
