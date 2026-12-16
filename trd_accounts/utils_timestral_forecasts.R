# La Société Nouvelle

# Timestral-5M forecast candidate (Mistral AI, Modified MIT), run by the Python
# environment of utils/utils_timestral_environment.R.

TIMESTRAL_MODEL_ID <- "mistralai/Timestral-5M"
TIMESTRAL_REVISION <- "bdd20cfc15a3fea0e4cb5ccef37f8d3ca7aa335f"

# Near-constant series: range negligible in absolute terms or relative to scale.
is_near_constant_serie <- function(values, tol_rel = 1e-4, tol_abs = 1e-8) {
  rng <- diff(range(values, na.rm = TRUE))
  scale <- max(abs(values), na.rm = TRUE)
  rng <= tol_abs || (scale > 0 && rng / scale <= tol_rel)
}

# Python module, loaded once per R session (kept when this file is sourced again).
if (!exists(".timestral_env")) .timestral_env <- new.env(parent = emptyenv())

# Stops when Timestral cannot be loaded: a silent fallback would change the
# published trends from one computer to another.
get_timestral_module <- function(verbose = FALSE) {
  if (!is.null(.timestral_env$module)) {
    return(.timestral_env$module)
  }

  if (!timestral_is_installed()) {
    stop(
      "Timestral environment not found: ", timestral_python_path(),
      ". Run install_timestral(), or set do_use_timestral <- FALSE in config/config.R."
    )
  }

  if (verbose) message("Loading Timestral model (", TIMESTRAL_MODEL_ID, ")...")

  reticulate::use_python(timestral_python_path(), required = TRUE)
  reticulate::source_python(file.path("trd_accounts", "timestral_forecast.py"), envir = .timestral_env)

  .timestral_env$module <- .timestral_env$timestral_load_module(TIMESTRAL_MODEL_ID, TIMESTRAL_REVISION)
  .timestral_env$module
}

# NULL (with a warning) when the forecast of a series fails.
run_timestral_forecasts <- function(
  data,
  forecast_horizon,
  constraint,
  verbose = FALSE
) {
  module <- get_timestral_module(verbose = verbose)

  # Multi-year step (e.g. biennial data): forecast on that step, years in between interpolated.
  years <- as.integer(data$year)
  step <- min(diff(years))
  n_steps <- ceiling(forecast_horizon / step)

  forecast <- tryCatch(
    unlist(.timestral_env$timestral_predict(
      module            = module,
      values            = as.numeric(data$value),
      prediction_length = as.integer(n_steps)
    )),
    error = function(e) {
      warning(
        "Timestral forecast failed for ", unique(data$country), " - ", unique(data$industry),
        ": ", conditionMessage(e), call. = FALSE
      )
      NULL
    }
  )

  if (is.null(forecast) || length(forecast) != n_steps || !all(is.finite(forecast))) return(NULL)

  if (step > 1) {
    last_year <- max(years)
    forecast <- stats::approx(
      x    = c(last_year, last_year + step * seq_len(n_steps)),
      y    = c(data$value[years == last_year], forecast),
      xout = last_year + seq_len(forecast_horizon)
    )$y
  }

  pmin(pmax(forecast, constraint$min), constraint$max)
}
