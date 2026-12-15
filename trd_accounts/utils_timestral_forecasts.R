# La Société Nouvelle

# Timestral-5M forecast candidate (Mistral AI, Modified MIT), via virtualenv TIMESTRAL_VENV
# (Python 3.12, torch, timestral @ git+https://github.com/mistralai/timestral.git@a534bdbd).

TIMESTRAL_MODEL_ID <- "mistralai/Timestral-5M"
TIMESTRAL_REVISION <- "bdd20cfc15a3fea0e4cb5ccef37f8d3ca7aa335f"
TIMESTRAL_VENV     <- "lsnmacro_timestral"

# Near-constant series: range negligible in absolute terms or relative to scale.
is_near_constant_serie <- function(values, tol_rel = 1e-4, tol_abs = 1e-8) {
  rng <- diff(range(values, na.rm = TRUE))
  scale <- max(abs(values), na.rm = TRUE)
  rng <= tol_abs || (scale > 0 && rng / scale <= tol_rel)
}

# Jump between consecutive values: from or to ~0, or more than x3.
has_jump_serie <- function(values) {
  v <- abs(values)
  lo <- pmin(head(v, -1), v[-1])
  hi <- pmax(head(v, -1), v[-1])
  mx <- max(v, na.rm = TRUE)
  any((lo < 0.01 * mx & hi >= 0.1 * mx) | (lo >= 0.01 * mx & hi > 3 * lo), na.rm = TRUE)
}

# Python module, loaded once per R session.
.timestral_env <- new.env(parent = emptyenv())

get_timestral_module <- function(verbose = FALSE) {
  if (!is.null(.timestral_env$module)) {
    return(.timestral_env$module)
  }

  if (verbose) message("Loading Timestral model (", TIMESTRAL_MODEL_ID, ")...")

  reticulate::use_virtualenv(TIMESTRAL_VENV, required = TRUE)
  reticulate::source_python(file.path("trd_accounts", "timestral_forecast.py"), envir = .timestral_env)

  .timestral_env$module <- .timestral_env$timestral_load_module(TIMESTRAL_MODEL_ID, TIMESTRAL_REVISION)
  .timestral_env$module
}

# NULL when Timestral is unavailable.
run_timestral_forecasts <- function(
  data,
  forecast_horizon,
  constraint,
  verbose = FALSE
) {
  module <- tryCatch(
    get_timestral_module(verbose = verbose),
    error = function(e) {
      if (verbose) message("Timestral unavailable: ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(module)) return(NULL)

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
      if (verbose) message("Timestral forecast failed: ", conditionMessage(e))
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
