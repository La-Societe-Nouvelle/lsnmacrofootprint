# La Societe Nouvelle

# Environnement Python de Timestral (Python 3.12, torch CPU, timestral), dans le
# dossier timestral_dir de config/config.R (par defaut timestral/, exclu de git).
#
# - timestral_python_path() : chemin du Python de l'environnement ;
# - timestral_is_installed() : environnement present ou non ;
# - install_timestral()     : creer l'environnement et installer ses dependances ;
# - find_uv()               : commande uv disponible sur le poste.

# Un chemin relatif part de la racine du projet.
timestral_python_path <- function(env_dir = timestral_dir) {
  if (!grepl("^(/|~|[A-Za-z]:)", env_dir)) env_dir <- file.path(project_root, env_dir)
  if (.Platform$OS.type == "windows") {
    file.path(env_dir, "Scripts", "python.exe")
  } else {
    file.path(env_dir, "bin", "python")
  }
}

timestral_is_installed <- function() file.exists(timestral_python_path())

# Executable uv, ou module uv de Python. Le prefixe se place avant les arguments.
find_uv <- function() {
  if (nzchar(Sys.which("uv"))) return(list(command = "uv", prefix = character()))
  for (python in c("python", "py", "python3")) {
    if (!nzchar(Sys.which(python))) next
    status <- suppressWarnings(
      system2(python, c("-m", "uv", "--version"), stdout = FALSE, stderr = FALSE)
    )
    if (identical(as.integer(status), 0L)) return(list(command = python, prefix = c("-m", "uv")))
  }
  stop("uv not found. Install it (for example: pip install uv), then run install_timestral().")
}

# Creer l'environnement avec uv, qui telecharge Python 3.12 au besoin (environ
# 1 Go avec torch). update = TRUE recree un environnement existant.
# Les poids du modele sont telecharges depuis Hugging Face a la premiere prevision.
install_timestral <- function(update = FALSE, verbose = TRUE) {
  python_bin <- timestral_python_path()
  env_dir <- dirname(dirname(python_bin))
  requirements <- file.path(project_root, "trd_accounts", "requirements-timestral.txt")

  if (file.exists(python_bin) && !update) {
    if (verbose) message("Timestral environment already installed: ", env_dir)
    return(invisible(python_bin))
  }

  # Ne jamais supprimer un dossier qui n'est pas un environnement Python.
  if (dir.exists(env_dir) && length(list.files(env_dir, all.files = TRUE, no.. = TRUE)) > 0L &&
    !file.exists(file.path(env_dir, "pyvenv.cfg"))) {
    stop("Not a Python environment, check timestral_dir in config/config.R: ", env_dir)
  }

  uv <- find_uv()
  run_uv <- function(args, step) {
    if (verbose) message("Timestral: ", step)
    output <- if (verbose) "" else FALSE
    status <- system2(uv$command, c(uv$prefix, args), stdout = output, stderr = output)
    if (!identical(as.integer(status), 0L)) stop("Timestral installation failed: ", step)
  }

  # Si une etape echoue, supprimer l'environnement incomplet : il ne doit pas
  # etre pris pour un environnement installe au chargement suivant.
  complete <- FALSE
  on.exit(if (!complete) unlink(env_dir, recursive = TRUE), add = TRUE)

  run_uv(c("venv", "--clear", "--python", "3.12", shQuote(env_dir)), "Python 3.12 environment")
  run_uv(
    c(
      "pip", "install", "--python", shQuote(python_bin),
      "torch==2.4.1+cpu", "--index-url", "https://download.pytorch.org/whl/cpu"
    ),
    "torch 2.4.1 (CPU)"
  )
  run_uv(
    c("pip", "install", "--python", shQuote(python_bin), "-r", shQuote(requirements)),
    "trd_accounts/requirements-timestral.txt"
  )

  status <- system2(python_bin, c("-c", shQuote("import torch, timestral")))
  if (!identical(as.integer(status), 0L)) stop("torch or timestral cannot be loaded from ", python_bin)

  complete <- TRUE
  if (verbose) message("Timestral environment installed: ", env_dir)
  invisible(python_bin)
}
