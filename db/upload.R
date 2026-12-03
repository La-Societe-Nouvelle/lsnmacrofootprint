# La Societe Nouvelle

# -------------------------------------------------------------------
# Helpers

read_output_files <- function(
  output_dir = "data_output",
  pattern,
  verbose = FALSE
) {
  files <- list.files(
    path = output_dir,
    pattern = pattern,
    full.names = TRUE
  )

  if (length(files) == 0) {
    stop("No file matching pattern '", pattern, "' found in ", output_dir, ".")
  }

  if (verbose) {
    message("Files to upload:")
    print(basename(files))
  }

  data <- purrr::map_dfr(
    files,
    function(file) {
      column_names <- names(readr::read_csv(
        file,
        n_max = 0,
        show_col_types = FALSE
      ))
      character_columns <- intersect(c("unit", "flag"), column_names)
      column_types <- do.call(
        readr::cols,
        stats::setNames(
          rep(list(readr::col_character()), length(character_columns)),
          character_columns
        )
      )

      readr::read_csv(
        file,
        col_types = column_types,
        show_col_types = FALSE
      )
    }
  )

  return(data)
}

upload_table_data <- function(
  data,
  schema,
  table,
  verbose = FALSE
) {
  if (!"serie_id" %in% names(data)) {
    stop("Column 'serie_id' is required to delete existing data before upload.")
  }

  conn <- get_connection_db()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  serie_ids <- unique(data$serie_id)
  serie_ids <- serie_ids[!is.na(serie_ids)]

  if (length(serie_ids) == 0) {
    stop("No valid serie_id found in data.")
  }

  DBI::dbWithTransaction(conn, {
    if (verbose) {
      message(
        "Deleting existing rows from ",
        schema, ".", table,
        " for ", length(serie_ids), " serie_id(s)..."
      )
    }

    DBI::dbExecute(
      conn,
      paste0(
        "DELETE FROM ",
        DBI::dbQuoteIdentifier(conn, schema),
        ".",
        DBI::dbQuoteIdentifier(conn, table),
        " WHERE serie_id IN (",
        paste(DBI::dbQuoteString(conn, serie_ids), collapse = ", "),
        ")"
      )
    )

    if (verbose) {
      message("Uploading ", nrow(data), " rows into ", schema, ".", table, "...")
    }

    DBI::dbWriteTable(
      conn = conn,
      name = DBI::Id(schema = schema, table = table),
      value = data,
      append = TRUE
    )
  })

  if (verbose) {
    message("Upload complete.")
    message("Uploaded series:")
    for (serie_id in serie_ids) {
      message("- ", serie_id)
    }
  }

  invisible(data)
}

# -------------------------------------------------------------------
# Accounts data

upload_accounts_data <- function(
  output_dir = "data_output",
  verbose = FALSE
) {
  if (verbose) message("read_output_files")
  accounts_data <- read_output_files(
    output_dir = output_dir,
    pattern = "^accounts_.*\\.csv$",
    verbose = verbose
  ) |>
    dplyr::select(
      serie_id,
      country,
      industry,
      year,
      value,
      flag,
      lastupdate
    )

  if (verbose) message("upload_table_data")
  upload_table_data(
    data = accounts_data,
    schema = "macrodata",
    table = "figaro_macro_accounts",
    verbose = verbose
  )
}

# -------------------------------------------------------------------
# Footprints data

upload_footprints_data <- function(
  output_dir = "data_output",
  series = NULL,
  verbose = FALSE
) {
  footprints_data <- read_output_files(
    output_dir = output_dir,
    pattern = "^footprints_.*\\.csv$",
    verbose = verbose
  )

  # indic : prefixe de serie_id en majuscules (ex. "ghg_obs" -> "GHG").
  footprints_data <- footprints_data %>%
    mutate(
      indic = toupper(sub("_.*$", "", serie_id)),
      currency = "CPEUR"
    ) %>%
    select(serie_id, country, industry, indic, aggregate, year, currency, value, flag, lastupdate)

  if (!is.null(series)) {
    footprints_data <- footprints_data %>%
      filter(serie_id %in% series)

    if (nrow(footprints_data) == 0) {
      stop("No footprint data found for selected series.")
    }
  }

  upload_table_data(
    data = footprints_data,
    schema = "macrodata",
    table = "figaro_macro_fpt",
    verbose = verbose
  )
}

# -------------------------------------------------------------------
# Footprints A*732

upload_macro_fpt_A732 <- function(
  data_dir = "disaggregation/data_temp",
  schema = "macrodata",
  table = "figaro_macro_fpt_a732",
  verbose = FALSE
) {
  file <- file.path(data_dir, "nace_a732_fpt.csv")

  if (verbose) {
    message("Reading ", file, "...")
  }

  a732_data <- readr::read_csv(
    file,
    show_col_types = FALSE
  ) %>%
    mutate(year = as.character(year))

  a732_data <- a732_data %>%
    transmute(
      year,
      country = "FR",
      code_ape_a732,
      aggregate,
      indic = "GHG",
      value = fpt,
      flag = "",
      currency = "CPEUR",
      lastupdate = Sys.Date(),
      accuracy_index = accuracy_fpt
    )

  uploaded_years <- sort(unique(a732_data$year))
  conn <- get_connection_db()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  DBI::dbWithTransaction(conn, {
    if (verbose) {
      message(
        "Deleting existing FR/GHG rows from ",
        schema, ".", table,
        " for year(s): ",
        paste(uploaded_years, collapse = ", ")
      )
    }

    DBI::dbExecute(
      conn,
      paste0(
        "DELETE FROM ",
        DBI::dbQuoteIdentifier(conn, schema),
        ".",
        DBI::dbQuoteIdentifier(conn, table),
        " WHERE country = ",
        DBI::dbQuoteString(conn, "FR"),
        " AND indic = ",
        DBI::dbQuoteString(conn, "GHG"),
        " AND year IN (",
        paste(DBI::dbQuoteString(conn, uploaded_years), collapse = ", "),
        ")"
      )
    )

    if (verbose) {
      message("Uploading ", nrow(a732_data), " rows into ", schema, ".", table, "...")
    }

    DBI::dbWriteTable(
      conn = conn,
      name = DBI::Id(schema = schema, table = table),
      value = a732_data,
      append = TRUE
    )
  })

  if (verbose) {
    message("Upload complete.")
  }

  invisible(a732_data)
}

# -------------------------------------------------------------------
