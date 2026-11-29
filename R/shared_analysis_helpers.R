#### Error helpers ####

format_safe_error_message <- function(title, details = NULL) {
  if (is.null(title) || !nzchar(title)) {
    title <- "Error"
  }

  if (inherits(details, "condition")) {
    details <- conditionMessage(details)
  }

  if (is.null(details)) {
    details <- ""
  }

  if (is.list(details)) {
    details <- unlist(details, recursive = TRUE, use.names = FALSE)
  }

  details <- vapply(details, as.character, character(1), USE.NAMES = FALSE)
  details <- trimws(details)
  details <- details[nzchar(details)]

  if (length(details) == 0) {
    return(paste0(title, ":"))
  }

  paste0(title, ":\n", paste(details, collapse = "\n"))
}

validate_numeric_columns <- function(data, columns, context_label = "response variables") {
  if (is.null(data) || !is.data.frame(data) || length(columns) == 0) {
    return(invisible(TRUE))
  }

  missing_cols <- setdiff(columns, names(data))
  if (length(missing_cols) > 0) {
    shiny::validate(shiny::need(
      FALSE,
      sprintf(
        "The following columns are no longer available: %s.",
        paste(missing_cols, collapse = ", ")
      )
    ))
  }

  non_numeric <- columns[!vapply(columns, function(col) is.numeric(data[[col]]), logical(1))]
  if (length(non_numeric) > 0) {
    shiny::validate(shiny::need(
      FALSE,
      sprintf(
        "The selected %s must be numeric. Please check their type in the Upload tab: %s.",
        context_label,
        paste(non_numeric, collapse = ", ")
      )
    ))
  }

  invisible(TRUE)
}

#### Levels helpers ####

resolve_order_levels <- function(values) {
  if (is.null(values)) return(character())
  
  if (is.factor(values)) {
    levels(values)
  } else {
    values <- values[!is.na(values)]
    unique(as.character(values))
  }
}

build_sum_contrasts <- function(data, variables) {
  variables <- intersect(variables, names(data))
  factor_variables <- variables[vapply(
    variables,
    function(variable) is.factor(data[[variable]]) || is.character(data[[variable]]),
    logical(1)
  )]

  contrast_list <- lapply(factor_variables, function(variable) {
    values <- data[[variable]]
    factor_values <- if (is.factor(values)) droplevels(values) else factor(values)
    if (nlevels(factor_values) < 2) return(NULL)

    stats::contr.sum(nlevels(factor_values))
  })
  names(contrast_list) <- factor_variables
  Filter(Negate(is.null), contrast_list)
}

# Select complete observations before dropping factor levels or building contrasts.
# All variables in the fitted formula (including random groups) define inclusion.
prepare_model_data <- function(data, formula, response) {
  if (!response %in% names(data) || !is.numeric(data[[response]])) {
    stop(sprintf("Response '%s' must be numeric.", response))
  }
  variables <- all.vars(formula)
  data <- droplevels(data[stats::complete.cases(data[, variables, drop = FALSE]), , drop = FALSE])
  if (nrow(data) < 2L) stop("Not enough complete observations to fit the model.")
  variance <- stats::var(data[[response]])
  if (!is.finite(variance) || variance <= 0) {
    stop(sprintf("Response '%s' has zero or non-finite variance in the model observations.", response))
  }
  data
}

#### Reactive helpers ####

resolve_reactive <- function(value, default = NULL) {
  if (is.null(value)) {
    return(default)
  }
  
  resolved <- if (is.reactive(value)) value() else value
  
  if (is.null(resolved)) default else resolved
}

analysis_download_guard <- function(data, run, reset_trigger = NULL, configuration = NULL) {
  current <- shiny::reactiveVal(FALSE)

  shiny::observeEvent(list(
    tryCatch(resolve_reactive(data), error = function(e) NULL),
    resolve_reactive(reset_trigger),
    resolve_reactive(configuration)
  ), {
    current(FALSE)
  }, ignoreNULL = FALSE, priority = 100)

  shiny::observeEvent(run(), {
    if (isTRUE(run() > 0)) current(TRUE)
  })

  function() {
    shiny::validate(shiny::need(
      isTRUE(current()),
      "Data or analysis changed. Run the analysis again before downloading results."
    ))
    invisible(TRUE)
  }
}

#### Export filename helpers ####

sanitize_export_part <- function(value) {
  safe <- gsub("[^A-Za-z0-9]+", "_", as.character(value))
  safe <- gsub("_+", "_", safe)
  safe <- gsub("^_|_$", "", safe)
  if (!nzchar(safe)) safe <- "unnamed"
  safe
}

format_export_timestamp <- function(time = Sys.time()) {
  format(time, "%Y%m%d-%H%M")
}

build_export_filename <- function(analysis,
                                  response = NULL,
                                  stratum = NULL,
                                  extra = NULL,
                                  time = Sys.time()) {
  parts <- c(sanitize_export_part(analysis))
  if (!is.null(extra)) {
    parts <- c(parts, vapply(extra, sanitize_export_part, character(1)))
  }
  if (!is.null(response)) {
    parts <- c(parts, sanitize_export_part(response))
  }
  if (!is.null(stratum)) {
    parts <- c(parts, "stratum", sanitize_export_part(stratum))
  }
  paste0(paste(parts, collapse = "_"), "_", format_export_timestamp(time), ".docx")
}
