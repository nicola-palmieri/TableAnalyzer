# Use the actual observations stored by the response/stratum fit.
# Descriptive callers without fitted models use the same complete-case policy.
anova_observations <- function(data, resp, factor1, factor2 = NULL, context = NULL, stratum = NULL) {
  models <- context$models
  if (!is.null(models)) {
    entry <- if (is.null(stratum)) models[[resp]] else models[[stratum]][[resp]]
    if (is.null(entry$model)) return(data[0, , drop = FALSE])
    model_data <- stats::model.frame(entry$model)
    if (!is.null(context$strat_var) && !is.null(stratum)) {
      model_data[[context$strat_var]] <- stratum
    }
    return(model_data)
  }
  columns <- intersect(unique(c(resp, factor1, factor2)), names(data))
  data[stats::complete.cases(data[, columns, drop = FALSE]), , drop = FALSE]
}

#### Section: Summary Calculations ####

anova_summarise_stats <- function(df_subset, resp_name, factor1, factor2) {
  if (is.null(factor1) || !factor1 %in% names(df_subset)) {
    return(tibble::tibble())
  }

  df_subset <- anova_observations(df_subset, resp_name, factor1, factor2)
  if (!nrow(df_subset)) return(tibble::tibble())

  if (is.null(factor2) || !factor2 %in% names(df_subset)) {
    df_subset |>
      dplyr::group_by(.data[[factor1]]) |>
      dplyr::summarise(
        .ta_mean = mean(.data[[resp_name]], na.rm = TRUE),
        .ta_se = sd(.data[[resp_name]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[resp_name]]))),
        .groups = "drop"
      )
  } else {
    df_subset |>
      dplyr::group_by(.data[[factor1]], .data[[factor2]]) |>
      dplyr::summarise(
        .ta_mean = mean(.data[[resp_name]], na.rm = TRUE),
        .ta_se = sd(.data[[resp_name]], na.rm = TRUE) / sqrt(sum(!is.na(.data[[resp_name]]))),
        .groups = "drop"
      )
  }
}

apply_anova_factor_levels <- function(stats_df, factor1, factor2, order1, order2) {
  if (!is.null(factor1) && factor1 %in% names(stats_df)) {
    if (!is.null(order1)) {
      stats_df[[factor1]] <- factor(as.character(stats_df[[factor1]]), levels = order1)
      stats_df <- stats_df[!is.na(stats_df[[factor1]]), , drop = FALSE]
    } else {
      stats_df[[factor1]] <- factor(as.character(stats_df[[factor1]]))
    }
  }

  if (!is.null(factor2) && factor2 %in% names(stats_df)) {
    levels2 <- if (!is.null(order2)) {
      order2
    } else {
      unique(as.character(stats_df[[factor2]]))
    }
    stats_df[[factor2]] <- factor(as.character(stats_df[[factor2]]), levels = levels2)
    stats_df <- stats_df[!is.na(stats_df[[factor2]]), , drop = FALSE]
  }

  stats_df
}
