library(testthat)
library(shiny)
library(dplyr)
library(ggplot2)
library(officer)
library(flextable)
for (file in list.files('../R', pattern = '[.]R$', full.names = TRUE)) source(file)

final_report_text <- function(file) {
  paste(officer::docx_summary(officer::read_docx(file))$text, collapse = '\n')
}

test_that('LM coefficients and stored warnings survive an actual Type III failure', {
  data <- data.frame(x = 1:12, duplicate = 2 * (1:12), y = (1:12)^1.3)
  model <- reg_fit_model('y', c('`x`', '`duplicate`'), data)
  attr(model, 'analysis_warnings') <- 'Stored model warning'
  original <- model
  expect_error(car::Anova(model, type = 3), 'aliased')
  text <- tryCatch(paste(capture.output(render_model_summary('lm', model)), collapse = '\n'),
    error = function(e) paste('UNHANDLED:', conditionMessage(e)))
  expect_match(text, 'Type III tests failed', fixed = TRUE)
  expect_match(text, 'aliased')
  expect_match(text, 'Coefficients:', fixed = TRUE)
  expect_match(text, 'Stored model warning', fixed = TRUE)
  expected_coefficients <- format_coef_matrix_lines(summary(model)$coefficients)
  expect_match(text, paste(expected_coefficients, collapse = '\n'), fixed = TRUE)
  expect_identical(model, original)
  file <- tempfile(fileext = '.docx')
  on.exit(unlink(file), add = TRUE)
  write_lm_docx_combined(list(list(model = model, response = 'y')), file)
  report <- final_report_text(file)
  expect_match(report, 'Type III tests failed', fixed = TRUE)
  expect_match(report, 'Stored model warning', fixed = TRUE)
  expect_match(report, 'Model Coefficients', fixed = TRUE)
})

test_that('LMM coefficients, random effects, ICC and warnings survive a Type III failure', {
  data <- expand.grid(subject = factor(1:8), replicate = 1:4)
  data$x <- data$replicate
  data$y <- 2 * data$x + rep(c(-1, 1, 1, -1), each = 8)
  model <- reg_fit_model('y', c('`x`', '(1|`subject`)'), data, 'lmm')
  original <- model
  expect_true(lme4::isSingular(model))
  # Inject only the Type III computation failure; keep the fitted model intact.
  local_mocked_bindings(anova = function(...) stop('Fixture Type III computation failure'),
    .package = 'stats')
  text <- tryCatch(paste(capture.output(render_model_summary('lmm', model)), collapse = '\n'),
    error = function(e) paste('UNHANDLED:', conditionMessage(e)))
  for (message in c('Type III tests failed', 'Fixture Type III computation failure',
    'Coefficients:', 'Random effects:', 'Intraclass Correlation (ICC):', 'singular')) {
    expect_match(text, message, fixed = TRUE)
  }
  expected_coefficients <- format_coef_matrix_lines(summary(model)$coefficients)
  expect_match(text, paste(expected_coefficients, collapse = '\n'), fixed = TRUE)
  expect_identical(model, original)
  file <- tempfile(fileext = '.docx')
  on.exit(unlink(file), add = TRUE)
  write_lm_docx_combined(list(list(model = model, response = 'y')), file)
  report <- final_report_text(file)
  for (message in c('Fixture Type III computation failure', 'Model Coefficients',
    'Random Effects', 'Intraclass Correlation (ICC)', 'singular')) {
    expect_match(report, message, fixed = TRUE)
  }
})

reference_fixture <- function() {
  data <- expand.grid(batch = factor(c('second', 'first'), levels = c('second', 'first')),
    treatment = factor(c('Control', 'Treatment A', 'Treatment B'),
      levels = c('Control', 'Treatment A', 'Treatment B')),
    stratum = factor(c('complete', 'missing')), replicate = 1:4)
  data$full <- as.integer(data$treatment) * 10 + as.integer(data$batch) + sin(seq_len(nrow(data)))
  data$partial <- data$full
  data$partial[data$treatment == 'Control' & data$stratum == 'missing'] <- NA
  data$no_reference <- data$full
  data$no_reference[data$treatment == 'Control'] <- NA
  data$no_nonreference <- data$full
  data$no_nonreference[data$treatment == 'Treatment A'] <- NA
  data
}

test_that('selected Dunnett references survive response-specific and stratum-specific exclusions', {
  data <- reference_fixture()
  responses <- c('full', 'partial', 'no_reference', 'no_nonreference')
  for (kind in c('oneway_anova', 'twoway_anova')) {
    factors <- if (kind == 'oneway_anova') 'treatment' else c('batch', 'treatment')
    for (stratified in c(FALSE, TRUE)) {
      info <- prepare_stratified_anova(data, responses, kind,
        factor1_var = factors[1], factor1_order = levels(data[[factors[1]]]),
        factor2_var = if (length(factors) == 2) factors[2] else NULL,
        factor2_order = if (length(factors) == 2) levels(data$treatment) else NULL,
        stratification = if (stratified) list(var = 'stratum', levels = c('complete', 'missing')) else NULL)
      compiled <- compile_anova_results(info)
      strata <- if (stratified) info$models else list(Overall = info$models)
      for (stratum in names(strata)) {
        for (response in responses) {
          entry <- strata[[stratum]][[response]]
          expect_s3_class(entry$model, 'lm')
          output <- prepare_anova_outputs(entry$model, factors)
          expect_null(output$error)
          expect_equal(as.matrix(output$anova_object), as.matrix(car::Anova(entry$model, type = 3)))
          available <- 'Control' %in% levels(model.frame(entry$model)$treatment)
          if (available) {
            expect_true(nrow(output$posthoc_table) > 0)
            identities <- attr(output$posthoc_table, 'comparison_levels')
            expect_true(all(identities$reference == 'Control'))
            specification <- if (length(factors) == 1) ~ treatment else ~ treatment | batch
            emm <- emmeans::emmeans(entry$model, specification)
            reference <- match('Control', levels(model.frame(entry$model)$treatment))
            expected <- as.data.frame(summary(emmeans::contrast(emm, 'trt.vs.ctrl',
              ref = reference, enhance.levels = FALSE)))
            expect_equal(output$posthoc_table$p.value, expected$p.value, tolerance = 1e-10)
          } else {
            expect_null(output$posthoc_table)
            expect_match(paste(anova_posthoc_errors(output), collapse = '\n'), 'Control', fixed = TRUE)
            expect_match(paste(anova_posthoc_errors(output), collapse = '\n'), 'unavailable|usable observations')
            error <- if (stratified) compiled$errors[[response]][[stratum]] else compiled$errors[[response]]
            expect_match(error, 'Control', fixed = TRUE)
            text <- paste(capture.output(print_anova_summary_and_posthoc(entry, factors)), collapse = '\n')
            expect_match(text, 'Anova Table (Type III tests)', fixed = TRUE)
            expect_match(text, 'Control', fixed = TRUE)
            frame <- model.frame(entry$model)
            statistics <- anova_summarise_stats(frame, response, factors[1],
              if (length(factors) == 2) factors[2] else NULL)
            plot <- if (length(factors) == 1) {
              build_single_factor_barplot(statistics, '', factors[1], 'red', 13, output$posthoc_table)
            } else {
              build_two_factor_barplot(statistics, '', factors[1], factors[2], NULL, 13, output$posthoc_table)
            }
            expect_false(any(vapply(plot$layers, function(layer) inherits(layer$geom, 'GeomText'), logical(1))))
          }
        }
      }
      file <- tempfile(fileext = '.docx')
      on.exit(unlink(file), add = TRUE)
      download_all_anova_results(info, file)
      report <- final_report_text(file)
      expect_match(report, 'ANOVA (Type III)', fixed = TRUE)
      expect_match(report, 'no_reference', fixed = TRUE)
      expect_match(report, 'Control', fixed = TRUE)
      expect_match(report, 'unavailable|usable observations')
      expect_false(grepl('Treatment B - Treatment A', report, fixed = TRUE))
    }
  }
})

test_that('custom first references are never substituted and ordinary external models still work', {
  data <- reference_fixture()
  data$missing_first <- data$full
  data$missing_first[data$treatment == 'Treatment B'] <- NA
  order <- c('Treatment B', 'Control', 'Treatment A')
  for (response in c('full', 'missing_first')) {
    info <- prepare_stratified_anova(data, response, 'oneway_anova', 'treatment', order)
    output <- prepare_anova_outputs(info$models[[response]]$model, 'treatment')
    expect_null(output$error)
    if (response == 'full') {
      expect_true(all(attr(output$posthoc_table, 'comparison_levels')$reference == 'Treatment B'))
    } else {
      expect_null(output$posthoc_table)
      expect_match(output$posthoc_details$treatment$error, 'Treatment B', fixed = TRUE)
    }
  }
  external <- lm(full ~ treatment, data, contrasts = list(treatment = contr.sum(3)))
  output <- prepare_anova_outputs(external, 'treatment')
  expect_true(all(attr(output$posthoc_table, 'comparison_levels')$reference == 'Control'))
})

test_that('successful LM and LMM Type III summaries keep their existing coefficient tables', {
  data <- expand.grid(subject = factor(1:6), replicate = 1:4)
  data$x <- data$replicate
  data$y <- 2 * data$x + as.integer(data$subject) / 5 + sin(seq_len(nrow(data)))
  for (engine in c('lm', 'lmm')) {
    model <- reg_fit_model('y', c('`x`', if (engine == 'lmm') '(1|`subject`)'), data, engine)
    text <- paste(capture.output(reg_display_summary(model, engine)), collapse = '\n')
    expect_match(text, 'Type III', fixed = TRUE)
    expect_false(grepl('Type III tests failed', text, fixed = TRUE))
    expect_match(text, paste(format_coef_matrix_lines(summary(model)$coefficients), collapse = '\n'), fixed = TRUE)
  }
})
