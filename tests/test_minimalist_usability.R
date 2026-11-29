library(testthat)
library(shiny)
library(DT)
library(ggplot2)
for (file in list.files('../R', pattern = '[.]R$', full.names = TRUE)) source(file)

minimalist_document <- function(ui) xml2::read_html(htmltools::renderTags(ui)$html)
minimalist_selected <- function(output) {
  document <- xml2::read_html(output$html)
  xml2::xml_attr(xml2::xml_find_all(document, '//option[@selected]'), 'value')
}

test_that('Upload examples are available through a link and the type editor follows successful loads', {
  withr::local_dir('..')
  path <- normalizePath('data/toy_animal_trial_data_long.xlsx')
  testServer(upload_server, {
    session$setInputs(data_source = 'long')
    expect_false(output$has_loaded_data)
    document <- xml2::read_html(output$layout_example$html)
    link <- minimalist_document(mod_upload_ui("upload"))
    expect_length(xml2::xml_find_all(link, '//a[@id="upload-open_layout_example"]'), 1)
    expect_match(xml2::xml_text(link), "Example layout", fixed = TRUE)
    expect_length(xml2::xml_find_all(document, '//details'), 0)
    expect_match(xml2::xml_text(document), 'Example layout (long format)', fixed = TRUE)
    expect_length(xml2::xml_find_all(document, '//*[contains(@class,"datatables")]'), 1)
    expect_equal(nrow(example_layout()$data), 5L)
    session$setInputs(data_source = 'wide')
    document <- xml2::read_html(output$layout_example$html)
    expect_match(xml2::xml_text(document), 'Example layout (wide format)', fixed = TRUE)
    expect_match(htmltools::renderTags(mod_upload_ui("upload"))$html, "open_layout_example", fixed = TRUE)
    session$setInputs(data_source = 'long', file = data.frame(name = 'valid.xlsx', datapath = path))
    expect_gt(nrow(df()), 0)
    expect_true(output$has_loaded_data)
    session$setInputs(open_type_editor = 1)
    expect_setequal(editable_cols(), names(df())[vapply(df(), is.numeric, logical(1))])
    session$setInputs(type_cortisol = 'Categorical')
    expect_true(is.factor(df()$cortisol))
    session$setInputs(file = data.frame(name = 'invalid.csv', datapath = path))
    expect_null(df())
    expect_false(output$has_loaded_data)
  })
})

test_that('Filter output regions keep the selector and filters before missing-value controls', {
  document <- minimalist_document(mod_filter_ui('filter'))
  ids <- xml2::xml_attr(xml2::xml_find_all(document, '//*[@id]'), 'id')
  expect_true(match('filter-column_selector', ids) < match('filter-filter_widgets', ids))
  expect_true(match('filter-filter_widgets', ids) < match('filter-na_controls', ids))
})

test_that('mode changes retain valid responses while dataset changes keep the original default', {
  data <- reactiveVal(data.frame(first = 1:4, second = 2:5, third = 3:6))
  testServer(multi_response_server, args = list(data = data), {
    session$setInputs(multi_resp = FALSE)
    expect_identical(minimalist_selected(output$response_ui), 'first')
    initial <- output$response_ui$html
    session$setInputs(response = 'third')
    expect_identical(output$response_ui$html, initial)
    session$setInputs(multi_resp = TRUE)
    expect_identical(minimalist_selected(output$response_ui), 'third')
    session$setInputs(response = c('third', 'second'), multi_resp = FALSE)
    expect_identical(minimalist_selected(output$response_ui), 'third')
    session$setInputs(multi_resp = TRUE, response = c('missing', 'second'))
    expect_identical(minimalist_selected(output$response_ui), 'second')
    data(data.frame(new_first = 1:4, second = 2:5))
    session$flushReact()
    expect_identical(minimalist_selected(output$response_ui), 'new_first')
    session$setInputs(response = 'second', multi_resp = FALSE)
    expect_identical(minimalist_selected(output$response_ui), 'second')
    data(NULL); session$flushReact()
    data(data.frame(first = 1:4, second = 2:5, third = 3:6)); session$flushReact()
    expect_identical(minimalist_selected(output$response_ui), 'first')
    data(data.frame(first = 1:4, second = letters[1:4])); session$flushReact()
    expect_identical(minimalist_selected(output$response_ui), 'first')
    expect_false('second' %in% xml2::xml_attr(xml2::xml_find_all(xml2::read_html(output$response_ui$html), '//option'), 'value'))
  })
})

test_that('PCA and correlation omit redundant selectors and PCA has only meaningful sections', {
  for (ui in list(visualize_pca_ui('pca'), visualize_ggpairs_ui('correlation'))) {
    document <- minimalist_document(ui)
    expect_length(xml2::xml_find_all(document, '//select[contains(@id,"plot_type")]'), 0)
    expect_identical('Analysis setup' %in% xml2::xml_text(xml2::xml_find_all(document, '//summary')),
      grepl('pca-grouping_section', htmltools::renderTags(ui)$html, fixed = TRUE))
  }
  document <- minimalist_document(pca_ui('analysis')$config)
  expect_identical(xml2::xml_text(xml2::xml_find_all(document, '//summary')), 'Analysis setup')
  document <- minimalist_document(visualize_pca_ui('pca'))
  for (id in c('pca-pca_label_size', 'pca-loading_scale')) {
    node <- xml2::xml_find_first(document, paste0('//*[@id="', id, '"]'))
    expect_length(xml2::xml_find_all(node, 'ancestor::*[@data-display-if]'), 1)
    expect_length(xml2::xml_find_all(node, 'ancestor::*[contains(@class,"col-sm-")]'), 0)
  }
})

test_that('PCA renders, updates and exports without a plot-type input', {
  data <- iris
  names(data)[5] <- 'group'
  frozen <- list(type = 'pca', model = list(data = data, model = prcomp(data[1:4], scale. = TRUE)))
  fit <- reactiveVal(frozen)
  testServer(visualize_pca_server, args = list(filtered_data = reactive(data), model_fit = fit), {
    session$setInputs(plot_width = 800, plot_height = 600, plot_base_size = 13)
    expect_null(input$plot_type)
    expect_false(is.null(plot_info()$plot))
    expect_true(file.exists(output$download_plot))
    session$setInputs(plot_width = 650, plot_height = 450)
    expect_equal(plot_dimensions(), list(w = 650, h = 450))
    session$setInputs(pca_label = 'group', pca_label_size = 3.5, show_loadings = TRUE, loading_scale = 2.2)
    session$setInputs(pca_label = 'None', show_loadings = FALSE)
    expect_equal(input$pca_label_size, 3.5)
    expect_equal(input$loading_scale, 2.2)
    expect_identical(fit(), frozen)
  })
})

test_that('correlation controls and exports no longer depend on a plot-type input', {
  data <- data.frame(x = 1:8, y = c(1, 4, 2, 5, 3, 8, 6, 7))
  frozen <- list(type = 'pairs', group_var = NULL, results = list(selected_vars = c('x', 'y')))
  fit <- reactiveVal(frozen)
  testServer(visualize_ggpairs_server, args = list(filtered_data = reactive(data), model_fit = fit), {
    session$setInputs(`ggpairs-plot_width` = 800, `ggpairs-plot_height` = 600)
    expect_null(input$plot_type)
    expect_true(output$show_controls)
    expect_false(is.null(ggpairs_state$plot()))
    expect_true(file.exists(output$download_plot))
    session$setInputs(`ggpairs-plot_width` = 650, `ggpairs-plot_height` = 450)
    expect_equal(ggpairs_state$dimensions(), list(width = 650, height = 450))
    expect_identical(fit(), frozen)
  })
})
