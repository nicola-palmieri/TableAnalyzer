library(testthat)
library(shiny)
library(DT)
for (file in list.files('../R', pattern = '[.]R$', full.names = TRUE)) source(file)

expect_stacked_controls <- function(ui) {
  doc <- xml2::read_html(htmltools::renderTags(ui)$html)
  expect_length(xml2::xml_find_all(doc, '//*[contains(@class,"col-sm-6")]'), 0)
}

test_that('sidebar controls use separate rows in static and dynamic layouts', {
  for (factory in list(visualize_pca_ui, visualize_oneway_ui, visualize_twoway_ui)) {
    expect_stacked_controls(factory('plot'))
  }
  expect_stacked_controls(plot_grid_ui('grid'))
  testServer(mod_filter_server, args = list(uploaded_data = reactive(data.frame(x = 1:4))), {
    session$setInputs(columns = 'x')
    expect_stacked_controls(build_numeric_widget('x', df()$x))
  })
  testServer(visualize_twoway_server, args = list(filtered_data = reactive(NULL), model_info = reactive(NULL)), {
    session$setInputs(plot_type = 'lineplot_mean_se')
    doc <- xml2::read_html(output$axis_and_jitter$html)
    expect_length(xml2::xml_find_all(doc, '//*[contains(@class,"col-sm-6")]'), 0)
    expect_match(output$axis_and_jitter$html, 'share_y_axis', fixed = TRUE)
    expect_match(output$axis_and_jitter$html, 'lineplot_show_jitter', fixed = TRUE)
  })
})

test_that('color pickers retain controls and values without explanatory tooltips', {
  data <- data.frame(group = factor(c('A', 'B')))
  doc <- xml2::read_html(htmltools::renderTags(render_color_inputs(NS('colors'), function() data, 'group'))$html)
  expect_length(xml2::xml_find_all(doc, '//*[contains(@class,"app-help")]'), 0)
  expect_length(xml2::xml_find_all(doc, '//button[contains(@id,"_button")]'), 2)
  fixture <- function(id) moduleServer(id, function(input, output, session) {
    colors <- add_color_customization_server(session$ns, input, output,
      data = reactive(data), color_var_reactive = reactive('None'))
    list(colors = colors)
  })
  testServer(fixture, {
    expect_false(grepl('Choose the colour|app-help', output$color_custom_ui$html))
    session$setInputs(single_color = '#123456')
    expect_identical(colors(), '#123456')
  })
})

test_that('Filter Reset clears saved filters and restores missing-value controls', {
  data <- data.frame(group = factor(c('A', 'B', 'A')), value = c(1, 2, NA_real_))
  testServer(mod_filter_server, args = list(uploaded_data = reactive(data)), {
    session$setInputs(columns = c('group', 'value'))
    session$setInputs(filter_group = 'B', min_value = 2, max_value = 2, drop_na_rows = TRUE, na_columns = 'value')
    expect_equal(nrow(filtered_df()), 1)
    session$setInputs(reset = 1)
    expect_length(active_cols(), 0)
    expect_null(filter_state$group)
    expect_null(filter_state$value)
    # Apply the browser acknowledgements to server-side input state.
    session$setInputs(columns = character(), drop_na_rows = FALSE, na_columns = names(data))
    expect_equal(filtered_df(), data)
    session$setInputs(columns = c('group', 'value'))
    expect_equal(filter_state$group$selected, c('A', 'B'))
    expect_equal(filter_state$value$min, 1)
    expect_equal(filter_state$value$max, 2)
  })
})
