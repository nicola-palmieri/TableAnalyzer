# ===============================================================
# 🔁 Multi-Response Selector Module (final simple version)
# ===============================================================

multi_response_ui <- function(id) {
  ns <- NS(id)
  tagList(
    with_help_tooltip(
      checkboxInput(
        ns("multi_resp"),
        "Allow multiple response variables",
        value = FALSE
      ),
      "Tick this to analyse several response variables one after another."
    ),
    uiOutput(ns("response_ui"))
  )
}

multi_response_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    df <- reactive({
      d <- if (is.function(data)) data() else data
      req(is.data.frame(d))
      d
    })
    
    reset_selection <- TRUE
    observeEvent(if (is.function(data)) data() else data, {
      reset_selection <<- TRUE
    }, ignoreNULL = FALSE, priority = 100)

    # Rebuild on mode/data changes without reacting to the selection itself.
    output$response_ui <- renderUI({
      d <- req(df())
      num_vars <- names(d)[sapply(d, is.numeric)]
      validate(need(length(num_vars) > 0, "No numeric variables available."))
      
      selected <- if (reset_selection) character() else intersect(isolate(input$response), num_vars)
      if (!length(selected)) selected <- num_vars[1]
      if (!isTRUE(input$multi_resp)) selected <- selected[1]
      reset_selection <<- FALSE

      with_help_tooltip(
        selectInput(
          ns("response"),
          label = if (isTRUE(input$multi_resp))
            "Response variables (numeric)"
          else
            "Response variable (numeric)",
          choices = num_vars,
          selected = selected,
          multiple = isTRUE(input$multi_resp)
        ),
        "Choose the numeric outcomes the model should process."
      )
    })
    
    # --- Reactive standardized vector
    reactive({
      res <- req(input$response)
      if (!isTRUE(input$multi_resp)) res <- res[1]
      unique(res)
    })
  })
}
