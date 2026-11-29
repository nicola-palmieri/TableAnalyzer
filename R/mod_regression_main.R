# mod_regression: server coordination and reactive state.
regression_server <- function(id, data, engine = c("lm", "lmm"), allow_multi_response = FALSE,
                              reset_trigger = reactive(NULL)) {
  engine <- match.arg(engine)
  allow_multi_response <- isTRUE(allow_multi_response)

  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    require_current <- analysis_download_guard(data, reactive(input$run), reset_trigger,
      configuration = reactive(list(
      input$dep,
      input$fixed,
      input$covar,
      input$random,
      input$random_nested,
      input$interactions,
      lapply(input$fixed, function(variable) input[[paste0("order_", variable)]]),
      input[["response-response"]],
      input[["response-multi_resp"]],
      input[["strat-stratify_var"]],
      input[["strat-strata_order"]]
    )))
    output$download_ready <- function(...) tryCatch({ require_current(); TRUE }, error = function(e) FALSE)
    outputOptions(output, "download_ready", suspendWhenHidden = FALSE)
    strat_info <- stratification_server("strat", data)

    if (allow_multi_response) {
      selected_responses <- multi_response_server("response", data)
    } else {
      output$response_ui <- renderUI({
        req(data())
        types <- reg_detect_types(data())
        with_help_tooltip(
          selectInput(ns("dep"), "Response variable (numeric)", choices = types$num),
          "Choose the outcome that the model should predict."
        )
      })

      selected_responses <- reactive({
        req(input$dep)
        input$dep
      })
    }

    output$fixed_selector <- renderUI({
      req(data())
      types <- reg_detect_types(data())
      with_help_tooltip(
        selectInput(
          ns("fixed"),
          "Categorical predictors",
          choices = types$fac,
          multiple = TRUE
        ),
        "Pick factor variables that might explain differences in the response."
      )
    })

    orders <- table_level_orders(input, data, reactive({
      if (!length(input$fixed)) return(list())
      stats::setNames(as.list(input$fixed), paste0("order_", input$fixed))
    }))

    output$level_order <- renderUI({
      req(data())
      req(input$fixed)

      df <- data()
      fac_vars <- input$fixed

      if (length(fac_vars) == 0) return(NULL)

      tagList(
        lapply(fac_vars, function(var) {
          values <- df[[var]]
          lvls <- resolve_order_levels(values)
          with_help_tooltip(
            selectInput(
              ns(paste0("order_", var)),
              paste("Order of levels", var),
              choices = lvls,
              selected = isolate(orders())[[var]] %||% lvls,
              multiple = TRUE
            ),
            sprintf(
              "Arrange the levels of %s for display and coefficient labels. Type III tests use sum-to-zero contrasts.",
              var
            )
          )
        })
      )
    })

    output$covar_selector <- renderUI({
      req(data())
      types <- reg_detect_types(data())
      with_help_tooltip(
        selectInput(
          ns("covar"),
          "Numeric covariates",
          choices = types$num,
          multiple = TRUE
        ),
        "Pick numeric predictors that could help explain the response."
      )
    })

    if (engine == "lmm") {
      output$random_selector <- renderUI({
        req(data())
        types <- reg_detect_types(data())
        tagList(
          with_help_tooltip(
            selectInput(
              ns("random"),
              "Random intercepts",
              choices = types$fac,
              multiple = TRUE
            ),
            "Choose grouping factors for random intercepts. Select multiple to include several random effects."
          ),
          with_help_tooltip(
            checkboxInput(ns("random_nested"), "Nest random effects in selection order", value = FALSE),
            "Enable to treat the selected random effects as nested in the order you chose them."
          )
        )
  })
    }

    output$interaction_select <- renderUI({
      req(data())
      types <- reg_detect_types(data())
      reg_interactions_ui(ns, input$fixed, types$fac, selected = isolate(input$interactions))
    })

    observeEvent(data(), {
      updateSelectInput(session, "interactions", selected = character(0))
    }, ignoreInit = TRUE)

    output$formula_preview <- renderUI({
      responses <- selected_responses()
      req(length(responses) > 0)
      rhs <- reg_compose_rhs(
        input$fixed,
        input$covar,
        input$interactions,
        if (engine == "lmm") input$random else NULL,
        random_nested = if (engine == "lmm") isTRUE(input$random_nested) else FALSE,
        engine = engine
      )
      tagList(lapply(responses, function(response) reg_formula_preview_ui(ns, response, rhs)))
    })

    models <- eventReactive(input$run, {
      req(data())
      df <- data()
      responses <- selected_responses()
      req(length(responses) > 0)

      rhs <- reg_compose_rhs(
        input$fixed,
        input$covar,
        input$interactions,
        if (engine == "lmm") input$random else NULL,
        random_nested = if (engine == "lmm") isTRUE(input$random_nested) else FALSE,
        engine = engine
      )

      strat_details <- strat_info()
      
      configured <- reactiveValuesToList(input)
      for (variable in input$fixed) configured[[paste0("order_", variable)]] <- orders()[[variable]]
      validate_regression_inputs(df, configured, engine, strat_details)

      if (engine == "lmm") {
        df <- sanitize_random_effects(df, input$random)
      }

      # ---- Apply user-specified factor level orders before sum-contrast fitting ----
      if (length(input$fixed) > 0) {
        df <- apply_fixed_level_orders(df, input$fixed, configured)
      }
      
      fit_all_models(df, responses, rhs, strat_details, engine, allow_multi_response)
    })

    output$results_ui <- renderUI({
      mod <- models()
      req(mod)
      build_model_ui(ns, mod)
    })

    observeEvent(models(), {
      mod <- models()
      req(mod)
      render_model_outputs(output, mod, engine)
    }, ignoreNULL = FALSE)

    output$download_model <- downloadHandler(
      filename = function() {
        mod <- models()
        if (is.null(mod) || length(mod$flat_models) == 0) {
          return(build_export_filename(analysis = engine))
        }

        responses <- if (!is.null(mod$responses)) {
          mod$responses
        } else {
          unique(vapply(mod$flat_models, function(x) x$response, character(1)))
        }
        n_resp <- length(responses)
        response_tag <- if (n_resp == 1) {
          janitor::make_clean_names(responses[1])
        } else {
          paste0(n_resp, "resp")
        }
        label <- if (!is.null(mod$stratification) && !is.null(mod$stratification$var)) {
          paste0("stratified_by_", janitor::make_clean_names(mod$stratification$var))
        } else {
          NULL
        }
        build_export_filename(
          analysis = engine,
          extra = c(response_tag, label)
        )
      },
      content = function(file) {
        require_current()
        mod <- models()
        if (is.null(mod)) stop("No models available. Please run the analysis first.")
        flat_models <- mod$flat_models
        if (length(flat_models) == 0) stop("No models available. Please run the analysis first.")

        write_lm_docx_combined(flat_models, file)
      }
    )

    df_final <- eventReactive(input$run, {
      data()
    })

    model_fit <- reactive({
      mod <- models()
      req(mod)
      mod$models
    })

    compiled_results <- reactive({
      mod <- models()
      req(mod)
      compile_regression_results(mod, engine)
    })

    summary_table <- reactive({
      res <- compiled_results()
      req(res)
      res$summary
    })

    effect_table <- reactive({
      res <- compiled_results()
      req(res)
      res$effects
    })

    error_table <- reactive({
      res <- compiled_results()
      req(res)
      res$errors
    })

    reactive({
      mod <- models()
      req(mod)

      data_used <- df_final()

      list(
        analysis_type = if (engine == "lm") "LM" else "LMM",
        type = if (engine == "lm") "lm" else "lmm",
        data_used = data_used,
        model = model_fit(),
        summary = summary_table(),
        posthoc = NULL,
        effects = effect_table(),
        stats = if (!is.null(data_used)) list(n = nrow(data_used), vars = names(data_used)) else NULL,
        responses = mod$responses,
        success_responses = mod$success_responses,
        error_responses = mod$error_responses,
        errors = mod$errors,
        stratification = mod$stratification,
        rhs = mod$rhs,
        allow_multi = mod$allow_multi,
        compiled_errors = error_table(),
        flat_models = mod$flat_models,
        engine = engine,
        message = mod$error
      )
    })
  })
}
