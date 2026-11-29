# ===============================================================
# 🧪 Table Analyzer — Upload Module (Stable wide-format version)
# ===============================================================

mod_upload_ui <- function(id) {
  ns <- NS(id)
  VetmeduniAppTemplate::app_layout(
    sidebar = VetmeduniAppTemplate::app_sidebar(
      title = "Upload",
      description = "Choose whether to load the example dataset or upload your own Excel file.",
      id = ns("sidebar"),
      with_help_tooltip(
        radioButtons(
          ns("data_source"),
          label = "Upload format",
          choices = c(
            "Long format" = "long",
            "Wide format" = "wide"
          ),
          selected = "long"
        ),
        "Choose the format of your Excel workbook."
      ),
      uiOutput(ns("file_input")),
      uiOutput(ns("sheet_selector")),
      conditionalPanel(
        condition = sprintf("input['%s'] === 'long' || input['%s'] === 'wide'", ns("data_source"), ns("data_source")),
        actionLink(ns("open_layout_example"), "Example layout")
      ),
      uiOutput(ns("replicate_col_input")),
      actionButton(ns("load_example"), "Load example data",
        icon = icon("flask"), class = "btn-outline-secondary w-100"),
      conditionalPanel(
        condition = sprintf("output['%s']", ns("has_loaded_data")),
        actionButton(ns("open_type_editor"), "Edit column types", class = "w-100")
      ),
      uiOutput(ns("type_editor_modal"))
      
    ),
    div(
      class = "ta-main-panel",
      h4("Data preview"),
      verbatimTextOutput(ns("validation_msg")),
      uiOutput(ns("metrics")),
      DTOutput(ns("preview"))
    )
  )
}

# Compatibility alias for existing callers.
upload_ui <- mod_upload_ui
