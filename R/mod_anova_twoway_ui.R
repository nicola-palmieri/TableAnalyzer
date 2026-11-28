# ===============================================================
# 🧪 Table Analyzer — Two-way ANOVA Module (Validated Version)
# ===============================================================

two_way_anova_ui <- function(id) {
  ns <- NS(id)
  list(
    config = tagList(
      VetmeduniAppTemplate::app_expander("Analysis setup", open = TRUE, id = ns("grouping_section"),
      VetmeduniAppTemplate::app_grouping_help_ui(ns("grouping_help"), mode = "table"),
      uiOutput(ns("inputs")),
      uiOutput(ns("level_order_1")),
      uiOutput(ns("level_order_2"))
      ),
      VetmeduniAppTemplate::app_expander("Advanced options",
        stratification_ui("strat", ns)
      ),
      actionButton(ns("run"), "Run analysis", width = "100%")
    ),
    download = VetmeduniAppTemplate::app_download_ui(ns, "download_all", label = "Download results"),
    results = uiOutput(ns("summary_ui"))
  )
}
