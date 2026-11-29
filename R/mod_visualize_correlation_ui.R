# ===============================================================
# 🧪 Visualization Module — Pairwise Correlation (Dispatcher)
# ===============================================================

visualize_ggpairs_ui <- function(id) {
  ns <- NS(id)
  VetmeduniAppTemplate::app_layout(
    sidebar = VetmeduniAppTemplate::app_sidebar(
      title = "Pairwise correlation",
      description = "Visualize pairwise relationships and correlation coefficients among numeric variables.",
      id = ns("sidebar"),
      conditionalPanel(
        condition = sprintf("output['%s']", ns("show_controls")),
        pairwise_correlation_visualize_ggpairs_ui(ns("ggpairs"))
      ),
      conditionalPanel(
        condition = sprintf("output['%s']", ns("show_placeholder")),
        helpText("Run the pairwise correlation analysis to configure plots.")
      ),
      VetmeduniAppTemplate::app_plot_actions_ui(ns)
    ),
    div(
      class = "ta-main-panel",
      VetmeduniAppTemplate::app_result_header_ui("Plots", VetmeduniAppTemplate::app_download_ui(ns)),
      uiOutput(ns("plot_container"))
    )
  )
}
