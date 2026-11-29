# ===============================================================
# 🧪 Table Analyzer — PCA Module
# ===============================================================

pca_ui <- function(id) {
  ns <- NS(id)
  list(
    config = tagList(
      VetmeduniAppTemplate::app_expander("Analysis setup", open = TRUE, id = ns("grouping_section"),
      uiOutput(ns("vars_ui"))
      ),
      actionButton(ns("run_pca"), "Run analysis", width = "100%")
    ),
    download = VetmeduniAppTemplate::app_download_ui(ns, "download_all", label = "Download results"),
    results = tagList(
      h5("PCA summary and loadings"),
      uiOutput(ns("results_ui"))
    )
  )
}
