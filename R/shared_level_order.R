# Ordering-only state with the same complete-permutation contract as the template.
# Existing input IDs are retained for the analysis modules.
table_level_orders <- function(input, data, variables) {
  orders <- shiny::reactiveVal(list())
  last_variable <- list()
  shiny::observe({
    d <- data()
    mapping <- variables()
    old <- shiny::isolate(orders())
    current <- old[intersect(names(old), names(d))]
    for (variable in names(current)) {
      current[[variable]] <- VetmeduniAppTemplate::merge_level_order(
        current[[variable]], resolve_order_levels(d[[variable]]))
    }
    for (key in names(mapping)) {
      variable <- mapping[[key]]
      if (length(variable) != 1L || !variable %in% names(d)) next
      available <- resolve_order_levels(d[[variable]])
      previous <- VetmeduniAppTemplate::merge_level_order(old[[variable]], available)
      candidate <- as.character(input[[key]])
      changed_variable <- !is.null(last_variable[[key]]) && !identical(last_variable[[key]], variable)
      if (!changed_variable && length(candidate) == length(available) && !anyDuplicated(candidate) &&
          setequal(candidate, available)) previous <- candidate
      last_variable[[key]] <<- variable
      current[[variable]] <- previous
    }
    if (!identical(old, current)) orders(current)
  }, priority = 100)
  shiny::reactive(orders())
}

table_dataset_metrics <- function(data, original_rows = NULL) {
  if (is.null(data)) return(NULL)
  fmt <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  rows <- fmt(nrow(data))
  if (!is.null(original_rows)) rows <- paste(rows, fmt(original_rows), sep = "/")
  VetmeduniAppTemplate::app_metric_strip(
    VetmeduniAppTemplate::app_metric("Rows", rows),
    VetmeduniAppTemplate::app_metric("Columns", fmt(ncol(data))),
    VetmeduniAppTemplate::app_metric("Numeric columns", fmt(sum(vapply(data, is.numeric, logical(1))))),
    VetmeduniAppTemplate::app_metric("Categorical columns", fmt(sum(vapply(data,
      function(x) is.factor(x) || is.character(x) || is.logical(x), logical(1)))))
  )
}
