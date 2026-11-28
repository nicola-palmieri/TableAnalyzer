# A self-contained visual guide; no Shiny server observers or data are needed.
app_grouping_help_ui <- function(id, mode = c("grouped", "table")) {
  mode <- match.arg(mode)
  ns <- shiny::NS(id)
  table <- identical(mode, "table")
  title <- "How grouping shapes your plot"
  roles <- if (table) list(
    c("X-axis factor", "Treatment", "Factor 1 places Control and Treated on the x-axis."),
    c("Second factor", "Day", "Factor 2 adds a separate color for each day within each treatment."),
    c("Responses", "Weight / Score", "Each selected response gets its own plot. Arrange them with Rows/Cols for responses."),
    c("Stratify by", "Sex", "Fit separate analyses for each stratum, then arrange them with Rows/Cols for strata.")
  ) else list(
    c("Inner grouping", "Treatment", "Control and Treated appear on the x-axis inside every block."),
    c("Outer grouping", "Day", "Day 1 and Day 2 form separate blocks, each repeating the inner groups."),
    c("Facet columns", "Site", "Site A and Site B split the figure into columns of panels."),
    c("Facet rows", "Sex", "Female and Male split the figure into rows of panels.")
  )
  # SVG is drawn from the same role structure as the explanatory cards.
  text <- function(x, y, label, ...) shiny::tags$text(x = x, y = y, label, ...)
  rect <- function(x, y, w, h, ...) shiny::tags$rect(x = x, y = y, width = w, height = h, ...)
  line <- function(x1, y1, x2, y2, ...) shiny::tags$line(x1 = x1, y1 = y1, x2 = x2, y2 = y2, ...)
  box <- function(x, y, color) shiny::tags$g(stroke = color, `stroke-width` = 2,
    line(x, y - 22, x, y + 22), line(x - 6, y - 22, x + 6, y - 22),
    line(x - 6, y + 22, x + 6, y + 22),
    rect(x - 10, y - 12, 20, 24, fill = "white"), line(x - 10, y, x + 10, y))
  panels <- lapply(0:1, function(row) lapply(0:1, function(col) {
    x <- 88 + col * 310; y <- 92 + row * 198
    shiny::tags$g(
      rect(x, y, 294, 170, rx = 6, fill = "#ffffff", stroke = "#d7dde4"),
      line(x + 20, y + 118, x + 274, y + 118, stroke = "#a7afb9"),
      if (table) shiny::tagList(
        lapply(0:1, function(g) shiny::tagList(
          box(x + 57 + g * 145, y + 73 - g * 8, "#126788"),
          box(x + 84 + g * 145, y + 60 + g * 5, "#a45421"),
          text(x + 70 + g * 145, y + 138, c("Control", "Treated")[g + 1], class = "gh-inner"))),
        text(x + 147, y + 158, "1 · Treatment", class = "gh-inner")
      ) else shiny::tagList(
        line(x + 147, y + 14, x + 147, y + 118, stroke = "#d7dde4", `stroke-dasharray` = "4 4"),
        lapply(0:1, function(g) shiny::tagList(
          box(x + 46 + g * 147, y + 72, "#126788"),
          box(x + 102 + g * 147, y + 57, "#126788"),
          text(x + 46 + g * 147, y + 138, "Control", class = "gh-inner"),
          text(x + 102 + g * 147, y + 138, "Treated", class = "gh-inner"),
          text(x + 74 + g * 147, y + 159, paste0("2 · Day ", g + 1), class = "gh-outer")))
      ))
  }))
  figure <- shiny::tags$svg(viewBox = "0 0 750 495", role = "img",
    `aria-labelledby` = ns("diagram-title"), class = "grouping-help-diagram",
    shiny::tags$title(id = ns("diagram-title"), if (table)
      "Example boxplots: treatments on the x-axis, days in color, responses in columns and sex strata in rows."
      else "Example boxplots: treatments inside day blocks, site panels in columns and sex panels in rows."),
    text(235, 44, if (table) "3 · Weight" else "3 · Site A", class = "gh-columns"),
    text(545, 44, if (table) "3 · Score" else "3 · Site B", class = "gh-columns"),
    text(235, 68, if (table) "Response" else "Facet columns"),
    text(545, 68, if (table) "Response" else "Facet columns"),
    panels,
    text(42, 166, "4 · Female", class = "gh-rows", transform = "rotate(-90 42 166)"),
    text(42, 364, "4 · Male", class = "gh-rows", transform = "rotate(-90 42 364)"),
    text(390, 480, if (table) "2 · Day 1 (blue) / Day 2 (orange)" else "1 · Control / Treated = Inner grouping",
      class = if (table) "gh-outer" else "gh-inner"))
  result <- shiny::div(class = "grouping-help",
    shiny::tags$button(type = "button", class = "grouping-help-trigger",
      `data-grouping-help` = ns("dialog"), `aria-haspopup` = "dialog",
      shiny::icon("circle-question"), title),
    shiny::tags$dialog(id = ns("dialog"), class = "grouping-help-dialog",
      `aria-labelledby` = ns("title"),
      shiny::div(class = "grouping-help-header", shiny::h2(id = ns("title"), title),
        shiny::tags$button(type = "button", `data-grouping-help-close` = "",
          class = "grouping-help-close", `aria-label` = "Close grouping guide", "×")),
      shiny::p(class = "grouping-help-intro", "Choose where each variable appears in the figure. Match the numbered labels to the example below."),
      shiny::div(class = "grouping-help-content",
        shiny::tags$figure(figure, shiny::tags$figcaption(
          if (table) "Illustrative two-way ANOVA boxplots. Panel arrangement is an example; your grid controls set the actual layout."
          else "Illustrative boxplots. The same grouping layout also applies to the phylum bar plot; its colors represent phyla.")),
        shiny::tags$ol(class = "grouping-help-roles", lapply(seq_along(roles), function(i) {
          item <- roles[[i]]
          shiny::tags$li(class = paste0("grouping-help-role gh-role-", i),
            shiny::span(class = "grouping-help-number", i),
            shiny::div(shiny::h3(item[1]), shiny::p(class = "grouping-help-example", paste("Example:", item[2])), shiny::p(item[3])))
        }))),
      shiny::p(class = "grouping-help-note", if (table)
        "Grouping factors and stratification are chosen under Analyze. Stratification fits separate models; it changes the analysis as well as the figure."
        else "Start with Inner grouping, then add Outer grouping and facets as needed. Choose None to leave a role unused. Color by is independent of these layout roles.")))
  htmltools::attachDependencies(result, app_dependencies(), append = TRUE)
}
