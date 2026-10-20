# Explorer report -----------------------------------------------------------------

# A report is the cards added to it: each holds the view as it was shown --
# its plot, caption and tables -- and the model it was of. It is written as
# one HTML file, figures embedded, needing nothing outside R; a browser
# prints it to PDF.

# Tables as HTML, for the page and the report alike.
ctgui_explore_tables_html <- function(tables, max_rows = 60L) {
  tables <- Filter(function(d) !is.null(d) && NROW(d) > 0L, tables)
  if (!length(tables)) return(NULL)
  cell <- function(v) {
    if (is.numeric(v)) v <- formatC(v, digits = 3, format = "g")
    v <- as.character(v)
    v[is.na(v) | v == "NA"] <- ""
    v
  }
  shiny::tagList(lapply(names(tables), function(name) {
    d <- as.data.frame(tables[[name]], stringsAsFactors = FALSE)
    shown <- utils::head(d, max_rows)
    cols <- lapply(shown, cell)
    shiny::tags$div(class = "ctgui-explore-table",
      shiny::tags$h6(name),
      shiny::tags$table(class = "table table-sm table-striped",
        shiny::tags$thead(shiny::tags$tr(lapply(names(shown), shiny::tags$th))),
        shiny::tags$tbody(lapply(seq_len(nrow(shown)), function(i)
          shiny::tags$tr(lapply(cols, function(col) shiny::tags$td(col[i])))))),
      if (nrow(d) > max_rows) shiny::tags$p(class = "text-muted small",
        paste("The first", max_rows, "of", nrow(d), "rows.")))
  }))
}

# A plot as an embedded PNG.
ctgui_explore_png_uri <- function(plot, width = 9, height = 5.5, res = 120) {
  path <- tempfile(fileext = ".png")
  on.exit(unlink(path), add = TRUE)
  grDevices::png(path, width = width, height = height, units = "in", res = res)
  tryCatch(print(plot), finally = grDevices::dev.off())
  # base64_enc() breaks its lines, which a data URI need not carry.
  paste0("data:image/png;base64,", gsub("[\r\n]", "", jsonlite::base64_enc(readBin(path,
    "raw", file.info(path)$size))))
}

ctgui_explore_report_css <- paste(
  "body { font-family: system-ui, sans-serif; max-width: 960px; margin: 2em auto;",
  "  padding: 0 1em; color: #222; }",
  "section { border-top: 1px solid #ccc; padding-top: 1em; margin-top: 1.5em;",
  "  break-inside: avoid; page-break-inside: avoid; }",
  "img { max-width: 100%; }",
  "table { border-collapse: collapse; font-size: 0.85em; margin: 0.5em 0; }",
  "th, td { border-bottom: 1px solid #ddd; padding: 2px 8px; text-align: left; }",
  ".meta { color: #666; font-size: 0.9em; }",
  ".note { background: #f6f6f6; padding: 0.5em 0.8em; }",
  "@media print { body { margin: 0; max-width: none; } }",
  sep = "\n")

#' Write the explorer's report as HTML
#'
#' @param cards The report's cards: each a list with `view` (from
#'   `ctgui_explore_view()`) and `model`.
#' @param notes Named list of notes, by card id.
#' @param title The report's title.
#' @return One string, a complete HTML document.
#' @keywords internal
ctgui_explore_report_html <- function(cards, notes = list(), title = "Diagnostics",
    generated = Sys.time()) {
  sections <- lapply(cards, function(card) {
    v <- card$view
    note <- notes[[card$id]]
    shiny::tags$section(
      shiny::tags$h2(v$title),
      shiny::tags$p(class = "meta", paste0("Model: ", card$model)),
      if (!is.null(v$caption) && nzchar(v$caption)) shiny::tags$p(v$caption),
      if (!is.null(v$plot)) shiny::tags$img(src = ctgui_explore_png_uri(v$plot,
        height = v$height %||% 5.5), alt = v$title),
      ctgui_explore_tables_html(v$tables),
      if (!is.null(note) && nzchar(trimws(note))) shiny::tags$p(class = "note", note)
    )
  })
  version <- tryCatch(as.character(utils::packageVersion("ctsem")), error = function(e) "?")
  doc <- shiny::tags$html(
    shiny::tags$head(shiny::tags$meta(charset = "utf-8"), shiny::tags$title(title),
      shiny::tags$style(shiny::HTML(ctgui_explore_report_css))),
    shiny::tags$body(
      shiny::tags$h1(title),
      shiny::tags$p(class = "meta", paste0("Written ", format(generated, "%Y-%m-%d %H:%M"),
        " by the ctsemGUI explorer, with ctsem ", version, ".")),
      sections))
  paste0("<!DOCTYPE html>\n", as.character(doc))
}
