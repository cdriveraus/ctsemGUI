# Explorer page ------------------------------------------------------------------

utils::globalVariables(".data")

# A card showing one view: its title, the plot (where the view has one), the
# caption and the tables, with the link that adds it to the report.
ctgui_explore_card <- function(key, plot = TRUE, height = 420) {
  bslib::card(
    full_screen = TRUE,
    bslib::card_header(
      class = "d-flex justify-content-between align-items-center",
      shiny::textOutput(paste0(key, "_title"), inline = TRUE),
      shiny::actionLink(paste0("add_", key), "Add to report", icon = shiny::icon("plus"))
    ),
    shiny::uiOutput(paste0(key, "_help")),
    if (plot) shiny::plotOutput(paste0(key, "_plot"), height = "auto",
      click = if (key == "families") "families_click"),
    shiny::uiOutput(paste0(key, "_caption")),
    shiny::uiOutput(paste0(key, "_tables"))
  )
}

ctgui_explore_ui <- function(entry) {
  cores <- ctgui_available_cores()
  bslib::page_navbar(
    id = "nav",
    title = "ctsem explorer",
    theme = bslib::bs_theme(version = 5),
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 290,
      shiny::selectInput("model", "Model", choices = c("Model 1" = "1")),
      shiny::uiOutput("model_summary"),
      shiny::numericInput("cores", ctgui_core_label("cores", cores), value = min(4L, cores),
        min = 1, max = cores, step = 1),
      shiny::actionButton("run_adequacy", "Run the adequacy checks", class = "btn-sm w-100"),
      shiny::actionButton("run_score", "Run the score tests", class = "btn-sm w-100"),
      shiny::actionButton("run_proposals", "Find changes", class = "btn-sm w-100"),
      shiny::uiOutput("job_status")
    ),
    bslib::nav_panel("1 Overview", value = "overview",
      bslib::card(bslib::card_header("Start here"), shiny::uiOutput("workflow")),
      bslib::layout_column_wrap(width = 1 / 3, fill = FALSE,
        shiny::uiOutput("vb_adequacy"), shiny::uiOutput("vb_score"),
        shiny::uiOutput("vb_changes")),
      bslib::layout_columns(col_widths = c(7, 5), fill = FALSE,
        ctgui_explore_card("families", height = 380),
        ctgui_explore_card("proposals", plot = FALSE))
    ),
    bslib::nav_panel("2 Adequacy", value = "adequacy",
      bslib::layout_sidebar(fillable = FALSE,
        sidebar = bslib::sidebar(width = 300, title = "Families",
          shiny::radioButtons("family", NULL, choices = character(), selected = character()),
          shiny::uiOutput("family_link")),
        ctgui_explore_card("family", height = 520)
      )
    ),
    bslib::nav_panel("3 Errors", value = "errors",
      bslib::layout_sidebar(fillable = FALSE,
        sidebar = bslib::sidebar(width = 300, title = "What to show",
          shiny::radioButtons("err_element", NULL, choices = c(
            "Prediction errors" = "error", "Latent updates" = "update")),
          shiny::checkboxGroupInput("err_vars", "Variables", choices = character()),
          shiny::selectInput("err_against", "Against", choices = ctgui_explore_against),
          shiny::conditionalPanel("input.err_against == 'clock'",
            shiny::numericInput("err_period", "Period", value = 24, min = 0)),
          shiny::conditionalPanel("input.err_against == 'predicted'",
            shiny::selectInput("err_latent", "Latent", choices = character())),
          shiny::checkboxInput("err_squared", "Squared", FALSE),
          shiny::checkboxInput("err_points", "Show every row", FALSE)),
        ctgui_explore_card("errors", height = 520)
      )
    ),
    bslib::nav_panel("4 Score tests", value = "score",
      bslib::layout_sidebar(fillable = FALSE,
        sidebar = bslib::sidebar(width = 260, title = "Family",
          shiny::selectInput("score_family", NULL, choices = c("All" = "all"))),
        ctgui_explore_card("score", height = 520)
      )
    ),
    bslib::nav_panel("5 Changes", value = "changes",
      bslib::layout_columns(col_widths = c(5, 7), fill = FALSE,
        bslib::card(
          bslib::card_header("Try changes"),
          shiny::uiOutput("changes_help"),
          shiny::checkboxGroupInput("pick", NULL, choices = character()),
          shiny::actionButton("try", "Refit with the selected changes",
            class = "btn-primary btn-sm")
        ),
        bslib::card(
          bslib::card_header("Refits tried"),
          shiny::uiOutput("tried_table")
        )
      )
    ),
    bslib::nav_panel("Search", value = "search", ctgui_explore_card("search", height = 460)),
    bslib::nav_panel("Parameters", value = "parameters",
      ctgui_explore_card("parameters", plot = FALSE)),
    bslib::nav_panel("Report", value = "report",
      bslib::layout_columns(col_widths = c(4, 8), fill = FALSE,
        bslib::card(
          bslib::card_header("Report"),
          shiny::textInput("report_title", "Title", value = "Diagnostics"),
          shiny::downloadButton("report_download", "Download (HTML)", class = "btn-sm"),
          shiny::div(class = "mt-2", shiny::uiOutput("report_help"))
        ),
        shiny::uiOutput("report_cards")
      )
    ),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::checkboxInput("explain", "Explanations", value = TRUE))
  )
}
