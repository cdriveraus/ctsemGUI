# Explorer server -----------------------------------------------------------------

# The models explored this session, each an entry (see ctgui_explore_entry());
# a change kept from the Changes page adds one. Checks run in the session's
# background process, one at a time, and their results land on the model they
# were started for.

ctgui_explore_server <- function(entry) {
  function(input, output, session) {
    models <- shiny::reactiveVal(list(entry))
    cards <- shiny::reactiveVal(list())
    tried <- shiny::reactiveVal(NULL)
    job <- shiny::reactiveValues(job = NULL, kind = NULL, model = NULL, log = NULL,
      offset = 0, state = ctgui_fit_log_state(), started = NULL, error = NULL)
    worker <- ctgui_worker()
    session$onSessionEnded(function() ctgui_worker_close(worker))

    index <- shiny::reactive({
      i <- suppressWarnings(as.integer(input$model))
      n <- length(models())
      if (length(i) != 1L || is.na(i) || i < 1L || i > n) 1L else i
    })
    current <- shiny::reactive(models()[[index()]])
    set_entry <- function(i, e) {
      m <- models()
      m[[i]] <- e
      models(m)
    }

    # A model just added is the one shown; otherwise the choice stays.
    shown <- 0L
    shiny::observe({
      m <- models()
      choices <- stats::setNames(as.character(seq_along(m)), vapply(m, `[[`, "", "label"))
      selected <- if (length(m) > shown) length(m) else shiny::isolate(index())
      shown <<- length(m)
      shiny::updateSelectInput(session, "model", choices = choices,
        selected = as.character(selected))
    })

    # --- the model and its results -------------------------------------------

    output$model_summary <- shiny::renderUI({
      e <- current()
      s <- ctgui_explore_fit_summary(e$fit)
      done <- c(adequacy = !is.null(e$adequacy), score = !is.null(e$score),
        changes = !is.null(e$proposals), search = !is.null(e$improve))
      shiny::tagList(
        if (!is.na(e$change)) shiny::tags$p(class = "small", shiny::tags$strong("Change: "),
          e$change),
        shiny::tags$p(class = "small text-muted", s$text),
        shiny::tags$p(class = "small", "Results: ", if (any(done))
          paste(names(done)[done], collapse = ", ") else "none yet"),
        lapply(e$notes, function(n) shiny::tags$p(class = "small text-warning", n)))
    })

    value_box <- function(title, value, detail, theme) bslib::value_box(title = title,
      value = value, shiny::tags$p(detail), theme = theme)
    output$vb_adequacy <- shiny::renderUI({
      ad <- current()$adequacy
      if (is.null(ad)) return(value_box("Adequacy", "Not run", "Run the checks from the side bar.",
        "secondary"))
      failing <- ad$families$family[ad$families$p_adj < ad$alpha]
      value_box("Adequacy", if (ad$adequate) "No misfit detected" else "Misfit detected",
        if (length(failing)) paste("Rejected by:", paste(failing, collapse = ", ")) else
          paste("No family rejects at alpha =", ad$alpha),
        if (ad$adequate) "success" else "warning")
    })
    output$vb_score <- shiny::renderUI({
      st <- current()$score
      if (is.null(st)) return(value_box("Score tests", "Not run",
        "Relaxations tested without refitting.", "secondary"))
      v <- ctgui_explore_view("score", current())
      n <- sum(v$tables$Families$indicated)
      value_box("Score tests", paste(n, "indicated"), paste("Across",
        nrow(v$tables$Families), "families, adjusted within each."),
        if (n) "warning" else "success")
    })
    output$vb_changes <- shiny::renderUI({
      pr <- current()$proposals
      if (is.null(pr)) return(value_box("Changes", "Not looked for",
        "From the score tests and the adequacy checks.", "secondary"))
      value_box("Changes", paste(nrow(pr), "proposed"),
        if (nrow(pr)) paste("Strongest:", pr$change[1]) else "Nothing to change.",
        if (nrow(pr)) "primary" else "success")
    })

    # --- views -----------------------------------------------------------------

    view_of <- list(
      families = shiny::reactive(ctgui_explore_view("families", current())),
      proposals = shiny::reactive(ctgui_explore_view("proposals", current())),
      family = shiny::reactive(ctgui_explore_view("family", current(),
        list(family = if (length(input$family) && nzchar(input$family)) input$family))),
      errors = shiny::reactive(ctgui_explore_view("errors", current(), list(
        element = input$err_element, variables = input$err_vars,
        against = input$err_against, period = input$err_period %||% 24,
        latent = input$err_latent, squared = isTRUE(input$err_squared),
        points = isTRUE(input$err_points)))),
      score = shiny::reactive(ctgui_explore_view("score", current(),
        list(family = if (!identical(input$score_family, "all")) input$score_family))),
      search = shiny::reactive(ctgui_explore_view("search", current())),
      parameters = shiny::reactive(ctgui_explore_view("parameters", current())))

    # --- explanations -------------------------------------------------------------

    explain <- shiny::reactive(!isFALSE(input$explain))
    output$workflow <- shiny::renderUI(ctgui_explore_workflow_ui(current(), explain()))
    help <- ctgui_explore_help()
    help_of <- list(
      families = function(v) ctgui_explore_help_ui("families", explain()),
      proposals = function(v) ctgui_explore_help_ui("proposals", explain()),
      family = function(v) ctgui_explore_help_ui(paste0("family_", v$family %||% ""),
        explain()),
      errors = function(v) ctgui_explore_help_ui("errors", explain(),
        means = help[[paste0("errors_", v$params$against %||% "clock")]]$means),
      score = function(v) ctgui_explore_help_ui("score", explain(),
        means = if (!is.null(v$params$family))
          help[[paste0("score_", v$params$family)]]$means),
      search = function(v) ctgui_explore_help_ui("search", explain()),
      parameters = function(v) ctgui_explore_help_ui("parameters", explain()))
    output$changes_help <- shiny::renderUI(ctgui_explore_help_ui("changes", explain()))
    output$report_help <- shiny::renderUI(ctgui_explore_help_ui("report", explain()))
    # A link to a page, or to the errors against something.
    shiny::observeEvent(input$goto, {
      to <- strsplit(input$goto, ":", fixed = TRUE)[[1]]
      if (identical(to[1], "errors") && length(to) > 1L) {
        if (to[2] == "family") {
          show_errors()
          return()
        }
        shiny::updateSelectInput(session, "err_against", selected = to[2])
        shiny::updateCheckboxInput(session, "err_squared", value = "squared" %in% to)
      }
      bslib::nav_select("nav", to[1])
    })

    plotted <- c("families", "family", "errors", "score", "search")
    lapply(names(view_of), function(key) {
      v <- view_of[[key]]
      output[[paste0(key, "_title")]] <- shiny::renderText(v()$title)
      output[[paste0(key, "_help")]] <- shiny::renderUI(help_of[[key]](v()))
      if (key %in% plotted) output[[paste0(key, "_plot")]] <- shiny::renderPlot({
        p <- v()$plot
        shiny::validate(shiny::need(!is.null(p), v()$caption))
        print(p)
      }, res = 96, height = function() round(96 * v()$height))
      output[[paste0(key, "_caption")]] <- shiny::renderUI(
        shiny::tags$p(class = "text-muted small", v()$caption))
      output[[paste0(key, "_tables")]] <- shiny::renderUI(
        ctgui_explore_tables_html(v()$tables))
      shiny::observeEvent(input[[paste0("add_", key)]], {
        shown <- v()
        if (isTRUE(shown$empty)) {
          shiny::showNotification("Nothing to add: this view is empty.", type = "warning")
          return()
        }
        id <- paste0("card", as.integer(stats::runif(1, 1, 1e9)))
        cards(c(cards(), list(list(id = id, view = shown, model = current()$label))))
        shiny::showNotification(paste0("Added to the report: ", shown$title), duration = 3)
      })
    })

    # --- adequacy: the families, and one at a time -----------------------------

    shiny::observe({
      ad <- current()$adequacy
      if (is.null(ad)) {
        # An empty set needs an empty selection: Shiny selects the first choice.
        shiny::updateRadioButtons(session, "family", choices = character(),
          selected = character())
        return()
      }
      f <- ad$families
      worst <- f$family[which.min(f$p_adj)]
      shiny::updateRadioButtons(session, "family",
        choiceNames = lapply(seq_len(nrow(f)), function(i) shiny::tags$span(
          class = if (f$p_adj[i] < ad$alpha) "text-danger", f$family[i],
          shiny::tags$small(class = "text-muted", sprintf("  p %.2g", f$p_adj[i])))),
        choiceValues = f$family,
        selected = shiny::isolate(if (isTRUE(input$family %in% f$family)) input$family else
          worst))
    })

    # A click on the families' plot opens that family: its y axis lists them.
    shiny::observeEvent(input$families_click, {
      click <- input$families_click
      levels <- unlist(click$domain$discrete_limits$y)
      i <- round(click$y)
      if (!length(levels) || i < 1L || i > length(levels)) return()
      family <- sub("  \\(.*$", "", levels[i])
      shiny::updateRadioButtons(session, "family", selected = family)
      bslib::nav_select("nav", "adequacy")
    })

    # Where a family's statistics have a view of the errors behind them.
    errors_for_family <- shiny::reactive({
      ad <- current()$adequacy
      family <- input$family
      if (is.null(ad) || is.null(ad$errors) || !length(family)) return(NULL)
      s <- ad$statistics[ad$statistics$family == family & is.finite(ad$statistics$z), ]
      if (!nrow(s)) return(NULL)
      worst <- s[which.max(abs(s$z)), ]
      latent <- !is.na(worst$variable) && startsWith(worst$variable, "latent ")
      variable <- sub("^latent ", "", worst$variable)
      switch(family,
        periodic = list(element = if (latent) "update" else "error", variable = variable,
          against = "clock", period = worst$period, squared = FALSE),
        volatility = list(element = "error", variable = variable, against = "predicted",
          squared = TRUE),
        subjects = , fit = list(element = "error", variable = NULL, against = "subject",
          squared = FALSE),
        NULL)
    })
    output$family_link <- shiny::renderUI({
      if (is.null(errors_for_family())) return(NULL)
      shiny::actionLink("show_errors", "Show the errors behind it", icon = shiny::icon("arrow-right"))
    })
    show_errors <- function() {
      to <- errors_for_family()
      if (is.null(to)) return()
      shiny::updateRadioButtons(session, "err_element", selected = to$element)
      shiny::updateSelectInput(session, "err_against", selected = to$against)
      if (!is.null(to$period)) shiny::updateNumericInput(session, "err_period", value = to$period)
      shiny::updateCheckboxInput(session, "err_squared", value = to$squared)
      if (!is.null(to$variable)) {
        pending_vars(to$variable)
        shiny::updateCheckboxGroupInput(session, "err_vars", selected = to$variable)
      }
      bslib::nav_select("nav", "errors")
    }
    shiny::observeEvent(input$show_errors, show_errors())

    # --- the errors' controls follow the model and the quantity ---------------

    pending_vars <- shiny::reactiveVal(NULL)
    shiny::observe({
      ad <- current()$adequacy
      element <- input$err_element
      if (is.null(ad) || is.null(ad$errors)) return()
      rows <- unique(ad$errors$Row[ad$errors$Element == element])
      selected <- shiny::isolate(pending_vars()) %||% rows
      shiny::updateCheckboxGroupInput(session, "err_vars", choices = rows,
        selected = intersect(selected, rows))
      pending_vars(NULL)
      shiny::updateSelectInput(session, "err_latent",
        choices = unique(ad$errors$Row[ad$errors$Element == "etaprior"]))
    })

    shiny::observe({
      families <- ctgui_explore_score_families(current()$score)
      shiny::updateSelectInput(session, "score_family", choices = c("All" = "all", families),
        selected = shiny::isolate(if (isTRUE(input$score_family %in% families))
          input$score_family else "all"))
    })

    # --- jobs --------------------------------------------------------------------

    start_job <- function(kind, name, args) {
      if (!is.null(job$job)) {
        shiny::showNotification("A job is running: wait for it, or stop it.", type = "warning")
        return(invisible(FALSE))
      }
      log <- ctgui_fit_log_path()
      job$job <- ctgui_background_start(worker, ctgui_ctsem_worker,
        list(name = name, args = args), log)
      job$kind <- kind; job$model <- index(); job$log <- log; job$offset <- 0
      job$state <- ctgui_fit_log_state(); job$started <- Sys.time(); job$error <- NULL
      invisible(TRUE)
    }
    with_fit <- function(need_julia = FALSE) {
      fit <- current()$fit
      if (is.null(fit)) {
        shiny::showNotification("This model has results but no fit to run on.", type = "error")
        return(NULL)
      }
      if (need_julia && !inherits(fit, "ctJuliaFit")) {
        shiny::showNotification("This needs a fit from backend = 'julia'.", type = "error")
        return(NULL)
      }
      fit
    }
    covariates <- function() ctgui_explore_available_covariates(current()$covariates,
      current()$fit)

    shiny::observeEvent(input$run_adequacy, {
      fit <- with_fit()
      if (!is.null(fit)) start_job("adequacy", "ctFitAdequacy", c(list(fit = fit,
        cores = input$cores), if (!is.null(covariates())) list(covariates = covariates())))
    })
    shiny::observeEvent(input$run_score, {
      fit <- with_fit(TRUE)
      if (!is.null(fit)) start_job("score", "ctScoreTest", c(list(fit = fit,
        cores = input$cores, verbose = FALSE),
        if (!is.null(covariates())) list(covariates = covariates())))
    })
    shiny::observeEvent(input$run_proposals, {
      fit <- with_fit(TRUE)
      e <- current()
      if (!is.null(fit)) start_job("proposals", "ctModelImproveProposals", c(list(fit = fit,
        score = e$score, adequacy = e$adequacy, cores = input$cores),
        if (!is.null(covariates())) list(covariates = covariates())))
    })
    shiny::observeEvent(input$try, {
      fit <- with_fit(TRUE)
      pr <- current()$proposals
      pick <- match(input$pick, pr$change)
      if (is.null(fit) || !length(pick)) {
        if (!length(pick)) shiny::showNotification("Select a change first.", type = "warning")
        return()
      }
      start_job("try", "ctModelImprove", c(list(fit = fit, changes = pr[pick, ],
        maxsteps = 1L, prune = FALSE, adequacy = FALSE, cores = input$cores, verbose = TRUE),
        if (!is.null(covariates())) list(covariates = covariates())))
    })
    shiny::observeEvent(input$stop_job, {
      if (!is.null(job$job)) ctgui_job_cancel(job$job)
    })

    shiny::observe({
      j <- job$job
      if (is.null(j)) return()
      shiny::invalidateLater(1000)
      running <- ctgui_job_running(j)
      read <- ctgui_fit_log_read(shiny::isolate(job$log), shiny::isolate(job$offset))
      if (nzchar(read$text)) {
        job$state <- ctgui_fit_log_append(shiny::isolate(job$state), read$text)
        job$offset <- read$offset
      }
      if (running) return()
      outcome <- ctgui_job_collect(j)
      kind <- shiny::isolate(job$kind)
      i <- shiny::isolate(job$model)
      job$job <- NULL
      unlink(shiny::isolate(job$log))
      if (!identical(outcome$status, "value")) {
        job$error <- if (identical(outcome$status, "cancelled")) "Stopped." else
          conditionMessage(outcome$error)
        return()
      }
      ctgui_explore_store(kind, outcome$value, i, models, set_entry, tried)
    })

    output$job_status <- shiny::renderUI({
      lines <- utils::tail(ctgui_fit_log_lines(job$state), 6)
      if (!is.null(job$job)) {
        shiny::tags$div(class = "mt-3",
          shiny::tags$p(class = "small", shiny::tags$strong("Running: "), job$kind, " (",
            format(round(as.numeric(difftime(Sys.time(), job$started, units = "mins")), 1)),
            " min)"),
          if (length(lines)) shiny::tags$pre(class = "small", paste(lines, collapse = "\n")),
          shiny::actionButton("stop_job", "Stop", class = "btn-sm btn-outline-danger"))
      } else if (!is.null(job$error)) {
        shiny::tags$p(class = "small text-danger mt-3", job$error)
      }
    })

    # --- changes ---------------------------------------------------------------

    shiny::observe({
      pr <- current()$proposals
      labels <- if (is.null(pr)) character() else pr$change
      names <- if (is.null(pr)) character() else
        sprintf("%s  [%s, p %s]", pr$change, pr$family, format(signif(pr$p, 2)))
      shiny::updateCheckboxGroupInput(session, "pick", choiceNames = as.list(names),
        choiceValues = as.list(labels), selected = character())
    })
    output$tried_table <- shiny::renderUI({
      d <- tried()
      if (is.null(d)) return(shiny::tags$p(class = "text-muted small", "None yet."))
      ctgui_explore_tables_html(list(Refits = d))
    })

    # --- report ----------------------------------------------------------------

    output$report_cards <- shiny::renderUI({
      cs <- cards()
      if (!length(cs)) return(bslib::card(shiny::tags$p(class = "text-muted",
        "Nothing yet: add views with their 'Add to report' links.")))
      shiny::tagList(lapply(seq_along(cs), function(k) {
        card <- cs[[k]]
        act <- function(action, label) shiny::tags$button(type = "button",
          class = "btn btn-sm btn-outline-secondary ms-1", label,
          onclick = sprintf(
            "Shiny.setInputValue('report_action', {action: '%s', id: '%s'}, {priority: 'event'})",
            action, card$id))
        bslib::card(
          bslib::card_header(class = "d-flex justify-content-between align-items-center",
            shiny::tags$span(paste0(k, ". ", card$view$title)),
            shiny::tags$span(if (k > 1) act("up", "Up"), act("remove", "Remove"))),
          shiny::tags$p(class = "small text-muted", paste0("Model: ", card$model, ". ",
            card$view$caption)),
          shiny::textAreaInput(paste0("note_", card$id), "Note", width = "100%",
            value = shiny::isolate(input[[paste0("note_", card$id)]]) %||% ""))
      }))
    })
    shiny::observeEvent(input$report_action, {
      a <- input$report_action
      cs <- cards()
      k <- which(vapply(cs, `[[`, "", "id") == a$id)
      if (!length(k)) return()
      if (identical(a$action, "remove")) cs <- cs[-k]
      if (identical(a$action, "up") && k > 1) cs[c(k - 1, k)] <- cs[c(k, k - 1)]
      cards(cs)
    })
    output$report_download <- shiny::downloadHandler(
      filename = function() paste0(gsub("[^A-Za-z0-9_-]+", "-",
        trimws(input$report_title %||% "report")), ".html"),
      content = function(file) {
        cs <- cards()
        notes <- stats::setNames(lapply(cs, function(card) input[[paste0("note_", card$id)]]),
          vapply(cs, `[[`, "", "id"))
        writeLines(ctgui_explore_report_html(cs, notes, input$report_title %||% "Diagnostics"),
          file, useBytes = TRUE)
      })
  }
}

# A finished job's result, put where it belongs: on the model it was started
# for, or, for a change that improved the fit, as a new model.
ctgui_explore_store <- function(kind, value, i, models, set_entry, tried) {
  e <- models()[[i]]
  if (kind == "adequacy") {
    e$adequacy <- value
    # The fit with the data it generated, which the next check reuses.
    if (ctgui_explore_is_fit(value$fit)) e$fit <- value$fit
    e$notes <- character()
  }
  if (kind == "score") e$score <- value
  if (kind == "proposals") e$proposals <- value
  if (kind != "try") {
    set_entry(i, e)
    shiny::showNotification(paste("Finished:", kind), duration = 4)
    return(invisible())
  }
  h <- value$history
  h <- h[!is.na(h$round), intersect(c("change", "dloglik", "dpar", "criterion", "kept",
    "note"), names(h)), drop = FALSE]
  h <- cbind(from = e$label, h, stringsAsFactors = FALSE)
  tried(rbind(tried(), ctgui_explore_signif(h)))
  if (any(h$kept)) {
    new <- ctgui_explore_entry(list(fit = value$fit, covariates = e$covariates),
      label = paste0("Model ", length(models()) + 1L))
    new$change <- paste(h$change[h$kept], collapse = "; ")
    models(c(models(), list(new)))
    shiny::showNotification(paste0("Kept: ", new$change, ". Now exploring ", new$label, "."),
      duration = 6)
  } else {
    shiny::showNotification("No change improved the fit.", duration = 6)
  }
  invisible()
}
