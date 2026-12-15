# The diagnostics explorer ----------------------------------------------------

# A page of its own for what a fit's checks say: the adequacy families, the
# score tests, the changes they propose, a search's path, and the errors
# behind them, with a report of the views chosen. It opens on a fit or on
# results already computed, and leaves the model builder alone: the two can
# share a page later. Everything statistical is ctsem's -- the tests, their
# plots, the proposals -- and this file arranges it.

# What the explorer holds for one model: the fit and whatever has been
# computed on it. A bundle is the list of these that `x` can be.
ctgui_explore_fields <- c("fit", "improve", "adequacy", "score", "proposals", "covariates")

#' Explore a fit's diagnostics
#'
#' Opens the diagnostics of a fit in a page of their own: the adequacy checks
#' by family, the score tests, the changes they propose, a model improvement
#' search, and the prediction errors and latent updates the checks rest on,
#' against time of day, time, gap, predicted state or subject. Checks not yet
#' run can be run from the page, in a background process; a proposed change
#' can be refitted and, if it improves the fit, explored as the next model.
#' Any view can be added to a report, written as one HTML file.
#'
#' @param x A fit from `ctsem::ctFit()`, a `ctModelImprove()` result, a
#'   `ctFitAdequacy()` result, a list holding any of `fit`, `improve`,
#'   `adequacy`, `score`, `proposals` and `covariates` (subject-level
#'   covariates, as for `ctModelImprove()`), a search's checkpoint file, or
#'   the path to an `.rds` file of any of these.
#' @param launch.browser Passed to `shiny::runApp()`.
#' @param ... Passed to `shiny::runApp()`.
#' @return Called for the app.
#' @export
#' @examples
#' \dontrun{
#' fit <- ctsem::ctFit(data, model, backend = "julia")
#' ctgui_explore(fit)
#' ctgui_explore("search.rds")
#' }
ctgui_explore <- function(x, launch.browser = interactive(), ...) {
  shiny::runApp(ctgui_explore_app(x), launch.browser = launch.browser, ...)
}

#' The explorer as a Shiny app object
#'
#' @param x As for `ctgui_explore()`.
#' @return A `shiny.appobj`.
#' @keywords internal
ctgui_explore_app <- function(x) {
  if (!requireNamespace("ctsem", quietly = TRUE) ||
      utils::packageVersion("ctsem") < "4.0.0" ||
      !"ctModelImproveProposals" %in% getNamespaceExports("ctsem")) {
    stop("The explorer needs ctsem 4.0 or later, with ctModelImproveProposals().",
      call. = FALSE)
  }
  entry <- ctgui_explore_entry(x)
  shiny::shinyApp(ctgui_explore_ui(entry), ctgui_explore_server(entry))
}

# One model's entry, from whatever `x` is. Results made by a ctsem older than
# this explorer's views are dropped with a note, rather than failing on the
# page that shows them.
ctgui_explore_entry <- function(x, label = "Model 1") {
  if (is.character(x) && length(x) == 1L) {
    if (!file.exists(x)) stop("No file ", x, ".", call. = FALSE)
    x <- readRDS(x)
  }
  entry <- stats::setNames(vector("list", length(ctgui_explore_fields)), ctgui_explore_fields)
  if (ctgui_explore_is_fit(x)) {
    entry$fit <- x
  } else if (inherits(x, "ctModelImprove")) {
    entry$improve <- x
  } else if (inherits(x, "ctFitAdequacy")) {
    entry$adequacy <- x
  } else if (is.list(x) && is.list(x$state) && !is.null(x$state$current)) {
    entry$improve <- ctgui_explore_from_checkpoint(x)
  } else if (is.list(x) && any(names(x) %in% ctgui_explore_fields)) {
    take <- intersect(names(x), ctgui_explore_fields)
    entry[take] <- x[take]
  } else {
    stop("x needs to be a fit, a ctModelImprove() or ctFitAdequacy() result, a ",
      "search's checkpoint, or a list of these.", call. = FALSE)
  }
  if (is.null(entry$fit) && !is.null(entry$improve)) entry$fit <- entry$improve$fit
  if (is.null(entry$adequacy) && !is.null(entry$improve)) entry$adequacy <- entry$improve$adequacy
  if (is.null(entry$fit) && !is.null(entry$adequacy) && ctgui_explore_is_fit(entry$adequacy$fit)) {
    entry$fit <- entry$adequacy$fit
  }
  entry$notes <- character()
  if (!is.null(entry$adequacy) && !"variable" %in% names(entry$adequacy$statistics)) {
    entry$notes <- c(entry$notes, paste("The adequacy checks were made by an earlier ctsem",
      "and are not shown; run them again."))
    entry$adequacy <- NULL
  }
  entry$label <- label
  entry$change <- NA_character_
  entry
}

ctgui_explore_is_fit <- function(x) inherits(x, c("ctJuliaFit", "ctStanFit"))

# The covariates a model can still take. ctsem's checks refuse one the model
# already has as a time independent predictor -- as a kept covariate change
# makes it -- and ctModelImprove() leaves those out of its own screens.
ctgui_explore_available_covariates <- function(covariates, fit) {
  if (is.null(covariates) || is.null(fit)) return(covariates)
  model <- ctgui_ctsem_fit_model(fit)
  keep <- setdiff(names(covariates), model$TIpredNames)
  ids <- intersect(c(model$subjectIDname, "id"), keep)
  if (!length(ids) || length(setdiff(keep, ids)) < 1L) return(NULL)
  covariates[, keep, drop = FALSE]
}

# A search still running, from its checkpoint: what it has kept so far, and
# its history, in the shape of a finished search's result.
ctgui_explore_from_checkpoint <- function(x) {
  st <- x$state
  history <- if (length(st$history)) do.call(rbind, st$history) else data.frame()
  stage <- x$stage
  structure(list(fit = st$current, history = history, screens = st$screens,
    adequacy = st$ad, stopped = if (isTRUE(stage$pruned)) "pruned (from a checkpoint)" else
      if (isTRUE(stage$searched)) "searched (from a checkpoint)" else
        paste0("running: ", stage$round, " round(s) saved")),
    class = "ctModelImprove")
}

# The model's headline numbers, for the context bar.
ctgui_explore_fit_summary <- function(fit) {
  if (is.null(fit)) return(list(text = "No fit: results only."))
  ll <- tryCatch(stats::logLik(fit), error = function(e) NULL)
  route <- tryCatch(fit$args$resolved$intoverpop, error = function(e) NULL)
  backend <- if (inherits(fit, "ctJuliaFit")) "julia" else "stan"
  list(text = paste0(
    if (!is.null(ll)) paste0("Log likelihood ", format(signif(as.numeric(ll), 7)),
      ", ", attr(ll, "df"), " parameters. ") else "",
    "Backend ", backend, if (length(route) && !is.null(route)) paste0(", ", route), "."),
    julia = identical(backend, "julia"))
}
