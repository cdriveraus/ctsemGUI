# The explorer: what it opens on, its views, the errors it plots, the report it
# writes, and the server's wiring -- on hand-built results of the shapes ctsem
# returns, so no fit and no Julia. The statistics and their plots are ctsem's,
# and tested there.

skip_if_not(exists("plot.ctFitAdequacy", envir = asNamespace("ctsem"), inherits = FALSE) &&
  "ctModelImproveProposals" %in% getNamespaceExports("ctsem"),
  "needs a ctsem with the diagnostics' plot methods and ctModelImproveProposals()")

ex <- function(name) getFromNamespace(name, "ctsemGUI")

.explore_results <- function() {
  set.seed(1)
  about <- function(n, variable = NA, with = NA, gap = NA, period = NA, covariate = NA)
    data.frame(variable = rep_len(as.character(variable), n), with = rep_len(as.character(with), n),
      gap = rep_len(as.character(gap), n), period = rep_len(as.numeric(period), n),
      covariate = rep_len(as.character(covariate), n), stringsAsFactors = FALSE)
  stat <- function(family, statistic, ab) data.frame(family = family, statistic = statistic,
    ab, observed = stats::rnorm(length(statistic), 0, 0.05),
    z = stats::rnorm(length(statistic)), p = stats::runif(length(statistic)),
    stringsAsFactors = FALSE)
  gaps <- c("<=1", "1-3", ">3")
  res <- stat("residuals", paste0("Y1~Y1 gap ", gaps), about(3, "Y1", "Y1", gaps))
  per <- stat("periodic", paste0(c("Y1", "latent eta1"), " period ", rep(c(12, 24), each = 2)),
    about(4, c("Y1", "latent eta1"), period = rep(c(12, 24), each = 2)))
  per$z[per$period == 24 & per$variable == "Y1"] <- 4
  dis <- stat("distribution", c("skew(Y1)", "distance"), about(2, c("Y1", NA)))
  # Two subjects, 30 rows each, every few hours.
  time <- rep(cumsum(c(0, rep(3, 29))), 2)
  subject <- factor(rep(c("a", "b"), each = 30))
  n <- length(time)
  errors <- rbind(
    data.frame(Subject = subject, Time = time, Element = "error", Row = "Y1",
      value = stats::rnorm(n), stringsAsFactors = FALSE),
    data.frame(Subject = subject, Time = time, Element = "update", Row = "eta1",
      value = stats::rnorm(n), stringsAsFactors = FALSE),
    data.frame(Subject = subject, Time = time, Element = "etaprior", Row = "eta1",
      value = seq_len(n), stringsAsFactors = FALSE))
  ad <- structure(list(
    families = data.frame(family = c("residuals", "periodic", "distribution"),
      statistics = c(3, 4, 2), worst = c("Y1~Y1 gap <=1", "Y1 period 24", "skew(Y1)"),
      worst_z = c(1, 4, 1.5), p = c(0.4, 0.0002, 0.2), p_adj = c(0.8, 0.0006, 0.4),
      stringsAsFactors = FALSE),
    statistics = rbind(res, per, dis),
    size = data.frame(family = "residuals", measure = "residual correlation, all gaps",
      estimate = 0.02, lower = 0, upper = 0.05, close = 0.05, p_close = 0.9,
      overall = TRUE),
    errors = errors, adequate = FALSE, close_fit = FALSE, alpha = 0.05, close = 0.05,
    projection = "derivative", nsamples = NA, fit = NULL), class = "ctFitAdequacy")
  st <- structure(list(
    heterogeneity = data.frame(parameter = c("drift_eta1", "mvarY1"), matrix = "DRIFT",
      z = c(3, 0.2), p = c(0.001, 0.4), p_adj = c(0.002, 0.4), sd = 0.1, sd_natural = 0.1),
    statedependence = list(terms = data.frame(term = "eta1*eta1", equation = "eta1",
      reads = "DRIFT[eta1,eta1] varies with eta1", LM = 2, p = 0.15, p_adj = 0.15),
      joint = data.frame(equation = c("eta1", "all"), LM = c(2, 2), df = 1, p = c(0.15, 0.15))),
    level = list(terms = data.frame(term = "drift_eta1 ~ mm1", parameter = "drift_eta1",
      level = "mm1", matrix = "DRIFT", LM = 7, p = 0.008, estimate = 0.3, se = 0.1,
      projected = TRUE, p_adj = 0.008),
      joint = data.frame(level = c("mm1", "all"), LM = 7, df = 1, p = 0.008)),
    info = list(route = "laplace", nsubjects = 2)), class = "ctScoreTest")
  imp <- structure(list(fit = NULL, history = data.frame(round = c(1, 1, NA),
    family = c("heterogeneity", "periodic", "prune"),
    change = c("drift_eta1 individually varying", "a cycle of period 24", "drop x"),
    screen_p = 0.01, dloglik = c(12, -1, NA), dpar = 1, criterion = 0.01,
    kept = c(TRUE, FALSE, FALSE), note = "", stringsAsFactors = FALSE),
    stopped = "adequate"), class = "ctModelImprove")
  pr <- structure(data.frame(change = c("drift_eta1 individually varying",
    "a cycle of period 24"), family = c("heterogeneity", "periodic"), p = c(0.002, 0.01),
    class = NA_character_, stringsAsFactors = FALSE), class = c("ctModelImproveProposals", "data.frame"))
  pr$proposal <- I(list(list(key = "het:drift_eta1"), list(key = "periodic:24")))
  list(adequacy = ad, score = st, improve = imp, proposals = pr)
}

test_that("the explorer opens on results, a search, or a checkpoint, and refuses the rest", {
  r <- .explore_results()
  e <- ex("ctgui_explore_entry")(r)
  expect_identical(e$label, "Model 1")
  expect_s3_class(e$adequacy, "ctFitAdequacy")
  expect_s3_class(e$score, "ctScoreTest")
  expect_null(e$fit)
  e <- ex("ctgui_explore_entry")(r$improve)
  expect_s3_class(e$improve, "ctModelImprove")
  # Adequacy made before the statistics said what they were about is not shown.
  old <- r$adequacy
  old$statistics <- old$statistics[, c("family", "statistic", "observed", "z", "p")]
  e <- ex("ctgui_explore_entry")(list(adequacy = old))
  expect_null(e$adequacy)
  expect_match(e$notes, "earlier ctsem")
  # A search still running, from its checkpoint.
  cp <- list(identity = list(), stage = list(round = 3L, searched = FALSE, pruned = FALSE),
    state = list(current = "fit", history = list(r$improve$history[1, ]), screens = list(),
      ad = NULL))
  e <- ex("ctgui_explore_entry")(cp)
  expect_match(e$improve$stopped, "3 round")
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path), add = TRUE)
  saveRDS(r, path)
  expect_s3_class(ex("ctgui_explore_entry")(path)$score, "ctScoreTest")
  expect_error(ex("ctgui_explore_entry")(1:3), "needs to be a fit")
})

test_that("covariates a model already has are left out of its checks", {
  covs <- data.frame(id = 1:3, z = 1:3, w = 3:1)
  available <- ex("ctgui_explore_available_covariates")
  fit <- list(modelbase = list(TIpredNames = "z", subjectIDname = "id"))
  expect_identical(names(available(covs, fit)), c("id", "w"))
  fit$modelbase$TIpredNames <- c("z", "w")
  expect_null(available(covs, fit))
  expect_identical(available(covs, NULL), covs)
})

test_that("each view gives a title, a caption, and its plot and tables", {
  e <- ex("ctgui_explore_entry")(.explore_results())
  view <- ex("ctgui_explore_view")
  for (v in list(view("families", e), view("family", e, list(family = "periodic")),
    view("score", e), view("score", e, list(family = "heterogeneity")),
    view("score", e, list(family = "level")),
    view("search", e), view("errors", e))) {
    expect_true(nzchar(v$title))
    expect_true(nzchar(v$caption))
    expect_s3_class(v$plot, "ggplot")
    expect_silent(ggplot2::ggplot_build(v$plot))
    expect_true(v$height >= 1.5 && v$height <= 14)
  }
  expect_match(view("families", e)$caption, "Misfit detected.*periodic")
  # The worst family by default; the statistics sorted by |z|, with only the
  # columns that say something.
  f <- view("family", e)
  expect_identical(f$params$family, NULL)
  expect_match(f$title, "periodic")
  expect_identical(names(f$tables$Statistics), c("statistic", "variable", "period",
    "observed", "z", "p"))
  expect_equal(f$tables$Statistics$z[1], 4)
  s <- view("score", e)$tables$Families
  expect_identical(s$indicated[s$family == "heterogeneity"], 1L)
  expect_identical(s$indicated[s$family == "level"], 1L)
  expect_identical(view("proposals", e)$tables$Changes$change[1],
    "drift_eta1 individually varying")
  # What has not been run says so.
  bare <- ex("ctgui_explore_entry")(list(score = e$score))
  expect_true(view("families", bare)$empty)
  expect_match(view("errors", bare)$caption, "not been run")
  expect_true(view("parameters", bare)$empty)
})

test_that("the errors are plotted against what was asked, and say which check covers them", {
  e <- ex("ctgui_explore_entry")(.explore_results())
  data <- ex("ctgui_explore_errors_data")
  d <- data(e$adequacy$errors, "error", "Y1", "clock", period = 24)
  expect_equal(d$x, d$Time %% 24)
  d <- data(e$adequacy$errors, "error", "Y1", "gap")
  expect_true(all(is.na(d$x[!duplicated(d$Subject)])))
  expect_equal(unique(d$x[!is.na(d$x)]), 3)
  # The predicted state of the same row: here the row's number.
  d <- data(e$adequacy$errors, "update", "eta1", "predicted", latent = "eta1")
  expect_equal(d$x, seq_len(nrow(d)))
  d <- data(e$adequacy$errors, "error", "Y1", "time", squared = TRUE)
  expect_equal(d$y, d$value^2)
  test <- ex("ctgui_explore_errors_test")
  expect_match(test(e, "error", "clock", FALSE), "periodic family.*p = 0.0002")
  expect_match(test(e, "error", "predicted", FALSE), "drift that depends on the state")
  expect_match(test(e, "error", "time", FALSE), "None of the checks")
  for (against in c("clock", "time", "gap", "predicted", "subject")) {
    v <- ex("ctgui_explore_view")("errors", e, list(against = against, squared = TRUE,
      points = TRUE, period = NA))
    expect_s3_class(v$plot, "ggplot")
    expect_silent(ggplot2::ggplot_build(v$plot))
  }
})

test_that("the report is one HTML file with the views as they were shown", {
  e <- ex("ctgui_explore_entry")(.explore_results())
  cards <- list(
    list(id = "c1", view = ex("ctgui_explore_view")("families", e), model = "Model 1"),
    list(id = "c2", view = ex("ctgui_explore_view")("proposals", e), model = "Model 1"))
  html <- ex("ctgui_explore_report_html")(cards, list(c1 = "Look at the cycle."), "Fisher")
  expect_match(html, "^<!DOCTYPE html>")
  expect_match(html, "<h1>Fisher</h1>")
  expect_identical(lengths(regmatches(html, gregexpr("data:image/png;base64,", html))), 1L)
  expect_match(html, "Look at the cycle.")
  expect_match(html, "drift_eta1 individually varying")
})

test_that("every family, test, view and link has its explanation", {
  help <- ex("ctgui_explore_help")()
  # Every family ctFitAdequacy() can run, including those run only when asked.
  families <- c(eval(formals(ctsem::ctFitAdequacy)$families), "scores", "lagged")
  expect_true(all(paste0("family_", families) %in% names(help)))
  expect_true(all(paste0("score_", eval(formals(ctsem::ctScoreTest)$tests)) %in% names(help)))
  expect_true(all(paste0("errors_", ex("ctgui_explore_against")) %in% names(help)))
  pages <- c("overview", "adequacy", "errors", "score", "changes", "search", "parameters",
    "report")
  targets <- unlist(c(lapply(help, function(h) vapply(h$nxt, `[`, "", 2)),
    lapply(help$workflow$steps, `[`, 2)))
  expect_true(all(sub(":.*$", "", targets) %in% pages))
  against <- sub("^errors:([^:]*).*$", "\\1", grep("^errors:", targets, value = TRUE))
  expect_true(all(against %in% c("family", ex("ctgui_explore_against"))))
  full <- as.character(ex("ctgui_explore_help_ui")("family_periodic", TRUE))
  brief <- as.character(ex("ctgui_explore_help_ui")("family_periodic", FALSE))
  expect_match(full, "How to read it")
  expect_false(grepl("How to read it", brief))
  expect_match(brief, "cycle the model lacks")
})

test_that("a model with no checks run yet says so on every page", {
  e <- ex("ctgui_explore_entry")(list(score = .explore_results()$score))
  shiny::testServer(ex("ctgui_explore_server")(e), {
    session$flushReact()
    session$setInputs(model = "1", err_element = "error", err_against = "clock",
      score_family = "all")
    # An error in any observer ends the session.
    expect_false(session$isClosed())
    expect_match(output$workflow$html, "not run")
    expect_match(output$vb_adequacy$html, "Not run")
    expect_match(output$vb_changes$html, "Not looked for")
    expect_match(output$families_caption$html, "not been run")
    expect_match(output$score_title, "Score tests")
  })
})

test_that("the server shows the model's results, adds views to the report and writes it", {
  e <- ex("ctgui_explore_entry")(.explore_results())
  # The page builds before any result fills its choices.
  expect_s3_class(ex("ctgui_explore_ui")(e), "shiny.tag.list")
  shiny::testServer(ex("ctgui_explore_server")(e), {
    # Before the browser has sent any input.
    session$flushReact()
    session$setInputs(model = "1", family = "periodic", err_element = "error",
      err_against = "clock", err_period = 24, score_family = "all")
    expect_match(output$vb_adequacy$html, "Misfit detected")
    expect_match(output$vb_changes$html, "2 proposed")
    expect_false(session$isClosed())
    expect_identical(output$family_title, "Adequacy: periodic")
    expect_match(output$family_help$html, "How to read it")
    expect_match(output$family_help$html, "rhythm")
    expect_match(output$families_caption$html, "What remains")
    session$setInputs(explain = FALSE)
    expect_false(grepl("How to read it", output$family_help$html))
    session$setInputs(explain = TRUE)
    expect_match(output$families_tables$html, "residuals")
    session$setInputs(add_families = 1)
    session$setInputs(add_errors = 1)
    expect_length(cards(), 2L)
    session$setInputs(report_action = list(action = "up", id = cards()[[2]]$id))
    expect_identical(cards()[[1]]$view$view, "errors")
    session$setInputs(report_action = list(action = "remove", id = cards()[[1]]$id))
    expect_length(cards(), 1L)
    session$setInputs(report_title = "My report")
    path <- output$report_download
    expect_match(paste(readLines(path, warn = FALSE), collapse = "\n"), "<h1>My report</h1>")
    # The model has no fit, so nothing can run on it.
    session$setInputs(run_score = 1)
    expect_null(job$job)
  })
})
