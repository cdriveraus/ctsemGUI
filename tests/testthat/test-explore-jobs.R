# The explorer's jobs on a real fit: checks run in the session's background
# process and land on the model they were started for, and a change kept
# from the Changes page becomes a model of its own. Needs Julia, and a
# ctsem with ctModelImproveProposals(); a few minutes.

skip_on_cran()
skip_if_not("ctModelImproveProposals" %in% getNamespaceExports("ctsem"),
  "needs a ctsem with ctModelImproveProposals()")
skip_if_not(isTRUE(tryCatch(ctsem::ctJuliaStatus()$available, error = function(e) FALSE)),
  "needs Julia")

test_that("checks and a refit run in the background and land where they belong", {
  # Subjects' means follow z, which the model does not have.
  set.seed(5)
  nsub <- 60L; nobs <- 15L
  z <- stats::rnorm(nsub)
  d <- do.call(rbind, lapply(seq_len(nsub), function(i) {
    times <- cumsum(c(0, stats::rexp(nobs - 1L, 1)))
    x <- numeric(nobs)
    x[1] <- stats::rnorm(1, 0, 0.8)
    for (t in 2:nobs) {
      dt <- times[t] - times[t - 1]
      x[t] <- exp(-0.5 * dt) * x[t - 1] + stats::rnorm(1, 0, 0.8 * sqrt(1 - exp(-dt)))
    }
    data.frame(id = i, time = times, Y1 = x + 0.8 * z[i] + stats::rnorm(1, 0, 0.3) +
      stats::rnorm(nobs, 0, 0.5), z = z[i])
  }))
  model <- suppressMessages(ctsem::ctModel(type = "ct", manifestNames = "Y1",
    latentNames = "eta1", LAMBDA = matrix(1)))
  fit <- suppressMessages(ctsem::ctFit(d[, c("id", "time", "Y1")], model,
    backend = "julia", cores = 1, verbose = 0))
  e <- ctgui_explore_entry(list(fit = fit, covariates = unique(d[, c("id", "z")])))
  shiny::testServer(ctgui_explore_server(e), {
    session$setInputs(model = "1", cores = 1, err_element = "error",
      err_against = "clock", score_family = "all")
    run <- function(button) {
      do.call(session$setInputs, stats::setNames(list(1), button))
      waited <- 0
      while (!is.null(job$job) && waited < 900) {
        Sys.sleep(1)
        waited <- waited + 1
        session$elapse(1000)
      }
      expect_null(job$error)
    }
    run("run_score")
    expect_s3_class(models()[[1]]$score, "ctScoreTest")
    run("run_proposals")
    pr <- models()[[1]]$proposals
    expect_s3_class(pr, "ctModelImproveProposals")
    zchange <- pr$change[startsWith(pr$change, "z ")]
    expect_length(zchange, 1L)
    session$setInputs(pick = zchange)
    run("try")
    expect_length(models(), 2L)
    expect_identical(models()[[2]]$change, zchange)
    expect_true(tried()$kept[1])
    expect_gt(as.numeric(stats::logLik(models()[[2]]$fit)), as.numeric(stats::logLik(fit)))
    # A check started on the second model lands there, not on the first.
    session$setInputs(model = "2")
    run("run_adequacy")
    expect_s3_class(models()[[2]]$adequacy, "ctFitAdequacy")
    expect_null(models()[[1]]$adequacy)
  })
})
