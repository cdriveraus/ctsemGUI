test_that("uncertainty choices keep importance sampling unambiguous", {
  choices <- unname(ctgui_uncertainty_method_choices())
  expect_true(all(c("hessian", "is", "bootstrap", "fullbootstrap", "sandwich", "opg") %in% choices))
  # Only what the installed ctsem accepts: 'surrogate' on 3.11, 'checked' on 4.0.
  accepted <- eval(formals(ctsem::ctOptimUncertainty)$uncertainty)
  expect_true(all(choices %in% accepted))
  expect_equal("checked" %in% choices, "checked" %in% accepted)
  expect_equal("surrogate" %in% choices, "surrogate" %in% accepted)
  expect_equal(unname(ctgui_uncertainty_draw_choices("is")), "imis")
  expect_equal(unname(ctgui_uncertainty_draw_choices("checked")), "imis")
  expect_true("empirical" %in% unname(ctgui_uncertainty_draw_choices("bootstrap")))
  expect_false("empirical" %in% unname(ctgui_uncertainty_draw_choices("hessian")))
  expect_equal(ctgui_uncertainty_default_draws("is"), "imis")
  expect_equal(ctgui_uncertainty_default_draws("hessian"), "auto")
})

test_that("uncertainty control normalizes optional values and fit control", {
  # Blank fields are left to ctsem's defaults, which depend on the method.
  expect_length(ctgui_uncertainty_control(), 0L)
  control <- ctgui_uncertainty_control(is_ess = "", imis_max_iter = NA, is_itersize = "250")
  expect_null(control$isESS)
  expect_null(control$imisMaxIter)
  expect_identical(control$isitersize, 250L)
  optimcontrol <- ctgui_uncertainty_optimcontrol("is", "normal", finishsamples = 25, control = control)
  expect_equal(optimcontrol$uncertainty, "is")
  expect_equal(optimcontrol$uncertaintyDraws, "imis")
  expect_equal(optimcontrol$finishsamples, 25L)
  merged <- ctgui_uncertainty_merge_optimcontrol(optimcontrol, list(finishsamples = 40L))
  expect_equal(merged$finishsamples, 40L)
})

test_that("uncertainty summary exposes stored diagnostics", {
  fit <- list(stanfit = list(
    rawposterior = matrix(0, nrow = 12, ncol = 2),
    uncertainty = list(
      method = "is", draws = "imis",
      details = list(
        importance_sampling = list(ess = 8.5, df_used = 4),
        proposal_covariance = list(method = "ridge_info", infoRidgeApplied = TRUE)
      )
    )
  ))
  summary <- ctgui_uncertainty_summary(fit)
  expect_match(summary, "Method: is", fixed = TRUE)
  expect_match(summary, "Approximate draws: 12", fixed = TRUE)
  expect_match(summary, "ESS: 8.5")
  expect_match(summary, "ridge", fixed = TRUE)
})
