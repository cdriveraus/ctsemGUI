test_that("ctgui_spec creates a valid default specification", {
  spec <- ctgui_spec(
    latent_names = c("eta1", "eta2"),
    manifest_names = c("Y1", "Y2")
  )

  expect_s3_class(spec, "ctsemgui_spec")
  expect_equal(ctgui_matrix_names(spec), c(
    "LAMBDA", "T0VAR", "T0MEANS", "MANIFESTMEANS",
    "MANIFESTVAR", "DRIFT", "CINT", "DIFFUSION"
  ))

  validation <- ctgui_validate(spec)
  expect_false(any(validation$severity == "error"))
})

test_that("matrix cell edits support labels and fixed values", {
  spec <- ctgui_spec(
    latent_names = c("eta1", "eta2"),
    manifest_names = c("Y1", "Y2")
  )

  spec <- ctgui_set_matrix_value(spec, "DRIFT", "eta1", "eta2", label = "cross12")
  spec <- ctgui_set_matrix_value(spec, "DRIFT", "eta2", "eta1", value = -0.2)

  drift <- ctgui_matrix(spec, "DRIFT")
  expect_equal(drift["eta1", "eta2"], "cross12")
  expect_equal(drift["eta2", "eta1"], "-0.2")
})

test_that("code export includes ctsem model construction", {
  spec <- ctgui_spec(latent_names = "eta1", manifest_names = "Y1")
  code <- ctgui_export_code(spec)

  expect_match(code, "ctsem::ctModel", fixed = TRUE)
  expect_match(code, "silent = TRUE", fixed = TRUE)
  expect_match(code, "LAMBDA", fixed = TRUE)
  expect_match(code, "DRIFT", fixed = TRUE)
})

test_that("core ctModel arguments survive spec creation and export", {
  spec <- ctgui_spec(
    latent_names = c("eta1", "eta2"),
    manifest_names = c("Y1", "Y2"),
    type = "dt",
    Tpoints = 5,
    manifest_type = c(0, 0),
    tdpred_names = "event",
    tipredDefault = FALSE
  )

  expect_equal(spec$type, "dt")
  expect_equal(spec$Tpoints, 5)
  expect_equal(spec$manifest_type, c(0, 0))
  expect_false(spec$tipredDefault)
  expect_false(any(ctgui_validate(spec)$severity == "error"))

  code <- ctgui_export_code(spec)
  expect_match(code, "Tpoints = 5", fixed = TRUE)
  expect_match(code, "manifesttype = c(0, 0)", fixed = TRUE)
  expect_match(code, "TDpredNames = \"event\"", fixed = TRUE)
  expect_match(code, "tipredDefault = FALSE", fixed = TRUE)
})

test_that("conversion to ctsem is available when ctsem is installed", {
  skip_if_not_installed("ctsem")

  spec <- ctgui_spec(latent_names = "eta1", manifest_names = "Y1")
  model <- ctgui_to_ctsem_model(spec)

  expect_true(inherits(model, "ctStanModel") || inherits(model, "ctsemInit"))
})

test_that("GUI ctModel construction is always silent", {
  skip_if_not_installed("ctsem")
  spec <- ctgui_spec(latent_names = "eta", manifest_names = "y")
  expect_silent(ctgui_to_ctsem_model(spec, silent = FALSE))
})

test_that("exported matrix code preserves matrix positions", {
  skip_if_not_installed("ctsem")

  spec <- ctgui_spec(
    latent_names = c("eta1", "eta2"),
    manifest_names = c("Y1", "Y2")
  )
  spec <- ctgui_set_matrix_value(spec, "DRIFT", "eta1", "eta2", label = "cross12")

  env <- new.env(parent = globalenv())
  suppressWarnings(eval(parse(text = ctgui_export_code(spec)), envir = env))
  drift <- ctsem::ctModelMatrices(env$model)$DRIFT

  expect_equal(drift[1, 2], "cross12")
})

test_that("whole matrix edits and generated data work", {
  skip_if_not_installed("ctsem")

  spec <- ctgui_spec(latent_names = "eta1", manifest_names = "Y1")
  spec <- ctgui_set_matrix_value(spec, "DRIFT", 1, 1, value = -0.3)

  expect_equal(as.numeric(ctgui_matrix(spec, "DRIFT")[1, 1]), -0.3)

  data <- ctgui_generate_data(spec, n.subjects = 2, Tpoints = 4)
  expect_s3_class(data, "data.frame")
  expect_equal(nrow(data), 8)
  expect_true(all(c("id", "time", "Y1") %in% names(data)))
})

test_that("latex equations are produced from ctsem", {
  skip_if_not_installed("ctsem")

  spec <- ctgui_spec(latent_names = "eta1", manifest_names = "Y1")
  latex <- ctgui_latex(spec)

  expect_type(latex, "character")
  expect_match(latex, "DRIFT", fixed = TRUE)
})

test_that("annotated TI parameter settings survive matrix round trips", {
  skip_if_not_installed("ctsem")

  spec <- ctgui_spec(
    latent_names = "eta", manifest_names = "Y",
    tipred_names = c("age", "group"), tipredDefault = FALSE
  )
  spec <- ctgui_set_matrix_value(spec, "DRIFT", "eta", "eta", label = "auto_eta||TRUE||age")
  expect_equal(ctgui_matrix(spec, "DRIFT")[1, 1], "auto_eta")
  model <- ctgui_to_ctsem_model(spec)
  drift <- model$pars[model$pars$matrix == "DRIFT", , drop = FALSE]
  expect_equal(as.character(drift$param[1]), "auto_eta")
  expect_true(isTRUE(drift$indvarying[1]))
  # Not isTRUE(): ctsem 3.11 holds a logical here, 3.12 a character spec that
  # can also say "fixed at 4.3" or name the effect. isTRUE() reads every one
  # of the latter as no effect, which is how this read as a failure rather
  # than as the version difference it is.
  expect_true(ctgui_tipred_effect_active(drift$age_effect[1]))
  expect_false(ctgui_tipred_effect_active(drift$group_effect[1]))

  restored <- ctgui_spec_from_model(model)
  metadata <- restored$parameter_metadata[restored$parameter_metadata$matrix == "DRIFT", , drop = FALSE]
  # The GUI's own metadata is a logical either way, because reading the
  # column is where the four states are resolved.
  expect_true(isTRUE(metadata$age_effect[1]))
  expect_false(isTRUE(metadata$group_effect[1]))
})

test_that("a named or fixed TI effect is neither dropped nor silently rewritten", {
  skip_if_not_installed("ctsem")
  # ctsem 3.12 lets an effect be fixed to a value, or named so that other
  # parameters can be constrained to the same one. as.logical() read both as
  # NA, and every caller downstream reads NA as "no effect", so loading such a
  # model lost the effect without saying anything.
  ctgui_tipred_effect_active <- getFromNamespace("ctgui_tipred_effect_active", "ctsemGUI")
  ctgui_tipred_effect_is_plain <- getFromNamespace("ctgui_tipred_effect_is_plain", "ctsemGUI")

  spec_column <- c("FALSE", "TRUE", "4.3", "myeffect", "0", "", NA)
  expect_equal(ctgui_tipred_effect_active(spec_column),
    c(FALSE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(ctgui_tipred_effect_is_plain(spec_column),
    c(TRUE, TRUE, FALSE, FALSE, FALSE, TRUE, TRUE))

  # ctsem 3.11 holds a logical, and it means exactly what it says.
  expect_equal(ctgui_tipred_effect_active(c(TRUE, FALSE, NA)), c(TRUE, FALSE, FALSE))
  expect_true(all(ctgui_tipred_effect_is_plain(c(TRUE, FALSE, NA))))

  # And what it cannot write back, it says so about rather than doing quietly.
  spec <- suppressWarnings(ctgui_spec(
    latent_names = "eta", manifest_names = "Y",
    tipred_names = "age", tipredDefault = FALSE
  ))
  spec <- ctgui_set_matrix_value(spec, "DRIFT", "eta", "eta",
    label = "auto_eta||TRUE||age")
  model <- suppressWarnings(suppressMessages(ctgui_to_ctsem_model(spec)))
  restored <- ctgui_spec_from_model(model)
  if (is.character(restored$pars$age_effect)) {
    restored$pars$age_effect[restored$pars$matrix == "DRIFT"] <- "shared_age"
    warnings <- suppressWarnings(ctgui_validate(restored))
    warnings <- warnings[warnings$severity == "warning", , drop = FALSE]
    expect_match(paste(warnings$message, collapse = " "), "shared_age", fixed = TRUE)
    expect_match(paste(warnings$message, collapse = " "), "ordinary free one",
      fixed = TRUE)
  }
})

test_that("expression-valued matrix cells never serialize compact metadata", {
  spec <- ctgui_spec(latent_names = "eta", manifest_names = "y", tipred_names = "group")
  spec$matrices$DRIFT["eta", "eta"] <- "d1+m1*eta"
  spec <- ctgui_refresh_parameter_metadata(spec)
  spec <- ctgui_set_parameter_metadata(
    spec, "DRIFT", "eta", "eta", transform = "exp(param)",
    indvarying = TRUE, sdscale = 0.5, tipred_effects = "group",
    extra_pars = "d1, m1", sync = FALSE
  )

  exported <- ctgui_matrices_with_metadata(spec)
  expect_true(ctgui_parameter_is_expression(spec$matrices$DRIFT["eta", "eta"], "eta"))
  expect_identical(exported$DRIFT["eta", "eta"], "d1+m1*eta")
  expect_false(grepl("|", exported$DRIFT["eta", "eta"], fixed = TRUE))
  expect_setequal(as.character(spec$matrices$PARS[, 1L]), c("d1", "m1"))
})

test_that("expression detection identifies specifications requiring compilation", {
  spec <- ctgui_spec(latent_names = "eta", manifest_names = "y")
  expect_false(ctgui_spec_has_expressions(spec))

  spec <- ctgui_set_matrix_value(spec, "DRIFT", "eta", "eta", label = "d1 + m1 * eta")
  expect_true(ctgui_spec_has_expressions(spec))
})

test_that("the validation names TI predictors that moderate no parameter", {
  spec <- ctgui_spec(latent_names = "eta", manifest_names = "Y",
    tipred_names = c("age", "group"))
  expect_false(spec$tipredDefault)
  messages <- ctgui_validate(spec)
  expect_match(messages$message[messages$field == "tipredDefault"],
    "No parameter is moderated by age, group.", fixed = TRUE)

  # A predictor counts once a parameter takes its effect, or a cell reads it.
  spec <- ctgui_set_parameter_metadata(spec, "DRIFT", "eta", "eta", tipred_effects = "age")
  expect_equal(ctgui_unused_tipreds(spec), "group")
  spec <- ctgui_set_matrix_value(spec, "CINT", "eta", "CINT", label = "c1 * group")
  expect_equal(ctgui_unused_tipreds(spec), character())

  every <- ctgui_spec(latent_names = "eta", manifest_names = "Y",
    tipred_names = c("age", "group"), tipredDefault = TRUE)
  expect_false("tipredDefault" %in% ctgui_validate(every)$field)
})

test_that("parameter metadata retains all selected-cell settings", {
  spec <- ctgui_spec(
    latent_names = "eta", manifest_names = "Y",
    tipred_names = c("age", "group"), tipredDefault = FALSE
  )
  spec <- ctgui_set_matrix_value(spec, "DRIFT", "eta", "eta", label = "auto_eta")
  spec <- ctgui_set_parameter_metadata(
    spec, "DRIFT", "eta", "eta",
    transform = "exp(param)", indvarying = TRUE, sdscale = 0.75,
    tipred_effects = "age"
  )
  metadata <- spec$parameter_metadata[spec$parameter_metadata$matrix == "DRIFT", , drop = FALSE]

  expect_equal(metadata$transform[1], "exp(param)")
  expect_true(isTRUE(metadata$indvarying[1]))
  expect_equal(metadata$sdscale[1], 0.75)
  expect_true(isTRUE(metadata$age_effect[1]))
  expect_false(isTRUE(metadata$group_effect[1]))
})

test_that("a matrix the installed ctModel does not take is dropped, not passed", {
  skip_if_not_installed("ctsem")
  # ctModelMatrices() reports more matrices than ctModel() accepts back, and
  # which ones depends on the version: THRESHOLDS is derived, and ctsem 3.12
  # added RAWPOPVAR. A matrix the GUI never touches must not become an
  # "unused argument" error on a ctsem this GUI was not written against, so the
  # rule is asked of the loaded ctModel() rather than listed in the package.
  ctgui_ctmodel_args <- getFromNamespace("ctgui_ctmodel_args", "ctsemGUI")
  spec <- ctgui_spec(latent_names = "eta1", manifest_names = "y1")

  accepted <- names(formals(ctsem::ctModel))
  expect_true(all(names(ctgui_ctmodel_args(spec)) %in% accepted))

  # A matrix from a newer ctsem, reaching the spec through a loaded model.
  spec$matrices$NOTANARGUMENT <- matrix(0, 1L, 1L)
  args <- ctgui_ctmodel_args(spec)
  expect_false("NOTANARGUMENT" %in% names(args))
  expect_true(all(names(args) %in% accepted))
  expect_no_error(suppressWarnings(suppressMessages(ctgui_to_ctsem_model(spec))))
})

test_that("an editable matrix set never shows one ctModel cannot take back", {
  skip_if_not_installed("ctsem")
  ctgui_prepare_matrices <- getFromNamespace("ctgui_prepare_matrices", "ctsemGUI")
  prepared <- ctgui_prepare_matrices(
    list(LAMBDA = matrix(1, 1L, 1L), NOTANARGUMENT = matrix(0, 1L, 1L)),
    latent_names = "eta1", manifest_names = "y1", tdpred_names = character()
  )
  expect_false("NOTANARGUMENT" %in% names(prepared))
  expect_true("LAMBDA" %in% names(prepared))
})

test_that("a cell takes part in the model when it is a parameter or a non-zero value", {
  cell_active <- getFromNamespace("ctgui_cell_active", "ctsemGUI")
  expect_false(cell_active("0"))
  expect_true(cell_active("-0.2"))
  expect_true(cell_active("drift_a||TRUE|1|group"))
  expect_false(cell_active("   "))
})
