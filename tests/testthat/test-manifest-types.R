ctgui_manifest_type_catalog <- getFromNamespace("ctgui_manifest_type_catalog", "ctsemGUI")
ctgui_manifest_type_entry <- getFromNamespace("ctgui_manifest_type_entry", "ctsemGUI")
ctgui_manifest_type_choices <- getFromNamespace("ctgui_manifest_type_choices", "ctsemGUI")
ctgui_manifest_type_needs <- getFromNamespace("ctgui_manifest_type_needs", "ctsemGUI")
ctgui_normalize_measurement <- getFromNamespace("ctgui_normalize_measurement", "ctsemGUI")
ctgui_measurement_problems <- getFromNamespace("ctgui_measurement_problems", "ctsemGUI")
ctgui_measurement_backends <- getFromNamespace("ctgui_measurement_backends", "ctsemGUI")
ctgui_measurement_requires_julia <- getFromNamespace("ctgui_measurement_requires_julia", "ctsemGUI")
ctgui_measurement_backend_message <- getFromNamespace("ctgui_measurement_backend_message", "ctsemGUI")
ctgui_measurement_model_args <- getFromNamespace("ctgui_measurement_model_args", "ctsemGUI")
ctgui_measurement_summary <- getFromNamespace("ctgui_measurement_summary", "ctsemGUI")
ctgui_measurement_input_values <- getFromNamespace("ctgui_measurement_input_values", "ctsemGUI")
ctgui_respec_preserving <- getFromNamespace("ctgui_respec_preserving", "ctsemGUI")
ctgui_measurement_matrix_note <- getFromNamespace("ctgui_measurement_matrix_note", "ctsemGUI")
ctgui_manifest_type_available <- getFromNamespace("ctgui_manifest_type_available", "ctsemGUI")
ctgui_thresholds_editable <- getFromNamespace("ctgui_thresholds_editable", "ctsemGUI")
ctgui_threshold_inactive_cells <- getFromNamespace("ctgui_threshold_inactive_cells", "ctsemGUI")
ctgui_matrix_group_names <- getFromNamespace("ctgui_matrix_group_names", "ctsemGUI")
ctgui_generation_matrices <- getFromNamespace("ctgui_generation_matrices", "ctsemGUI")
ctgui_ctmodel_args <- getFromNamespace("ctgui_ctmodel_args", "ctsemGUI")
ctgui_commit_spec <- getFromNamespace("ctgui_commit_spec", "ctsemGUI")
ctgui_commit_result <- getFromNamespace("ctgui_commit_result", "ctsemGUI")

# ctModel()'s argument names in ctsem 3.11.1, verbatim, so what the tests
# simulate is the real signature rather than a guess at it. The three the
# 3.12 measurement models need -- ncategories, censormin, censormax -- are the
# ones absent here.
ctmodel_formals_3_11_1 <- c(
  "LAMBDA", "type", "n.manifest", "n.latent", "Tpoints", "manifestNames",
  "manifesttype", "latentNames", "id", "time", "silent", "T0VAR", "T0MEANS",
  "MANIFESTMEANS", "MANIFESTVAR", "DRIFT", "CINT", "DIFFUSION", "n.TDpred",
  "TDpredNames", "TDPREDEFFECT", "TDPREDMEANS", "TDPREDVAR", "n.TIpred",
  "TIpredNames", "tipredDefault", "PARS"
)

# Mocks the environment rather than the answer, so the availability rule is
# what gets tested rather than stubbed out.
local_ctsem_3_11 <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    ctgui_ctmodel_formals = function() ctmodel_formals_3_11_1,
    ctgui_ctsem_version = function() package_version("3.11.1"),
    .package = "ctsemGUI", .env = env
  )
}

local_ctsem_3_12 <- function(env = parent.frame()) {
  testthat::local_mocked_bindings(
    ctgui_ctmodel_formals = function() {
      c(ctmodel_formals_3_11_1, "ncategories", "censormin", "censormax")
    },
    ctgui_ctsem_version = function() package_version("3.12.0"),
    .package = "ctsemGUI", .env = env
  )
}

# Ordinal, count and censored measurement need ctsem 3.12. On 3.11 the types
# cannot be built at all, so these cases have nothing to assert; the refusal
# that replaces them is covered by its own test below.
skip_without_extended_measurement <- function() {
  testthat::skip_if_not(ctgui_manifest_type_available(2L),
    "installed ctsem has no ordinal, count or censored measurement")
}

# ctsem 4.0's ctModel() takes THRESHOLDS, and the GUI then edits it as a matrix.
skip_without_threshold_matrix <- function() {
  skip_without_extended_measurement()
  testthat::skip_if_not(ctgui_thresholds_editable(),
    "installed ctModel() has no THRESHOLDS argument")
}

quiet_types <- function(code) suppressWarnings(suppressMessages(force(code)))

ordinal_spec <- function() {
  quiet_types(ctgui_spec(
    latent_names = c("eta1", "eta2"),
    manifest_names = c("mood", "score"),
    manifest_type = c(2L, 4L), ncategories = c(5L, 0L),
    censormin = c(-Inf, 0), censormax = c(Inf, 20)
  ))
}

test_that("the catalog covers every type ctsem accepts", {
  values <- vapply(ctgui_manifest_type_catalog(), function(e) e$value, integer(1L))
  expect_equal(sort(values), 0:4)

  for (entry in ctgui_manifest_type_catalog()) {
    expect_true(nzchar(entry$label))
    expect_true(nzchar(entry$short))
    expect_true(nzchar(entry$detail))
    expect_true(entry$needs %in% c("none", "ncategories", "censor"))
    expect_true(length(entry$backends) > 0L)
  }
  expect_equal(unname(ctgui_manifest_type_choices()), 0:4)
})

test_that("only the types that use an extra argument ask for one", {
  # Asking for a category count on a continuous variable would be noise; not
  # asking on an ordinal one is a fit-time failure.
  expect_equal(ctgui_manifest_type_needs(0L), "none")
  expect_equal(ctgui_manifest_type_needs(1L), "none")
  expect_equal(ctgui_manifest_type_needs(2L), "ncategories")
  expect_equal(ctgui_manifest_type_needs(3L), "none")
  expect_equal(ctgui_manifest_type_needs(4L), "censor")
})

test_that("normalising keeps the vectors aligned and clears what is unused", {
  measurement <- ctgui_normalize_measurement(
    c("a", "b", "c"),
    manifest_type = c(2L, 4L, 0L),
    ncategories = c(5L, 9L, 7L),
    censormin = c(1, 0, 2), censormax = c(9, 20, 8)
  )
  expect_length(measurement$manifest_type, 3L)

  # A count belongs to the type that uses it. Left on a censored or continuous
  # variable it would be written into the model and quietly ignored there.
  expect_equal(measurement$ncategories, c(5L, 0L, 0L))
  expect_equal(measurement$censormin, c(-Inf, 0, -Inf))
  expect_equal(measurement$censormax, c(Inf, 20, Inf))

  # Short, absent or nonsense input still yields full-length vectors.
  short <- ctgui_normalize_measurement(c("a", "b"), manifest_type = 2L)
  expect_equal(short$manifest_type, c(2L, 0L))
  unknown <- ctgui_normalize_measurement("a", manifest_type = 99L)
  expect_equal(unknown$manifest_type, 0L)
  expect_equal(ctgui_normalize_measurement(character())$manifest_type, integer())
})

test_that("a type missing its argument is caught before ctsem sees it", {
  # These are the rules about which type needs which argument, so they hold
  # whatever ctsem is installed. Pinned, or on a ctsem that cannot fit these
  # types every case would also carry the version problem and count twice.
  local_ctsem_3_12()
  problems <- function(...) ctgui_measurement_problems(c("a", "b"), ...)

  # ctsem needs at least three categories; two is binary, not ordinal.
  expect_length(problems(c(2L, 0L), c(0L, 0L)), 1L)
  expect_length(problems(c(2L, 0L), c(2L, 0L)), 1L)
  expect_length(problems(c(2L, 0L), c(3L, 0L)), 0L)

  # Censored nowhere is just a Gaussian variable.
  expect_length(problems(c(4L, 0L)), 1L)
  expect_length(problems(c(4L, 0L), censormin = c(0, -Inf)), 0L)
  expect_length(problems(c(4L, 0L), censormax = c(9, Inf)), 0L)

  # A floor at or above the ceiling admits no observation at all.
  crossed <- problems(c(4L, 0L), censormin = c(9, -Inf), censormax = c(2, Inf))
  expect_length(crossed, 1L)
  expect_match(crossed[[1L]]$message, "no value", fixed = TRUE)

  expect_length(problems(c(0L, 1L)), 0L)
  expect_length(problems(c(3L, 3L)), 0L)
})

test_that("the engine a model needs follows from its measurement types", {
  # Non-Gaussian measurement is julia-only, with binary also available in stan.
  expect_setequal(ctgui_measurement_backends(c(0L, 1L)), c("julia", "stan"))
  expect_equal(ctgui_measurement_backends(2L), "julia")
  expect_equal(ctgui_measurement_backends(c(0L, 3L)), "julia")

  expect_false(ctgui_measurement_requires_julia(c(0L, 1L)))
  expect_true(ctgui_measurement_requires_julia(c(0L, 4L)))

  # The message names the variables responsible rather than leaving the user
  # to work out which one it means.
  message <- ctgui_measurement_backend_message(c("mood", "score"), c(2L, 0L))
  expect_match(message, "mood", fixed = TRUE)
  expect_false(grepl("score", message, fixed = TRUE))
  expect_equal(ctgui_measurement_backend_message(c("a", "b"), c(0L, 1L)), "")
})

test_that("ctModel is given the extra arguments only when a type uses them", {
  plain <- ctgui_measurement_model_args(ctgui_normalize_measurement(c("a", "b")))
  expect_equal(names(plain), "manifesttype")

  ordinal <- ctgui_measurement_model_args(ctgui_normalize_measurement(
    c("a", "b"), c(2L, 0L), c(4L, 0L)))
  expect_true("ncategories" %in% names(ordinal))
  expect_false("censormin" %in% names(ordinal))

  censored <- ctgui_measurement_model_args(ctgui_normalize_measurement(
    c("a", "b"), c(4L, 0L), censormax = c(9, Inf)))
  expect_true(all(c("censormin", "censormax") %in% names(censored)))
  expect_false("ncategories" %in% names(censored))
})

test_that("a specification carries its measurement model into ctsem", {
  skip_without_extended_measurement()
  skip_if_not_installed("ctsem")
  spec <- ordinal_spec()

  expect_equal(spec$manifest_type, c(2L, 4L))
  expect_equal(spec$ncategories, c(5L, 0L))
  expect_equal(spec$censormax, c(Inf, 20))

  model <- quiet_types(ctgui_to_ctsem_model(spec))
  expect_equal(as.integer(model$manifesttype), c(2L, 4L))
  expect_equal(as.integer(model$ncategories), c(5L, 0L))
  expect_equal(model$censormax, c(Inf, 20))
})

test_that("THRESHOLDS is an editable measurement matrix where ctModel() takes it", {
  skip_without_threshold_matrix()
  spec <- ordinal_spec()
  thresholds <- spec$matrices$THRESHOLDS
  expect_equal(dimnames(thresholds),
    list(c("mood", "score"), paste0("threshold", 1:4)))
  expect_equal(unname(thresholds["mood", ]),
    c("0", "threshold_mood_2", "threshold_mood_3", "threshold_mood_4"))
  expect_equal(unname(thresholds["score", ]), rep("0", 4L))
  expect_true("THRESHOLDS" %in% ctgui_matrix_group_names(spec, "Measurement"))
  # The censored variable's row is never read, so the editor disables it.
  expect_equal(ctgui_threshold_inactive_cells(spec, thresholds),
    rbind(rep(FALSE, 4L), rep(TRUE, 4L)))
  expect_no_error(quiet_types(ctgui_to_ctsem_model(spec)))
})

test_that("THRESHOLDS is not carried where ctModel() has no such argument", {
  skip_without_extended_measurement()
  skip_if_not_installed("ctsem")
  local_ctsem_3_12()
  spec <- ordinal_spec()
  expect_false("THRESHOLDS" %in% names(spec$matrices))
  expect_false("THRESHOLDS" %in% names(ctgui_ctmodel_args(spec)))
})

test_that("an incomplete choice is a draft rather than a crash", {
  skip_without_extended_measurement()
  skip_if_not_installed("ctsem")
  # Choosing Ordinal before typing a category count is an ordinary in-progress
  # state. Building the ctsem model would throw and take the session with it.
  spec <- quiet_types(ctgui_spec(
    latent_names = "eta1", manifest_names = "item",
    manifest_type = 2L, ncategories = 0L
  ))
  expect_s3_class(spec, "ctsemgui_spec")
  expect_equal(spec$source, "draft")

  validation <- quiet_types(ctgui_validate(spec))
  errors <- validation[validation$field == "manifesttype" & validation$severity == "error", ]
  expect_equal(nrow(errors), 1L)
  expect_match(errors$message[1L], "at least 3", fixed = TRUE)
})

test_that("an ordinal variable keeps its free manifest mean", {
  skip_without_extended_measurement()
  skip_if_not_installed("ctsem")
  # ctsem used to leave the first threshold free and warn that it and
  # MANIFESTMEANS both set the location. It now fixes the first threshold at
  # zero, so the ambiguity cannot be built and MANIFESTMEANS is where the
  # location belongs -- and, being the only one of the two that can vary by
  # person, it is what lets a random effect shift an indicator's categories
  # together. Warning about it here would talk the user out of that.
  spec <- quiet_types(ctgui_spec(
    latent_names = "eta1", manifest_names = "item",
    manifest_type = 2L, ncategories = 5L
  ))
  validation <- quiet_types(ctgui_validate(spec))
  combined <- paste(validation$message, collapse = " ")
  expect_false(grepl("not separately identified", combined, fixed = TRUE))
  expect_equal(nrow(validation[validation$severity == "error", , drop = FALSE]), 0L)

  # And ctsem really does fix the first one, which is what makes that safe.
  model <- quiet_types(ctgui_to_ctsem_model(spec))
  thresholds <- ctsem::ctModelMatrices(model)$THRESHOLDS
  expect_equal(ncol(thresholds), 4L)          # one fewer than 5 categories
  expect_equal(unname(thresholds[1L, 1L]), "0")
  expect_equal(sum(thresholds[1L, ] == "0"), 1L)

  # None of this applies to an ordinary continuous model.
  plain <- quiet_types(ctgui_spec(latent_names = "eta1", manifest_names = "y1"))
  plain_validation <- quiet_types(ctgui_validate(plain))
  expect_equal(nrow(plain_validation[plain_validation$field == "manifesttype", ]), 0L)
})

test_that("a measurement model survives resizing and renaming", {
  skip_without_extended_measurement()
  skip_if_not_installed("ctsem")
  spec <- ordinal_spec()

  grown <- quiet_types(ctgui_respec_preserving(
    spec, latent_names = spec$latent_names,
    manifest_names = c("mood", "score", "extra")
  ))
  expect_equal(grown$manifest_type, c(2L, 4L, 0L))
  expect_equal(grown$ncategories, c(5L, 0L, 0L))
  expect_equal(grown$censormax, c(Inf, 20, Inf))

  renamed <- quiet_types(ctgui_respec_preserving(
    spec, latent_names = spec$latent_names,
    manifest_names = c("feeling", "score"), rename = c(mood = "feeling")
  ))
  expect_equal(renamed$manifest_type, c(2L, 4L))
  expect_equal(renamed$ncategories, c(5L, 0L))
})

test_that("a loaded model brings its measurement model with it", {
  skip_without_extended_measurement()
  skip_if_not_installed("ctsem")
  model <- quiet_types(ctgui_to_ctsem_model(ordinal_spec()))
  loaded <- quiet_types(ctgui_spec_from_model(model))

  expect_equal(loaded$manifest_type, c(2L, 4L))
  expect_equal(loaded$ncategories, c(5L, 0L))
  expect_equal(loaded$censormax, c(Inf, 20))
})

test_that("exported code reproduces the measurement model", {
  skip_without_extended_measurement()
  skip_if_not_installed("ctsem")
  code <- ctgui_export_code(ordinal_spec())

  for (argument in c("manifesttype", "ncategories", "censormin", "censormax")) {
    expect_match(code, argument, fixed = TRUE)
  }
  env <- new.env(parent = globalenv())
  quiet_types(eval(parse(text = code), envir = env))
  rebuilt <- get("model", envir = env)
  expect_equal(as.integer(rebuilt$manifesttype), c(2L, 4L))
  expect_equal(as.integer(rebuilt$ncategories), c(5L, 0L))
})

test_that("the controls read back into a measurement description", {
  values <- list(
    manifest_type_1 = "2", manifest_ncategories_1 = 6,
    manifest_type_2 = "4", manifest_censormin_2 = 0, manifest_censormax_2 = NA
  )
  measurement <- ctgui_measurement_input_values(c("a", "b"), values)

  expect_equal(measurement$manifest_type, c(2L, 4L))
  expect_equal(measurement$ncategories, c(6L, 0L))
  # A blank limit means "not censored on that side", which is how a one-sided
  # censor is expressed rather than an error.
  expect_equal(measurement$censormin, c(-Inf, 0))
  expect_equal(measurement$censormax, c(Inf, Inf))
})

test_that("a summary describes a variable in the terms of its type", {
  expect_equal(ctgui_measurement_summary("a", 0L), "Continuous")
  expect_match(ctgui_measurement_summary("a", 2L, 5L), "5 categories", fixed = TRUE)
  expect_match(ctgui_measurement_summary("a", 4L, 0L, 0, 10), "from 0 to 10", fixed = TRUE)
  expect_match(ctgui_measurement_summary("a", 4L, 0L, -Inf, 10), "to 10", fixed = TRUE)
})

test_that("the matrix editor explains what is not a matrix", {
  skip_without_extended_measurement()
  skip_if_not_installed("ctsem")
  spec <- ordinal_spec()
  notes <- ctgui_measurement_matrix_note(spec)
  combined <- paste(notes, collapse = " ")

  # Censoring limits are constants of a type, not cells.
  expect_match(combined, "not parameters", fixed = TRUE)
  # The note says where the level is set, and which matrix holds the
  # thresholds where there is one.
  expect_match(combined, "MANIFESTMEANS", fixed = TRUE)
  if (ctgui_thresholds_editable()) {
    expect_match(combined, "set in THRESHOLDS", fixed = TRUE)
    expect_match(combined, "fixed at zero by default", fixed = TRUE)
  }

  local({
    local_ctsem_3_12()
    old <- paste(ctgui_measurement_matrix_note(spec), collapse = " ")
    expect_match(old, "not edited here", fixed = TRUE)
    expect_match(old, "first fixed at zero", fixed = TRUE)
  })

  plain <- quiet_types(ctgui_spec(latent_names = "eta1", manifest_names = "y1"))
  expect_null(ctgui_measurement_matrix_note(plain))
})

two_ordinal_spec <- function(ncategories = c(5L, 5L)) {
  quiet_types(ctgui_spec(
    latent_names = c("eta1", "eta2"), manifest_names = c("mood", "energy"),
    manifest_type = c(2L, 2L), ncategories = ncategories
  ))
}

# Both variables estimate one set of gaps between thresholds.
shared_thresholds_spec <- function() {
  spec <- two_ordinal_spec()
  edited <- spec
  edited$matrices$THRESHOLDS[, 2:4] <- matrix(
    rep(c("gap2", "gap3", "gap4"), each = 2L), 2L, 3L)
  quiet_types(ctgui_commit_result(ctgui_commit_spec(spec, edited, reason = "matrix-cell")))
}

respec_types <- function(spec, manifest_type, ncategories,
    manifest_names = spec$manifest_names, rename = character()) {
  previous <- spec
  updated <- quiet_types(ctgui_respec_preserving(
    spec, latent_names = spec$latent_names, manifest_names = manifest_names,
    manifest_type = manifest_type, ncategories = ncategories, rename = rename
  ))
  quiet_types(ctgui_commit_result(ctgui_commit_spec(previous, updated, reason = "specification")))
}

test_that("thresholds shared across variables are built, exported and loaded", {
  skip_without_threshold_matrix()
  spec <- shared_thresholds_spec()
  expect_equal(spec$source, "ctsem")

  pars <- spec$model$pars
  cells <- pars[pars$matrix %in% "THRESHOLDS" & !is.na(pars$param), , drop = FALSE]
  expect_equal(nrow(cells), 6L)
  expect_setequal(cells$param, c("gap2", "gap3", "gap4"))
  # The gaps keep ctsem's positive transform: the GUI writes no transform.
  expect_true(all(grepl("log1p_exp", cells$transform, fixed = TRUE)))

  code <- ctgui_export_code(spec)
  expect_match(code, "THRESHOLDS", fixed = TRUE)
  env <- new.env(parent = globalenv())
  quiet_types(eval(parse(text = code), envir = env))
  exported <- ctsem::ctModelMatrices(get("model", envir = env))$THRESHOLDS
  expect_equal(unname(exported[, 2]), c("gap2", "gap2"))

  loaded <- quiet_types(ctgui_spec_from_model(spec$model))
  expect_equal(unname(loaded$matrices$THRESHOLDS), unname(spec$matrices$THRESHOLDS))
})

test_that("a free first threshold beside a free manifest mean is reported", {
  skip_without_threshold_matrix()
  spec <- two_ordinal_spec()
  edited <- spec
  edited$matrices$THRESHOLDS["mood", "threshold1"] <- "start_mood"
  refused <- quiet_types(ctgui_commit_result(ctgui_commit_spec(spec, edited, reason = "matrix-cell")))

  # ctModel() refuses it. The editor keeps the edit and validation says why,
  # rather than the refusal first appearing when the model is fitted.
  expect_equal(unname(refused$matrices$THRESHOLDS["mood", "threshold1"]), "start_mood")
  validation <- ctgui_validate(refused)
  errors <- validation[validation$severity == "error", , drop = FALSE]
  expect_equal(errors$field, "model")
  expect_match(errors$message, "neither is identified", fixed = TRUE)
  expect_error(quiet_types(ctgui_to_ctsem_model(refused)), "neither is identified")

  # With the manifest mean fixed, the first threshold sets the level.
  fixed <- refused
  fixed$matrices$MANIFESTMEANS["mood", 1L] <- "0"
  built <- quiet_types(ctgui_commit_result(ctgui_commit_spec(refused, fixed, reason = "matrix-cell")))
  expect_equal(built$source, "ctsem")
  expect_false(any(ctgui_validate(built)$severity == "error"))
  pars <- built$model$pars
  expect_true("start_mood" %in% pars$param[pars$matrix %in% "THRESHOLDS"])
})

test_that("THRESHOLDS cells follow a change of category count, type or name", {
  skip_without_threshold_matrix()
  spec <- shared_thresholds_spec()

  # Fewer categories: the cell past the last threshold goes back to 0.
  fewer <- respec_types(spec, c(2L, 2L), c(4L, 5L))
  expect_equal(fewer$source, "ctsem")
  expect_equal(unname(fewer$matrices$THRESHOLDS["mood", ]), c("0", "gap2", "gap3", "0"))
  expect_equal(unname(fewer$matrices$THRESHOLDS["energy", ]), c("0", "gap2", "gap3", "gap4"))

  # More categories: the new columns take ctsem's defaults.
  more <- respec_types(spec, c(2L, 2L), c(7L, 5L))
  expect_equal(more$source, "ctsem")
  expect_equal(unname(more$matrices$THRESHOLDS["mood", ]),
    c("0", "gap2", "gap3", "gap4", "threshold_mood_5", "threshold_mood_6"))
  expect_equal(unname(more$matrices$THRESHOLDS["energy", ]),
    c("0", "gap2", "gap3", "gap4", "0", "0"))

  # A variable that stops being ordinal leaves its row at 0, and one that
  # becomes ordinal takes ctsem's defaults rather than those zeros.
  continuous <- respec_types(spec, c(0L, 2L), c(0L, 5L))
  expect_equal(continuous$source, "ctsem")
  expect_equal(unname(continuous$matrices$THRESHOLDS["mood", ]), rep("0", 4L))
  expect_equal(unname(continuous$matrices$THRESHOLDS["energy", ]), c("0", "gap2", "gap3", "gap4"))
  back <- respec_types(continuous, c(2L, 2L), c(5L, 5L))
  expect_equal(unname(back$matrices$THRESHOLDS["mood", ]),
    c("0", "threshold_mood_2", "threshold_mood_3", "threshold_mood_4"))

  # A renamed variable keeps its row.
  renamed <- respec_types(spec, c(2L, 2L), c(5L, 5L),
    manifest_names = c("feeling", "energy"), rename = c(mood = "feeling"))
  expect_equal(unname(renamed$matrices$THRESHOLDS["feeling", ]), c("0", "gap2", "gap3", "gap4"))
})

test_that("generated data takes positive gaps between thresholds", {
  skip_without_threshold_matrix()
  spec <- two_ordinal_spec(c(5L, 3L))
  generation <- ctgui_generation_matrices(spec)
  expect_equal(unname(generation$THRESHOLDS["mood", ]), c(0, 1, 1, 1))
  expect_equal(unname(generation$THRESHOLDS["energy", ]), c(0, 1, 0, 0))
  # ctModel() refuses a gap of 0, so a 0 here would stop generation.
  preview <- spec
  preview$matrices <- generation
  preview$parameter_metadata <- preview$parameter_metadata[0, , drop = FALSE]
  expect_no_error(quiet_types(ctgui_to_ctsem_model(preview)))
})

test_that("the engine sent to ctFit is resolved against the measurement types", {
  skip_without_extended_measurement()
  skip_if_not_installed("shiny")
  ctgui_blueprint_apply <- getFromNamespace("ctgui_blueprint_apply", "ctsemGUI")
  empty <- quiet_types(ctgui_spec(latent_names = character(), manifest_names = character()))

  suppressWarnings(shiny::testServer(ctgui_app_server(empty, ctgui_help_catalog()), {
    julia_status(list(available = TRUE, message = "Julia is available."))
    session$setInputs(fit_backend = "stan")

    ordinal <- quiet_types(ctgui_blueprint_apply(empty, ctgui_blueprint(
      "coupled", c("mood", "energy"), indicator_type = 2L, indicator_ncategories = 5L
    ), "replace"))
    commit_current_spec(ordinal, reason = "blueprint")

    # Stan cannot fit these at all, so the engine is switched rather than left
    # to fail inside ctFit with a message naming a backend nobody chose.
    switched <- fit_backend_for_model(current_spec())
    expect_equal(switched$backend, "julia")
    expect_match(switched$message, "Switched to the Julia engine", fixed = TRUE)

    # A model Stan can fit is left alone.
    plain <- quiet_types(ctgui_blueprint_apply(
      empty, ctgui_blueprint("coupled", c("a", "b")), "replace"
    ))
    commit_current_spec(plain, reason = "blueprint")
    untouched <- fit_backend_for_model(current_spec())
    expect_equal(untouched$backend, "stan")
    expect_equal(untouched$message, "")

    # With no Julia the fit is refused up front, since it cannot succeed.
    julia_status(list(available = FALSE, message = "not set up"))
    commit_current_spec(ordinal, reason = "blueprint")
    refused <- fit_backend_for_model(current_spec())
    expect_true(is.na(refused$backend))
    expect_match(refused$message, "cannot be fitted", fixed = TRUE)
  }))
})

test_that("a type the installed ctsem cannot fit is refused where it was chosen", {
  skip_if_not_installed("ctsem")
  # Simulates a ctsem 3.11 session, where ctModel() has no ncategories
  # argument. Without this the choice fails much later, inside ctModel(), with
  # an unused-argument error naming an argument the user never wrote.
  local_ctsem_3_11()

  # 3.11 knows continuous and binary. It does not validate manifesttype, so
  # the other three are not refused there -- they are accepted and then fitted
  # with no measurement model -- which is why the GUI has to hold this itself.
  expect_true(ctgui_manifest_type_available(0L))
  expect_true(ctgui_manifest_type_available(1L))
  for (value in c(2L, 3L, 4L)) expect_false(ctgui_manifest_type_available(value))

  problems <- ctgui_measurement_problems(
    c("mood", "score"), manifest_type = c(2L, 0L), ncategories = c(5L, 0L)
  )
  messages <- vapply(problems, function(p) p$message, character(1L))
  expect_true(any(grepl("mood (ordinal)", messages, fixed = TRUE)))
  expect_true(any(grepl("ctsem 3.12.0 or later", messages, fixed = TRUE)))
  expect_true(all(vapply(problems, function(p) p$severity, character(1L)) == "error"))

  # Continuous and binary are unaffected.
  expect_length(ctgui_measurement_problems(c("a", "b"), manifest_type = c(0L, 1L)), 0L)

  # And the controls stop offering what cannot be built, while the catalog
  # keeps every label so a spec loaded from elsewhere still reads correctly.
  expect_equal(unname(ctgui_manifest_type_choices(available_only = TRUE)), 0:1)
  expect_equal(unname(ctgui_manifest_type_choices()), 0:4)
})

test_that("a count is placed by version, having no argument to look for", {
  skip_if_not_installed("ctsem")
  # Ordinal and censored can be settled by asking ctModel() for their
  # arguments. A count needs none, so the version is the only thing that
  # places it, and a signature check alone would have let it through.
  expect_equal(ctgui_manifest_type_entry(3L)$requires_args, character())
  expect_equal(ctgui_manifest_type_entry(3L)$since, "3.12.0")

  local_ctsem_3_11()
  expect_false(ctgui_manifest_type_available(3L))
})

test_that("every type is available on the ctsem that introduced it", {
  skip_if_not_installed("ctsem")
  local_ctsem_3_12()
  for (entry in ctgui_manifest_type_catalog()) {
    expect_true(ctgui_manifest_type_available(entry$value))
  }
  expect_equal(unname(ctgui_manifest_type_choices(available_only = TRUE)), 0:4)
})
