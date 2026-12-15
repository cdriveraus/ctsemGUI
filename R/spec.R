ctgui_required_matrices <- c(
  "LAMBDA", "T0VAR", "T0MEANS", "MANIFESTMEANS",
  "MANIFESTVAR", "DRIFT", "CINT", "DIFFUSION"
)

ctgui_optional_matrices <- c("THRESHOLDS", "TDPREDEFFECT", "TDPREDMEANS", "TDPREDVAR", "PARS")

# Matrices that ctModel() takes in some supported ctsem versions only, dropped
# when the installed ctModel() cannot be inspected. Before ctsem 4.0, ctModel()
# has no THRESHOLDS argument and builds the thresholds from the category count.
ctgui_version_dependent_matrices <- c("THRESHOLDS")

# The matrices the GUI does not carry: any the loaded ctModel() has no argument
# for. ctModelMatrices() reports more matrices than ctModel() will take back,
# and which ones depends on the ctsem version: 3.12 added RAWPOPVAR, the
# population spread, and THRESHOLDS is an argument from 4.0. Handing one back
# is an "unused argument" error. The signature is read from the installed
# ctsem, so a matrix added in a later version does not break the GUI.
ctgui_matrices_not_carried <- function(matrix_names) {
  accepted <- ctgui_ctmodel_formals()
  if (is.null(accepted)) return(intersect(matrix_names, ctgui_version_dependent_matrices))
  setdiff(matrix_names, accepted)
}

#' Create, edit, validate, and export ctsem GUI specifications
#'
#' @param latent_names Character vector of latent process names.
#' @param manifest_names Character vector of manifest variable names.
#' @param type Model type passed to `ctsem::ctModel()`, currently `"ct"` or
#'   `"dt"`.
#' @param id Subject identifier column name.
#' @param time Time column name.
#' @param Tpoints Optional number of time points.
#' @param manifest_type Manifest variable type vector passed to ctsem.
#' @param ncategories Category counts for ordinal manifest variables, passed
#'   to `ctsem::ctModel()` and ignored for the other types.
#' @param censormin,censormax Lower and upper censoring limits for censored
#'   manifest variables, passed to `ctsem::ctModel()` and ignored for the
#'   other types.
#' @param tdpred_names Optional time-dependent predictor names.
#' @param tipred_names Optional time-independent predictor names.
#' @param matrices Optional named list of matrix overrides.
#' @param tipredDefault Passed to `ctsem::ctModel()`. TRUE gives each free
#'   parameter an effect of every time independent predictor. FALSE (the
#'   default) gives effects only to the parameters chosen for each predictor.
#' @param free_defaults Whether data generation should substitute stable
#'   numeric defaults for free model parameters.
#'
#' @return A `ctsemgui_spec` object.
ctgui_spec <- function(latent_names = "eta1",
    manifest_names = "y1",
    type = c("ct", "dt"),
    id = "id",
    time = "time",
    Tpoints = NULL,
    manifest_type = rep(0, length(manifest_names)),
    ncategories = NULL,
    censormin = NULL,
    censormax = NULL,
    tdpred_names = character(),
    tipred_names = character(),
    matrices = NULL,
    tipredDefault = FALSE) {

  type <- match.arg(type)
  # A GUI session deliberately begins as a draft.  ctsem itself needs both
  # kinds of variables, so defer model construction until that structure is
  # present rather than creating a placeholder model.
  latent_names <- ctgui_as_names(latent_names, "latent_names", allow_empty = TRUE)
  manifest_names <- ctgui_as_names(manifest_names, "manifest_names", allow_empty = TRUE)
  tdpred_names <- ctgui_as_names(tdpred_names, "tdpred_names", allow_empty = TRUE)
  tipred_names <- ctgui_as_names(tipred_names, "tipred_names", allow_empty = TRUE)

  if (length(manifest_type) != length(manifest_names)) {
    stop("manifest_type must have the same length as manifest_names", call. = FALSE)
  }
  # The extra arguments only some types use are kept aligned with the manifest
  # names here, so nothing downstream has to reason about their length.
  measurement <- ctgui_normalize_measurement(
    manifest_names, manifest_type, ncategories, censormin, censormax
  )
  manifest_type <- measurement$manifest_type

  base_matrices <- NULL
  model <- NULL
  pars <- NULL
  parameter_metadata <- NULL
  source <- "fallback"

  # A measurement type chosen before its argument has been typed is an ordinary
  # in-progress state, not a failure. Building the ctsem model would throw and
  # take the session with it, so construction is deferred and validation
  # reports the problem where the choice was made.
  measurement_incomplete <- length(ctgui_measurement_problems(
    manifest_names, measurement$manifest_type, measurement$ncategories,
    measurement$censormin, measurement$censormax
  )) > 0L

  if (ctgui_has_ctsem() && length(latent_names) && length(manifest_names) &&
      !measurement_incomplete) {
    model <- ctgui_new_ctsem_model(
      latent_names = latent_names,
      manifest_names = manifest_names,
      type = type,
      id = id,
      time = time,
      Tpoints = Tpoints,
      manifest_type = manifest_type,
      ncategories = measurement$ncategories,
      censormin = measurement$censormin,
      censormax = measurement$censormax,
      tdpred_names = tdpred_names,
      tipred_names = tipred_names,
      matrices = matrices,
      tipredDefault = tipredDefault,
      silent = TRUE
    )
    base_matrices <- ctgui_prepare_matrices(ctgui_ctsem_matrices(model),
      latent_names = latent_names,
      manifest_names = manifest_names,
      tdpred_names = tdpred_names)
    pars <- model[["pars"]]
    parameter_metadata <- ctgui_parameter_metadata_from_pars(pars, tipred_names, base_matrices)
    # Only a transform written into a cell was chosen; the rest are ctsem's
    # defaults and stay blank, so ctsem resolves them again whenever the model
    # is rebuilt (see ctgui_sync_model_from_matrices).
    chosen <- vapply(seq_len(nrow(parameter_metadata)), function(i) {
      cell <- matrices[[parameter_metadata$matrix[i]]]
      if (is.null(cell) || !is.matrix(cell) || is.null(rownames(cell))) return(FALSE)
      r <- match(parameter_metadata$row[i], rownames(cell)); c <- match(parameter_metadata$col[i], colnames(cell))
      !is.na(r) && !is.na(c) && nzchar(ctgui_parse_parameter_cell(cell[r, c], tipred_names)$transform)
    }, logical(1L))
    parameter_metadata$transform[!chosen] <- ""
    source <- "ctsem"
  } else {
    base_matrices <- ctgui_default_matrices(
      latent_names = latent_names,
      manifest_names = manifest_names,
      tdpred_names = tdpred_names,
      Tpoints = Tpoints
    )
    if (!is.null(matrices)) {
      for (matrix_name in names(matrices)) base_matrices[[matrix_name]] <- matrices[[matrix_name]]
    }
    base_matrices <- ctgui_prepare_matrices(base_matrices,
      latent_names = latent_names,
      manifest_names = manifest_names,
      tdpred_names = tdpred_names)
    if (ctgui_has_ctsem() && (!length(latent_names) || !length(manifest_names) ||
        measurement_incomplete)) {
      source <- "draft"
    }
  }

  spec <- list(
    version = 3L,
    type = type,
    id = id,
    time = time,
    Tpoints = Tpoints,
    latent_names = latent_names,
    manifest_names = manifest_names,
    manifest_type = manifest_type,
    ncategories = measurement$ncategories,
    censormin = measurement$censormin,
    censormax = measurement$censormax,
    tdpred_names = tdpred_names,
    tipred_names = tipred_names,
    tipredDefault = tipredDefault,
    matrices = base_matrices,
    # Parameters entered beside a matrix cell are kept separately from the
    # manually maintained PARS entries.  Their union is written to PARS.
    matrix_extra_pars = character(),
    pars = pars,
    parameter_metadata = parameter_metadata,
    # Presentation-only state used by the visual specification editor.  It is
    # deliberately kept outside ctsem matrices and never affects estimation.
    visual = list(version = 1L, layouts = list(state_space = list(), initial_state = list())),
    model = model,
    source = source
  )
  class(spec) <- "ctsemgui_spec"
  spec
}

#' @export
print.ctsemgui_spec <- function(x, ...) {
  cat("<ctsemgui_spec>\n")
  cat("  type: ", x$type, "\n", sep = "")
  cat("  latent: ", paste(x$latent_names, collapse = ", "), "\n", sep = "")
  cat("  manifest: ", paste(x$manifest_names, collapse = ", "), "\n", sep = "")
  cat("  matrices: ", paste(ctgui_matrix_names(x), collapse = ", "), "\n", sep = "")
  cat("  source: ", x$source, "\n", sep = "")
  invisible(x)
}

# TI predictors that no parameter takes an effect of and no matrix cell reads.
ctgui_unused_tipreds <- function(spec) {
  metadata <- spec$parameter_metadata
  if (!length(spec$tipred_names) || is.null(metadata) || !nrow(metadata)) return(character())
  cells <- unlist(lapply(spec$matrices, as.character), use.names = FALSE)
  if (any(grepl("tipreds[", cells, fixed = TRUE))) return(character())
  spec$tipred_names[vapply(spec$tipred_names, function(tipred) {
    !any(metadata[[paste0(tipred, "_effect")]] %in% TRUE) &&
      !any(grepl(paste0("\\b", tipred, "\\b"), cells))
  }, logical(1L))]
}

#' @rdname ctgui_spec
#' @param spec A `ctsemgui_spec` object.
ctgui_validate <- function(spec) {
  ctgui_check_spec(spec)
  messages <- list()

  add_message <- function(severity, field, message) {
    messages[[length(messages) + 1L]] <<- data.frame(
      severity = severity,
      field = field,
      message = message,
      stringsAsFactors = FALSE
    )
  }

  all_names <- c(spec$latent_names, spec$manifest_names, spec$tdpred_names, spec$tipred_names, spec$id, spec$time)
  bad_names <- all_names[grepl("\\W", all_names)]
  if (length(bad_names) > 0) {
    add_message("error", "names", paste("Names contain non-word characters:", paste(unique(bad_names), collapse = ", ")))
  }

  for (name_field in c("latent_names", "manifest_names", "tdpred_names", "tipred_names")) {
    values <- spec[[name_field]]
    if (anyDuplicated(values)) {
      add_message("error", name_field, paste("Duplicate names:", paste(unique(values[duplicated(values)]), collapse = ", ")))
    }
  }

  expected <- ctgui_expected_dims(spec)
  for (matrix_name in names(expected)) {
    mat <- spec$matrices[[matrix_name]]
    if (is.null(mat)) {
      if (!matrix_name %in% c(ctgui_required_matrices, "TDPREDEFFECT")) next
      add_message("error", matrix_name, paste(matrix_name, "is missing"))
      next
    }
    if (!is.matrix(mat)) {
      add_message("error", matrix_name, paste(matrix_name, "must be a matrix"))
      next
    }
    if (!identical(dim(mat), expected[[matrix_name]])) {
      add_message(
        "error",
        matrix_name,
        paste0(
          matrix_name, " has dimensions ", paste(dim(mat), collapse = " x "),
          " but should be ", paste(expected[[matrix_name]], collapse = " x ")
        )
      )
    }
  }

  for (matrix_name in c("T0VAR", "DIFFUSION")) {
    mat <- spec$matrices[[matrix_name]]
    if (!is.null(mat) && is.matrix(mat) && nrow(mat) > 1L) {
      upper <- mat[upper.tri(mat)]
      upper_numeric <- suppressWarnings(as.numeric(upper))
      if (any(is.na(upper_numeric) | upper_numeric != 0)) {
        add_message("warning", matrix_name, paste(matrix_name, "should usually be lower triangular, with fixed zeroes above the diagonal"))
      }
    }
  }

  mat <- spec$matrices[["MANIFESTVAR"]]
  if (!is.null(mat) && is.matrix(mat) && length(mat) > 1L) {
    offdiag <- mat[row(mat) != col(mat)]
    offdiag_numeric <- suppressWarnings(as.numeric(offdiag))
    if (any(is.na(offdiag_numeric) | offdiag_numeric != 0)) {
      add_message("info", "MANIFESTVAR", "MANIFESTVAR has off-diagonal entries, so measurement errors are correlated across those variables")
    }
  }

  # A type that needs an argument it has not been given fails at ctModel(),
  # well after the point where the user chose it. Reporting it here puts the
  # problem beside the choice.
  for (problem in ctgui_measurement_problems(
      spec$manifest_names, spec$manifest_type, spec$ncategories,
      spec$censormin, spec$censormax)) {
    add_message(problem$severity %||% "error", problem$field, problem$message)
  }
  for (problem in ctgui_measurement_identification_problems(
      spec$manifest_type, spec$matrices$CINT)) {
    add_message(problem$severity %||% "warning", problem$field, problem$message)
  }

  # An edit that ctModel() refuses, such as a THRESHOLDS cell it does not
  # allow, leaves the previous model in place (ctgui_sync_model_from_matrices).
  # Without this the refusal is first seen when the model is fitted.
  source <- as.character(spec$source %||% "")
  if (startsWith(source, "ctsem-unsynced: ")) {
    add_message("error", "model", paste0("ctsem could not build the model from ",
      "the last edit: ", sub("^ctsem-unsynced: ", "", source)))
  }

  # A TI effect that is fixed to a value, or named so other parameters can
  # share it, is kept when the model is loaded but cannot be written back: this
  # GUI's label lists predictor names and nothing else. Saying so before the
  # model is rebuilt is the difference between a limitation and a silent edit.
  for (tipred in spec$tipred_names %||% character()) {
    field <- paste0(tipred, "_effect")
    column <- spec$pars[[field]]
    if (is.null(column)) next
    lossy <- !ctgui_tipred_effect_is_plain(column) & ctgui_tipred_effect_active(column)
    if (!any(lossy)) next
    add_message("warning", field, paste0(
      "The ", tipred, " effect on ",
      paste(unique(as.character(spec$pars$param)[lossy]), collapse = ", "),
      " is written as ", paste(unique(trimws(as.character(column)[lossy])), collapse = ", "),
      ", which this editor cannot express. Rebuilding the model keeps the ",
      "effect but makes it an ordinary free one."
    ))
  }

  lambda <- spec$matrices[["LAMBDA"]]
  if (!is.null(lambda) && is.matrix(lambda)) {
    reaches <- ctgui_latents_reaching_measurement(spec)
    for (col in seq_len(ncol(lambda))) {
      active <- vapply(lambda[, col], ctgui_cell_active, logical(1L))
      latent <- colnames(lambda)[col]
      if (any(active)) next
      # An unmeasured latent is normal and often the point: velocities, slopes
      # and trends are never observed directly, they act through the process
      # they drive. Only a latent that reaches nothing observed is a problem,
      # because nothing in the data can inform it.
      if (isTRUE(reaches[[latent]])) next
      add_message("warning", "LAMBDA", paste0(
        "Latent process ", latent, " is not measured and does not influence any measured process, ",
        "so the data cannot inform it. Give it a manifest loading, or a DRIFT effect on a measured process."
      ))
    }
    for (row in seq_len(nrow(lambda))) {
      active <- vapply(lambda[row, ], ctgui_cell_active, logical(1L))
      if (!any(active)) {
        add_message("warning", "LAMBDA", paste("Manifest variable", rownames(lambda)[row], "does not load on any latent process"))
      }
    }
  }

  drift <- spec$matrices[["DRIFT"]]
  if (!is.null(drift) && is.matrix(drift) && identical(spec$type, "ct")) {
    diagonal <- diag(drift)
    diagonal_numeric <- suppressWarnings(as.numeric(diagonal))
    positive <- !is.na(diagonal_numeric) & diagonal_numeric > 0
    if (any(positive)) {
      add_message("warning", "DRIFT", paste("Positive continuous-time auto-effects may imply explosive dynamics:",
        paste(names(diagonal)[positive] %||% which(positive), collapse = ", ")))
    }
  }

  unused <- ctgui_unused_tipreds(spec)
  if (length(unused)) {
    add_message("warning", "tipredDefault", paste0(
      "No parameter is moderated by ", paste(unused, collapse = ", "),
      ". Choose the parameters under Time Independent Predictors in a matrix cell's details, ",
      "or check 'Time independent predictors moderate every free parameter' under Options."))
  }

  pars <- spec$matrices[["PARS"]]
  if (!is.null(pars) && is.matrix(pars)) {
    par_values <- as.character(pars)
    duplicate_pars <- par_values[nzchar(par_values) & duplicated(par_values)]
    if (length(duplicate_pars)) {
      add_message("warning", "PARS", paste("Duplicate PARS entries:", paste(unique(duplicate_pars), collapse = ", ")))
    }
  }

  if (length(messages) == 0L) {
    return(data.frame(
      severity = "ok",
      field = "spec",
      message = "No validation issues found",
      stringsAsFactors = FALSE
    ))
  }

  do.call(rbind, messages)
}

#' @rdname ctgui_spec
ctgui_matrix_names <- function(spec) {
  ctgui_check_spec(spec)
  names(ctgui_order_matrices(spec$matrices))
}

#' @rdname ctgui_spec
#' @param matrix Matrix name.
ctgui_matrix <- function(spec, matrix) {
  ctgui_check_spec(spec)
  matrix <- ctgui_match_matrix_name(spec, matrix)
  spec$matrices[[matrix]]
}

#' @rdname ctgui_spec
#' @param value A scalar matrix cell value.
#' @param row Row index or row name.
#' @param col Column index or column name.
#' @param label Free-parameter label for a matrix cell.
#' @param free Logical; when `TRUE`, `label` or `value` is treated as a
#'   parameter label.
ctgui_set_matrix_value <- function(spec, matrix, row, col = 1, value = NULL,
    label = NULL, free = NULL) {
  ctgui_check_spec(spec)
  previous <- spec
  matrix <- ctgui_match_matrix_name(spec, matrix)
  mat <- spec$matrices[[matrix]]
  if (is.null(mat)) stop(matrix, " is not present in spec", call. = FALSE)

  row_index <- ctgui_matrix_index(row, rownames(mat), "row")
  col_index <- ctgui_matrix_index(col, colnames(mat), "col")

  if (!is.null(label) && !is.null(value)) {
    stop("Use either label or value, not both", call. = FALSE)
  }
  if (isTRUE(free) && is.null(label)) {
    label <- if (is.null(value)) {
      ctgui_auto_label(matrix, rownames(mat)[row_index], colnames(mat)[col_index])
    } else {
      as.character(value)
    }
  }

  if (!is.null(label)) {
    mat[row_index, col_index] <- as.character(label)
  } else if (!is.null(value)) {
    if (length(value) != 1L || is.na(value)) stop("value must be a single non-missing value", call. = FALSE)
    mat[row_index, col_index] <- value
  } else if (isFALSE(free)) {
    mat[row_index, col_index] <- 0
  } else {
    stop("Provide value, label, or free = TRUE/FALSE", call. = FALSE)
  }

  spec$matrices[[matrix]] <- mat
  ctgui_commit_result(ctgui_commit_spec(previous = previous, updated = spec, reason = "matrix-cell"))
}

# Which latent processes can affect something that is actually observed.
#
# DRIFT[i, j] active means latent j influences latent i, so influence travels
# from column to row.  A latent that is not measured itself but drives one that
# is remains identifiable; a latent that reaches nothing measured cannot be
# informed by the data at all.
ctgui_latents_reaching_measurement <- function(spec) {
  lambda <- spec$matrices[["LAMBDA"]]
  drift <- spec$matrices[["DRIFT"]]
  latents <- spec$latent_names
  if (!length(latents)) return(stats::setNames(logical(), character()))

  measured <- vapply(latents, function(latent) {
    if (is.null(lambda) || !is.matrix(lambda) || !latent %in% colnames(lambda)) return(FALSE)
    any(vapply(lambda[, latent], ctgui_cell_active, logical(1L)))
  }, logical(1L))

  if (is.null(drift) || !is.matrix(drift)) return(measured)

  # Repeatedly extend the reachable set until it stops growing: a slope drives
  # a level that drives an observed process, and every step of that chain is
  # identifiable.
  reaches <- measured
  repeat {
    grown <- reaches
    for (source in latents) {
      if (isTRUE(grown[[source]])) next
      targets <- latents[vapply(latents, function(target) {
        ctgui_cell_active(drift[target, source])
      }, logical(1L))]
      if (any(vapply(targets, function(target) isTRUE(reaches[[target]]), logical(1L)))) {
        grown[[source]] <- TRUE
      }
    }
    if (identical(grown, reaches)) break
    reaches <- grown
  }
  reaches
}

# Rebuild a specification at new variable dimensions, carrying over everything
# that still has somewhere to live.
#
# Adding one variable must not discard the rest of the model.  A ctsemgui_spec
# holds its matrices at fixed dimensions, so any change to the variable names
# needs a differently shaped spec; building that from ctgui_spec() alone
# regenerates default matrices and silently throws away every edited cell, its
# parameter metadata, and the visual layout.  Cells are matched by name, so a
# renamed variable carries its cells across only when the rename is known.
ctgui_respec_preserving <- function(previous, latent_names, manifest_names,
    tdpred_names = previous$tdpred_names, tipred_names = previous$tipred_names,
    manifest_type = NULL, ncategories = NULL, censormin = NULL, censormax = NULL,
    rename = character()) {
  ctgui_check_spec(previous)

  inverse_name <- function(name) {
    found <- names(rename)[rename == name]
    if (length(found)) found[1L] else name
  }

  # A manifest keeps its measurement model through a resize or a rename. Losing
  # it would silently turn an ordinal item back into a continuous one, which
  # changes the model without changing anything the user can see.
  carried <- match(vapply(manifest_names, inverse_name, character(1L)), previous$manifest_names)
  carry <- function(values, default) {
    if (!length(manifest_names)) return(values[0L])
    taken <- rep(default, length(manifest_names))
    known <- !is.na(carried)
    if (any(known) && length(values) >= max(carried[known], 0L)) {
      taken[known] <- values[carried[known]]
    }
    taken
  }
  if (is.null(manifest_type)) {
    manifest_type <- as.integer(carry(previous$manifest_type %||% integer(), 0L))
  }
  measurement <- ctgui_normalize_measurement(
    manifest_names, manifest_type,
    ncategories %||% carry(previous$ncategories %||% integer(), 0L),
    censormin %||% carry(previous$censormin %||% numeric(), -Inf),
    censormax %||% carry(previous$censormax %||% numeric(), Inf)
  )

  rebuilt <- ctgui_spec(
    latent_names = latent_names, manifest_names = manifest_names,
    type = previous$type, id = previous$id, time = previous$time,
    Tpoints = previous$Tpoints, manifest_type = measurement$manifest_type,
    ncategories = measurement$ncategories,
    censormin = measurement$censormin, censormax = measurement$censormax,
    tdpred_names = tdpred_names, tipred_names = tipred_names,
    tipredDefault = previous$tipredDefault
  )

  # PARS carries free parameters that belong to no particular variable, so it
  # survives a resize whole rather than cell by cell.
  rebuilt$matrices[["PARS"]] <- previous$matrices[["PARS"]]
  # A THRESHOLDS cell is carried only where it is a threshold before and after:
  # a variable that stops being ordinal, or has fewer categories, must leave 0
  # in the cells ctsem no longer reads, and one that becomes ordinal or gains
  # categories takes ctsem's defaults in its new cells rather than those zeros.
  threshold_used <- function(spec, mat) {
    ctgui_threshold_cells_used(spec$manifest_type, spec$ncategories, ncol(mat))
  }
  for (matrix in intersect(names(previous$matrices), names(rebuilt$matrices))) {
    old <- previous$matrices[[matrix]]
    target <- rebuilt$matrices[[matrix]]
    if (!is.matrix(old) || !is.matrix(target)) next
    carried_cell <- function(r, c, source_r, source_c) TRUE
    if (identical(matrix, "THRESHOLDS")) {
      used_old <- threshold_used(previous, old)
      used_new <- threshold_used(rebuilt, target)
      carried_cell <- function(r, c, source_r, source_c) {
        isTRUE(used_new[r, c]) && isTRUE(used_old[source_r, source_c])
      }
    }
    for (r in seq_len(nrow(target))) for (c in seq_len(ncol(target))) {
      source_r <- match(inverse_name(rownames(target)[r]), rownames(old))
      source_c <- match(inverse_name(colnames(target)[c]), colnames(old))
      if (!is.na(source_r) && !is.na(source_c) &&
          carried_cell(r, c, source_r, source_c)) {
        target[r, c] <- old[source_r, source_c]
      }
    }
    rebuilt$matrices[[matrix]] <- target
  }

  metadata <- previous$parameter_metadata
  if (!is.null(metadata) && nrow(metadata)) {
    rename_values <- function(values) {
      mapped <- unname(rename[values])
      missing <- is.na(mapped) | !nzchar(mapped)
      mapped[missing] <- values[missing]
      mapped
    }
    metadata$row <- rename_values(metadata$row)
    metadata$col <- rename_values(metadata$col)
    # A TI predictor's effects are columns named after it, so they follow it
    # through a rename instead of resetting to the default.
    for (old_name in names(rename)) {
      old_field <- paste0(old_name, "_effect")
      if (old_field %in% names(metadata) && nzchar(rename[[old_name]])) {
        names(metadata)[names(metadata) == old_field] <- paste0(rename[[old_name]], "_effect")
      }
    }
    keep <- vapply(seq_len(nrow(metadata)), function(i) {
      mat <- rebuilt$matrices[[metadata$matrix[i]]]
      !is.null(mat) && metadata$row[i] %in% rownames(mat) && metadata$col[i] %in% colnames(mat)
    }, logical(1L))
    rebuilt$parameter_metadata <- metadata[keep, , drop = FALSE]
  }

  rebuilt$matrix_extra_pars <- previous$matrix_extra_pars
  rebuilt$visual <- previous$visual
  ctgui_refresh_parameter_metadata(rebuilt)
}

#' @rdname ctgui_spec
#' @param silent Retained for compatibility. GUI model construction is always
#'   quiet (`silent = TRUE`).
ctgui_to_ctsem_model <- function(spec, silent = TRUE, tipredDefault = spec$tipredDefault) {
  ctgui_check_spec(spec)
  if (!ctgui_has_ctsem()) stop("ctsem must be installed to create a ctsem model", call. = FALSE)
  if (!length(spec$latent_names) || !length(spec$manifest_names)) {
    stop("Specify at least one latent process and one manifest variable before creating a ctsem model.", call. = FALSE)
  }

  errors <- ctgui_validate(spec)
  errors <- errors[errors$severity == "error", , drop = FALSE]
  if (nrow(errors) > 0L) {
    stop("Cannot create ctsem model because validation errors are present:\n",
      paste(errors$message, collapse = "\n"),
      call. = FALSE)
  }

  ctgui_new_ctsem_model(
    latent_names = spec$latent_names,
    manifest_names = spec$manifest_names,
    type = spec$type,
    id = spec$id,
    time = spec$time,
    Tpoints = spec$Tpoints,
    manifest_type = spec$manifest_type,
    ncategories = spec$ncategories,
    censormin = spec$censormin,
    censormax = spec$censormax,
    tdpred_names = spec$tdpred_names,
    tipred_names = spec$tipred_names,
    matrices = ctgui_matrices_with_metadata(spec),
    tipredDefault = tipredDefault,
    silent = silent
  )
}

#' Convert a raw ctsem model object into an editable GUI specification
#'
#' @param model A model created by `ctsem::ctModel()`.
ctgui_spec_from_model <- function(model) {
  if (is.null(model$pars) || is.null(model$latentNames) || is.null(model$manifestNames)) {
    stop("RDS does not contain a ctsem model created by ctModel()", call. = FALSE)
  }
  matrices <- ctgui_ctsem_matrices(model)
  spec <- ctgui_spec(
    latent_names = model$latentNames,
    manifest_names = model$manifestNames,
    type = if (isTRUE(model$continuoustime)) "ct" else "dt",
    id = model$subjectIDname %||% "id",
    time = model$timeName %||% "time",
    manifest_type = model$manifesttype %||% rep(0L, length(model$manifestNames)),
    # A loaded model brings its measurement description with it; dropping these
    # would turn an ordinal item back into a continuous one on load.
    ncategories = model$ncategories,
    censormin = model$censormin,
    censormax = model$censormax,
    tdpred_names = model$TDpredNames %||% character(),
    tipred_names = model$TIpredNames %||% character(),
    matrices = matrices,
    tipredDefault = FALSE
  )
  spec$model <- model
  spec$pars <- model$pars
  spec$parameter_metadata <- ctgui_parameter_metadata_from_pars(model$pars, spec$tipred_names, spec$matrices)
  # The default for parameters added later. ctsem 4.0 keeps it on the model;
  # 3.11 does not, and assuming TRUE gave a model built with FALSE an effect of
  # every predictor on every parameter, so there it follows the effects read
  # from the parameters above. A model without TI predictors takes the GUI's
  # default.
  effects <- grep("_effect$", names(spec$parameter_metadata), value = TRUE)
  if (is.logical(model[["tipredDefault"]]) && length(model[["tipredDefault"]]) == 1L) {
    spec$tipredDefault <- isTRUE(model[["tipredDefault"]])
  } else if (length(effects) && nrow(spec$parameter_metadata)) {
    spec$tipredDefault <- all(vapply(effects, function(field) all(spec$parameter_metadata[[field]]), logical(1L)))
  }
  spec$source <- "ctsem-rds"
  spec
}

#' @rdname ctgui_spec
#' @param object_name Name used for the model object in exported code.
ctgui_export_code <- function(spec, object_name = "model") {
  ctgui_check_spec(spec)
  args <- ctgui_ctmodel_args(spec, matrices = ctgui_matrices_with_metadata(spec), silent = TRUE)

  lines <- c(
    "library(ctsem)",
    "",
    paste0(object_name, " <- ctsem::ctModel(")
  )

  arg_names <- names(args)
  for (i in seq_along(args)) {
    arg_code <- paste(ctgui_deparse(args[[i]]), collapse = "\n")
    arg_lines <- paste0("  ", arg_names[[i]], " = ", arg_code)
    if (i < length(args)) arg_lines[length(arg_lines)] <- paste0(arg_lines[length(arg_lines)], ",")
    lines <- c(lines, arg_lines)
  }
  lines <- c(lines, ")")
  paste(lines, collapse = "\n")
}

#' @rdname ctgui_spec
#' @param ... Additional arguments passed to the underlying ctsem function.
ctgui_latex <- function(spec, ...) {
  ctgui_check_spec(spec)
  if (!ctgui_has_ctsem()) stop("ctsem must be installed to create model equations", call. = FALSE)
  model <- ctgui_to_ctsem_model(spec, silent = TRUE)
  out <- tryCatch(ctgui_ctsem_call("ctModelLatex", model,
    compile = FALSE,
    open = FALSE,
    equationonly = TRUE,
    includeNote = FALSE,
    ...
  ), error = function(e) e)
  if (inherits(out, "error")) return(ctgui_latex_fallback(spec, out))
  out
}

ctgui_latex_fallback <- function(spec, error) {
  lines <- c(
    "% ctModelLatex fallback generated by ctsemGUI",
    paste0("% ctsem renderer error: ", conditionMessage(error))
  )
  for (matrix_name in ctgui_matrix_names(spec)) {
    mat <- spec$matrices[[matrix_name]]
    if (!is.matrix(mat)) next
    lines <- c(lines, paste0("\\textbf{", matrix_name, "}"), "\\begin{verbatim}",
      paste(utils::capture.output(print(mat, quote = FALSE)), collapse = "\n"),
      "\\end{verbatim}")
  }
  paste(lines, collapse = "\n")
}

#' @rdname ctgui_spec
#' @param n.subjects Number of subjects to generate.
#' @param burnin Number of initial generated time points to discard.
#' @param dtmean Mean time interval for generated data.
#' @param logdtsd Log time interval standard deviation.
#' @param wide Logical; passed to `ctsem::ctGenerate()`.
#' @param backend Passed to `ctsem::ctGenerate()` where that version takes it;
#'   ctsem 3.11.1 does not, and generates in R.
ctgui_generate_data <- function(spec, n.subjects = 100, Tpoints = spec$Tpoints %||% 10,
    burnin = 0, dtmean = 1, logdtsd = 0, wide = FALSE, free_defaults = TRUE,
    backend = NULL) {
  ctgui_check_spec(spec)
  if (!ctgui_has_ctsem()) stop("ctsem must be installed to generate data", call. = FALSE)
  gen_matrices <- if (isTRUE(free_defaults)) ctgui_generation_matrices(spec) else ctgui_matrices_with_metadata(spec)
  ctgui_assert_generation_numeric(gen_matrices, free_defaults = free_defaults)
  model <- ctgui_new_ctsem_model(
    latent_names = spec$latent_names,
    manifest_names = spec$manifest_names,
    type = spec$type,
    id = spec$id,
    time = spec$time,
    Tpoints = Tpoints,
    manifest_type = spec$manifest_type,
    ncategories = spec$ncategories,
    censormin = spec$censormin,
    censormax = spec$censormax,
    tdpred_names = spec$tdpred_names,
    tipred_names = spec$tipred_names,
    matrices = gen_matrices,
    tipredDefault = spec$tipredDefault,
    silent = TRUE
  )
  args <- list(ctmodelobj = model)
  args[[ctgui_generate_count_param()]] <- n.subjects
  args <- c(args, list(
    burnin = burnin,
    dtmean = dtmean,
    logdtsd = logdtsd,
    Tpoints = Tpoints,
    wide = wide
  ))
  if (!is.null(backend) && "backend" %in% names(formals(getExportedValue("ctsem", "ctGenerate")))) {
    args$backend <- backend
  }
  generated <- ctgui_ctsem_call("ctGenerate", .args = args)
  as.data.frame(generated, stringsAsFactors = FALSE)
}

ctgui_assert_generation_numeric <- function(matrices, free_defaults) {
  bad <- character()
  for (matrix_name in names(matrices)) {
    mat <- matrices[[matrix_name]]
    if (!is.matrix(mat)) next
    numeric <- suppressWarnings(as.numeric(mat))
    if (any(is.na(numeric) & !is.na(as.vector(mat)))) bad <- c(bad, matrix_name)
  }
  if (length(bad)) {
    stop("Data generation requires numeric model matrices. ",
      "Free labels remain in: ", paste(unique(bad), collapse = ", "), ". ",
      if (isTRUE(free_defaults)) {
        "Some entries could not be converted to preview values."
      } else {
        "Enable preview generation to replace free labels with simple numeric values."
      },
      call. = FALSE)
  }
  invisible(TRUE)
}

ctgui_generation_matrices <- function(spec) {
  out <- spec$matrices
  for (matrix_name in names(out)) {
    mat <- out[[matrix_name]]
    if (!is.matrix(mat)) next
    numeric <- suppressWarnings(matrix(as.numeric(mat), nrow = nrow(mat), ncol = ncol(mat), dimnames = dimnames(mat)))
    missing <- is.na(numeric)
    if (any(missing)) numeric[missing] <- ctgui_generation_default(matrix_name, row(numeric)[missing], col(numeric)[missing])
    out[[matrix_name]] <- numeric
  }
  out
}

ctgui_generation_default <- function(matrix_name, row, col) {
  if (matrix_name %in% "DRIFT") return(ifelse(row == col, -0.2, 0))
  if (matrix_name %in% c("DIFFUSION", "T0VAR")) return(ifelse(row == col, 1, 0))
  if (matrix_name %in% "MANIFESTVAR") return(ifelse(row == col, 0.1, 0))
  if (matrix_name %in% "LAMBDA") return(ifelse(row == col, 1, 0))
  # Columns after the first are distances between thresholds, which ctsem
  # refuses at 0.
  if (matrix_name %in% "THRESHOLDS") return(ifelse(col == 1, 0, 1))
  rep(0, length(row))
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || is.na(x[1L])) y else x
}

ctgui_new_ctsem_model <- function(latent_names, manifest_names, type, id, time,
    Tpoints, manifest_type, tdpred_names, tipred_names, matrices,
    tipredDefault, silent, ncategories = NULL, censormin = NULL, censormax = NULL) {
  args <- ctgui_ctmodel_args_from_values(
    latent_names = latent_names,
    manifest_names = manifest_names,
    type = type,
    id = id,
    time = time,
    Tpoints = Tpoints,
    manifest_type = manifest_type,
    ncategories = ncategories,
    censormin = censormin,
    censormax = censormax,
    tdpred_names = tdpred_names,
    tipred_names = tipred_names,
    matrices = matrices,
    tipredDefault = tipredDefault,
    silent = silent
  )
  ctgui_ctsem_new_model(args)
}

ctgui_ctmodel_args <- function(spec, matrices = spec$matrices, silent = TRUE) {
  ctgui_ctmodel_args_from_values(
    latent_names = spec$latent_names,
    manifest_names = spec$manifest_names,
    type = spec$type,
    id = spec$id,
    time = spec$time,
    Tpoints = spec$Tpoints,
    manifest_type = spec$manifest_type,
    ncategories = spec$ncategories,
    censormin = spec$censormin,
    censormax = spec$censormax,
    tdpred_names = spec$tdpred_names,
    tipred_names = spec$tipred_names,
    matrices = matrices,
    tipredDefault = spec$tipredDefault,
    silent = silent
  )
}

ctgui_ctmodel_args_from_values <- function(latent_names, manifest_names, type, id, time,
    Tpoints, manifest_type, tdpred_names, tipred_names, matrices,
    tipredDefault, silent, ncategories = NULL, censormin = NULL, censormax = NULL) {
  if (is.null(matrices)) {
    matrices <- list(LAMBDA = ctgui_default_lambda(manifest_names, latent_names))
  }
  measurement <- ctgui_normalize_measurement(
    manifest_names, manifest_type, ncategories, censormin, censormax
  )
  args <- c(list(
    type = type,
    latentNames = latent_names,
    manifestNames = manifest_names,
    id = id,
    time = time,
    tipredDefault = tipredDefault,
    silent = silent
  ), ctgui_measurement_model_args(measurement))
  if (!is.null(Tpoints)) args$Tpoints <- Tpoints
  if (length(tdpred_names) > 0L) args$TDpredNames <- tdpred_names
  if (length(tipred_names) > 0L) args$TIpredNames <- tipred_names

  # Filtering here rather than at each caller means no path into the model can
  # pass a matrix the GUI does not carry, including loading one straight from
  # an RDS written by a different ctsem version.
  for (matrix_name in setdiff(names(matrices), ctgui_matrices_not_carried(names(matrices)))) {
    if (!is.null(matrices[[matrix_name]])) args[[matrix_name]] <- matrices[[matrix_name]]
  }
  if (is.null(args$LAMBDA)) args$LAMBDA <- ctgui_default_lambda(manifest_names, latent_names)
  args
}

ctgui_default_matrices <- function(latent_names, manifest_names, tdpred_names, Tpoints) {
  n_latent <- length(latent_names)
  n_manifest <- length(manifest_names)

  matrices <- list(
    LAMBDA = ctgui_default_lambda(manifest_names, latent_names),
    T0VAR = ctgui_lower_label_matrix("T0VAR", latent_names),
    T0MEANS = ctgui_label_matrix("T0MEANS", latent_names, "mean", ncol = 1L),
    MANIFESTMEANS = ctgui_label_matrix("MANIFESTMEANS", manifest_names, "mean", ncol = 1L),
    MANIFESTVAR = ctgui_diag_label_matrix("MANIFESTVAR", manifest_names),
    DRIFT = ctgui_label_matrix("DRIFT", latent_names, latent_names),
    CINT = ctgui_fixed_matrix(0, latent_names, "cint", ncol = 1L),
    DIFFUSION = ctgui_lower_label_matrix("DIFFUSION", latent_names)
  )

  if (length(tdpred_names) > 0L) {
    matrices$TDPREDEFFECT <- ctgui_label_matrix("TDPREDEFFECT", latent_names, tdpred_names)
    if (!is.null(Tpoints)) {
      td_rows <- paste0(rep(tdpred_names, times = Tpoints), "_T", rep(seq_len(Tpoints), each = length(tdpred_names)))
      matrices$TDPREDMEANS <- ctgui_label_matrix("TDPREDMEANS", td_rows, "mean", ncol = 1L)
      matrices$TDPREDVAR <- ctgui_lower_label_matrix("TDPREDVAR", td_rows)
    }
  }

  matrices
}

ctgui_default_lambda <- function(manifest_names, latent_names) {
  mat <- matrix(0, nrow = length(manifest_names), ncol = length(latent_names),
    dimnames = list(manifest_names, latent_names))
  diag_n <- min(nrow(mat), ncol(mat))
  if (diag_n > 0L) mat[cbind(seq_len(diag_n), seq_len(diag_n))] <- 1
  mat
}

ctgui_fixed_matrix <- function(value, row_names, col_names, ncol = length(col_names)) {
  if (ncol == 1L) {
    col_names <- col_names[1L]
  }
  if (length(row_names) * ncol == 0L) {
    return(matrix(numeric(), nrow = length(row_names), ncol = ncol,
      dimnames = list(row_names, col_names)))
  }
  matrix(value, nrow = length(row_names), ncol = ncol, dimnames = list(row_names, col_names))
}

ctgui_label_matrix <- function(prefix, row_names, col_names, ncol = length(col_names)) {
  if (length(row_names) * ncol == 0L) {
    if (ncol == 1L) col_names <- col_names[1L]
    return(matrix(character(), nrow = length(row_names), ncol = ncol,
      dimnames = list(row_names, col_names)))
  }
  if (ncol == 1L) {
    labels <- if (toupper(prefix) %in% c("T0MEANS", "MANIFESTMEANS", "CINT")) {
      vapply(row_names, function(row) ctgui_auto_label(prefix, row, col_names[1L]), character(1L))
    } else {
      paste(prefix, row_names, sep = "_")
    }
    mat <- matrix(labels,
      nrow = length(row_names), ncol = 1L,
      dimnames = list(row_names, col_names[1L]))
    return(mat)
  }

  mat <- outer(row_names, col_names, function(r, c) ctgui_auto_label(prefix, r, c))
  dimnames(mat) <- list(row_names, col_names)
  mat
}

ctgui_lower_label_matrix <- function(prefix, names) {
  mat <- matrix(0, nrow = length(names), ncol = length(names), dimnames = list(names, names))
  for (r in seq_along(names)) {
    for (c in seq_len(r)) mat[r, c] <- ctgui_auto_label(prefix, names[r], names[c])
  }
  mat
}

ctgui_diag_label_matrix <- function(prefix, names) {
  mat <- matrix(0, nrow = length(names), ncol = length(names), dimnames = list(names, names))
  for (i in seq_along(names)) mat[i, i] <- ctgui_auto_label(prefix, names[i], names[i])
  mat
}

ctgui_auto_label <- function(matrix, row_name, col_name) {
  clean <- function(x) gsub("\\W", "_", x)
  matrix <- toupper(matrix)
  row <- clean(row_name)
  col <- clean(col_name)
  if (matrix == "MANIFESTMEANS") return(paste0("mm_", row))
  if (matrix == "CINT") return(paste0("cint_", row))
  if (matrix == "T0MEANS") return(paste0("T0m_", row))
  if (identical(row_name, col_name)) {
    if (matrix == "DRIFT") return(paste0("drift_", row))
    if (matrix == "DIFFUSION") return(paste0("diff_", row))
    if (matrix == "MANIFESTVAR") return(paste0("mvar_", row))
    if (matrix == "T0VAR") return(paste0("T0var_", row))
  }
  paste(clean(tolower(matrix)), row, col, sep = "_")
}

ctgui_expected_dims <- function(spec) {
  ctgui_matrix_schema_dims(spec)
}

ctgui_prepare_matrices <- function(matrices, latent_names, manifest_names, tdpred_names) {
  matrices <- matrices[setdiff(names(matrices), ctgui_matrices_not_carried(names(matrices)))]
  matrices <- ctgui_order_matrices(matrices)
  for (matrix_name in names(matrices)) {
    matrices[[matrix_name]] <- ctgui_apply_dimnames_to_one(
      matrix_name, matrices[[matrix_name]],
      latent_names = latent_names,
      manifest_names = manifest_names,
      tdpred_names = tdpred_names
    )
  }
  matrices
}

ctgui_order_matrices <- function(matrices) {
  preferred <- c(ctgui_required_matrices, ctgui_optional_matrices)
  ordered <- preferred[preferred %in% names(matrices)]
  extra <- setdiff(names(matrices), ordered)
  matrices[c(ordered, extra)]
}

ctgui_apply_dimnames_to_one <- function(matrix_name, mat, latent_names, manifest_names, tdpred_names) {
  if (!is.matrix(mat)) return(mat)
  dims <- switch(matrix_name,
    LAMBDA = list(manifest_names, latent_names),
    T0VAR = list(latent_names, latent_names),
    T0MEANS = list(latent_names, matrix_name),
    MANIFESTMEANS = list(manifest_names, matrix_name),
    MANIFESTVAR = list(manifest_names, manifest_names),
    DRIFT = list(latent_names, latent_names),
    CINT = list(latent_names, matrix_name),
    DIFFUSION = list(latent_names, latent_names),
    TDPREDEFFECT = list(latent_names, tdpred_names),
    THRESHOLDS = list(manifest_names, ctgui_threshold_colnames(ncol(mat))),
    NULL
  )
  if (!is.null(dims) && length(dims[[1L]]) == nrow(mat) && length(dims[[2L]]) == ncol(mat)) {
    dimnames(mat) <- dims
  }
  mat
}

# The matrix labels returned by ctModelMatrices() deliberately omit the
# per-parameter annotations stored in model$pars.  Keep those annotations in
# the GUI specification and reapply them only when calling ctModel().
ctgui_parameter_metadata_from_pars <- function(pars, tipred_names = character(), matrices = NULL) {
  fields <- c("matrix", "row", "col", "param", "transform", "indvarying", "sdscale")
  if (is.null(pars) || !is.data.frame(pars) || !all(fields %in% names(pars))) {
    return(data.frame(matrix = character(), row = character(), col = character(),
      param = character(), transform = character(), indvarying = logical(),
      sdscale = numeric(), extra_pars = character(), stringsAsFactors = FALSE))
  }
  out <- pars[, fields, drop = FALSE]
  out <- out[!is.na(out$param) & nzchar(as.character(out$param)), , drop = FALSE]
  out$matrix <- as.character(out$matrix)
  out$row <- as.character(out$row)
  out$col <- as.character(out$col)
  if (!is.null(matrices)) for (i in seq_len(nrow(out))) {
    mat <- matrices[[out$matrix[i]]]
    if (is.null(mat) || !is.matrix(mat)) next
    row_index <- suppressWarnings(as.integer(out$row[i])); col_index <- suppressWarnings(as.integer(out$col[i]))
    if (!is.na(row_index) && row_index >= 1L && row_index <= nrow(mat) && !is.null(rownames(mat))) out$row[i] <- rownames(mat)[row_index]
    if (!is.na(col_index) && col_index >= 1L && col_index <= ncol(mat) && !is.null(colnames(mat))) out$col[i] <- colnames(mat)[col_index]
  }
  out$param <- as.character(out$param)
  out$transform <- as.character(out$transform %||% "")
  as_flag <- function(x) !is.na(x) & tolower(as.character(x)) %in% c("true", "t", "1")
  as_sdscale <- function(x) {
    values <- suppressWarnings(as.numeric(as.character(x)))
    text <- tolower(trimws(as.character(x)))
    values[is.na(values) & text %in% c("true", "t")] <- 1
    values[is.na(values) & text %in% c("false", "f")] <- 0
    values[is.na(values)] <- 1
    values
  }
  out$indvarying <- as_flag(out$indvarying)
  out$sdscale <- as_sdscale(out$sdscale)
  out$extra_pars <- ""
  for (tipred in tipred_names) {
    field <- paste0(tipred, "_effect")
    out[[field]] <- if (field %in% names(pars)) {
      ctgui_tipred_effect_active(pars[[field]][match(out$param, as.character(pars$param))])
    } else FALSE
  }
  rownames(out) <- NULL
  out
}

ctgui_cell_key <- function(matrix, row, col) paste(matrix, row, col, sep = "\r")

ctgui_metadata_keys <- function(metadata) {
  if (is.null(metadata) || !nrow(metadata)) return(character())
  ctgui_cell_key(metadata$matrix, metadata$row, metadata$col)
}

ctgui_split_pars <- function(x) {
  values <- trimws(unlist(strsplit(paste(x %||% character(), collapse = ","), "[,\r\n]+"), use.names = FALSE))
  unique(values[nzchar(values)])
}

ctgui_merge_extra_metadata <- function(metadata, previous) {
  if (is.null(previous) || !nrow(previous)) return(metadata)
  index <- match(ctgui_cell_key(metadata$matrix, metadata$row, metadata$col),
    ctgui_cell_key(previous$matrix, previous$row, previous$col))
  keep <- !is.na(index)
  # ctModel supplies useful defaults when a parameter is first created, but
  # subsequent GUI edits are authoritative.  In particular, ctsem defaults
  # some mean parameters to individual-varying; do not restore that default
  # after a user has explicitly turned RandomEffects off.
  fields <- intersect(c("transform", "indvarying", "sdscale", "extra_pars",
    grep("_effect$", names(previous), value = TRUE)), names(metadata))
  for (field in fields) {
    field_keep <- keep
    if (identical(field, "transform")) {
      # An unannotated cell asks ctModel to choose its matrix-specific
      # transform. Keep that ctsem result instead of replacing it with the
      # blank placeholder created while the GUI metadata row was initialized.
      previous_transform <- trimws(as.character(previous[[field]][index[keep]]))
      field_keep[keep] <- nzchar(previous_transform)
    }
    metadata[[field]][field_keep] <- previous[[field]][index[field_keep]]
  }
  metadata
}

ctgui_sync_extra_pars <- function(spec) {
  metadata <- spec$parameter_metadata
  extra <- if (!is.null(metadata) && nrow(metadata) && "extra_pars" %in% names(metadata)) {
    ctgui_split_pars(metadata$extra_pars)
  } else character()
  previous <- spec$matrix_extra_pars %||% character()
  current <- spec$matrices[["PARS"]]
  current <- if (is.null(current)) character() else as.character(current[, 1L, drop = TRUE])
  manual <- current[!(current %in% previous)]
  values <- unique(c(ctgui_split_pars(manual), extra))
  spec$matrix_extra_pars <- extra
  if (length(values)) {
    spec$matrices[["PARS"]] <- matrix(values, ncol = 1L,
      dimnames = list(paste0("PARS", seq_along(values)), "PARS"))
  } else {
    spec$matrices[["PARS"]] <- NULL
  }
  spec$matrices <- ctgui_order_matrices(spec$matrices)
  spec
}

ctgui_parse_parameter_cell <- function(value, tipred_names = character()) {
  ctgui_parameter_annotation_decode(value, tipred_names)
}

ctgui_refresh_parameter_metadata <- function(spec, matrices = spec$matrices) {
  tipred_names <- spec$tipred_names
  old <- spec$parameter_metadata
  if (is.null(old)) old <- ctgui_parameter_metadata_from_pars(spec$pars, tipred_names, matrices)
  rows <- list()
  cleaned <- matrices
  for (matrix_name in names(matrices)) {
    mat <- matrices[[matrix_name]]
    if (!is.matrix(mat)) next
    for (r in seq_len(nrow(mat))) for (c in seq_len(ncol(mat))) {
      parsed <- ctgui_parse_parameter_cell(mat[r, c], tipred_names)
      if (is.na(parsed$param)) next
      cleaned[[matrix_name]][r, c] <- parsed$param
      key <- ctgui_cell_key(matrix_name, rownames(mat)[r], colnames(mat)[c])
      prior <- old[ctgui_cell_key(old$matrix, old$row, old$col) == key, , drop = FALSE]
      row <- data.frame(matrix = matrix_name, row = rownames(mat)[r], col = colnames(mat)[c],
        param = parsed$param, transform = parsed$transform, indvarying = parsed$indvarying,
        sdscale = parsed$sdscale, extra_pars = "", stringsAsFactors = FALSE)
      cell <- as.character(mat[r, c])
      has_annotation <- grepl("|", cell, fixed = TRUE)
      # An annotation names TI effects only with all five fields; a shorter one
      # leaves them to the default, as ctsem reads it.
      explicit_tipreds <- has_annotation &&
        lengths(regmatches(cell, gregexpr("|", cell, fixed = TRUE))) >= 4L
      # A label another cell already uses is the same parameter -- an equality
      # constraint -- so it takes that parameter's settings rather than its own
      # matrix's defaults. Otherwise one raw parameter is transformed two ways,
      # a softplus on a diagonal and the identity off it, and the cells differ.
      # That holds whether the cell was fixed or held another parameter: its own
      # prior settings belonged to the parameter it no longer names.
      relabelled <- !nrow(prior) || !identical(as.character(prior$param[1L]), parsed$param)
      shared <- if (relabelled && !has_annotation && nrow(old)) {
        old[old$param == parsed$param & ctgui_cell_key(old$matrix, old$row, old$col) != key, , drop = FALSE]
      } else old[0L, , drop = FALSE]
      source <- if (nrow(shared)) shared[1L, , drop = FALSE] else if (nrow(prior) && !has_annotation) prior else NULL
      if (!is.null(source)) {
        row$transform <- source$transform[1L] %||% ""
        if (!nzchar(row$transform) && nrow(shared) && !is.null(spec$pars)) {
          # The shared parameter's blank transform is its own matrix's default.
          fitted <- spec$pars$transform[spec$pars$param %in% parsed$param]
          if (length(fitted)) row$transform <- as.character(fitted[1L])
        }
        row$indvarying <- isTRUE(source$indvarying[1L])
        row$sdscale <- suppressWarnings(as.numeric(source$sdscale[1L]))
        if (is.na(row$sdscale)) row$sdscale <- if (isTRUE(source$sdscale[1L])) 1 else 0
        if ("extra_pars" %in% names(source)) row$extra_pars <- source$extra_pars[1L] %||% ""
      }
      # These mean/intercept paths are individual-varying by default in the
      # visual and matrix editors.  An existing metadata row or an explicit
      # compact annotation (including ||FALSE) always takes precedence.
      if (is.null(source) && !has_annotation &&
          matrix_name %in% c("CINT", "MANIFESTMEANS", "T0MEANS")) {
        row$indvarying <- TRUE
      }
      for (tipred in tipred_names) {
        field <- paste0(tipred, "_effect")
        # A parameter with no choice of its own for this predictor -- new, or
        # the predictor is -- takes the predictor's visual all/none policy, or
        # else the model's tipredDefault, written explicitly so that what is
        # shown is what ctsem fits.
        default <- isTRUE(spec$visual$tipred_defaults[[tipred]] %||% spec$tipredDefault)
        row[[field]] <- if (explicit_tipreds) {
          tipred %in% parsed$tipreds
        } else if (!is.null(source) && field %in% names(source)) {
          isTRUE(source[[field]][1L])
        } else default
      }
      if (!identical(matrix_name, "PARS") &&
          ctgui_parameter_is_expression(mat[r, c], spec$latent_names)) {
        # An expression has no parent-cell parameter settings.  Its transform,
        # individual differences, and TI effects belong to its individual PARS
        # elements; retain only the expression-to-PARS association below.
        row$transform <- ""
        row$indvarying <- FALSE
        row$sdscale <- 1
        for (tipred in tipred_names) row[[paste0(tipred, "_effect")]] <- FALSE
      } else if (nrow(prior) && ctgui_parameter_is_expression(prior$param[1L], spec$latent_names)) {
        # A cell that held an expression and was given a plain label kept the
        # expression's PARS list, and those PARS stayed in the model as free
        # parameters nothing used -- flat directions in every fit.
        row$extra_pars <- ""
      }
      rows[[length(rows) + 1L]] <- row
    }
  }
  empty <- ctgui_parameter_metadata_from_pars(NULL, tipred_names)
  spec$parameter_metadata <- if (length(rows)) do.call(rbind, rows) else empty
  spec$matrices <- ctgui_order_matrices(cleaned)
  ctgui_sync_extra_pars(spec)
}

ctgui_matrices_with_metadata <- function(spec) {
  matrices <- spec$matrices
  metadata <- spec$parameter_metadata
  if (is.null(metadata) || !nrow(metadata)) return(matrices)
  for (i in seq_len(nrow(metadata))) {
    matrix_name <- metadata$matrix[i]
    mat <- matrices[[matrix_name]]
    if (is.null(mat) || !is.matrix(mat)) next
    r <- match(metadata$row[i], rownames(mat))
    c <- match(metadata$col[i], colnames(mat))
    if (is.na(r) || is.na(c)) next
    if (ctgui_parameter_is_expression(mat[r, c], spec$latent_names)) {
      # Do not serialize `|` metadata on expressions: ctsem rejects it and
      # requires any settings to live on the expression's singular PARS rows.
      mat[r, c] <- ctgui_parameter_annotation_base(mat[r, c])
      matrices[[matrix_name]] <- mat
      next
    }
    transform <- metadata$transform[i] %||% ""
    indvarying <- isTRUE(metadata$indvarying[i])
    sdscale <- suppressWarnings(as.numeric(metadata$sdscale[i]))
    if (is.na(sdscale)) sdscale <- if (isTRUE(metadata$sdscale[i])) 1 else 0
    effects <- vapply(spec$tipred_names, function(tipred) {
      field <- paste0(tipred, "_effect")
      field %in% names(metadata) && isTRUE(metadata[[field]][i])
    }, logical(1L))
    mat[r, c] <- ctgui_parameter_annotation_encode(
      param = mat[r, c], transform = transform, indvarying = indvarying,
      sdscale = sdscale, tipreds = spec$tipred_names[effects],
      explicit_tipreds = length(spec$tipred_names) > 0L
    )
    matrices[[matrix_name]] <- mat
  }
  matrices
}

# A blank transform means ctsem's own default for the matrix, which is a
# positive transform for a standard deviation and a negative one for an
# auto-effect -- not the identity. It used to be shown as "param", and the
# inputs then sent "param" back, so freeing a variance path or editing any
# setting of such a cell set it to the identity: measurement error sds came
# back negative. Blank is shown as blank.
ctgui_display_transform <- function(transform) {
  value <- trimws(as.character(transform)[1L])
  if (is.na(value) || !nzchar(value)) "" else value
}

ctgui_transform_default_label <- "ctsem default"

# The transform ctsem resolved for a parameter, to show what a blank field means.
ctgui_resolved_transform <- function(spec, param) {
  pars <- spec$pars
  if (is.null(pars) || is.null(param) || !length(param) || is.na(param[1L])) return("")
  found <- as.character(pars$transform[!is.na(pars$param) & pars$param == param[1L]])
  if (length(found)) gsub("\\s+", "", found[1L]) else ""
}

ctgui_transform_input <- function(id, label, transform, resolved = "") {
  shiny::textInput(id, label, value = ctgui_display_transform(transform),
    placeholder = if (nzchar(resolved %||% "")) {
      paste0(ctgui_transform_default_label, ": ", resolved)
    } else ctgui_transform_default_label)
}

# Transforms stored as the default ctsem resolved for them, as every spec saved
# before transforms were kept blank has them, made blank again, so that a
# change ctsem resolves differently -- the time type -- takes effect.
ctgui_unfreeze_default_transforms <- function(spec) {
  metadata <- spec$parameter_metadata
  if (is.null(metadata) || !nrow(metadata) || !ctgui_has_ctsem()) return(spec)
  probe <- spec
  probe$parameter_metadata$transform <- ""
  model <- tryCatch(suppressWarnings(suppressMessages(ctgui_to_ctsem_model(probe))),
    error = function(e) NULL)
  if (is.null(model)) return(spec)
  defaults <- ctgui_parameter_metadata_from_pars(model$pars, spec$tipred_names, spec$matrices)
  index <- match(ctgui_metadata_keys(metadata), ctgui_metadata_keys(defaults))
  squash <- function(x) gsub("\\s+", "", as.character(x))
  default <- !is.na(index) & squash(metadata$transform) == squash(defaults$transform[index])
  metadata$transform[default] <- ""
  spec$parameter_metadata <- metadata
  spec
}

ctgui_set_parameter_metadata <- function(spec, matrix, row, col, transform = NULL,
    indvarying = NULL, sdscale = NULL, tipred_effects = NULL, extra_pars = NULL,
    sync = TRUE) {
  previous <- spec
  spec <- ctgui_refresh_parameter_metadata(spec)
  index <- which(spec$parameter_metadata$matrix == matrix &
    spec$parameter_metadata$row == row & spec$parameter_metadata$col == col)
  if (!length(index)) return(spec)
  index <- index[1L]
  value <- spec$matrices[[matrix]][match(row, rownames(spec$matrices[[matrix]])), match(col, colnames(spec$matrices[[matrix]]))]
  expression <- !identical(matrix, "PARS") && ctgui_parameter_is_expression(value, spec$latent_names)
  if (expression) {
    # Keep the parent expression's PARS association, but its transform,
    # random-effects, scale, and TI moderation belong to individual PARS rows.
    transform <- NULL
    indvarying <- NULL
    sdscale <- NULL
    tipred_effects <- NULL
  }
  if (!is.null(transform)) spec$parameter_metadata$transform[index] <- trimws(as.character(transform))
  if (!is.null(indvarying)) spec$parameter_metadata$indvarying[index] <- isTRUE(indvarying)
  if (!is.null(sdscale)) {
    value <- suppressWarnings(as.numeric(sdscale)[1L])
    if (is.na(value)) value <- if (isTRUE(sdscale)) 1 else 0
    spec$parameter_metadata$sdscale[index] <- value
  }
  if (!is.null(tipred_effects)) for (tipred in spec$tipred_names) {
    spec$parameter_metadata[[paste0(tipred, "_effect")]][index] <- tipred %in% tipred_effects
  }
  if (!is.null(extra_pars)) spec$parameter_metadata$extra_pars[index] <- paste(ctgui_split_pars(extra_pars), collapse = ", ")
  spec <- ctgui_sync_extra_pars(spec)
  if (!isTRUE(sync)) return(spec)
  ctgui_commit_result(ctgui_commit_spec(previous = previous, updated = spec,
    reason = "parameter-metadata"))
}

ctgui_sync_model_from_matrices <- function(spec, ctsem_default_keys = character(), normalize = TRUE) {
  if (isTRUE(normalize)) {
    spec$matrices <- ctgui_normalize_matrices(spec)
    spec <- ctgui_refresh_parameter_metadata(spec)
  }
  if (!length(spec$latent_names) || !length(spec$manifest_names)) {
    spec$model <- NULL
    spec$pars <- NULL
    spec$parameter_metadata <- NULL
    spec$source <- "draft"
    return(spec)
  }
  if (!is.null(spec$model) && ctgui_has_ctsem()) {
    synced <- tryCatch({
      # ctsem rewrites T0VAR while an initial mean has RandomEffects. Keep
      # the user's complete T0VAR specification as dormant model-spec state:
      # ctsem ignores the affected cells while random effects are enabled,
      # but they must become available again if RandomEffects is later off.
      rebuilt <- ctgui_ctsem_dormant_t0var(spec, function() {
        # Rebuilding through ctModel is more reliable than ctModelMatrices<-
        # for annotated cells: the latter normalises legacy annotation fields.
        ctgui_new_ctsem_model(
          latent_names = spec$latent_names, manifest_names = spec$manifest_names,
          type = spec$type, id = spec$id, time = spec$time, Tpoints = spec$Tpoints,
          manifest_type = spec$manifest_type, ncategories = spec$ncategories,
          censormin = spec$censormin, censormax = spec$censormax,
          tdpred_names = spec$tdpred_names,
          tipred_names = spec$tipred_names, matrices = ctgui_matrices_with_metadata(spec),
          tipredDefault = spec$tipredDefault, silent = TRUE
        )
      })
      spec <- rebuilt$spec
      spec$model <- rebuilt$model
      spec$pars <- spec$model[["pars"]]
      previous_metadata <- spec$parameter_metadata
      # A transform nobody chose stays blank, so ctsem resolves it each time the
      # model is built. Stored as the string ctsem returned, it was frozen: a
      # model switched to discrete time kept the continuous-time DRIFT
      # diagonal, a negative softplus, where ctsem uses a logistic, and every
      # autoregression was forced negative.
      default_keys <- if (is.null(previous_metadata) || !nrow(previous_metadata)) character() else {
        ctgui_metadata_keys(previous_metadata)[!nzchar(trimws(as.character(previous_metadata$transform)))]
      }
      if (length(ctsem_default_keys) && !is.null(previous_metadata) && nrow(previous_metadata)) {
        previous_keys <- ctgui_cell_key(previous_metadata$matrix, previous_metadata$row, previous_metadata$col)
        previous_metadata <- previous_metadata[!(previous_keys %in% ctsem_default_keys), , drop = FALSE]
      }
      spec$parameter_metadata <- ctgui_merge_extra_metadata(
        ctgui_parameter_metadata_from_pars(spec$pars, spec$tipred_names, spec$matrices),
        previous_metadata
      )
      if (length(default_keys) && nrow(spec$parameter_metadata)) {
        unchosen <- ctgui_metadata_keys(spec$parameter_metadata) %in% default_keys
        spec$parameter_metadata$transform[unchosen] <- ""
      }
      # ctsem's global tipredDefault is used while constructing the model, but
      # the visual editor supports a persistent all/none policy per predictor.
      # Reapply that policy only to newly created parameters, preserving any
      # per-parameter choices already made by the user.
      if (length(ctsem_default_keys) && nrow(spec$parameter_metadata)) {
        keys <- ctgui_cell_key(spec$parameter_metadata$matrix, spec$parameter_metadata$row, spec$parameter_metadata$col)
        new_rows <- keys %in% ctsem_default_keys
        for (tipred in spec$tipred_names) {
          policy <- spec$visual$tipred_defaults[[tipred]] %||% NULL
          field <- paste0(tipred, "_effect")
          if (!is.null(policy) && field %in% names(spec$parameter_metadata)) {
            spec$parameter_metadata[[field]][new_rows] <- isTRUE(policy)
          }
        }
      }
      spec$source <- "ctsem"
      spec
    }, error = function(e) {
      spec$source <- paste0("ctsem-unsynced: ", conditionMessage(e))
      spec
    })
    return(synced)
  }
  spec
}

ctgui_match_matrix_name <- function(spec, matrix) {
  if (length(matrix) != 1L) stop("matrix must have length 1", call. = FALSE)
  matched <- match.arg(matrix, choices = names(spec$matrices))
  matched
}

ctgui_matrix_index <- function(index, names, label) {
  if (is.character(index)) {
    matched <- match(index, names)
    if (is.na(matched)) stop(label, " name not found: ", index, call. = FALSE)
    return(matched)
  }
  if (!is.numeric(index) || length(index) != 1L || is.na(index)) {
    stop(label, " must be a single index or name", call. = FALSE)
  }
  index <- as.integer(index)
  if (index < 1L || index > length(names)) stop(label, " index out of bounds", call. = FALSE)
  index
}

ctgui_as_names <- function(x, field, allow_empty = FALSE) {
  if (is.null(x)) x <- character()
  x <- trimws(as.character(x))
  x <- x[nzchar(x)]
  if (!allow_empty && length(x) == 0L) stop(field, " must contain at least one name", call. = FALSE)
  x
}

ctgui_check_spec <- function(spec) {
  if (!inherits(spec, "ctsemgui_spec")) stop("spec must be a ctsemgui_spec object", call. = FALSE)
  invisible(TRUE)
}

ctgui_deparse <- function(x) {
  if (is.matrix(x)) return(ctgui_deparse_matrix(x))
  deparse(x, width.cutoff = 500L, control = "keepNA")
}

ctgui_deparse_matrix <- function(x) {
  value_code <- paste(deparse(as.vector(x), width.cutoff = 500L, control = "keepNA"), collapse = "\n")
  out <- paste0("matrix(", value_code, ", nrow = ", nrow(x), ", ncol = ", ncol(x))
  if (!is.null(dimnames(x))) {
    dimnames_code <- paste(deparse(dimnames(x), width.cutoff = 500L, control = "keepNA"), collapse = "\n")
    out <- paste0(out, ", dimnames = ", dimnames_code)
  }
  paste0(out, ")")
}

# Whether a matrix cell takes part in the model: a parameter, or a fixed value
# other than zero.
ctgui_cell_active <- function(x) {
  if (length(x) == 0L || is.na(x[1L])) return(FALSE)
  value <- trimws(as.character(x[1L]))
  if (!nzchar(value)) return(FALSE)
  decoded <- ctgui_parameter_annotation_decode(value)
  if (!is.na(decoded$param)) return(TRUE)
  numeric <- suppressWarnings(as.numeric(value))
  !is.na(numeric) && numeric != 0
}
