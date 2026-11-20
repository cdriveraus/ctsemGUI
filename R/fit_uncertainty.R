# Every uncertainty method the GUI has a label for. ctsem 3.11 has
# 'surrogate', which 4.0 replaced with 'checked'.
ctgui_uncertainty_method_labels <- c(
  "Hessian approximation" = "hessian",
  "Hessian, checked by importance sampling" = "checked",
  "Local quadratic surrogate" = "surrogate",
  "Importance sampling" = "is",
  "Score bootstrap" = "bootstrap",
  "Full subject bootstrap" = "fullbootstrap",
  "Sandwich covariance" = "sandwich",
  "OPG covariance" = "opg"
)

# The methods offered: those the installed ctOptimUncertainty() accepts.
ctgui_uncertainty_method_choices <- function() {
  accepted <- tryCatch(
    eval(formals(getExportedValue("ctsem", "ctOptimUncertainty"))$uncertainty, baseenv()),
    error = function(e) NULL)
  labels <- ctgui_uncertainty_method_labels
  if (is.character(accepted) && length(accepted)) labels <- labels[labels %in% accepted]
  labels
}

ctgui_uncertainty_draw_choices <- function(method = "hessian") {
  method <- match.arg(method, unname(ctgui_uncertainty_method_labels))
  if (method %in% c("is", "checked")) return(c("Importance sampling" = "imis"))
  if (method %in% c("bootstrap", "fullbootstrap")) {
    return(c("Automatic" = "auto", "Empirical draws" = "empirical",
      "Normal approximation" = "normal", "Importance sampling" = "imis"))
  }
  c("Automatic" = "auto", "Normal approximation" = "normal",
    "Importance sampling" = "imis")
}

ctgui_uncertainty_default_draws <- function(method = "hessian") {
  unname(ctgui_uncertainty_draw_choices(method))[1L]
}

# Each entry is passed only when its field holds a value. Left blank, ctsem
# uses its own default, which for several of these depends on the method
# (imisMaxIter and isitersize are 100 for 'checked', 50 and 1000 otherwise).
ctgui_uncertainty_control <- function(ridge = NA, hessian_step = NA,
  imis_max_iter = NA, imis_scale_init = NA, imis_tail_scale = NA,
  is_ess = NA, is_itersize = NA, bootstrap_fit_cores = NA,
  bootstrap_tol = NA) {
  optional_number <- function(x, as = as.numeric) {
    x <- suppressWarnings(as.numeric(x)[1])
    if (is.na(x)) NULL else as(x)
  }
  control <- list(
    ridge = optional_number(ridge),
    hessianStep = optional_number(hessian_step),
    imisMaxIter = optional_number(imis_max_iter, as.integer),
    imisScaleInit = optional_number(imis_scale_init),
    imisTailScale = optional_number(imis_tail_scale),
    isESS = optional_number(is_ess),
    isitersize = optional_number(is_itersize, as.integer),
    bootstrapFitCores = optional_number(bootstrap_fit_cores, as.integer),
    bootstrapTol = optional_number(bootstrap_tol)
  )
  control[!vapply(control, is.null, logical(1L))]
}

ctgui_uncertainty_optimcontrol <- function(method = "hessian", draws = "auto",
  finishsamples = 1000, control = list()) {
  method <- match.arg(method, unname(ctgui_uncertainty_method_labels))
  allowed_draws <- unname(ctgui_uncertainty_draw_choices(method))
  if (!draws %in% allowed_draws) draws <- allowed_draws[1L]
  list(
    uncertainty = method,
    uncertaintyDraws = draws,
    finishsamples = as.integer(finishsamples)[1],
    uncertaintyControl = control
  )
}

ctgui_uncertainty_merge_optimcontrol <- function(gui_control, supplied = NULL) {
  if (is.null(supplied)) return(gui_control)
  if (!is.list(supplied)) stop("optimcontrol in Extra ctFit arguments must be a list", call. = FALSE)
  utils::modifyList(gui_control, supplied)
}

ctgui_optim_uncertainty_eligibility <- function(fit) {
  if (is.null(fit)) return(list(ok = FALSE, message = "No fit is available."))
  # A Julia fit is not a ctStanFit and has none of Stan's components, but
  # ctOptimUncertainty works on it. Requiring the Stan shape refused a feature
  # that was available all along.
  engine <- ctgui_ctsem_fit_engine(fit)
  if (is.na(engine)) {
    return(list(ok = FALSE, message = "Uncertainty recomputation requires a fit produced by ctFit."))
  }
  if (ctgui_ctsem_fit_is_sampled(fit)) {
    return(list(ok = FALSE, message = "This is a sampled fit. ctOptimUncertainty applies only to optimized fits."))
  }
  missing <- ctgui_ctsem_fit_missing_components(fit)
  if (length(missing)) {
    return(list(ok = FALSE, message = paste("Fit is missing", paste(missing, collapse = ", "), "required for optimized uncertainty.")))
  }
  list(ok = TRUE, message = "Optimized-fit uncertainty can be recomputed.")
}

ctgui_uncertainty_summary <- function(fit) {
  uncertainty <- ctgui_ctsem_fit_uncertainty(fit)
  if (is.null(uncertainty)) return("No optimized uncertainty information is stored in this fit.")
  settings <- uncertainty$settings %||% list()
  lines <- c(
    paste("Method:", uncertainty$method %||% settings$method %||% "unknown"),
    paste("Draws:", uncertainty$draws %||% settings$draws %||% "unknown")
  )
  rawposterior <- ctgui_ctsem_fit_rawposterior(fit)
  nsamples <- if (is.null(rawposterior)) NA_integer_ else nrow(rawposterior)
  if (!is.na(nsamples)) lines <- c(lines, paste("Approximate draws:", nsamples))
  importance <- uncertainty$details$importance_sampling
  if (!is.null(importance)) {
    lines <- c(lines, paste("Importance-sampling ESS:", format(importance$ess, digits = 5)),
      paste("Importance-sampling df used:", format(importance$df_used, digits = 5)))
  }
  fullbootstrap <- uncertainty$details$fullbootstrap
  if (!is.null(fullbootstrap)) {
    lines <- c(lines, paste("Full-bootstrap refits retained:", length(fullbootstrap$sampledSubjects %||% list())),
      paste("Full-bootstrap workers:", fullbootstrap$outerCores %||% "unknown"))
  }
  covariance <- uncertainty$details$covariance %||% uncertainty$details$proposal_covariance
  if (!is.null(covariance)) {
    lines <- c(lines, paste("Covariance construction:", covariance$method %||% "unknown"))
    repairs <- c(
      if (isTRUE(covariance$usedNearPD)) "nearPD",
      if (isTRUE(covariance$infoRidgeApplied) || isTRUE(covariance$covRidgeApplied)) "ridge",
      if (isTRUE(covariance$usedGinv)) "MASS::ginv"
    )
    lines <- c(lines, if (length(repairs)) paste("Numerical repair used:", paste(repairs, collapse = ", ")) else "Numerical repair used: none")
  }
  paste(lines, collapse = "\n")
}
