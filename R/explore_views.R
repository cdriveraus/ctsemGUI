# Explorer views ---------------------------------------------------------------

# Each view is a function of one model's entry and the view's settings. It
# returns what the page and the report show: a title, a caption, a plot and
# tables. The page and the report call the same function, so a report shows
# what was looked at, redrawn from the same results.

ctgui_explore_view <- function(view, entry, params = list()) {
  f <- switch(view,
    families = ctgui_explore_view_families,
    family = ctgui_explore_view_family,
    score = ctgui_explore_view_score,
    proposals = ctgui_explore_view_proposals,
    errors = ctgui_explore_view_errors,
    search = ctgui_explore_view_search,
    parameters = ctgui_explore_view_parameters,
    stop("Unknown view '", view, "'.", call. = FALSE))
  out <- f(entry, params)
  # The plot's height in inches, set by views whose plots grow with rows.
  out$height <- out$height %||% 5
  out$view <- view
  out$params <- params
  out$model <- entry$label
  out
}

# Heights in inches: for a row per label, and for a grid of panels as
# facet_wrap() lays them out.
ctgui_explore_rows_height <- function(rows) min(14, 1.6 + 0.26 * rows)
ctgui_explore_panels_height <- function(panels, per = 2.2) {
  ncol <- ceiling(sqrt(panels))
  min(14, 1.4 + per * ceiling(panels / ncol))
}

ctgui_explore_empty <- function(title, why) {
  list(title = title, caption = why, plot = NULL, tables = list(), empty = TRUE)
}

ctgui_explore_signif <- function(d, digits = 3) {
  num <- vapply(d, is.numeric, logical(1))
  d[num] <- lapply(d[num], signif, digits)
  d
}

# --- adequacy -----------------------------------------------------------------

ctgui_explore_view_families <- function(entry, params) {
  ad <- entry$adequacy
  if (is.null(ad)) return(ctgui_explore_empty("Adequacy families",
    "The adequacy checks have not been run on this model."))
  f <- ad$families
  tab <- data.frame(family = f$family, statistics = f$statistics, worst = f$worst,
    z = f$worst_z, p = f$p, `Holm p` = f$p_adj, check.names = FALSE)
  tables <- list(Families = ctgui_explore_signif(tab))
  if (!is.null(ad$size) && nrow(ad$size)) {
    tables[["Size of what remains (root mean square correlation)"]] <- ctgui_explore_signif(
      ad$size[, intersect(c("measure", "estimate", "lower", "upper", "close", "p_close"),
        names(ad$size))])
  }
  failing <- f$family[f$p_adj < ad$alpha]
  list(title = "Adequacy families",
    caption = paste0(if (ad$adequate) "No misfit detected" else "Misfit detected",
      " at alpha = ", ad$alpha, if (length(failing)) paste0(": ",
        paste(failing, collapse = ", "), " reject the model") else
        ": no family rejects the model",
      if (!ad$adequate && isTRUE(ad$close_fit))
        ", each shown within the close-fit bound" else "", ".",
      ctgui_explore_size_sentence(ad)),
    plot = plot(ad), tables = tables, height = ctgui_explore_rows_height(nrow(f)))
}

# What remains, as the root mean square correlations over all gaps, in a
# sentence.
ctgui_explore_size_sentence <- function(ad) {
  s <- ad$size
  if (is.null(s) || !nrow(s)) return("")
  s <- s[!grepl("shortest", s$measure), , drop = FALSE]
  if (!nrow(s)) return("")
  what <- sub(" correlation.*$", "", s$measure)
  paste0(" What remains, as root mean square correlations: ", paste0(what, " ",
    format(signif(s$estimate, 2)), " (up to ", format(signif(s$upper, 2)), ")",
    collapse = ", "), "; a close fit is below ", s$close[1], ".")
}

ctgui_explore_view_family <- function(entry, params) {
  ad <- entry$adequacy
  if (is.null(ad)) return(ctgui_explore_empty("A family of checks",
    "The adequacy checks have not been run on this model."))
  family <- params$family %||% ad$families$family[which.min(ad$families$p_adj)]
  s <- ad$statistics[ad$statistics$family %in% family, , drop = FALSE]
  if (!nrow(s)) return(ctgui_explore_empty(family, "This family was not checked."))
  about <- c("variable", "with", "gap", "period", "covariate")
  about <- about[vapply(about, function(a) any(!is.na(s[[a]])), logical(1))]
  s <- s[order(-abs(s$z)), c("statistic", about, "observed", "z", "p"), drop = FALSE]
  fam <- ad$families[ad$families$family == family, , drop = FALSE]
  p <- plot(ad, family)
  height <- if (!is.null(p$data$pair)) ctgui_explore_panels_height(nlevels(p$data$pair)) else
    if (family == "periodic") 4.5 else ctgui_explore_rows_height(nrow(p$data))
  list(title = paste0("Adequacy: ", family), height = height,
    caption = paste0("The ", family, " family: ", nrow(s), " statistics; p = ",
      signif(fam$p, 2), ", Holm-adjusted ", signif(fam$p_adj, 2), ". It ",
      if (isTRUE(fam$p_adj < ad$alpha)) "rejects" else "does not reject",
      " the model at alpha = ", ad$alpha, "."),
    family = family,
    plot = p,
    tables = list(Statistics = ctgui_explore_signif(s)))
}

# --- score tests --------------------------------------------------------------

ctgui_explore_score_families <- function(st) {
  if (is.null(st)) return(character())
  has <- c(heterogeneity = !is.null(st$heterogeneity),
    covariates = length(st$covariates) > 0L,
    statedependence = !is.null(st$statedependence),
    volatility = !is.null(st$volatility), level = !is.null(st$level),
    fixed = !is.null(st$fixed), instability = !is.null(st$instability))
  names(has)[has]
}

# One family's relaxations, the columns worth reading first.
ctgui_explore_score_table <- function(st, family) {
  pick <- function(d, cols) d[, intersect(cols, names(d)), drop = FALSE]
  d <- switch(family,
    heterogeneity = pick(st$heterogeneity, c("parameter", "z", "p", "p_adj", "sd_natural")),
    covariates = do.call(rbind, lapply(st$covariates, function(cv) cbind(
      covariate = cv$joint$covariate, joint_p = cv$joint$p,
      pick(cv$parameters, c("parameter", "estimate_natural", "p", "p_adj"))))),
    statedependence = pick(st$statedependence$terms, c("equation", "term", "LM", "p", "p_adj",
      "reads")),
    volatility = pick(st$volatility$terms, c("equation", "by", "LM", "p", "p_adj")),
    level = pick(st$level$terms, c("parameter", "level", "LM", "p", "p_adj", "estimate")),
    fixed = pick(st$fixed$cells, c("cell", "LM", "p", "p_adj", "estimate")),
    instability = pick(st$instability$parameters, c("ordering", "parameter", "L", "p", "p_adj")),
    NULL)
  if (is.null(d)) return(NULL)
  rownames(d) <- NULL
  ctgui_explore_signif(d)
}

ctgui_explore_score_joint <- function(st, family) {
  j <- switch(family, statedependence = st$statedependence$joint,
    volatility = st$volatility$joint, level = st$level$joint, fixed = st$fixed$joint,
    instability = st$instability$joint, NULL)
  if (is.null(j) || !nrow(j)) NULL else ctgui_explore_signif(j)
}

ctgui_explore_view_score <- function(entry, params) {
  st <- entry$score
  if (is.null(st)) return(ctgui_explore_empty("Score tests",
    "The score tests have not been run on this model."))
  families <- ctgui_explore_score_families(st)
  family <- params$family
  if (!is.null(family) && !family %in% families) family <- NULL
  shown <- if (is.null(family)) families else family
  tables <- list()
  if (is.null(family)) {
    tables$Families <- do.call(rbind, lapply(families, function(f) {
      d <- ctgui_explore_score_table(st, f)
      w <- if (nrow(d)) which.min(d$p_adj) else integer()
      data.frame(family = f, tested = nrow(d), indicated = sum(d$p_adj < 0.05, na.rm = TRUE),
        strongest = if (length(w)) as.character(d[w, 1]) else NA_character_,
        p_adj = if (length(w)) d$p_adj[w] else NA_real_, stringsAsFactors = FALSE)
    }))
  } else {
    tables$Relaxations <- ctgui_explore_score_table(st, family)
    joint <- ctgui_explore_score_joint(st, family)
    if (!is.null(joint)) tables[["Joint tests"]] <- joint
  }
  p <- tryCatch(plot(st, family = shown), error = function(e) NULL)
  list(title = if (is.null(family)) "Score tests" else paste0("Score tests: ", family),
    caption = paste0("Relaxations of the fitted model, tested without refitting (",
      st$info$route, " route, ", st$info$nsubjects, " subjects); p adjusted within ",
      "each family."),
    plot = p, tables = tables, height = if (!is.null(p))
      ctgui_explore_rows_height(nrow(p$data) + 1.5 * length(shown)))
}

# --- changes ------------------------------------------------------------------

ctgui_explore_view_proposals <- function(entry, params) {
  pr <- entry$proposals
  if (is.null(pr)) return(ctgui_explore_empty("Changes proposed",
    "No changes have been looked for on this model."))
  if (!nrow(pr)) return(ctgui_explore_empty("Changes proposed",
    "The checks run so far propose no change."))
  tab <- data.frame(change = pr$change, family = pr$family, p = signif(pr$p, 3),
    stringsAsFactors = FALSE)
  list(title = "Changes proposed",
    caption = paste0(nrow(pr), " change(s) the checks point to, strongest first within ",
      "the relaxations and within the structural changes."),
    plot = NULL, tables = list(Changes = tab))
}

# --- a search -----------------------------------------------------------------

ctgui_explore_view_search <- function(entry, params) {
  imp <- entry$improve
  if (is.null(imp)) return(ctgui_explore_empty("Model improvement search",
    "This model did not come from a search."))
  h <- imp$history
  cols <- intersect(c("round", "family", "change", "screen_p", "dloglik", "dpar", "kept",
    "note"), names(h))
  p <- tryCatch(plot(imp), error = function(e) NULL)
  list(title = "Model improvement search",
    caption = paste0("The search stopped because ", imp$stopped, "."),
    # Rows of wrapped labels: ctsem wraps them at 45 characters.
    plot = p, height = if (!is.null(p)) ctgui_explore_rows_height(
      sum(pmax(1, ceiling(nchar(as.character(p$data$label)) / 45)))), tables = list(History = ctgui_explore_signif(h[, cols, drop = FALSE])))
}

# --- the fitted parameters ----------------------------------------------------

ctgui_explore_view_parameters <- function(entry, params) {
  fit <- entry$fit
  if (is.null(fit)) return(ctgui_explore_empty("Parameters", "No fit to summarise."))
  s <- tryCatch(suppressMessages(summary(fit)), error = function(e) NULL)
  pm <- if (is.null(s)) NULL else s$popmeans
  if (is.null(pm)) return(ctgui_explore_empty("Parameters",
    "The fit's summary has no population means."))
  pm <- as.data.frame(pm)
  pm <- cbind(parameter = rownames(pm), pm, stringsAsFactors = FALSE)
  rownames(pm) <- NULL
  list(title = "Parameters", caption = "Population means, on the natural scale.",
    plot = NULL, tables = list(Parameters = ctgui_explore_signif(pm)))
}

# --- the errors behind the checks ---------------------------------------------

ctgui_explore_against <- c(
  "Time of day (time modulo a period)" = "clock",
  "Time" = "time",
  "Time since the subject's previous row" = "gap",
  "Predicted state of a latent" = "predicted",
  "Subject" = "subject")

# The rows of one quantity, with what they are plotted against. `errors` is
# ctFitAdequacy()'s long table, each (Element, Row) block in the data's row
# order: a row's position in its block is what joins it to the same row's
# predicted state.
ctgui_explore_errors_data <- function(errors, element = "error", variables = NULL,
    against = "clock", period = 24, latent = NULL, squared = FALSE) {
  e <- errors
  e$row <- stats::ave(seq_len(nrow(e)), e$Element, e$Row, FUN = seq_along)
  if (is.null(variables)) variables <- unique(e$Row[e$Element == element])
  d <- e[e$Element == element & e$Row %in% variables & is.finite(e$value), , drop = FALSE]
  if (!nrow(d)) return(d)
  d$y <- if (isTRUE(squared)) d$value^2 else d$value
  d$x <- switch(against,
    clock = d$Time %% period,
    time = d$Time,
    gap = {
      first <- e[e$Element == e$Element[1] & e$Row == e$Row[1], c("Subject", "Time", "row")]
      gap <- stats::ave(first$Time, first$Subject, FUN = function(t) c(NA, diff(t)))
      gap[match(d$row, first$row)]
    },
    predicted = {
      eta <- e[e$Element == "etaprior" & e$Row %in% latent, , drop = FALSE]
      eta$value[match(d$row, eta$row)]
    },
    subject = d$Subject,
    stop("Unknown 'against': ", against, call. = FALSE))
  d
}

# Means of the plotted quantity within bins of what it is plotted against,
# with 95 per cent intervals: twelve bins of equal width over a period, else
# of equal count.
ctgui_explore_errors_bins <- function(d, against, period = 24, nbins = 12L) {
  d <- d[is.finite(d$x) & is.finite(d$y), , drop = FALSE]
  do.call(rbind, lapply(split(d, d$Row), function(part) {
    breaks <- if (against == "clock") seq(0, period, length.out = nbins + 1L) else
      unique(stats::quantile(part$x, seq(0, 1, length.out = nbins + 1L), names = FALSE))
    if (length(breaks) < 2L) return(NULL)
    bin <- cut(part$x, breaks, include.lowest = TRUE)
    out <- do.call(rbind, lapply(split(part, bin), function(b) {
      if (nrow(b) < 2L) return(NULL)
      data.frame(Row = b$Row[1], x = mean(b$x), mean = mean(b$y),
        se = stats::sd(b$y) / sqrt(nrow(b)), n = nrow(b), stringsAsFactors = FALSE)
    }))
    out
  }))
}

# Which check covers a view of the errors, and what it found. Said as what
# each test is about, since none is exactly the picture.
ctgui_explore_errors_test <- function(entry, element, against, squared) {
  ad <- entry$adequacy
  st <- entry$score
  fam <- function(f, what) {
    r <- if (is.null(ad)) NULL else ad$families[ad$families$family == f, , drop = FALSE]
    if (is.null(r) || !nrow(r)) return(NULL)
    sprintf("the %s family (%s): p = %.2g, Holm-adjusted %.2g", f, what, r$p, r$p_adj)
  }
  joint <- function(j, what) {
    if (is.null(j) || !nrow(j)) return(NULL)
    p <- j$p[nrow(j)]
    if (!is.finite(p)) return(NULL)
    sprintf("the score tests of %s: joint p = %.2g", what, p)
  }
  quantity <- if (element == "update") "the latent updates" else "the errors"
  found <- switch(against,
    clock = list(fam("periodic", paste(quantity, "at each period"))),
    gap = list(fam(if (element == "update") "latent" else "residuals",
      paste("how", quantity, "correlate across gaps"))),
    predicted = if (isTRUE(squared)) list(fam("volatility",
      "squared errors over time"), joint(st$volatility$joint,
      "innovation sds that depend on the state")) else
      list(joint(st$statedependence$joint, "drift that depends on the state")),
    time = list(joint(st$instability$joint, "parameters stable over the data")),
    subject = list(fam("fit", "each subject's fit"), fam("subjects",
      "how subjects differ, against generated data")))
  found <- unlist(found)
  paste0(if (length(found)) paste0("Tested by ", paste(found, collapse = "; "), ". ") else
    "None of the checks run so far tests this view directly. ",
    "Patterns found by looking through many views arise by chance too; the ",
    "tests allow for how many statistics they cover.")
}

ctgui_explore_view_errors <- function(entry, params) {
  ad <- entry$adequacy
  if (is.null(ad) || is.null(ad$errors)) return(ctgui_explore_empty("Errors",
    "The adequacy checks with their error rows have not been run on this model."))
  element <- params$element %||% "error"
  against <- params$against %||% "clock"
  period <- params$period
  if (!is.numeric(period) || length(period) != 1L || !is.finite(period) || period <= 0)
    period <- 24
  squared <- isTRUE(params$squared)
  latent <- params$latent
  if (!length(latent) || !nzchar(latent[1]))
    latent <- unique(ad$errors$Row[ad$errors$Element == "etaprior"])[1]
  d <- ctgui_explore_errors_data(ad$errors, element, params$variables, against, period,
    latent, squared)
  what <- paste0(if (squared) "Squared " else "", if (element == "update")
    "standardised latent updates" else "standardised prediction errors")
  xlab <- switch(against, clock = paste0("Time modulo ", period), time = "Time",
    gap = "Time since the subject's previous row", predicted = paste0("Predicted ", latent),
    subject = "Subjects, ordered by their mean")
  title <- paste0(what, " against ", tolower(names(ctgui_explore_against)[
    ctgui_explore_against == against]))
  title <- paste0(toupper(substr(title, 1, 1)), substring(title, 2))
  if (!nrow(d)) return(ctgui_explore_empty(title, "No rows to show."))
  list(title = title,
    caption = ctgui_explore_errors_test(entry, element, against, squared),
    plot = ctgui_explore_errors_plot(d, against, squared, isTRUE(params$points), period,
      what, xlab),
    height = ctgui_explore_panels_height(length(unique(d$Row)), per = 2.6),
    tables = list())
}

ctgui_explore_errors_plot <- function(d, against, squared, points, period, what, xlab) {
  ref <- if (squared) 1 else 0
  if (against == "subject") {
    agg <- do.call(rbind, lapply(split(d, d$Row), function(part) {
      m <- tapply(part$y, part$x, mean)
      s <- tapply(part$y, part$x, stats::sd) / sqrt(tapply(part$y, part$x, length))
      ok <- is.finite(m)
      m <- m[ok]; s <- s[ok]
      o <- order(m)
      data.frame(Row = part$Row[1], rank = seq_along(o), mean = m[o], se = s[o],
        stringsAsFactors = FALSE)
    }))
    return(ggplot2::ggplot(agg, ggplot2::aes(x = .data$rank, y = .data$mean)) +
      ggplot2::geom_hline(yintercept = ref, linetype = 2, colour = "grey50") +
      ggplot2::geom_pointrange(ggplot2::aes(ymin = .data$mean - 1.96 * .data$se,
        ymax = .data$mean + 1.96 * .data$se), size = 0.2, na.rm = TRUE) +
      ggplot2::facet_wrap(~Row, scales = "free_x") +
      ggplot2::labs(x = xlab, y = paste("Mean of the", tolower(what))) +
      ggplot2::theme_bw())
  }
  agg <- ctgui_explore_errors_bins(d, against, period)
  d <- d[is.finite(d$x), , drop = FALSE]
  p <- ggplot2::ggplot(d, ggplot2::aes(x = .data$x, y = .data$y))
  if (points) p <- p + ggplot2::geom_point(alpha = 0.15, size = 0.6, colour = "grey40")
  lim <- if (points) stats::quantile(d$y, c(0.005, 0.995), names = FALSE) else
    range(c(ref, agg$mean - 2 * agg$se, agg$mean + 2 * agg$se), finite = TRUE)
  p <- p + ggplot2::geom_hline(yintercept = ref, linetype = 2, colour = "grey50")
  if (!is.null(agg) && nrow(agg)) {
    p <- p + ggplot2::geom_line(data = agg, ggplot2::aes(x = .data$x, y = .data$mean),
      colour = "red3") +
      ggplot2::geom_pointrange(data = agg, ggplot2::aes(x = .data$x, y = .data$mean,
        ymin = .data$mean - 1.96 * .data$se, ymax = .data$mean + 1.96 * .data$se),
        colour = "red3", size = 0.3)
  }
  p + ggplot2::facet_wrap(~Row) + ggplot2::coord_cartesian(ylim = lim) +
    ggplot2::labs(x = xlab, y = what,
      subtitle = paste0("Red: means in bins, with 95% intervals. Dashed: ",
        if (squared) "1" else "0", ", what the model implies.")) +
    ggplot2::theme_bw()
}
