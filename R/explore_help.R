# Explorer explanations ------------------------------------------------------------

# What each view shows, how to read it, what a pattern in it could mean, and
# where to look next. Written from ctsem's own documentation of each test
# (?ctFitAdequacy, ?ctScoreTest, ?ctModelImprove), and as possibilities: a
# misfit can have more than one cause, and the text says what else could
# produce a pattern rather than naming one. `nxt` is a list of
# c(label, page) pairs, drawn as links. A page 'errors:<against>' opens the
# errors against that ('errors:predicted:squared' squared), and
# 'errors:family' the errors behind the family shown.

ctgui_explore_help <- function() {
  list(
    workflow = list(
      what = paste(
        "The checks of the model you opened, and what they point to. Work through",
        "the numbered pages in order; each says what it shows and how to read it."),
      steps = list(
        c("Do the checks detect misfit?", "adequacy", paste(
          "The adequacy checks test the model in families, each aimed at one way a",
          "continuous-time model can fall short. Start with the families plot below:",
          "a red family rejects the model.")),
        c("Where does it fall short?", "adequacy", paste(
          "Open a family that rejects. Its plot shows which variables, time gaps or",
          "periods carry the misfit, and links to the rows behind it.")),
        c("What do the rows show?", "errors", paste(
          "The prediction errors and latent updates the checks are computed from,",
          "against time of day, time, gap, predicted state or subject.")),
        c("What could fix it?", "score", paste(
          "The score tests ask whether relaxing the model in a specific way would",
          "improve the fit, without refitting.")),
        c("Try a change", "changes", paste(
          "The changes the checks point to. Refit with one; if it improves the fit",
          "it becomes a new model, and its checks start again from step 1.")),
        c("Report", "report", paste(
          "Add any view to the report as you go, with a note, and download it."))),
      caution = paste(
        "A model changed because these data favoured each change fits these data",
        "better than it will fit new data, and its tests do not allow for the",
        "choosing. Prefer changes you can interpret, treat the result as a",
        "hypothesis for new data, or confirm the changes on subjects held out of",
        "the search (ctModelImprove(holdout = ))."),
      read = NULL, means = NULL, nxt = NULL),

    families = list(
      what = paste(
        "Each row is a family of tests aimed at one kind of misfit. The point is",
        "the family's p-value after Holm's adjustment for testing several",
        "families; the dashed line is alpha. Red families reject the model."),
      read = paste(
        "When no family rejects, these checks did not detect misfit -- which is",
        "not the same as the model being right: each family has limited power",
        "against departures it does not target. A rejection says the data contain",
        "a pattern the model does not reproduce; it does not say how large the",
        "pattern is, and with many observations small departures are detected.",
        "'Size of what remains' gives the root mean square of the residual",
        "correlations left, with a 95% interval. A fit is called close only when",
        "that size is shown below the bound (0.05 by default): its interval's",
        "upper end under it. Even then it is an average over many correlations;",
        "one large discrepancy, or a biased estimate of what you care about, can",
        "sit under a small average. Very small p-values can sit at",
        "the bootstrap's floor, 1 / (nboot + 1) before adjustment: read them as",
        "'at least this small'."),
      means = paste(
        "Several families can respond to one cause: a slower process the model",
        "lacks shows in both the residual and the latent families, and a missing",
        "cycle in the periodic family and often the residual family too. Start",
        "with the family with the smallest p, and read the others in its light."),
      nxt = list(c("Open a family", "adequacy"))),

    family_residuals = list(
      what = paste(
        "Correlations of each variable's prediction errors with the same subject's",
        "errors at later rows, by the time between the rows. Each panel is a pair:",
        "the first variable's error with the second's at a later row."),
      read = paste(
        "Under the model the errors are uncorrelated at every gap, so points",
        "scatter around zero. Each has a 95% interval; red points lie beyond what",
        "chance gives for that one statistic, before allowing for how many there",
        "are. The family's p above does allow for that."),
      means = paste(
        "Positive correlation that persists over long gaps suggests slow structure",
        "the model lacks: a slower process beneath one it has, a trend, or subjects",
        "differing in ways not modelled. Correlation at short gaps only suggests",
        "dynamics that are wrong over short intervals, or a process specific to",
        "one variable. A correlation between two variables' errors at later rows",
        "suggests a missing cross effect, or a process they share. The latent",
        "family says whether it is in the processes or in the items."),
      nxt = list(c("Rows behind it", "errors"), c("Score tests", "score"))),

    family_latent = list(
      what = paste(
        "The same as the residual family, for each latent process: how much each",
        "observation moved the predicted state, standardised, correlated with the",
        "same subject's updates at later rows."),
      read = paste(
        "Under the model the updates are uncorrelated at every gap. One panel per",
        "pair of processes, so a misfit in the dynamics is not diluted by noise",
        "specific to the items."),
      means = paste(
        "Positive correlation over longer gaps suggests a process that persists",
        "differently than modelled: a slower component beneath it, or subjects",
        "differing in persistence. Correlation between two processes' updates at",
        "later rows suggests a missing or wrong cross effect."),
      nxt = list(c("Rows behind it", "errors"), c("Changes", "changes"))),

    family_volatility = list(
      what = paste(
        "Correlations of each variable's squared prediction errors with the same",
        "subject's at later rows, by gap: whether large errors come in clusters."),
      read = paste(
        "Under the model the squared errors are uncorrelated over time. Positive",
        "values say that a large error tends to be followed by large errors."),
      means = paste(
        "Variance that clusters in time could come from innovations whose size",
        "changes with the state or over time, from subjects differing in how",
        "variable they are, or from heavy-tailed shocks. The score tests of",
        "volatility test the first; the heterogeneity tests of the diffusion and",
        "measurement variance test the second."),
      nxt = list(c("Squared errors by predicted state", "errors:predicted:squared"),
        c("Score tests", "score"))),

    family_pairs = list(
      what = paste(
        "For each pair of variables, the correlation of their prediction errors at",
        "the same row, against the correlation the model implies."),
      read = "Under the model the difference is zero.",
      means = paste(
        "A difference could indicate a wrong measurement error covariance, a",
        "missing or wrong loading, or a process the two variables share that the",
        "model lacks."),
      nxt = list(c("Changes", "changes"))),

    family_periodic = list(
      what = paste(
        "Whether there is a cycle the model lacks: each variable's errors (and",
        "each latent's updates, labelled 'latent') correlated with the same",
        "subject's at other times, weighted by the cosine of the time between them",
        "over a period. One line per variable, z against the period."),
      read = paste(
        "Under the model the lines stay between the dashed lines (z of +/-1.96)",
        "apart from chance. It depends only on the time between rows, so it finds",
        "a cycle whatever its phase in each subject. The estimate in the table is",
        "the errors' autocorrelation at the period: a cycle of amplitude a, in",
        "error standard deviations, gives a^2 / 2."),
      means = paste(
        "A large positive z at a period suggests a rhythm of that period: at 24,",
        "with time in hours, a daily rhythm. Peaks at a period and at its half",
        "suggest one rhythm that is not a pure sine. Negative values have no such",
        "reading. A latent's update can carry a rhythm its items do not show",
        "clearly."),
      nxt = list(c("Rows by time of day", "errors:family"), c("Changes", "changes"))),

    family_distribution = list(
      what = paste(
        "The shape of the prediction errors: skewness and kurtosis of each",
        "variable's errors, Anderson-Darling tests against the normal, and each",
        "row's distance against the chi-square the model implies."),
      read = paste(
        "Under the model the errors are standard normal and each row's distance",
        "follows a chi-square. Positive z means more skew, heavier tails, or",
        "larger distances than that."),
      means = paste(
        "Departures could come from skewed or heavy-tailed data, floor or ceiling",
        "effects in a rating scale, a few outlying occasions or subjects, or a",
        "variance the model gets wrong in some rows. How much it matters depends",
        "on the use: prediction intervals rest on the distribution more than the",
        "dynamics' estimates do."),
      nxt = list(c("Rows by subject", "errors:subject"))),

    family_fit = list(
      what = paste(
        "How evenly subjects are fitted: the spread of each subject's summed",
        "distance against what the model implies, and the worst subject."),
      read = paste(
        "Under the model subjects' fit varies only as much as chance allows. The",
        "worst subject is named in the table."),
      means = paste(
        "A rejection suggests some subjects are fitted much worse than others:",
        "subjects whose dynamics or variability differ from the rest, or data",
        "problems in a few records. Look at the worst subject's data."),
      nxt = list(c("Rows by subject", "errors:subject"))),

    family_dependence = list(
      what = paste(
        "Whether each variable's error, or its square, depends on what came",
        "before -- the predicted states, the previous errors, the time interval --",
        "in any form (distance correlation, tested by permutation)."),
      read = "Under the model the errors are independent of the past.",
      means = paste(
        "A rejection suggests a mean or a variance the model gets wrong as a",
        "function of the past, without saying which form. The score tests of",
        "state dependence and volatility test specific forms."),
      nxt = list(c("Rows by predicted state", "errors:predicted"), c("Score tests", "score"))),

    family_effects = list(
      what = paste(
        "Whether the random effects are normally distributed: subjects' posterior",
        "probabilities of lying below cuts along each effect, against the normal's."),
      read = "Under the model the differences have mean zero.",
      means = paste(
        "A departure could indicate a skewed or bimodal distribution of person",
        "differences, or a subgroup of subjects."),
      nxt = list(c("Parameters", "parameters"))),

    family_tvcovariates = list(
      what = paste(
        "Whether time-varying variables the model does not use relate to its",
        "errors and updates: at the same row, and at the subject's previous row."),
      read = paste(
        "Under the model they are unrelated. The estimate is the regression of",
        "the standardised error on the standardised covariate."),
      means = paste(
        "A relation with the previous row's value suggests the covariate predicts",
        "change the model misses. A relation at the same row is an association,",
        "which a covariate the outcome itself moves would show as well."),
      nxt = list(c("Score tests", "score"))),

    family_scores = list(
      what = paste(
        "White's dynamic information matrix test: each row's score correlated",
        "with the same subject's other rows, by gap."),
      read = "Under the model a subject's row scores are uncorrelated.",
      means = paste(
        "A broad check for dynamic misspecification of any kind; being broad, it",
        "is weak, and the targeted score tests find what it covers more often."),
      nxt = list(c("Score tests", "score"))),

    family_subjects = list(
      what = paste(
        "How much subjects differ in mean, standard deviation and lag-one",
        "correlation, in the data against datasets generated from the fit."),
      read = paste(
        "z says how far the data's statistic is from the generated ones. These",
        "use the data twice and are conservative."),
      means = paste(
        "A departure suggests person differences the model does not reproduce:",
        "in level, variability or persistence."),
      nxt = list(c("Score tests: heterogeneity", "score"))),

    family_nonlinear = list(
      what = paste(
        "Whether change depends on level nonlinearly: correlations of the data's",
        "changes with products of deviations, against generated datasets."),
      read = "z says how far the data are from the generated datasets.",
      means = "A departure suggests dynamics that depend on the state.",
      nxt = list(c("Score tests: state dependence", "score"))),

    family_covariates = list(
      what = paste(
        "Whether subjects' statistics depend on the covariates given, in the data",
        "against generated datasets."),
      read = "z says how far the data are from the generated datasets.",
      means = paste(
        "A departure suggests a covariate the model should include, as a",
        "predictor of the parameters it relates to."),
      nxt = list(c("Score tests: covariates", "score"))),

    family_lagged = list(
      what = paste(
        "The data's lagged correlations against generated datasets. Conservative,",
        "since the fit reproduces them."),
      read = "z says how far the data are from the generated datasets.",
      means = "A departure suggests dynamics the model gets wrong at that lag.",
      nxt = list(c("Score tests", "score"))),

    errors = list(
      what = paste(
        "The rows the error-based families are computed from. A prediction error",
        "is an observation minus the model's prediction from the subject's",
        "earlier rows, standardised, and taken given the other variables observed",
        "at the same time. A latent update is how much an observation moved the",
        "predicted state of a process, standardised."),
      read = paste(
        "Under the model both have mean 0 and variance 1, whatever they are",
        "plotted against. Red points are means within bins of the horizontal",
        "axis, with 95% intervals, which should scatter around the dashed line;",
        "with 'Squared' the plot shows variance instead of mean, against 1."),
      nxt = list(c("Score tests", "score"), c("Changes", "changes"))),

    errors_clock = list(means = paste(
      "Means that rise and fall over the period suggest a rhythm the model lacks;",
      "squared values that do suggest variability that follows the clock. The",
      "period is in the data's time units: 24 is a day if time is in hours.")),
    errors_time = list(means = paste(
      "A trend in the means suggests a level that changes over the study; in",
      "squared values, variability that changes. The score tests' stability",
      "family tests parameters for change over time.")),
    errors_gap = list(means = paste(
      "Means that depend on the time since the previous row suggest dynamics that",
      "are wrong over some intervals: a process that returns to its mean faster or",
      "slower than modelled. Squared values that grow with the gap suggest an",
      "innovation variance that is wrong.")),
    errors_predicted = list(means = paste(
      "Means that change with the predicted state suggest dynamics that depend on",
      "the state; squared values that change suggest innovations whose size",
      "depends on it. The score tests of state dependence and of volatility test",
      "these.")),
    errors_subject = list(means = paste(
      "Each point is one subject's mean, subjects in order. Under the model most",
      "intervals cover the dashed line; many that do not suggest person",
      "differences the model does not capture -- with 'Squared', subjects who",
      "differ in variability.")),

    score = list(
      what = paste(
        "Each test asks whether the model would fit better with one relaxation it",
        "does not contain, without refitting: the slope of the log likelihood in",
        "that direction at the fitted model."),
      read = paste(
        "Points left of the dashed line (.05) indicate a relaxation; p is adjusted",
        "within each family (Benjamini-Hochberg). The table's estimate is a",
        "one-step guess at the relaxation's size, for screening: refit before",
        "reading sizes. Relaxations sharing a class letter explain the same",
        "signal, and the data cannot tell them apart at this order; refit with the",
        "most plausible."),
      means = NULL,
      nxt = list(c("Changes", "changes"))),

    score_heterogeneity = list(means = paste(
      "Whether a parameter differs between subjects more than one shared value",
      "allows: an unmodelled random effect. One sided. It responds to other",
      "misfits too -- a subject-varying drift also moves the diffusion's test,",
      "and a missing nonlinearity moves several -- so read it as a pointer.")),
    score_covariates = list(means = paste(
      "Whether a subject-level covariate the model does not include would predict",
      "its parameters. The joint test per covariate is the screen; the rows per",
      "parameter say where the effect would go.")),
    score_statedependence = list(means = paste(
      "Whether a drift coefficient varies with a latent state: a term in an",
      "equation's drift that is a product of states. 'reads' gives the",
      "coefficients it could be, which the data cannot tell apart at this order.")),
    score_volatility = list(means = paste(
      "Whether a process's innovations are larger at higher (or lower) values of a",
      "state, as when negative affect is more variable when high.")),
    score_level = list(means = paste(
      "Whether a parameter shared by all subjects -- a drift, a diffusion, a",
      "measurement error -- depends on a subject's level, the random intercept.",
      "Where levels sit in the intercepts the latent states are deviations from",
      "them, so the state dependence and volatility tests cannot see this.")),
    score_fixed = list(means = paste(
      "Whether freeing a cell the model fixes at zero -- a cross effect, a",
      "covariance, a cross loading, a predictor effect -- would improve the fit:",
      "the modification index, with the expected parameter change.")),
    score_instability = list(means = paste(
      "Whether parameters are stable across the data, ordered by time and by",
      "each latent's predicted state. Ordered by a state, this tests state",
      "dependence of any form.")),

    proposals = list(
      what = paste(
        "The changes the checks point to: relaxations from the score tests, and",
        "structural changes from the adequacy families -- a process of an item's",
        "own, a process two items share, a slow process beneath a latent, a cycle,",
        "a second order. Ranked within each kind by the evidence, p."),
      read = paste(
        "A structural change's p is the adequacy evidence for it, not a test of",
        "the change itself (a cycle is also scored before refitting, which sets",
        "its rank); a second order has no p, since no check measures it",
        "directly."),
      means = NULL,
      nxt = list(c("Try a change", "changes"))),

    changes = list(
      what = "Refit the current model with changes the checks propose.",
      read = paste(
        "Select one or more and refit. They are tried in the order listed; the",
        "first that improves the fit by the likelihood ratio test, at alpha",
        "divided by the number tried, is kept and becomes a new model in the",
        "Model selector. Run its checks again there: a change often removes more",
        "than the misfit that proposed it, or shifts it elsewhere. Every refit",
        "tried, kept or not, is listed on the right."),
      means = paste(
        "Each change kept because these data favoured it makes the model fit",
        "these data better than new data. Prefer changes you can interpret."),
      nxt = list(c("Back to the checks", "overview"))),

    search = list(
      what = paste(
        "A search made by ctModelImprove(): each row is one refit, in the order",
        "tried. The line runs from the log likelihood its round started at to the",
        "one the refit reached, both relative to the starting fit; filled points",
        "were kept, open ones rejected by the criterion."),
      read = paste(
        "The history gives each change's screening p, the log likelihood gained,",
        "the parameters added and the criterion's verdict. Pruning rows try",
        "dropping each kept change at the end."),
      means = NULL, nxt = NULL),

    parameters = list(
      what = "The fitted population means, on the parameters' natural scale.",
      read = paste(
        "Read them with the model's specification. What dynamics imply over a",
        "time interval is easier to see in ctsem's dynamics plots",
        "(ctDiscretePars) than in the drift values themselves."),
      means = NULL, nxt = NULL),

    report = list(
      what = paste(
        "The views added with 'Add to report', each kept as it was shown, with the",
        "model it was of."),
      read = paste(
        "Reorder, remove and add notes, then download one HTML file. It needs",
        "nothing to open; print it from a browser for a PDF."),
      means = NULL, nxt = NULL)
  )
}

# A link to another page of the explorer.
ctgui_explore_goto <- function(label, page) {
  shiny::tags$a(href = "#", class = "me-3", label,
    onclick = sprintf(
      "Shiny.setInputValue('goto', '%s', {priority: 'event'}); return false;", page))
}

#' An explanation block
#'
#' The first line, what the view shows, is always there; how to read it, what
#' it could mean and where to go next come with full explanations.
#'
#' @param key A key of `ctgui_explore_help()`.
#' @param full Whether to give the whole explanation.
#' @param means Text replacing the entry's own `means`.
#' @param reading A sentence about this result, shown first.
#' @return A tag, or `NULL` for an unknown key.
#' @keywords internal
ctgui_explore_help_ui <- function(key, full = TRUE, means = NULL, reading = NULL) {
  h <- ctgui_explore_help()[[key]]
  if (is.null(h)) return(NULL)
  means <- means %||% h$means
  part <- function(label, text) if (!is.null(text) && nzchar(text))
    shiny::tags$p(class = "mb-1", shiny::tags$strong(label), " ", text)
  shiny::div(class = "explore-help small mb-2",
    if (!is.null(reading)) shiny::tags$p(class = "mb-1 fw-semibold", reading),
    shiny::tags$p(class = "mb-1 text-muted", h$what),
    if (full) shiny::tagList(
      part("How to read it.", h$read),
      part("What it could mean.", means),
      if (length(h$nxt)) shiny::tags$p(class = "mb-1", shiny::tags$strong("Next."), " ",
        lapply(h$nxt, function(n) ctgui_explore_goto(n[1], n[2])))))
}

# The overview's guide: the steps, each with whether it has been done for
# this model.
ctgui_explore_workflow_ui <- function(entry, full = TRUE) {
  h <- ctgui_explore_help()$workflow
  done <- c(adequacy = !is.null(entry$adequacy), errors = !is.null(entry$adequacy$errors),
    score = !is.null(entry$score), changes = !is.null(entry$proposals),
    report = FALSE)
  shiny::div(class = "explore-help",
    shiny::tags$p(h$what),
    shiny::tags$ol(lapply(h$steps, function(s) shiny::tags$li(class = "mb-1",
      ctgui_explore_goto(s[1], s[2]),
      if (isTRUE(done[s[2]])) shiny::tags$span(class = "badge text-bg-success ms-1", "done")
      else if (s[2] %in% c("adequacy", "score")) shiny::tags$span(
        class = "badge text-bg-secondary ms-1", "not run"),
      if (full) shiny::tags$div(class = "small text-muted", s[3])))),
    if (full) shiny::tags$p(class = "small", shiny::tags$strong("A caution."), " ",
      h$caution))
}
