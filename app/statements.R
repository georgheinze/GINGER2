## null-default operator (base R >= 4.4 has it; defined here for older R versions)
if (!exists("%||%", mode = "function")) `%||%` <- function(x, y) if (is.null(x)) y else x

## GINGER2 - generated statements (Classic GINGER and design assistant)
##
## Four styles with the same information:
##   1 protocol, one paragraph (present tense)
##   2 protocol, short list (present tense)
##   3 compact, for word-limited forms
##   4 methods section of a paper (past tense)

statement_styles <- c("1: Protocol, one paragraph" = 1, "2: Protocol, list" = 2,
                      "3: Compact (word-limited forms)" = 3, "4: Methods section (past tense)" = 4)

ginger_url <- "https://clinicalbiometrics.shinyapps.io/GINGER2/"

and_join <- function(x) if (length(x) <= 1) paste(x) else paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])

## --------------------------------------------------------------------------
## building blocks

st_citation <- function(style) switch(as.character(style),
  "1" = paste0(" The GINGER2 tool of the Institute of Clinical Biometrics, Medical University of Vienna (", ginger_url, "), was used for sample size calculation."),
  "2" = paste0("\nCalculated with the GINGER2 tool of the Institute of Clinical Biometrics, Medical University of Vienna (", ginger_url, ")."),
  "3" = paste0(" Calculated with GINGER2 (Institute of Clinical Biometrics, Medical University of Vienna; ", ginger_url, ")."),
  "4" = paste0("The sample size was calculated with the GINGER2 tool of the Institute of Clinical Biometrics, Medical University of Vienna (", ginger_url, "). "))

## significance level, incl. Bonferroni correction for several outcome variables
st_level <- function(sl, m, familywise, short = FALSE) {
  lev <- if (short) paste0(if (familywise) "familywise " else "", "\u03b1 = ", sl) else
    paste0(if (familywise) "familywise " else "", "significance level of ", sl)
  if (m > 1) lev <- paste0(lev, if (short) paste0(", divided by ", m, " outcome variables to ", signif(sl / m, 3)) else
                             paste0(", divided by ", m, " outcome variables to ", signif(sl / m, 3)))
  lev
}

## balanced allocation of sex and runs within each group
st_alloc <- function(n, sex, runs) {
  if (sex && runs > 1) paste0(n / (2 * runs), " animals of each sex per run in each group") else
  if (sex) paste0(n / 2, " animals of each sex in each group") else
  if (runs > 1) paste0(n / runs, " animals per run in each group") else NULL
}

## units within which the residual SD is defined
st_within <- function(sex, runs, base = "groups") {
  if (!sex && runs == 1) return(base)
  and_join(c("group", if (sex) "sex", if (runs > 1) "replication run"))
}

## model terms for sex and runs, appended to the group terms
st_model <- function(group_terms, sex, interaction, runs, plus = FALSE) {
  covs <- c(if (sex) "sex", if (interaction) "the sex-by-group interaction",
            if (runs > 1) paste0("replication run (", runs, " runs)"))
  if (!length(covs)) return(paste0("a linear model with ", group_terms))
  add <- if (interaction) "" else if (length(covs) > 1) " as additive effects" else " as an additive effect"
  if (plus) paste0("a linear model with ", group_terms, ", plus ", and_join(covs), add) else
    paste0("a linear model with ", and_join(c(group_terms, covs)), add)
}

design_description <- function(factors, present) {
  dims <- paste(lengths(factors), collapse = " \u00d7 ")
  lv <- paste(paste0(names(factors), ": ", vapply(factors, paste, "", collapse = ", ")), collapse = "; ")
  if (length(factors) == 1)
    return(paste0("one-factor design (", lv, ")"))
  paste0(if (all(present)) "" else "incomplete ", dims, " factorial design",
         if (all(present)) "" else paste0(" with ", sum(present), " of ", length(present), " combinations"),
         " (", lv, ")")
}

## compact design description, e.g. 2 x 3 factorial design Treatment [vehicle, drug] x Genotype [WT, KO]
design_compact <- function(factors, present) {
  fl <- paste(paste0(names(factors), " [", vapply(factors, paste, "", collapse = ", "), "]"), collapse = " \u00d7 ")
  if (length(factors) == 1) return(paste0("one-factor design ", fl))
  paste0(paste(lengths(factors), collapse = " \u00d7 "), " factorial design ", fl,
         if (!all(present)) paste0(", ", sum(present), " of ", length(present), " combinations") else "")
}

st_wrap <- function(parts) paste(parts[!vapply(parts, is.null, TRUE) & nzchar(unlist(lapply(parts, function(x) if (is.null(x)) "" else x)))], collapse = "")

## SD from a pilot experiment: wording of the power and an explanatory note
st_is_pilot <- function(sdp) !is.null(sdp) && identical(sdp$source, "pilot")
st_pct <- function(x) if (x < 0.005) "below 1%" else if (x > 0.995) "above 99%" else paste0(round(100 * x), "%")
## "at least 80% power" / "an expected power of at least 80%"; short: "≥80% power"
st_power_txt <- function(sdp, power, short = FALSE) {
  if (short) return(paste0("\u2265", power, "% ", if (st_is_pilot(sdp)) "expected power" else "power"))
  if (st_is_pilot(sdp)) paste0("an expected power of at least ", power, "%") else paste0("at least ", power, "% power")
}
## note: style 1 (sentence), 4 (sentence, past tense), 2 (list line), 3 (inside parentheses)
st_sd_note <- function(sdp, power, prob, style = 1) {
  if (!st_is_pilot(sdp)) return("")
  pr <- st_pct(prob)
  switch(as.character(style),
    "1" = paste0(" The standard deviation was estimated in a pilot experiment with ", sdp$n_pilot,
                 " animals; the expected power is the power averaged over the uncertainty of this estimate (",
                 sdp$df, " degrees of freedom), and the probability that the actual power is below ", power, "% is ", pr, "."),
    "4" = paste0(" The standard deviation had been estimated in a pilot experiment with ", sdp$n_pilot,
                 " animals; the expected power was the power averaged over the uncertainty of this estimate (",
                 sdp$df, " degrees of freedom), and the probability that the actual power was below ", power, "% was ", pr, "."),
    "2" = paste0("\nUncertainty of the standard deviation: estimated in a pilot experiment with ", sdp$n_pilot,
                 " animals (", sdp$df, " degrees of freedom); power averaged over this uncertainty; probability that the actual power is below ",
                 power, "%: ", pr, "."),
    "3" = paste0("; SD from a pilot with n = ", sdp$n_pilot, ", power averaged over its uncertainty, P(power < ", power, "%) = ", pr))
}

## --------------------------------------------------------------------------
## Classic GINGER
## p: list(sl, m, method, k, j, effects, G, power, diff, std, name, unit, n,
##         sex, interaction, runs, df, sdp); std is the SD used for planning,
##         sdp (optional) the result of sd_planning()
compute_statement <- function(p, style = 1) {
  sdp <- p$sdp %||% list(s = p$std, used = p$std, source = "large")
  sdd <- sd_shown(sdp)
  note <- function(st) st_sd_note(sdp, p$power, p$prob_below, st)
  style <- as.numeric(style)
  past <- style == 4
  k <- p$k; n <- p$n; N <- k * n
  cov <- p$sex || p$runs > 1
  ## family of comparisons
  if (!p$effects) {
    L <- switch(p$method, Tukey = k * (k - 1) / 2, Dunnett = k - 1, Bonferroni = p$j, None = 1)
    fam <- if (k == 2) paste0("the comparison of the 2 groups", if (!cov) " (two-sample t-test)" else "") else
      switch(p$method,
        Tukey = paste0("the ", L, " pairwise comparisons between the ", k, " groups (Tukey's HSD correction)"),
        Dunnett = if (L == 1) "the comparison of the experimental group with the control group" else
          paste0("the ", L, " comparisons of experimental groups with a control group (Dunnett's correction)"),
        Bonferroni = if (L == 1) paste0("the pre-specified comparison between 2 of the ", k, " groups") else
          paste0("the ", L, " pre-specified comparisons between the ", k, " groups (Bonferroni correction)"),
        None = paste0("the pre-specified comparison between 2 of the ", k, " groups (no multiplicity correction)"))
    fam_short <- if (k == 2) "the comparison of the 2 groups" else
      switch(p$method,
        Tukey = paste0("each of the ", L, " pairwise comparisons"),
        Dunnett = if (L == 1) "the comparison with the control group" else paste0("each of the ", L, " comparisons with a control group"),
        Bonferroni = if (L == 1) "the pre-specified comparison" else paste0("each of the ", L, " pre-specified comparisons"),
        None = "the pre-specified comparison")
    meth_short <- if (k == 2) (if (!cov) ", two-sample t-test" else "") else
      switch(p$method, Tukey = ", Tukey's HSD correction", Dunnett = if (L == 1) "" else ", Dunnett's correction",
             Bonferroni = if (L == 1) "" else ", Bonferroni correction", None = ", no multiplicity correction")
    diff_txt <- "mean difference"
    groups_txt <- paste0(k, " groups (", N, " in total)")
    groups_short <- paste0(k, " groups, N = ", N)
  } else {
    G <- p$G
    L <- switch(p$method, Tukey = G * (G - 1) / 2, Dunnett = G - 1, Bonferroni = p$j, None = 1)
    fam <- if (L == 1) paste0("the comparison of the treatment effects (treated minus control) of 2 strata") else
      switch(p$method,
        Tukey = paste0("the ", L, " pairwise comparisons of the treatment effects (treated minus control) of the ", G, " strata (Tukey's HSD correction)"),
        Dunnett = paste0("the ", L, " comparisons of the treatment effects (treated minus control) of ", L, " strata with that of a reference stratum (Dunnett's correction)"),
        Bonferroni = paste0("the ", L, " pre-specified comparisons of the treatment effects (treated minus control) between the ", G, " strata (Bonferroni correction)"))
    if (p$method == "None") fam <- paste0(fam, " (no multiplicity correction)")
    fam_short <- if (L == 1) "the comparison of the treatment effects of 2 strata" else
      switch(p$method,
        Tukey = paste0("each of the ", L, " pairwise comparisons of treatment effects"),
        Dunnett = paste0("each of the ", L, " comparisons of treatment effects with a reference stratum"),
        Bonferroni = paste0("each of the ", L, " pre-specified comparisons of treatment effects"))
    meth_short <- if (L == 1) (if (p$method == "None") ", no multiplicity correction" else "") else
      switch(p$method, Tukey = ", Tukey's HSD correction", Dunnett = ", Dunnett's correction", Bonferroni = ", Bonferroni correction")
    diff_txt <- "difference between treatment effects"
    groups_txt <- paste0(k, " groups (", G, " strata, each with a treated and a control group; ", N, " in total)")
    groups_short <- paste0(k, " groups in ", G, " strata, N = ", N)
  }
  familywise <- L > 1 && p$method != "None"
  es <- abs(round(p$diff / p$std, 3))
  sd_name <- if (cov) paste0("residual standard deviation within ", st_within(p$sex, p$runs)) else "within-group standard deviation"
  model <- if (cov) paste0(st_model("group", p$sex, p$interaction, p$runs), " (", p$df, " error degrees of freedom)") else NULL
  alloc <- st_alloc(n, p$sex, p$runs)
  each <- if (L > 1) "each of " else ""
  verb <- if (past) "had" else "has"

  txt <- switch(as.character(style),
    "1" = paste0("With ", n, " animals in each of the ", groups_txt, ", ", each, fam,
                 ", tested two-sided at a ", st_level(p$sl, p$m, familywise), ", ", verb, " ", st_power_txt(sdp, p$power),
                 " to detect a ", diff_txt, " of ", p$diff, " ", p$unit, " in the primary outcome ", p$name,
                 ", assuming a ", sd_name, " of ", sdd, " ", p$unit, " (effect size ", es, ").", note(1),
                 if (cov) paste0(" The calculation assumes analysis by ", model, ", with a balanced allocation of ", alloc, ".") else "",
                 st_citation(1)),
    "2" = paste0("Sample size: ", n, " animals in each of the ", groups_txt, ".",
                 "\nComparisons: ", fam, "; two-sided, ", st_level(p$sl, p$m, familywise), ".",
                 if (st_is_pilot(sdp)) "\nExpected power: at least " else "\nPower: at least ", p$power, "% for ", if (L > 1) "each comparison" else "the comparison", " to detect a ", diff_txt, " of ",
                 p$diff, " ", p$unit, " in the primary outcome ", p$name, " (", sd_name, " ", sdd, " ", p$unit,
                 ", effect size ", es, ").", note(2),
                 if (cov) paste0("\nAssumed analysis: ", sub("^a l", "L", model), "; balanced allocation of ", alloc, ".") else "",
                 st_citation(2)),
    "3" = paste0(n, " animals per group (", groups_short, ") provide ", st_power_txt(sdp, p$power, short = TRUE), " for ", fam_short,
                 " (two-sided, ", st_level(p$sl, p$m, familywise, short = TRUE), meth_short, ") to detect a ", diff_txt, " of ",
                 p$diff, " ", p$unit, " in the primary outcome ", p$name, " (", if (cov) paste0("residual SD within ", st_within(p$sex, p$runs)) else "within-group SD",
                 " ", sdd, " ", p$unit, ", effect size ", es, note(3),
                 if (cov) paste0("; ", sub("^a linear", "linear", sub(" error degrees of freedom", " error df", model)), ", ", alloc) else "", ").",
                 st_citation(3)),
    "4" = paste0(st_citation(4), "With ", n, " animals in each of the ", groups_txt, ", ", each, fam,
                 ", tested two-sided at a ", st_level(p$sl, p$m, familywise), ", ", verb, " ", st_power_txt(sdp, p$power),
                 " to detect a ", diff_txt, " of ", p$diff, " ", p$unit, " in the primary outcome ", p$name,
                 ", assuming a ", sd_name, " of ", sdd, " ", p$unit, " (effect size ", es, ").", note(4),
                 if (cov) paste0(" The calculation assumed analysis by ", model, ", with a balanced allocation of ", alloc, ".") else ""))
  txt
}

## --------------------------------------------------------------------------
## Design assistant

## compact description of the comparisons of one question
question_compact <- function(q, factors) {
  within_txt <- function(within) {
    if (!length(within)) return("")
    if (length(within) == 1) return(paste0(" within each level of ", within, " (", paste(factors[[within]], collapse = ", "), ")"))
    paste0(" within each of the ", prod(lengths(factors[within])), " combinations of ", and_join(within))
  }
  avg_txt <- function(av) if (length(av)) paste0(", averaged over ", and_join(av)) else ""
  switch(q$type,
    levels = {
      lv <- factors[[q$f]]
      core <- if (q$pairs == "reference") {
        a <- setdiff(lv, q$ref)
        if (length(a) == 1) paste0(a, " vs. ", q$ref) else paste0("each of ", and_join(a), " vs. ", q$ref)
      } else if (length(lv) == 2) paste0(lv[2], " vs. ", lv[1]) else
        paste0("all pairs of ", q$f, " levels (", and_join(lv), ")")
      paste0(core, within_txt(q$within), avg_txt(q$averaged))
    },
    interaction = {
      fl <- factors[[q$f]]; hl <- factors[[q$h]]
      a <- setdiff(fl, q$ref_f)
      eff <- if (length(a) == 1) paste0("the ", a, " effect (", a, " minus ", q$ref_f, ")") else
        paste0("the effects of ", and_join(a), " (each minus ", q$ref_f, ")")
      betw <- if (q$pairs == "reference") paste0(" in ", paste(setdiff(hl, q$ref_h), collapse = " and in "), " vs. that in ", q$ref_h, " (", q$h, ")") else
        if (length(hl) == 2) paste0(" in ", hl[2], " vs. that in ", hl[1], " (", q$h, ")") else
          paste0(" compared between all pairs of ", q$h, " levels (", and_join(hl), ")")
      paste0(eff, betw, within_txt(q$within), avg_txt(q$averaged))
    },
    cells = paste0(q$cell_i, " vs. ", q$cell_j))
}

## index ranges, e.g. 1-3 or 4, 6
st_ranges <- function(idx) {
  idx <- sort(idx); out <- character(0); s <- idx[1]; e <- idx[1]
  for (i in idx[-1]) { if (i == e + 1) e <- i else { out <- c(out, if (s == e) s else paste0(s, "\u2013", e)); s <- e <- i } }
  out <- c(out, if (s == e) s else paste0(s, "\u2013", e))
  paste(out, collapse = ", ")
}

## model terms in terms of the factors of the design
st_model_terms <- function(factors, present) {
  fn <- names(factors); nf <- length(fn)
  if (!all(present)) return(paste0("one mean for each of the ", sum(present), " included combinations of ", and_join(fn)))
  if (nf == 1) fn else if (nf == 2) paste0(fn[1], ", ", fn[2], " and their interaction") else
    paste0(paste(fn, collapse = ", "), " and all their interactions")
}

## res: result of design_n plus sex, interaction, runs; settings: sl, m, power, std, method
design_statement <- function(res, fam, questions, factors, present, settings, name, unit, style = 1) {
  style <- as.numeric(style); past <- style == 4
  fn <- names(factors); L <- nrow(fam$C); n <- res$n
  method <- settings$method
  familywise <- L > 1 && method != "none"
  meth_long <- if (L == 1) "" else switch(method,
    maxt = " with the maximum-t method (multivariate t distribution)",
    bonferroni = " with Bonferroni correction", none = " without correction for multiple testing")
  meth_mid <- if (L == 1) "" else switch(method, maxt = ", maximum-t method based on the multivariate t distribution",
    bonferroni = ", Bonferroni correction", none = ", no correction for multiple testing")
  meth_short <- if (L == 1) "" else switch(method, maxt = ", maximum-t method/multivariate t",
    bonferroni = ", Bonferroni correction", none = ", no multiplicity correction")
  ## comparisons grouped by question and relevant difference
  grp <- unique(data.frame(q = fam$question, d = fam$delta))
  items <- lapply(seq_len(nrow(grp)), function(i) {
    idx <- which(fam$question == grp$q[i] & fam$delta == grp$d[i])
    list(idx = idx, txt = question_compact(questions[[grp$q[i]]], factors), d = grp$d[i])
  })
  num <- function(it) if (L > 1) paste0("(", st_ranges(it$idx), ") ") else ""
  dtxt <- function(d) paste0(d, if (nzchar(unit)) paste0(" ", unit) else "")
  cmp_long <- paste(vapply(items, function(it) paste0(num(it), it$txt, ", with a smallest biologically relevant difference of ", dtxt(it$d)), ""), collapse = "; ")
  cmp_list <- paste(vapply(items, function(it) paste0(num(it), it$txt, "; smallest biologically relevant difference ", dtxt(it$d)), ""), collapse = ";\n")
  cmp_short <- and_join(vapply(seq_along(items), function(i) paste0(items[[i]]$txt, " (", if (i == 1) "smallest relevant difference \u0394 = " else "\u0394 = ", dtxt(items[[i]]$d), ")"), ""))
  cmp_past <- paste(vapply(items, function(it) paste0(it$txt, " (smallest biologically relevant difference ", dtxt(it$d), ")"), ""), collapse = "; ")
  design <- design_description(factors, present)
  groups_n <- paste0(n, " animals in each of the ", res$cells, " groups (", res$total, " in total)")
  model <- st_model(st_model_terms(factors, present), res$sex, res$interaction, res$runs, plus = TRUE)
  alloc <- st_alloc(n, res$sex, res$runs)
  within <- st_within(res$sex, res$runs)
  sdp <- settings$sdp %||% list(s = settings$std, used = settings$std, source = "large")
  sdu <- paste0(sd_shown(sdp), if (nzchar(unit)) paste0(" ", unit) else "")
  note <- function(st) st_sd_note(sdp, settings$power, res$prob_below, st)
  ncmp <- if (L > 1) paste0("each of ", L, " pre-specified comparisons") else "the pre-specified comparison"
  name_txt <- paste0("the primary outcome ", name)

  switch(as.character(style),
    "1" = paste0("A ", design, " with ", groups_n, " gives ", st_power_txt(sdp, settings$power), " for ", ncmp, " of ", name_txt,
                 ", tested two-sided at a ", st_level(settings$sl, settings$m, familywise), meth_long, ": ", cmp_long, ".",
                 " The calculation assumes analysis by ", model, " (", res$df, " error degrees of freedom)",
                 if (!is.null(alloc)) paste0(", a balanced allocation of ", alloc) else "",
                 " and a residual standard deviation of ", sdu, " within ", within, ".", note(1), st_citation(1)),
    "2" = paste0("With ", n, " animals in each of the ", res$cells, " groups of a ", design, ", ", res$total, " in total, ",
                 if (L > 1) paste0("each of the following ", L, " comparisons") else "the following comparison",
                 " of ", name_txt, " has ", st_power_txt(sdp, settings$power), " (two-sided, ",
                 st_level(settings$sl, settings$m, familywise), meth_mid, "):\n", cmp_list, ".",
                 "\nAssumed analysis: ", sub("^a l", "L", model), " (", res$df, " error degrees of freedom)",
                 if (!is.null(alloc)) paste0("; balanced allocation of ", alloc) else "",
                 "; residual standard deviation within ", within, " ", sdu, ".", note(2), st_citation(2)),
    "3" = paste0(n, " animals per group (", design_compact(factors, present), "; ", res$cells, " groups, N = ", res$total, ") provide ", st_power_txt(sdp, settings$power, short = TRUE),
                 " for ", if (L > 1) paste0("each of ", L, " comparisons") else "the comparison", " of ", name_txt,
                 " (two-sided, ", st_level(settings$sl, settings$m, familywise, short = TRUE), meth_short, "): ", cmp_short,
                 ", assuming a residual SD of ", sdu, " within ", within, " in ", model, " (", res$df, " error df",
                 if (!is.null(alloc)) paste0("; ", alloc) else "", note(3), ").", st_citation(3)),
    "4" = paste0(st_citation(4), "The experiment had a ", design, " with ", groups_n, ". This gave ", st_power_txt(sdp, settings$power),
                 " for ", ncmp, " of ", name_txt, ", tested two-sided at a ", st_level(settings$sl, settings$m, familywise),
                 meth_long, ": ", cmp_past, ". The calculation assumed analysis by ", model, " (", res$df, " error degrees of freedom)",
                 if (!is.null(alloc)) paste0(", a balanced allocation of ", alloc) else "",
                 " and a residual standard deviation of ", sdu, " within ", within, ".", note(4)))
}
