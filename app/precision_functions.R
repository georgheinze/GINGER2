## GINGER2 - Precision tab: sample size for estimating group means or standard
## deviations with a desired precision (descriptive or exploratory experiments).
##
## Groups: combinations of factor levels (as in the design assistant), G groups
## with n animals each. Normally distributed outcome within groups.
##
## Group means: confidence interval  mean +/- t(1 - alpha/2, df) * s / sqrt(n),
##   s = pooled SD of all groups (df = G (n - 1), linear model with one mean per
##   group) or the SD of the respective group (df = n - 1).
##   Criteria for the half-width target w:
##   - assurance: P(half-width <= w) >= gamma; with sigma known,
##       P(chi^2_df <= df n w^2 / (t^2 sigma^2));
##     with an SD s_p from a pilot experiment (nu_p df), s^2 / s_p^2 ~ F(df, nu_p):
##       P(F(df, nu_p) <= n w^2 / (t^2 s_p^2))
##   - expected half-width: t E(s) / sqrt(n) <= w, E(s) = c4(df) sigma; with a pilot SD,
##       E(sigma) = s_p sqrt(nu_p / 2) Gamma((nu_p - 1) / 2) / Gamma(nu_p / 2)
## Standard deviation (groupwise: df = n - 1; common/pooled: df = G (n - 1)):
##   - probability formulation: P(|s / sigma - 1| <= r) =
##       P(df (1 - r)^2 <= chi^2_df <= df (1 + r)^2) >= gamma
##   - CI formulation: the (1 - alpha) CI for sigma,
##       [s sqrt(df / chi^2_{df, 1 - alpha/2}), s sqrt(df / chi^2_{df, alpha/2})],
##     deviates from s by at most r (relative to s) on both sides.

c4 <- function(df) sqrt(2 / df) * exp(lgamma((df + 1) / 2) - lgamma(df / 2))

prec_df <- function(n, G, pooled) if (pooled) G * (n - 1) else n - 1

## expected value of sigma given a pilot SD s_p with nu_p df (confidence distribution)
pilot_mean_sigma <- function(s_p, nu_p)
  if (nu_p > 1) s_p * sqrt(nu_p / 2) * exp(lgamma((nu_p - 1) / 2) - lgamma(nu_p / 2)) else Inf

## evaluation of a sample size n
## settings (list): target ("mean" or "sd"), G, pooled, conf (e.g. 0.95), gamma (e.g. 0.9)
##   mean: w (target half-width, absolute), sigma (SD or pilot SD; for half-widths in SD
##         units: sigma = 1 and w = multiple of the SD), nu_p (NA or pilot df),
##         criterion ("assurance" or "expected")
##   sd:   r (relative precision, e.g. 0.2), formulation ("probability" or "ci")
prec_eval <- function(n, st) {
  df <- prec_df(n, st$G, st$pooled)
  if (df < 1) return(NULL)
  a <- 1 - st$conf
  if (st$target == "mean") {
    tq <- qt(1 - a / 2, df)
    q <- n * st$w^2 / (tq^2 * st$sigma^2)
    pilot <- !is.na(st$nu_p %||% NA)
    prob <- if (pilot) pf(q, df, st$nu_p) else pchisq(df * q, df)
    e_sigma <- if (pilot) pilot_mean_sigma(st$sigma, st$nu_p) else st$sigma
    out <- list(n = n, df = df, t = tq, prob = prob,
                hw_at_sigma = tq * st$sigma / sqrt(n),        # half-width if s equals sigma (or the pilot SD)
                expected_hw = tq * c4(df) * e_sigma / sqrt(n))
    out$ok <- if (st$criterion == "assurance") prob >= st$gamma else out$expected_hw <= st$w
  } else {
    r <- st$r
    prob <- pchisq(df * (1 + r)^2, df) - pchisq(df * max(0, 1 - r)^2, df)
    lo <- sqrt(df / qchisq(1 - a / 2, df)); hi <- sqrt(df / qchisq(a / 2, df))
    out <- list(n = n, df = df, prob = prob, ci_lo = lo, ci_hi = hi, ci_dev = max(hi - 1, 1 - lo))
    out$ok <- if (st$formulation == "probability") prob >= st$gamma else out$ci_dev <= r
  }
  out
}

## smallest n per group (at least 2) meeting the target; NULL if more than n_max
prec_n <- function(st, n_min = 2, n_max = 2000) {
  for (n in n_min:n_max) {
    e <- prec_eval(n, st)
    if (!is.null(e) && isTRUE(e$ok)) {
      e$G <- st$G; e$total <- st$G * n
      e$prev <- if (n > n_min) prec_eval(n - 1, st) else NULL   # one animal fewer
      return(e)
    }
  }
  NULL
}

## settings check; returns NULL or an error message
prec_check <- function(st) {
  bad <- function(x) is.null(x) || length(x) != 1 || is.na(x)
  if (bad(st$conf) || st$conf <= 0.5 || st$conf >= 1) return("The confidence level must be between 50 and 100 percent.")
  if (st$target == "mean") {
    if (bad(st$w) || st$w <= 0) return("Please specify a positive target half-width.")
    if (bad(st$sigma) || st$sigma <= 0) return("Please specify a positive standard deviation.")
    if (st$criterion == "assurance" && (bad(st$gamma) || st$gamma <= 0 || st$gamma >= 1))
      return("The probability (assurance) must be between 0 and 100 percent.")
    if (!is.na(st$nu_p %||% NA) && st$criterion == "expected" && st$nu_p < 2)
      return("The expected half-width with an SD from a pilot experiment requires at least 3 animals in the pilot experiment.")
  } else {
    if (bad(st$r) || st$r <= 0 || st$r >= 1) return("The relative precision must be between 0 and 100 percent.")
    if (st$formulation == "probability" && (bad(st$gamma) || st$gamma <= 0 || st$gamma >= 1))
      return("The probability must be between 0 and 100 percent.")
  }
  NULL
}

## ---------------------------------------------------------------------------
## statements (four styles as in the other tabs)
## st: settings as above plus hw_type ("absolute", "sd", "relative"), hw_value (as entered),
##     mu0 (assumed mean for relative half-widths), sdp (sd_planning result, for means)
prec_num <- function(x, d = 3) format(signif(x, d))
prec_pct <- function(x) paste0(format(round(100 * x, 1), nsmall = 1), "%")

precision_statement <- function(res, st, factors, present, name, unit, style = 1) {
  style <- as.character(style)
  u <- if (nzchar(unit %||% "")) paste0(" ", unit) else ""
  G <- st$G; n <- res$n
  past <- style == "4"
  design <- if (G == 1) "a single group" else design_description(factors, present)
  groups_n <- if (G == 1) paste0(n, " animals") else
    paste0(n, " animals in each of the ", G, " groups (", res$total, " in total)")
  groups_short <- if (G == 1) paste0("N = ", n) else paste0(G, " groups, N = ", res$total)
  each <- if (G == 1) "" else if (style == "3") " per group" else " in each group"
  conf <- paste0(round(100 * st$conf, 1), "%")
  gam <- paste0(round(100 * st$gamma, 1), "%")
  is_ <- if (past) "was" else "is"; has_ <- if (past) "had" else "has"
  if (st$target == "mean") {
    sdp <- st$sdp %||% list(source = "large")
    pilot <- identical(sdp$source, "pilot") && st$hw_type != "sd"
    sd_basis <- if (st$pooled) paste0("the pooled standard deviation of all groups (linear model with one mean per group, ",
                                      res$df, " degrees of freedom)") else
      paste0("the standard deviation of the respective group (", res$df, " degrees of freedom)")
    sd_basis_short <- if (st$pooled) paste0("pooled SD, ", res$df, " df") else paste0("SD of each group, ", res$df, " df")
    target <- switch(st$hw_type,
      absolute = paste0(format(st$w), u),
      sd = paste0(format(st$hw_value), " times the within-group standard deviation"),
      relative = paste0(format(st$hw_value), "% of the assumed mean of ", format(st$mu0), u, " (", format(signif(st$w, 4)), u, ")"))
    target_short <- switch(st$hw_type, absolute = paste0(format(st$w), u), sd = paste0(format(st$hw_value), " SD"),
                           relative = paste0(format(st$hw_value), "% of ", format(st$mu0), u))
    sd_txt <- if (st$hw_type == "sd") "" else
      paste0(", assuming a within-group standard deviation of ", format(st$sigma), u,
             if (pilot) paste0(" estimated in a pilot experiment with ", sdp$n_pilot, " animals, whose uncertainty ",
                               if (past) "was" else "is", " taken into account (", sdp$df, " degrees of freedom)") else "")
    sd_short <- if (st$hw_type == "sd") "" else
      paste0("; SD ", format(st$sigma), u, if (pilot) paste0(" from a pilot with n = ", sdp$n_pilot) else "")
    if (st$criterion == "assurance") {
      claim <- paste0(has_, " a half-width of at most ", target, " with a probability of at least ", gam,
                      " (assurance; achieved: ", prec_pct(res$prob), ")")
      claim_short <- paste0("half-width \u2264 ", target_short, " with probability \u2265", gam, " (", prec_pct(res$prob), ")")
    } else {
      claim <- paste0(has_, " an expected half-width of at most ", target, " (achieved: ", prec_num(res$expected_hw, 4), u, ")")
      claim_short <- paste0("expected half-width \u2264 ", target_short, " (", prec_num(res$expected_hw, 4), u, ")")
    }
    obj <- paste0("the ", conf, " confidence interval for the mean ", name, each)
    txt <- switch(style,
      "1" = paste0("With ", groups_n, " of a ", design, ", ", obj, ", based on ", sd_basis, ", ", claim, sd_txt,
                   ". The calculation assumes normally distributed data.", st_citation(1)),
      "2" = paste0("Sample size: ", groups_n, if (G > 1) paste0(" of a ", design) else "", ".",
                   "\nAim: estimation of the mean ", name, each, " with a ", conf, " confidence interval based on ", sd_basis, ".",
                   "\nPrecision: ", if (st$criterion == "assurance") paste0("half-width of at most ", target, " with a probability of at least ", gam,
                     " (assurance; achieved: ", prec_pct(res$prob), ")") else paste0("expected half-width of at most ", target,
                     " (achieved: ", prec_num(res$expected_hw, 4), u, ")"), ".",
                   if (st$hw_type != "sd") paste0("\nAssumed within-group standard deviation: ", format(st$sigma), u,
                     if (pilot) paste0(", estimated in a pilot experiment with ", sdp$n_pilot, " animals (uncertainty taken into account, ",
                                       sdp$df, " degrees of freedom)") else "", ".") else "",
                   "\nAssumption: normally distributed data.", st_citation(2)),
      "3" = paste0(n, " animals", if (G > 1) paste0(" per group (", design_compact(factors, present), "; ", groups_short, ")") else "",
                   " give a ", conf, " CI for the mean ", name, each, " with ", claim_short, " (", sd_basis_short, sd_short, "; normal data).",
                   st_citation(3)),
      "4" = paste0(st_citation(4), "With ", groups_n, " of a ", design, ", ", obj, ", based on ", sd_basis, ", ", claim, sd_txt,
                   ". The calculation assumed normally distributed data."))
  } else {
    which_sd <- if (st$pooled) paste0("the pooled within-group standard deviation of ", name, " (", res$df, " degrees of freedom)") else
      paste0("the standard deviation of ", name, if (G > 1) " in each group" else "", " (", res$df, " degrees of freedom)")
    which_short <- if (st$pooled) paste0("pooled SD of ", name, " (", res$df, " df)") else
      paste0("SD of ", name, if (G > 1) " per group" else "", " (", res$df, " df)")
    r <- paste0(round(100 * st$r, 1), "%")
    if (st$formulation == "probability") {
      claim <- paste0(if (past) "was" else "is", " within \u00b1", r, " of the true standard deviation with a probability of at least ",
                      gam, " (achieved: ", prec_pct(res$prob), ")")
      claim_short <- paste0("within \u00b1", r, " of the true SD with probability \u2265", gam, " (", prec_pct(res$prob), ")")
      lead <- paste0("the estimate of ", which_sd, " ")
      lead_short <- paste0("the estimated ", which_short, " is ")
    } else {
      claim <- paste0(if (past) "deviated" else "deviates", " from the estimate by at most ", r, " (from ", format(round(res$ci_lo, 3), nsmall = 3),
                      " to ", format(round(res$ci_hi, 3), nsmall = 3), " times the estimate)")
      claim_short <- paste0("within \u00b1", r, " of the estimate (", format(round(res$ci_lo, 3), nsmall = 3), "\u2013",
                            format(round(res$ci_hi, 3), nsmall = 3), " \u00d7 estimate)")
      lead <- paste0("the ", conf, " confidence interval for ", which_sd, " ")
      lead_short <- paste0("the ", conf, " CI for the ", which_short, " lies ")
    }
    txt <- switch(style,
      "1" = paste0("With ", groups_n, if (G > 1) paste0(" of a ", design) else "", ", ", lead, claim,
                   ". The calculation assumes normally distributed data.", st_citation(1)),
      "2" = paste0("Sample size: ", groups_n, if (G > 1) paste0(" of a ", design) else "", ".",
                   "\nAim: estimation of ", which_sd, ".",
                   "\nPrecision: ", if (st$formulation == "probability") paste0("estimate within \u00b1", r,
                     " of the true standard deviation with a probability of at least ", gam, " (achieved: ", prec_pct(res$prob), ")") else
                     paste0(conf, " confidence interval deviating from the estimate by at most ", r, " (from ",
                            format(round(res$ci_lo, 3), nsmall = 3), " to ", format(round(res$ci_hi, 3), nsmall = 3), " times the estimate)"), ".",
                   "\nAssumption: normally distributed data.", st_citation(2)),
      "3" = paste0(n, " animals", if (G > 1) paste0(" per group (", design_compact(factors, present), "; ", groups_short, ")") else "",
                   " ensure that ", lead_short, claim_short, " (normal data).", st_citation(3)),
      "4" = paste0(st_citation(4), "With ", groups_n, if (G > 1) paste0(" of a ", design) else "", ", ", lead, claim,
                   ". The calculation assumed normally distributed data."))
  }
  txt
}
