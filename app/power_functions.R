## GINGER2 - closed-form power and sample size computations
##
## Setting: k groups of n animals each, one continuous outcome analysed by a
## linear model (ANOVA) with group as factor and, optionally,
##   - sex as additive covariate (1 df) or with a sex-by-group interaction (k df),
##   - replication run as additive factor with R levels (R-1 df).
## Animals are assumed to be allocated in a balanced way (equal numbers per
## group x sex x run cell), so that group contrasts are orthogonal to the
## covariates. The variance of a pairwise group difference is then 2 sigma^2/n,
## where sigma is the residual SD (within group, sex and run), and only the
## error degrees of freedom change.
##
## Power is the per-comparison power of a simultaneous two-sided test
## (equivalently, the probability that the simultaneous confidence interval of a
## given pairwise difference excludes 0) when the true difference is psi*sigma:
##   P(|T| > c),  T ~ noncentral t(df, ncp = psi * sqrt(n/2)),
## where c is the critical value of the multiplicity correction.
##
## Comparisons of treatment effects between strata ("differences of
## differences"): the k = 2G groups are G strata (e.g. genotypes), each with a
## treated and a control group. The treatment effect of stratum g is
## d_g = mean(treated_g) - mean(control_g), with variance 2 sigma^2/n, and the
## d_g are independent. A comparison d_g - d_h is a contrast with sum of squared
## coefficients v = 4 (instead of 2 for a pairwise group comparison), so
##   ncp = psi * sqrt(n / v),
## where psi is the relevant difference between treatment effects divided by
## sigma. Comparisons of the d_g among each other have the same structure as
## comparisons of G group means, so the Tukey and Dunnett critical values are
## those for G "means" (nmeans = G), with the error df of the full model
## (k = 2G groups).

## error degrees of freedom of the planned analysis model
ginger_df <- function(n, k, sex = FALSE, interaction = FALSE, runs = 1) {
  s <- if (!sex) 0 else if (interaction) k else 1
  k * n - k - s - (runs - 1)
}

## n per group must be a multiple of this number for a balanced allocation
balance_unit <- function(sex = FALSE, runs = 1) (if (sex) 2 else 1) * runs

## P(max_i |T_i| <= q) for G two-sided Dunnett comparisons with equal group
## sizes (equicorrelated multivariate t, rho = 0.5), by numerical integration
## Gauss-Hermite nodes/weights for E[f(Z)], Z ~ N(0,1) (Golub-Welsch)
.gh <- local({
  N <- 96
  J <- matrix(0, N, N)
  b <- sqrt(seq_len(N - 1))
  J[cbind(1:(N - 1), 2:N)] <- b
  J[cbind(2:N, 1:(N - 1))] <- b
  e <- eigen(J, symmetric = TRUE)
  list(x = e$values, w = e$vectors[1, ]^2)
})

pdunnett2 <- function(q, G, df) {
  if (G == 1) return(2 * pt(q, df) - 1)
  z <- .gh$x; wz <- .gh$w
  inner <- function(v) {
    w <- matrix(q * v * sqrt(2), length(z), length(v), byrow = TRUE)  # nodes x v
    colSums(wz * (pnorm(z + w) - pnorm(z - w))^G)
  }
  # V = S/sigma, df * V^2 ~ chi^2_df
  lo <- sqrt(qchisq(1e-12, df) / df)
  hi <- sqrt(qchisq(1e-12, df, lower.tail = FALSE) / df)
  dens <- function(v) 2 * df * v * dchisq(df * v^2, df)
  integrate(function(v) inner(v) * dens(v), lo, hi, rel.tol = 1e-9)$value
}

## two-sided Dunnett critical value
qdunnett2 <- function(alpha, G, df) {
  if (G == 1) return(qt(1 - alpha / 2, df))
  lower <- qt(1 - alpha / 2, df)               # no correction
  upper <- qt(1 - alpha / (2 * G), df) + 1e-6  # Bonferroni
  uniroot(function(q) pdunnett2(q, G, df) - (1 - alpha),
          c(lower, upper), tol = 1e-8)$root
}

## critical value on the t scale
## method: "Tukey", "Dunnett", "Bonferroni", "None"; alpha: familywise level
## (already divided by the number of outcomes); j: number of Bonferroni contrasts
## k: number of compared "means" (groups, or strata when comparing treatment effects)
ginger_crit <- function(method, alpha, k, df, j = 1) {
  switch(method,
         Tukey      = qtukey(1 - alpha, nmeans = k, df = df) / sqrt(2),
         Dunnett    = qdunnett2(alpha, G = k - 1, df = df),
         Bonferroni = qt(1 - alpha / (2 * j), df),
         None       = qt(1 - alpha / 2, df),
         stop("unknown method"))
}

## power for given n per group
## k: number of groups; nmeans: number of compared means for Tukey/Dunnett
## (k for group comparisons, G = k/2 strata for comparisons of treatment
## effects); v: sum of squared contrast coefficients (2 for a pairwise group
## comparison, 4 for a difference of two treatment effects)
ginger_power <- function(n, k, psi, method, alpha = 0.05, m = 1, j = 1,
                         sex = FALSE, interaction = FALSE, runs = 1,
                         nmeans = k, v = 2) {
  df <- ginger_df(n, k, sex, interaction, runs)
  if (df < 1) return(NA_real_)
  crit <- ginger_crit(method, alpha / m, nmeans, df, j)
  ncp <- abs(psi) * sqrt(n / v)
  suppressWarnings(
    pt(crit, df, ncp, lower.tail = FALSE) + pt(-crit, df, ncp)
  )
}

## smallest n per group (multiple of the balancing unit) reaching the power
ginger_n <- function(k, psi, power, method, alpha = 0.05, m = 1, j = 1,
                     sex = FALSE, interaction = FALSE, runs = 1,
                     nmeans = k, v = 2, n_min = 3, n_max = 1000) {
  args <- list(k = k, psi = psi, method = method, alpha = alpha, m = m, j = j,
               sex = sex, interaction = interaction, runs = runs,
               nmeans = nmeans, v = v)
  pw <- function(n, meth = method) do.call(ginger_power, modifyList(args, list(n = n, method = meth)))
  # smallest n with at least 1 error df
  n0 <- n_min
  while (ginger_df(n0, k, sex, interaction, runs) < 1) n0 <- n0 + 1
  # power is increasing in n: bisection on the uncorrected test (cheap) gives a
  # lower bound for the corrected n, then step upwards
  # smallest n in [a, b] with power >= target (power increasing in n)
  bisect <- function(a, b, meth) {
    if (pw(a, meth) >= power) return(a)
    while (b - a > 1) { mid <- (a + b) %/% 2; if (pw(mid, meth) >= power) b <- mid else a <- mid }
    b
  }
  if (pw(n_max, "None") < power) return(NULL)
  lo <- bisect(n0, n_max, "None")
  if (method == "None") {
    n_raw <- lo
  } else {
    # the corrected n is usually only slightly larger: step up a few times,
    # then fall back to bisection
    n_raw <- NA
    for (n in lo:min(lo + 4, n_max)) if (pw(n) >= power) { n_raw <- n; break }
    if (is.na(n_raw)) {
      if (pw(n_max) < power) return(NULL)
      n_raw <- bisect(min(lo + 4, n_max), n_max, method)
    }
  }
  u <- balance_unit(sex, runs)
  n <- u * ceiling(n_raw / u)
  list(n = n, n_unbalanced = n_raw, unit = u,
       df = ginger_df(n, k, sex, interaction, runs),
       actual_power = pw(n))
}

## --------------------------------------------------------------------------
## Standard deviation used for planning
## If the SD s was estimated in a pilot experiment with n_pilot animals, the
## one-sided upper (conf)% confidence bound from the chi-squared distribution
## of (n_pilot - 1) s^2 / sigma^2 is used:
##   s_U = s * sqrt((n_pilot - 1) / qchisq(1 - conf, n_pilot - 1))
sd_upper <- function(s, n_pilot, conf = 0.9) {
  df <- n_pilot - 1
  s * sqrt(df / qchisq(1 - conf, df))
}

## s: SD as entered; source: "large" (previous large-sample study) or "pilot";
## n_pilot: animals in the pilot experiment; conf: confidence level in percent.
## Returns list(s, used, source, n_pilot, conf, df) or a character error message.
sd_planning <- function(s, source = "large", n_pilot = NA, conf = 90) {
  if (is.null(s) || is.na(s) || s <= 0) return("Please specify a positive standard deviation.")
  if (!identical(source, "pilot"))
    return(list(s = s, used = s, source = "large", n_pilot = NA, conf = NA, df = NA))
  if (is.null(n_pilot) || is.na(n_pilot) || n_pilot < 2 || n_pilot != round(n_pilot))
    return("Please specify the number of animals in the pilot experiment (a whole number of at least 2).")
  if (is.null(conf) || is.na(conf) || conf < 50 || conf >= 100)
    return("Please specify a confidence level for the upper bound of the standard deviation of at least 50 and below 100 percent.")
  list(s = s, used = sd_upper(s, n_pilot, conf / 100), source = "pilot",
       n_pilot = n_pilot, conf = conf, df = n_pilot - 1)
}

## SD as shown in texts: as entered, or the upper bound with 4 significant digits
sd_shown <- function(sdp) if (identical(sdp$source, "pilot")) format(signif(sdp$used, 4)) else format(sdp$s)
