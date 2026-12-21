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
                         nmeans = k, v = 2, nu_p = NA) {
  df <- ginger_df(n, k, sex, interaction, runs)
  if (df < 1) return(NA_real_)
  crit <- ginger_crit(method, alpha / m, nmeans, df, j)
  ncp <- abs(psi) * sqrt(n / v)
  ## nu_p: degrees of freedom of a pilot SD estimate -> expected power
  if (is.na(nu_p)) t_power(crit, df, ncp) else t_power_expected(crit, df, ncp, nu_p)
}

## smallest n per group (multiple of the balancing unit) reaching the power
ginger_n <- function(k, psi, power, method, alpha = 0.05, m = 1, j = 1,
                     sex = FALSE, interaction = FALSE, runs = 1,
                     nmeans = k, v = 2, n_min = 3, n_max = 1000, nu_p = NA) {
  ## nu_p: degrees of freedom of an SD from a pilot experiment (n_pilot - 1);
  ## if given, n is chosen such that the expected power reaches the target
  args <- list(k = k, psi = psi, method = method, alpha = alpha, m = m, j = j,
               sex = sex, interaction = interaction, runs = runs,
               nmeans = nmeans, v = v, nu_p = nu_p)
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
  df <- ginger_df(n, k, sex, interaction, runs)
  res <- list(n = n, n_unbalanced = n_raw, unit = u, df = df,
              actual_power = pw(n))     # expected power if nu_p is given
  if (!is.na(nu_p)) {
    crit <- ginger_crit(method, alpha / m, nmeans, df, j)
    ncp <- abs(psi) * sqrt(n / v)
    res$power_at_s <- t_power(crit, df, ncp)               # power if sigma = s
    res$prob_below <- prob_power_below(crit, df, ncp, power, nu_p)
  }
  res
}

## --------------------------------------------------------------------------
## Standard deviation estimated in a pilot experiment: expected power
## If the SD s was estimated in a pilot experiment with n_pilot animals
## (nu = n_pilot - 1 degrees of freedom), the uncertainty about the true SD
## sigma is described by its confidence distribution
##   sigma^2 = nu s^2 / X,  X ~ chi^2_nu,
## and the sample size is chosen such that the expected power (power averaged
## over this distribution) reaches the target. The noncentrality parameter
## computed with s is multiplied by s / sigma = sqrt(X / nu); the integral over
## X is approximated by the mean over M = 100 quantile midpoints of X.

## s: SD as entered; source: "large" (previous large-sample study) or "pilot";
## n_pilot: animals in the pilot experiment.
## Returns list(s, used, source, n_pilot, df) or a character error message.
sd_planning <- function(s, source = "large", n_pilot = NA) {
  if (is.null(s) || is.na(s) || s <= 0) return("Please specify a positive standard deviation.")
  if (!identical(source, "pilot"))
    return(list(s = s, used = s, source = "large", n_pilot = NA, df = NA))
  if (is.null(n_pilot) || is.na(n_pilot) || n_pilot < 2 || n_pilot != round(n_pilot))
    return("Please specify the number of animals in the pilot experiment (a whole number of at least 2).")
  list(s = s, used = s, source = "pilot", n_pilot = n_pilot, df = n_pilot - 1)
}

## SD as shown in texts
sd_shown <- function(sdp) format(sdp$s)

## multipliers s / sigma = sqrt(X / nu) at M quantile midpoints of X ~ chi^2_nu
sd_nodes <- function(nu, M = 100) sqrt(qchisq((seq_len(M) - 0.5) / M, nu) / nu)

## power of a two-sided t test (vectorized in ncp)
t_power <- function(crit, df, ncp)
  suppressWarnings(pt(crit, df, ncp, lower.tail = FALSE) + pt(-crit, df, ncp))

## expected power over the confidence distribution of sigma, for each ncp (computed with s)
t_power_expected <- function(crit, df, ncp, nu, M = 100) {
  r <- sd_nodes(nu, M)
  rowMeans(matrix(t_power(crit, df, outer(ncp, r)), nrow = length(ncp)))
}

## probability that the actual power is below the target for at least one of the
## comparisons (with noncentrality parameters ncp computed with s): the power of
## comparison l is below the target iff X < nu (d* / ncp_l)^2, where d* is the
## noncentrality parameter giving the target power
prob_power_below <- function(crit, df, ncp, target, nu) {
  if (t_power(crit, df, 0) >= target) return(0)
  dstar <- uniroot(function(d) t_power(crit, df, d) - target, c(0, 1), extendInt = "upX", tol = 1e-10)$root
  pchisq(nu * max((dstar / abs(ncp))^2), nu)
}
