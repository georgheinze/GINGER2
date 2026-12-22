## Monte Carlo check of power for comparisons of treatment effects between strata
## (differences of differences). G strata x (treated, control) = k = 2G groups.
## folder of this script: works with Rscript, source() and RStudio ("Source" button);
## otherwise the working directory must be the validation folder
here <- local({
  f <- sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))
  if (!length(f)) for (i in rev(seq_len(sys.nframe()))) {
    of <- sys.frame(i)$ofile
    if (!is.null(of)) { f <- of; break }
  }
  if (!length(f) && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable())
    f <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) character(0))
  d <- if (length(f) && nzchar(f[1])) dirname(normalizePath(f[1])) else getwd()
  if (!file.exists(file.path(d, "..", "app", "power_functions.R")))
    stop("Cannot find the GINGER2 app folder. Please set the working directory to the 'validation' folder, e.g. setwd(\"C:/.../GINGER2/validation\").")
  normalizePath(d)
})
source(file.path(here, "..", "app", "power_functions.R"))
sim <- function(G, n, psi, method, j = 1, sex = FALSE, runs = 1, nsim = 100000, alpha = 0.05) {
  k <- 2 * G
  g <- factor(rep(1:k, each = n))                      # groups: 2s-1 = treated, 2s = control of stratum s
  sx <- factor(rep(rep(1:2, length.out = n), k))
  rn <- factor(rep(rep(1:runs, each = n / runs), k))
  X <- model.matrix(reformulate(c("g", if (sex) "sx", if (runs > 1) "rn")), data.frame(g, sx, rn))
  qrX <- qr(X); df <- nrow(X) - qrX$rank
  stopifnot(df == ginger_df(n, k, sex, FALSE, runs))
  crit <- ginger_crit(method, alpha, G, df, j)
  # true treatment effect 0 in all strata except stratum 1 (effect psi)
  mu <- ifelse(g == 1, psi, 0) + sex * 1.5 * (sx == 2) + c(0, 1, -2)[as.integer(rn)]
  cvec <- c(1, -1, -1, 1, rep(0, k - 4))                # (T1 - C1) - (T2 - C2)
  rej <- 0
  for (i in 1:nsim) {
    y <- mu + rnorm(length(mu))
    s <- sqrt(sum(qr.resid(qrX, y)^2) / df)
    est <- sum(cvec * tapply(y, g, mean))
    rej <- rej + (abs(est) / (s * sqrt(4 / n)) > crit)
  }
  c(df = df, simulated = rej / nsim,
    formula = ginger_power(n, k, psi, method, alpha, j = j, sex = sex, runs = runs, nmeans = G, v = 4))
}
## the Tukey critical value for G treatment effects equals the max-|t| critical
## value of the G(G-1)/2 difference-of-differences contrasts (correlations +-0.5)
if (requireNamespace("mvtnorm", quietly = TRUE)) {
  set.seed(1)
  C <- rbind(c(1,-1,-1,1,0,0), c(1,-1,0,0,-1,1), c(0,0,1,-1,-1,1))
  R <- cov2cor(C %*% t(C))
  cat(sprintf("critical value, df = 102: mvtnorm %.4f, qtukey(3)/sqrt(2) %.4f\n",
      mvtnorm::qmvt(0.95, tail = "both.tails", df = 102, corr = R, abseps = 1e-5)$quantile,
      qtukey(0.95, 3, 102) / sqrt(2)))
}
set.seed(20261211)
for (s in list(list(3, 18, 23/15, "Tukey"), list(3, 17, 23/15, "Dunnett"), list(3, 19, 23/15, "Bonferroni", 3),
               list(2, 14, 23/15, "None"), list(3, 6, 2.5, "Tukey", 1, TRUE, 3))) {
  a <- setNames(s, c("G", "n", "psi", "method", "j", "sex", "runs")[seq_along(s)])
  r <- do.call(sim, a)
  cat(sprintf("G=%d n=%2d %-10s sex=%-5s runs=%d df=%3d simulated=%.4f (MC se %.4f) formula=%.4f\n",
      a$G, a$n, a$method, isTRUE(a$sex), if (is.null(a$runs)) 1 else a$runs, r["df"], r["simulated"],
      sqrt(r["simulated"] * (1 - r["simulated"]) / 100000), r["formula"]))
}
