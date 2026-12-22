## Monte Carlo check of the GINGER2 formulae when sex and replication run enter
## the analysis model. Data have strong sex and run effects; the residual SD is 1.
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
sim_power <- function(k, n, psi, method, sex, interaction, runs, nsim = 100000, alpha = 0.05) {
  g <- factor(rep(1:k, each = n))
  sx <- factor(rep(rep(1:2, length.out = n), k))                    # balanced sex
  rn <- factor(rep(rep(1:runs, each = n / runs), k))                 # balanced runs
  if (sex) stopifnot(all(table(g, sx, rn) == n / (2 * runs)))
  terms <- c("g", if (sex) "sx", if (sex && interaction) "g:sx", if (runs > 1) "rn")
  f <- reformulate(terms)
  X <- model.matrix(f, data.frame(g, sx, rn))
  qrX <- qr(X); df <- nrow(X) - qrX$rank
  stopifnot(df == ginger_df(n, k, sex, interaction, runs))
  crit <- ginger_crit(method, alpha, k, df)
  mu <- ifelse(g == 2, psi, 0) + sex * 2 * (sx == 2) + c(0, 1.5, -1)[as.integer(rn)]
  rej <- 0
  for (i in 1:nsim) {
    y <- mu + rnorm(length(mu))
    s <- sqrt(sum(qr.resid(qrX, y)^2) / df)
    d <- mean(y[g == 2]) - mean(y[g == 1])                           # = LS-mean difference (balanced)
    rej <- rej + (abs(d) / (s * sqrt(2 / n)) > crit)
  }
  c(df = df, simulated = rej / nsim,
    formula = ginger_power(n, k, psi, method, alpha, sex = sex, interaction = interaction, runs = runs))
}
set.seed(20261211)
sc <- list(
  list(3, 10, 23/15, "Tukey",   TRUE,  FALSE, 1),
  list(3, 10, 23/15, "Tukey",   TRUE,  TRUE,  1),
  list(3, 12, 23/15, "Tukey",   FALSE, FALSE, 3),
  list(4,  6, 2,     "Dunnett", TRUE,  FALSE, 3),
  list(3,  4, 3,     "Tukey",   TRUE,  TRUE,  2),
  list(5, 21, 5/4,   "Dunnett", FALSE, FALSE, 3))
for (s in sc) {
  r <- do.call(sim_power, setNames(s, c("k","n","psi","method","sex","interaction","runs")))
  cat(sprintf("k=%d n=%2d %-7s sex=%-5s int=%-5s runs=%d  df=%3d  simulated=%.4f (MC se %.4f)  formula=%.4f\n",
      s[[1]], s[[2]], s[[4]], s[[5]], s[[6]], s[[7]], r["df"], r["simulated"],
      sqrt(r["simulated"] * (1 - r["simulated"]) / 100000), r["formula"]))
}
