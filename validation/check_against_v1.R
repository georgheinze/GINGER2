## Compare GINGER2 closed-form results with the GINGER v1 lookup table
## usage: Rscript check_against_v1.R <path to v1 simulated_data.csv>
args <- commandArgs(TRUE)
here <- dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)))
source(file.path(here, "..", "app", "power_functions.R"))
d <- read.csv(args[1], header = FALSE)
names(d) <- c("k", "n", "alpha", "no", "method", "EffectSize", "estimation", "power")
d <- d[d$power %in% c(50, 80, 90) & d$estimation != "approximation", ]
set.seed(1); d <- d[sample(nrow(d), 300), ]
d$analytic <- mapply(function(k, n, no, meth, es)
  ginger_power(n, k, es, ifelse(meth == "tukey", "Tukey", "Dunnett"), 0.05, no) * 100,
  d$k, d$n, d$no, d$method, d$EffectSize)
d$diff <- d$analytic - d$power
cat("Simulated v1 table power minus closed-form power (percentage points):\n")
print(tapply(d$diff, d$method, function(x) round(c(mean = mean(x), sd = sd(x), maxabs = max(abs(x))), 2)))
## Dunnett critical values vs mvtnorm
if (requireNamespace("mvtnorm", quietly = TRUE)) {
  set.seed(2)
  cat("\nDunnett critical value: own integration vs mvtnorm::qmvt\n")
  for (s in list(c(3, 12), c(5, 40), c(10, 90), c(20, 57))) {
    G <- s[1]; df <- s[2]; R <- matrix(0.5, G, G); diag(R) <- 1
    q2 <- mvtnorm::qmvt(0.95, tail = "both.tails", df = df, corr = R, abseps = 1e-5)$quantile
    cat(sprintf("G=%2d df=%2d  own=%.5f  mvtnorm=%.5f\n", G, df, qdunnett2(0.05, G, df), q2))
  }
}
