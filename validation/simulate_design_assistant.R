## Monte Carlo check of the design assistant (Example 8): 2 x 3 design
## (Treatment: vehicle, drug; Genotype: WT, KO1, KO2), cell-means model.
## Family: drug vs vehicle within each genotype (difference 23) and the treatment
## effect in KO1 and KO2 vs WT (difference 30); sigma = 15, n = 12 per group.
here <- dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)))
source(file.path(here, "..", "app", "power_functions.R"))
source(file.path(here, "..", "app", "design_functions.R"))
f <- list(Treatment = c("vehicle", "drug"), Genotype = c("WT", "KO1", "KO2")); pr <- rep(TRUE, 6)
qa <- contrasts_levels(f, pr, "Treatment", "reference", "vehicle", within = "Genotype"); qa$delta <- 23
qb <- contrasts_interaction(f, pr, "Treatment", "vehicle", "Genotype", "reference", "WT"); qb$delta <- 30
fam <- build_family(list(qa, qb), pr)
r <- design_n(fam, 15, 0.8, factors = f, present = pr)
n <- r$n; df <- r$df; crit <- r$crit; C <- fam$C; v <- rowSums(C^2)
cat(sprintf("n = %d, df = %d, critical value = %.4f\n", n, df, crit))
sim <- function(mu, nsim = 20000) {
  rej <- matrix(FALSE, nsim, nrow(C))
  for (i in 1:nsim) {
    y <- matrix(rnorm(6 * n, rep(mu, each = n), 15), n)      # columns = cells
    m <- colMeans(y); s <- sqrt(sum(sweep(y, 2, m)^2) / df)
    rej[i, ] <- abs(C %*% m) / (s * sqrt(v / n)) > crit
  }
  rej
}
set.seed(20261214)
r0 <- sim(rep(0, 6))
cat(sprintf("familywise error under the global null: %.4f (nominal 0.05, MC se %.4f)\n",
            mean(apply(r0, 1, any)), sqrt(0.05 * 0.95 / 20000)))
# cells: vehicle/WT, drug/WT, vehicle/KO1, drug/KO1, vehicle/KO2, drug/KO2
r1 <- sim(c(0, 23, 0, 0, 0, 0))     # drug effect 23 in WT only
cat(sprintf("power, drug vs vehicle in WT (difference 23): simulated %.4f, formula %.4f\n",
            mean(r1[, 1]), r$power[1]))
r2 <- sim(c(0, 0, 0, 30, 0, 0))     # drug effect 30 in KO1 only: interaction KO1 vs WT = 30
cat(sprintf("power, treatment effect KO1 vs WT (difference 30): simulated %.4f, formula %.4f\n",
            mean(r2[, 4]), r$power[4]))
