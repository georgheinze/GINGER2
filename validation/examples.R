## Recompute the examples on the GINGER2 help page
here <- dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)))
source(file.path(here, "..", "app", "power_functions.R"))
source(file.path(here, "..", "app", "design_functions.R"))
show <- function(lab, ...) {
  r <- ginger_n(...)
  cat(sprintf("%-42s n = %3d (without balancing: %3d), error df = %3d, actual power = %.2f%%\n",
              lab, r$n, r$n_unbalanced, r$df, 100 * r$actual_power))
}
show("1: two groups, no correction",      k = 2, psi = 23/15, power = .8, method = "None")
show("2: Tukey, 3 groups",                k = 3, psi = 23/15, power = .8, method = "Tukey")
show("3: Dunnett, 5 groups, 3 outcomes",  k = 5, psi = 5/4,   power = .8, method = "Dunnett", m = 3)
show("4: Bonferroni, 4 contrasts, 4 groups", k = 4, psi = 23/15, power = .8, method = "Bonferroni", j = 4)
show("4: (Tukey, 4 groups)",              k = 4, psi = 23/15, power = .8, method = "Tukey")
show("5: as 2, sex additive",             k = 3, psi = 23/15, power = .8, method = "Tukey", sex = TRUE)
show("5: as 2, sex with interaction",     k = 3, psi = 23/15, power = .8, method = "Tukey", sex = TRUE, interaction = TRUE)
show("6: as 3, 3 runs",                   k = 5, psi = 5/4,   power = .8, method = "Dunnett", m = 3, runs = 3)
show("6: as 3, 3 runs and sex additive",  k = 5, psi = 5/4,   power = .8, method = "Dunnett", m = 3, runs = 3, sex = TRUE)
show("7: 3 genotypes, effects, Tukey",     k = 6, psi = 23/15, power = .8, method = "Tukey",   nmeans = 3, v = 4)
show("7: 3 genotypes, effects, Dunnett",   k = 6, psi = 23/15, power = .8, method = "Dunnett", nmeans = 3, v = 4)
show("7: (6 single groups, Tukey)",        k = 6, psi = 23/15, power = .8, method = "Tukey")
cat(sprintf("7: power for treatment-effect comparisons with n = 13: %.2f%%\n",
            100 * ginger_power(13, 6, 23/15, "Tukey", nmeans = 3, v = 4)))
f8 <- list(Treatment = c("vehicle", "drug"), Genotype = c("WT", "KO1", "KO2")); p8 <- rep(TRUE, 6)
qa <- contrasts_levels(f8, p8, "Treatment", "reference", "vehicle", within = "Genotype")
qb <- contrasts_interaction(f8, p8, "Treatment", "vehicle", "Genotype", "reference", "WT")
for (d in list(c(23, 30), c(23, 23))) for (meth in c("maxt", "bonferroni", "none")) {
  qa$delta <- d[1]; qb$delta <- d[2]
  r <- design_n(build_family(list(qa, qb), p8), 15, 0.8, method = meth, factors = f8, present = p8)
  cat(sprintf("8: design assistant, differences %g/%g, %-10s n = %3d, error df = %3d, critical value = %.4f, power = %s%%\n",
              d[1], d[2], meth, r$n, r$df, r$crit, paste(sprintf("%.2f", 100 * r$power), collapse = "/")))
}
