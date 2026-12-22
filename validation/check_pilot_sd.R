## Check of the option "SD from a pilot experiment" (sample size by expected power):
## (1) expected power with 100 quantile points vs. integrate(), (2) probability that the
## actual power is below the target vs. simulation, (3) Compute tab vs. design assistant,
## (4) statements, (5) reproducible sample size notebook. Needs mvtnorm and knitr.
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
app <- file.path(here, "..", "app")
suppressMessages({library(shiny); library(shinyWidgets)})
for (f in c("power_functions.R", "statements.R", "design_functions.R", "design_assistant.R", "qmd_export.R")) source(file.path(app, f))

ep_integrate <- function(crit, df, ncp, nu)
  integrate(function(x) t_power(crit, df, ncp * sqrt(x / nu)) * dchisq(x, nu), 0, Inf, rel.tol = 1e-10)$value

## 1. accuracy of the expected power
cat("1. Expected power: 100 quantile points vs. integrate()\n")
worst <- 0
for (nu in c(1, 2, 4, 9, 19, 49)) for (df in c(6, 27, 120)) for (ncp in c(1, 2.5, 3.5, 5)) {
  crit <- qt(0.99, df); a <- t_power_expected(crit, df, ncp, nu); b <- ep_integrate(crit, df, ncp, nu)
  worst <- max(worst, abs(a - b))
}
cat(sprintf("   largest absolute difference over 72 settings: %.2e\n", worst))

## 2. Compute tab, Example 4.2 (Tukey, 3 groups, difference 23 mg, SD 15 mg)
cat("\n2. Example 4.2 (Tukey, 3 groups, difference 23, SD 15)\n")
set.seed(2026)
for (np in c(NA, 5, 10, 20, 50)) {
  nu <- np - 1
  r <- ginger_n(k = 3, psi = 23 / 15, power = .8, method = "Tukey", nu_p = nu)
  if (is.na(np)) { cat(sprintf("   SD from a large study: n = %d, power %.2f%%\n", r$n, 100 * r$actual_power)); next }
  crit <- ginger_crit("Tukey", .05, 3, r$df); ncp <- 23 / 15 * sqrt(r$n / 2)
  x <- rchisq(1e5, nu); sim <- mean(t_power(crit, r$df, ncp * sqrt(x / nu)) < .8)
  rm1 <- ginger_power(r$n - 1, 3, 23 / 15, "Tukey", nu_p = nu)
  cat(sprintf("   pilot %2d animals: n = %2d, expected power %.2f%% (n - 1: %.2f%%; integrate: %.2f%%), power at s %.2f%%, P(power < 80%%) = %.4f (simulated %.4f)\n",
              np, r$n, 100 * r$actual_power, 100 * rm1, 100 * ep_integrate(crit, r$df, ncp, nu),
              100 * r$power_at_s, r$prob_below, sim))
}
sdp <- sd_planning(15, "pilot", 10)
r <- ginger_n(k = 3, psi = 23 / 15, power = .8, method = "Tukey", nu_p = sdp$df)
p <- list(sl = .05, m = 1, method = "Tukey", k = 3, j = 3, effects = FALSE, G = NA, power = 80, diff = 23,
          std = 15, sdp = sdp, prob_below = r$prob_below, name = "tumor weight", unit = "mg", n = r$n, sex = FALSE,
          interaction = FALSE, runs = 1, df = r$df)
for (s in 1:4) cat("\n   Style", s, ":\n", compute_statement(p, s), "\n")
cat("\n   Invalid input: "); print(sd_planning(15, "pilot", 1))

## 3. design assistant: same family as Example 4.2 (all pairs of 3 groups), and Example 4.8
cat("\n3. Design assistant\n")
f1 <- list(Group = c("A", "B", "C"))
q1 <- list(type = "levels", f = "Group", pairs = "all", within = character(0), averaged = character(0),
           levels = f1$Group, delta = 23)
fam1 <- build_family(lapply(list(q1), question_contrasts, factors = f1, present = rep(TRUE, 3)), rep(TRUE, 3))
r1 <- design_n(fam1, 15, .8, .05, 1, "maxt", factors = f1, present = rep(TRUE, 3), nu_p = 9)
cat(sprintf("   3 groups, all pairs, pilot 10 animals: n = %d (Compute tab: %d), expected power %.2f%%, P(power < 80%%) = %.4f (Compute tab %.4f)\n",
            r1$n, r$n, 100 * min(r1$power), r1$prob_below, r$prob_below))
f <- list(Treatment = c("vehicle", "drug"), Genotype = c("WT", "KO1", "KO2")); pr <- rep(TRUE, 6)
qa <- list(type = "levels", f = "Treatment", pairs = "reference", ref = "vehicle", within = "Genotype",
           averaged = character(0), levels = f$Treatment, delta = 23)
qb <- list(type = "interaction", f = "Treatment", ref_f = "vehicle", h = "Genotype", pairs = "reference", ref_h = "WT",
           within = character(0), averaged = character(0), f_levels = f$Treatment, h_levels = f$Genotype, delta = 30)
qs <- list(qa, qb)
fam <- build_family(lapply(qs, question_contrasts, factors = f, present = pr), pr)
r0 <- design_n(fam, 15, .8, .05, 1, "maxt", factors = f, present = pr)
sdp <- sd_planning(15, "pilot", 12)
r8 <- design_n(fam, 15, .8, .05, 1, "maxt", factors = f, present = pr, nu_p = sdp$df)
r8$sex <- FALSE; r8$interaction <- FALSE; r8$runs <- 1
x <- rchisq(1e5, 11); ncp <- abs(fam$delta) / 15 * sqrt(r8$n / r8$v)
sim <- mean(vapply(x, function(xx) min(t_power(r8$crit, r8$df, ncp * sqrt(xx / 11))), 0) < .8)
cat(sprintf("   Example 4.8: SD known n = %d; pilot 12 animals n = %d, lowest expected power %.2f%%, lowest power at s %.2f%%, P(any power < 80%%) = %.4f (simulated %.4f)\n",
            r0$n, r8$n, 100 * min(r8$power), 100 * min(r8$power_at_s), r8$prob_below, sim))
st <- list(sl = .05, m = 1, power = 80, std = 15, sdp = sdp, method = "maxt")
for (s in 1:4) cat("\n   Style", s, ":\n", design_statement(r8, fam, qs, f, pr, st, "tumor weight", "mg", s), "\n")

## 4. sample size notebook with these settings
txt <- make_samplesize_qmd(r8, fam, qs, f, pr, st, "tumor weight", "mg", app_dir = app)
dir <- tempfile("ss"); dir.create(dir)
writeLines(enc2utf8(txt), file.path(dir, "s.Rmd"), useBytes = TRUE)
invisible(knitr::purl(file.path(dir, "s.Rmd"), file.path(dir, "s.R"), quiet = TRUE))
e <- new.env(); pdf(NULL); invisible(suppressMessages(capture.output(sys.source(file.path(dir, "s.R"), envir = e)))); invisible(dev.off())
cat(sprintf("\n4. Notebook: n = %d (app %d), P(power < 80%%) = %.4f (app %.4f), same statement: %s\n",
            e$res$n, r8$n, e$res$prob_below, r8$prob_below,
            identical(design_statement(r8, fam, qs, f, pr, st, "tumor weight", "mg", 1),
                      design_statement(e$res, e$fam, e$questions, e$factors, e$present, e$settings, e$outcome_name, e$unit, 1))))
an <- make_qmd(r8, fam, qs, f, pr, st, "tumor weight", "mg", statement = "")
cat("   Analysis notebook:", grep("Planned sample size", strsplit(an, "\n")[[1]], value = TRUE), "\n")
