## Recompute the examples on the GINGER2 help page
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
## Recomputes all 13 examples of the Examples tab of the app (app/www/help.html) and compares
## (a) every number stated in the examples and (b) every generated statement quoted there
## with the results of the app's functions. Each check prints OK or DIFFERENT; a summary
## follows at the end. Needs mvtnorm (design assistant) and shiny/shinyWidgets.
app <- file.path(here, "..", "app")
suppressMessages({library(shiny); library(shinyWidgets)})
for (f in c("power_functions.R", "statements.R", "design_functions.R", "design_assistant.R",
            "precision_functions.R")) source(file.path(app, f))

## ---------------------------------------------------------------------------
## helpers
results <- data.frame(example = character(0), check = character(0), app = character(0),
                      stated = character(0), ok = logical(0))
check <- function(ex, what, value, stated, digits = 2) {
  v <- if (is.numeric(value)) round(value, digits) else value
  ok <- if (is.numeric(stated)) isTRUE(all.equal(as.numeric(v), stated, tolerance = 1e-9)) else identical(v, stated)
  results[nrow(results) + 1, ] <<- list(ex, what, paste(format(v, nsmall = if (is.numeric(v)) digits else 0), collapse = "/"),
                                        paste(stated, collapse = "/"), ok)
  cat(sprintf("  %-58s app %-14s stated %-14s %s\n", what, paste(format(v), collapse = "/"),
              paste(stated, collapse = "/"), if (ok) "OK" else "DIFFERENT"))
}
## statements quoted in help.html, per example (text between the quotes after 'Generate')
help_txt <- local({
  h <- paste(readLines(file.path(app, "www", "help.html"), encoding = "UTF-8", warn = FALSE), collapse = "\n")
  parts <- strsplit(h, '<div class="title2', fixed = TRUE)[[1]][-1]
  num <- as.integer(sub("^[^>]*> <h2> *([0-9]+)\\..*", "\\1", parts))
  setNames(parts, num)
})
norm <- function(x) {
  x <- gsub("<[^>]+>", " ", x)
  x <- gsub("&times;", "\u00d7", x, fixed = TRUE); x <- gsub("&ndash;", "\u2013", x, fixed = TRUE)
  x <- gsub("&plusmn;", "\u00b1", x, fixed = TRUE); x <- gsub("&minus;", "\u2212", x, fixed = TRUE)
  trimws(gsub("\\s+", " ", x))
}
check_statement <- function(ex, generated) {
  q <- regmatches(help_txt[[as.character(ex)]],
                  gregexpr("\u2018(With|A) [^\u2018]*?sample size calculation\\.\u2019", help_txt[[as.character(ex)]]))[[1]]
  stated <- if (length(q)) norm(sub("^\u2018", "", sub("\u2019$", "", q[1]))) else NA
  ok <- identical(norm(generated), stated)
  results[nrow(results) + 1, ] <<- list(as.character(ex), "statement (style 1)", "", "", ok)
  cat(sprintf("  %-58s %s\n", "generated statement = statement on the Examples page", if (ok) "OK" else "DIFFERENT"))
  if (!ok) cat("    app:    ", norm(generated), "\n    stated: ", stated, "\n")
}
cs <- function(r, method, k, j, diff, std, name, unit, effects = FALSE, G = NA, m = 1, sex = FALSE,
               interaction = FALSE, runs = 1, sdp = NULL)
  compute_statement(list(sl = 0.05, m = m, method = method, k = k, j = j, effects = effects, G = G, power = 80,
                         diff = diff, std = std, sdp = sdp %||% sd_planning(std), prob_below = r$prob_below,
                         name = name, unit = unit, n = r$n, sex = sex, interaction = interaction, runs = runs, df = r$df), 1)
pw <- function(r) 100 * r$actual_power
psi <- 23 / 15

## ---------------------------------------------------------------------------
cat("Example 1: two groups\n")
r <- ginger_n(k = 2, psi = psi, power = .8, method = "None")
check(1, "n per group", r$n, 8); check(1, "actual power (%)", pw(r), 81.35); check(1, "effect size", psi, 1.533, 3)
check_statement(1, cs(r, "None", 2, 1, 23, 15, "tumor weight", "mg"))

cat("Example 2: Tukey, 3 groups\n")
r2 <- ginger_n(k = 3, psi = psi, power = .8, method = "Tukey")
check(2, "n per group", r2$n, 10); check(2, "actual power (%)", pw(r2), 82.16)
check_statement(2, cs(r2, "Tukey", 3, 3, 23, 15, "tumor weight", "mg"))

cat("Example 3: Dunnett, 5 groups, 3 outcome variables\n")
check(3, "critical outcome (smallest effect size)", c(23/15, 10/5, 5/4)[which.min(c(23/15, 10/5, 5/4))], 1.25, 3)
r3 <- ginger_n(k = 5, psi = 5/4, power = .8, method = "Dunnett", m = 3)
check(3, "n per group", r3$n, 19)

cat("Example 4: as Example 3, SD from a pilot experiment with 10 animals\n")
sdp4 <- sd_planning(4, "pilot", 10)
r4 <- ginger_n(k = 5, psi = 5/4, power = .8, method = "Dunnett", m = 3, nu_p = 9)
check(4, "n per group", r4$n, 23); check(4, "expected power (%)", pw(r4), 80.85)
check(4, "power if the true SD equals 4 (%)", 100 * r4$power_at_s, 90.85)
check(4, "P(actual power < 80%) (%)", 100 * r4$prob_below, 36.3, 1)
check(4, "expected power with 22 per group (%)", 100 * ginger_power(22, 5, 5/4, "Dunnett", m = 3, nu_p = 9), 79.21)
check(4, "n with a pilot of 20 animals", ginger_n(k = 5, psi = 5/4, power = .8, method = "Dunnett", m = 3, nu_p = 19)$n, 21)
check_statement(4, cs(r4, "Dunnett", 5, 4, 5, 4, "total weight gain", "g", m = 3, sdp = sdp4))

cat("Example 5: Bonferroni, 4 contrasts between 4 groups\n")
r <- ginger_n(k = 4, psi = psi, power = .8, method = "Bonferroni", j = 4)
check(5, "n per group", r$n, 11); check(5, "actual power (%)", pw(r), 83.07)
check(5, "n per group with Tukey (6 comparisons)", ginger_n(k = 4, psi = psi, power = .8, method = "Tukey")$n, 11)

cat("Example 6: as Example 2, both sexes\n")
r6 <- ginger_n(k = 3, psi = psi, power = .8, method = "Tukey", sex = TRUE)
check(6, "n per group (sex additive)", r6$n, 10); check(6, "error df", r6$df, 26, 0)
check(6, "actual power (%)", pw(r6), 82.00)
r <- ginger_n(k = 3, psi = psi, power = .8, method = "Tukey", sex = TRUE, interaction = TRUE)
check(6, "n per group (sex-by-group interaction)", r$n, 10); check(6, "error df (interaction)", r$df, 24, 0)
check(6, "actual power, interaction (%)", pw(r), 81.63)
check_statement(6, cs(r6, "Tukey", 3, 3, 23, 15, "tumor weight", "mg", sex = TRUE))

cat("Example 7: as Example 3, 3 replication runs\n")
r7 <- ginger_n(k = 5, psi = 5/4, power = .8, method = "Dunnett", m = 3, runs = 3)
check(7, "n per group", r7$n, 21); check(7, "n without balancing", r7$n_unbalanced, 19, 0)
check(7, "error df", r7$df, 98, 0); check(7, "actual power (%)", pw(r7), 87.24)
r <- ginger_n(k = 5, psi = 5/4, power = .8, method = "Dunnett", m = 3, runs = 3, sex = TRUE)
check(7, "n per group (3 runs and both sexes)", r$n, 24); check(7, "actual power, runs and sex (%)", pw(r), 92.26)
check_statement(7, cs(r7, "Dunnett", 5, 4, 5, 4, "total weight gain", "g", m = 3, runs = 3))

cat("Example 8: treatment effects between 3 genotypes\n")
r8 <- ginger_n(k = 6, psi = psi, power = .8, method = "Tukey", nmeans = 3, v = 4)
check(8, "n per group (Tukey, effects)", r8$n, 18); check(8, "total", 6 * r8$n, 108, 0)
check(8, "actual power (%)", pw(r8), 80.74)
r <- ginger_n(k = 6, psi = psi, power = .8, method = "Dunnett", nmeans = 3, v = 4)
check(8, "n per group (Dunnett, effects)", r$n, 17); check(8, "actual power, Dunnett (%)", pw(r), 81.86)
check(8, "n for 15 pairwise comparisons of 6 groups (Tukey)", ginger_n(k = 6, psi = psi, power = .8, method = "Tukey")$n, 13)
check(8, "power for effects with 13 per group (%)", 100 * ginger_power(13, 6, psi, "Tukey", nmeans = 3, v = 4), 64.51)
check_statement(8, cs(r8, "Tukey", 6, 3, 23, 15, "tumor weight", "mg", effects = TRUE, G = 3))

## design assistant
da <- function(f, qs, method = "maxt", sex = FALSE, runs = 1) {
  pr <- rep(TRUE, prod(lengths(f)))
  fam <- build_family(lapply(qs, question_contrasts, factors = f, present = pr), pr)
  r <- design_n(fam, 15, 0.8, method = method, sex = sex, runs = runs, factors = f, present = pr)
  r$sex <- sex; r$interaction <- FALSE; r$runs <- runs
  list(r = r, fam = fam, qs = qs, f = f, pr = pr,
       statement = function() design_statement(r, fam, qs, f, pr, list(sl = 0.05, m = 1, power = 80, std = 15, method = method),
                                               "tumor weight", "mg", 1))
}
q_within <- function(f, delta, within = "Genotype")
  list(type = "levels", f = "Treatment", pairs = "reference", ref = "vehicle", within = within,
       averaged = character(0), levels = f$Treatment, delta = delta)
q_inter <- function(f, delta)
  list(type = "interaction", f = "Treatment", ref_f = "vehicle", h = "Genotype", pairs = "reference", ref_h = "WT",
       within = character(0), averaged = character(0), f_levels = f$Treatment, h_levels = f$Genotype, delta = delta)

cat("Example 9: design assistant, family of different comparisons\n")
f9 <- list(Treatment = c("vehicle", "drug"), Genotype = c("WT", "KO1", "KO2"))
d9 <- da(f9, list(q_within(f9, 23), q_inter(f9, 30)))
check(9, "n per group (max-t)", d9$r$n, 12); check(9, "total", d9$r$total, 72, 0)
check(9, "power drug vs vehicle / effects (%)", 100 * d9$r$power[c(1, 4)], c(88.12, 81.49))
check(9, "critical value", d9$r$crit, 2.5559, 4); check(9, "error df", d9$r$df, 66, 0)
check(9, "n per group (Bonferroni)", da(f9, list(q_within(f9, 23), q_inter(f9, 30)), "bonferroni")$r$n, 13)
check(9, "n per group (none)", da(f9, list(q_within(f9, 23), q_inter(f9, 30)), "none")$r$n, 9)
check(9, "n per group if both differences are 23", da(f9, list(q_within(f9, 23), q_inter(f9, 23)))$r$n, 20)
check_statement(9, d9$statement())

cat("Example 10: design assistant, three factors\n")
f10 <- list(Treatment = c("vehicle", "low dose", "high dose"), Genotype = c("WT", "KO"), Age = c("young", "old"))
d10 <- da(f10, list(q_within(f10, 23, c("Genotype", "Age"))))
check(10, "n per group (max-t)", d10$r$n, 12); check(10, "total", d10$r$total, 144, 0)
check(10, "lowest power (%)", 100 * min(d10$r$power), 83.95)
check(10, "critical value", d10$r$crit, 2.7547, 4); check(10, "error df", d10$r$df, 132, 0)
b10 <- da(f10, list(q_within(f10, 23, c("Genotype", "Age"))), "bonferroni")$r
check(10, "n per group (Bonferroni)", b10$n, 12); check(10, "lowest power, Bonferroni (%)", 100 * min(b10$power), 83.35)
check(10, "n per group (none)", da(f10, list(q_within(f10, 23, c("Genotype", "Age"))), "none")$r$n, 7)
check_statement(10, d10$statement())

cat("Example 11: design assistant, both sexes and 2 replication runs\n")
f11 <- list(Treatment = c("vehicle", "drug"), Genotype = c("WT", "KO"))
d11 <- da(f11, list(q_within(f11, 23), q_inter(f11, 30)), sex = TRUE, runs = 2)
check(11, "n per group", d11$r$n, 12); check(11, "total", d11$r$total, 48, 0)
check(11, "n without balancing", d11$r$n_unbalanced, 11, 0); check(11, "error df", d11$r$df, 42, 0)
check(11, "power drug vs vehicle / effects (%)", 100 * d11$r$power[c(1, 3)], c(90.72, 85.13))
check(11, "n per group (Bonferroni)", da(f11, list(q_within(f11, 23), q_inter(f11, 30)), "bonferroni", TRUE, 2)$r$n, 12)
check_statement(11, d11$statement())

## precision
cat("Example 12: precision of group means\n")
f12 <- list(Sex = c("female", "male"), Genotype = c("WT", "KO")); p12 <- rep(TRUE, 4)
s12 <- list(target = "mean", G = 4, pooled = TRUE, conf = .95, gamma = .9, w = 20, sigma = 40, nu_p = NA,
            criterion = "assurance", hw_type = "absolute", hw_value = 20, sdp = sd_planning(40))
r12 <- prec_n(s12)
check(12, "n per group", r12$n, 20); check(12, "total", r12$total, 80, 0); check(12, "df", r12$df, 76, 0)
check(12, "assurance (%)", 100 * r12$prob, 93.8, 1); check(12, "assurance with 19 per group (%)", 100 * r12$prev$prob, 87.7, 1)
check(12, "expected half-width", r12$expected_hw, 17.76)
check(12, "n with criterion 'expected half-width'", prec_n(modifyList(s12, list(criterion = "expected")))$n, 16)
check(12, "n with the SD of each group", prec_n(modifyList(s12, list(pooled = FALSE)))$n, 24)
check(12, "n with an SD from a pilot of 10 animals",
      prec_n(modifyList(s12, list(nu_p = 9, sdp = sd_planning(40, "pilot", 10))))$n, 35)
check_statement(12, precision_statement(r12, s12, f12, p12, "heart rate", "bpm", 1))

cat("Example 13: precision of a standard deviation\n")
f13 <- list(Sex = c("female", "male")); p13 <- c(TRUE, TRUE)
s13 <- list(target = "sd", G = 2, pooled = TRUE, conf = .95, gamma = .9, formulation = "probability", r = .2)
r13 <- prec_n(s13)
check(13, "n per group", r13$n, 18); check(13, "total", r13$total, 36, 0); check(13, "df", r13$df, 34, 0)
check(13, "probability (%)", 100 * r13$prob, 90.2, 1); check(13, "probability with 17 per group (%)", 100 * r13$prev$prob, 89.1, 1)
check(13, "95% CI for the SD (relative to the estimate)", c(r13$ci_lo, r13$ci_hi), c(0.81, 1.31))
check(13, "n for the SD of each sex", prec_n(modifyList(s13, list(pooled = FALSE)))$n, 35)
r13c <- prec_n(modifyList(s13, list(formulation = "ci")))
check(13, "n with the CI formulation", r13c$n, 36)
check(13, "CI with the CI formulation", c(r13c$ci_lo, r13c$ci_hi), c(0.86, 1.20))
check(13, "n with r = 30%", prec_n(modifyList(s13, list(r = .3)))$n, 9)

## ---------------------------------------------------------------------------
cat(sprintf("\nSummary: %d checks, %d OK, %d DIFFERENT\n", nrow(results), sum(results$ok), sum(!results$ok)))
if (any(!results$ok)) print(results[!results$ok, ], row.names = FALSE)
## exit status 1 if any check failed (shown as ERROR by run_all_validation.R)
if (any(!results$ok) && !interactive()) quit(status = 1)
