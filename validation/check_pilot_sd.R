## Check of the option "SD from a pilot experiment": upper confidence bound of the SD,
## its coverage, the sample sizes of the Compute tab and the design assistant, the statements
## and the reproducible sample size notebook. Needs mvtnorm and knitr.
here <- normalizePath(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE))))
app <- file.path(here, "..", "app")
`%||%` <- function(a, b) if (is.null(a)) b else a
suppressMessages({library(shiny); library(shinyWidgets)})
for (f in c("power_functions.R", "statements.R", "design_functions.R", "design_assistant.R", "qmd_export.R")) source(file.path(app, f))

## 1. upper bound and its coverage (simulation: pilot of n animals, true sigma = 1)
set.seed(2026)
for (n in c(5, 10, 20)) for (conf in c(80, 90, 95)) {
  s <- sqrt(rchisq(2e5, n - 1) / (n - 1))
  cat(sprintf("pilot n = %2d, conf = %d%%: factor s_U/s = %.4f, simulated coverage P(s_U >= sigma) = %.4f\n",
              n, conf, sd_upper(1, n, conf / 100), mean(sd_upper(s, n, conf / 100) >= 1)))
}

## 2. Compute tab, Example 4.2 (Tukey, 3 groups, difference 23 mg, SD 15 mg)
for (src in list(list("large", NA, NA), list("pilot", 10, 90), list("pilot", 20, 90), list("pilot", 10, 80))) {
  sdp <- sd_planning(15, src[[1]], src[[2]], src[[3]])
  r <- ginger_n(k = 3, psi = 23 / sdp$used, power = .8, method = "Tukey")
  cat(sprintf("Example 4.2, SD source %-5s n_pilot %2s conf %2s: SD used %.4f, n = %d, power %.2f%%\n",
              src[[1]], src[[2]], src[[3]], sdp$used, r$n, 100 * r$actual_power))
}
sdp <- sd_planning(15, "pilot", 10, 90)
r <- ginger_n(k = 3, psi = 23 / sdp$used, power = .8, method = "Tukey")
p <- list(sl = .05, m = 1, method = "Tukey", k = 3, j = 3, effects = FALSE, G = NA, power = 80, diff = 23,
          std = sdp$used, sdp = sdp, name = "tumor weight", unit = "mg", n = r$n, sex = FALSE,
          interaction = FALSE, runs = 1, df = r$df)
for (s in 1:4) cat("\nStyle", s, ":\n", compute_statement(p, s), "\n")
cat("\nInvalid inputs:\n"); print(sd_planning(15, "pilot", 1, 90)); print(sd_planning(15, "pilot", 10, 100))

## 3. design assistant, Example 4.8 with SD from a pilot of 12 animals, 90%
f <- list(Treatment = c("vehicle", "drug"), Genotype = c("WT", "KO1", "KO2")); pr <- rep(TRUE, 6)
qa <- list(type = "levels", f = "Treatment", pairs = "reference", ref = "vehicle", within = "Genotype",
           averaged = character(0), levels = f$Treatment, delta = 23)
qb <- list(type = "interaction", f = "Treatment", ref_f = "vehicle", h = "Genotype", pairs = "reference", ref_h = "WT",
           within = character(0), averaged = character(0), f_levels = f$Treatment, h_levels = f$Genotype, delta = 30)
qs <- list(qa, qb)
fam <- build_family(lapply(qs, question_contrasts, factors = f, present = pr), pr)
sdp <- sd_planning(15, "pilot", 12, 90)
r <- design_n(fam, sdp$used, .8, .05, 1, "maxt", factors = f, present = pr)
r$sex <- FALSE; r$interaction <- FALSE; r$runs <- 1
st <- list(sl = .05, m = 1, power = 80, std = sdp$used, sdp = sdp, method = "maxt")
cat(sprintf("\nExample 4.8, pilot of 12 animals, 90%%: SD used %.4f, n = %d, crit = %.4f\n", sdp$used, r$n, r$crit))
for (s in 1:4) cat("\nStyle", s, ":\n", design_statement(r, fam, qs, f, pr, st, "tumor weight", "mg", s), "\n")

## 4. sample size notebook with these settings
txt <- make_samplesize_qmd(r, fam, qs, f, pr, st, "tumor weight", "mg", app_dir = app)
dir <- tempfile("ss"); dir.create(dir)
writeLines(enc2utf8(txt), file.path(dir, "s.Rmd"), useBytes = TRUE)
invisible(knitr::purl(file.path(dir, "s.Rmd"), file.path(dir, "s.R"), quiet = TRUE))
e <- new.env(); pdf(NULL); invisible(suppressMessages(capture.output(sys.source(file.path(dir, "s.R"), envir = e)))); invisible(dev.off())
cat(sprintf("\nNotebook: SD used %.4f, n = %d, crit = %.4f, same statement: %s\n", e$sd_plan, e$res$n, e$res$crit,
            identical(design_statement(r, fam, qs, f, pr, st, "tumor weight", "mg", 1),
                      design_statement(e$res, e$fam, e$questions, e$factors, e$present, e$settings, e$outcome_name, e$unit, 1))))
## analysis notebook header
an <- make_qmd(r, fam, qs, f, pr, st, "tumor weight", "mg", statement = "")
cat(grep("Planned sample size", strsplit(an, "\n")[[1]], value = TRUE), "\n")
