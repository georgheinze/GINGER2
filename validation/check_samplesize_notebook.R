## Check of the reproducible sample size notebook of the design assistant: the notebook is
## generated for several designs and run; its sample size, critical value and statement are
## compared with those of the app, also after changing assumptions in the notebook.
## Needs mvtnorm and knitr.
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
`%||%` <- function(a, b) if (is.null(a)) b else a
for (f in c("power_functions.R", "statements.R", "design_functions.R", "qmd_export.R")) source(file.path(app, f))
run_nb <- function(txt, edit = NULL) {
  if (!is.null(edit)) txt <- sub(edit[1], edit[2], txt, fixed = TRUE)
  dir <- tempfile("ss"); dir.create(dir)
  writeLines(enc2utf8(txt), file.path(dir, "s.Rmd"), useBytes = TRUE)
  knitr::purl(file.path(dir, "s.Rmd"), file.path(dir, "s.R"), quiet = TRUE)
  e <- new.env(); pdf(NULL); suppressMessages(capture.output(sys.source(file.path(dir, "s.R"), envir = e))); dev.off(); e
}
check <- function(lab, f, pr, qs, sd, method = "maxt", sex = FALSE, inter = FALSE, runs = 1) {
  fam <- build_family(lapply(qs, question_contrasts, factors = f, present = pr), pr)
  r <- design_n(fam, sd, .8, .05, 1, method, sex, inter, runs, factors = f, present = pr)
  r$sex <- sex; r$interaction <- inter; r$runs <- runs
  st <- list(sl = .05, m = 1, power = 80, std = sd, method = method)
  txt <- make_samplesize_qmd(r, fam, qs, f, pr, st, "tumor weight", "mg", app_dir = app)
  e <- run_nb(txt)
  same <- identical(design_statement(r, fam, qs, f, pr, st, "tumor weight", "mg", 1),
                    design_statement(e$res, e$fam, e$questions, e$factors, e$present, e$settings, e$outcome_name, e$unit, 1))
  cat(sprintf("%-32s app n = %3d, crit = %.4f | notebook n = %3d, crit = %.4f | same statement: %s\n",
              lab, r$n, r$crit, e$res$n, e$res$crit, same))
  invisible(txt)
}
f <- list(Treatment = c("vehicle", "drug"), Genotype = c("WT", "KO1", "KO2")); pr <- rep(TRUE, 6)
qa <- list(type = "levels", f = "Treatment", pairs = "reference", ref = "vehicle", within = "Genotype",
           averaged = character(0), levels = f$Treatment, delta = 23)
qb <- list(type = "interaction", f = "Treatment", ref_f = "vehicle", h = "Genotype", pairs = "reference", ref_h = "WT",
           within = character(0), averaged = character(0), f_levels = f$Treatment, h_levels = f$Genotype, delta = 30)
txt <- check("Example 8", f, pr, list(qa, qb), 15)
check("Example 8, sex, 2 runs", f, pr, list(qa, qb), 15, sex = TRUE, runs = 2)
check("Example 8, Bonferroni", f, pr, list(qa, qb), 15, method = "bonferroni")
e <- run_nb(txt, c("sd_within  <- 15", "sd_within  <- 12"))
r12 <- design_n(build_family(lapply(list(qa, qb), question_contrasts, factors = f, present = pr), pr), 12, .8, factors = f, present = pr)
cat(sprintf("Example 8, standard deviation changed to 12 in the notebook: n = %d (app: %d)\n", e$res$n, r12$n))
