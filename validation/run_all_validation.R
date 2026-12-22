## Runs all GINGER2 validation scripts, each in its own R process, and writes the
## output of each script to validation/output/<script>.txt.
## Windows: double-click run_validation.bat, or open this file in RStudio and click 'Source'.
## Other systems: Rscript run_all_validation.R
##
## Required R packages: shiny, shinyWidgets, mvtnorm, multcomp, ggplot2, knitr
## (missing ones are installed). The Monte Carlo simulations take several minutes;
## set include_simulations <- FALSE for a quick run (about 2-5 minutes).
include_simulations <- TRUE
v1_file <- ""   # optional: path of simulated_data.csv of GINGER version 1 (for check_against_v1.R)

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
    stop("Cannot find the GINGER2 app folder. Please set the working directory to the 'validation' folder.")
  normalizePath(d)
})

pkgs <- c("shiny", "shinyWidgets", "mvtnorm", "multcomp", "ggplot2", "knitr")
missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("Installing missing packages: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = "https://cloud.r-project.org")
}

scripts <- c("examples.R", "check_samplesize_notebook.R", "check_analysis_notebook.R",
             "check_pilot_sd.R", "check_precision.R")
if (include_simulations)
  scripts <- c(scripts, "simulate_covariates.R", "simulate_effect_contrasts.R", "simulate_design_assistant.R")
if (nzchar(v1_file)) scripts <- c(scripts, "check_against_v1.R")

rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
outdir <- file.path(here, "output"); dir.create(outdir, showWarnings = FALSE)
res <- data.frame(script = scripts, status = NA_character_, minutes = NA_real_)
for (i in seq_along(scripts)) {
  s <- scripts[i]
  out <- file.path(outdir, sub("\\.R$", ".txt", s))
  cat(sprintf("[%d/%d] %s ... ", i, length(scripts), s)); flush.console()
  t0 <- Sys.time()
  args <- c(shQuote(file.path(here, s)), if (s == "check_against_v1.R") shQuote(v1_file))
  code <- system2(rscript, args, stdout = out, stderr = out)
  res$minutes[i] <- round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1)
  res$status[i] <- if (identical(code, 0L)) "ok" else paste("ERROR (see", basename(out), ")")
  cat(res$status[i], "(", res$minutes[i], "min )\n")
}
cat("\nSummary (outputs in ", outdir, "):\n", sep = "")
print(res, row.names = FALSE)
