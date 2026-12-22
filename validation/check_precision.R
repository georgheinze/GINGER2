## Check of the Precision tab: (1) simulated assurance and expected half-width of the
## confidence intervals for group means (known SD and SD from a pilot experiment),
## (2) simulated probability that an SD estimate is within +/- r, (3) Examples 12 and 13,
## (4) sample size notebook and analysis notebook. Needs knitr and ggplot2.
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
for (f in c("power_functions.R", "statements.R", "design_functions.R", "design_assistant.R", "qmd_export.R",
            "precision_functions.R", "precision_export.R")) source(file.path(app, f))
set.seed(2026); B <- 20000

## simulate the half-width of the CI for the mean of group 1 (pooled SD over G groups, or SD of the group)
sim_mean <- function(st, n) {
  df <- prec_df(n, st$G, st$pooled); tq <- qt(1 - (1 - st$conf) / 2, df)
  sigma <- if (is.na(st$nu_p)) rep(st$sigma, B) else st$sigma * sqrt(st$nu_p / rchisq(B, st$nu_p))  # true SD
  ## data: pilot SD (if any) was observed as st$sigma; true sigma drawn from its confidence distribution
  s <- vapply(sigma, function(sg) {
    y <- matrix(rnorm(n * (if (st$pooled) st$G else 1), 0, sg), nrow = n)
    sqrt(sum(sweep(y, 2, colMeans(y))^2) / df)
  }, 0)
  hw <- tq * s / sqrt(n)
  c(prob = mean(hw <= st$w), expected = mean(hw))
}
cat("1. Confidence intervals for group means (", B, " simulations each)\n", sep = "")
for (cfg in list(list(G = 4, pooled = TRUE, nu_p = NA), list(G = 4, pooled = FALSE, nu_p = NA),
                 list(G = 4, pooled = TRUE, nu_p = 9), list(G = 2, pooled = FALSE, nu_p = 9))) {
  st <- c(list(target = "mean", conf = .95, gamma = .9, w = 20, sigma = 40, criterion = "assurance"), cfg)
  r <- prec_n(st); sm <- sim_mean(st, r$n)
  cat(sprintf("   G = %d, %s SD, %s: n = %d, assurance %.4f (simulated %.4f), expected half-width %.3f (simulated %.3f)\n",
              st$G, if (st$pooled) "pooled" else "own", if (is.na(st$nu_p)) "SD known" else "SD from pilot of 10",
              r$n, r$prob, sm["prob"], r$expected_hw, sm["expected"]))
}

cat("\n2. Precision of a standard deviation\n")
for (cfg in list(list(G = 2, pooled = TRUE, r = .2), list(G = 2, pooled = FALSE, r = .2), list(G = 4, pooled = TRUE, r = .1))) {
  st <- c(list(target = "sd", conf = .95, gamma = .9, formulation = "probability"), cfg)
  r <- prec_n(st)
  s <- vapply(seq_len(B), function(i) {
    y <- matrix(rnorm(r$n * (if (st$pooled) st$G else 1), 5, 3), nrow = r$n)
    sqrt(sum(sweep(y, 2, colMeans(y))^2) / r$df)
  }, 0)
  cat(sprintf("   G = %d, %s SD, r = %.0f%%: n = %d (df %d), probability %.4f (simulated %.4f)\n",
              st$G, if (st$pooled) "pooled" else "own", 100 * st$r, r$n, r$df, r$prob, mean(abs(s / 3 - 1) <= st$r)))
}

cat("\n3. Examples 12 and 13\n")
f12 <- list(Sex = c("female", "male"), Genotype = c("WT", "KO")); p12 <- rep(TRUE, 4)
s12 <- list(target = "mean", G = 4, pooled = TRUE, conf = .95, gamma = .9, w = 20, sigma = 40, nu_p = NA,
            criterion = "assurance", hw_type = "absolute", hw_value = 20, sdp = sd_planning(40))
r12 <- prec_n(s12)
cat(sprintf("   Example 12: n = %d (assurance %.4f; n - 1: %.4f), expected criterion n = %d, own SD n = %d, pilot n = %d\n",
            r12$n, r12$prob, r12$prev$prob, prec_n(modifyList(s12, list(criterion = "expected")))$n,
            prec_n(modifyList(s12, list(pooled = FALSE)))$n,
            prec_n(modifyList(s12, list(nu_p = 9, sdp = sd_planning(40, "pilot", 10))))$n))
f13 <- list(Sex = c("female", "male")); p13 <- c(TRUE, TRUE)
s13 <- list(target = "sd", G = 2, pooled = TRUE, conf = .95, gamma = .9, formulation = "probability", r = .2)
r13 <- prec_n(s13)
cat(sprintf("   Example 13: n = %d (probability %.4f; n - 1: %.4f), groupwise n = %d, CI formulation n = %d, r = 30%% n = %d\n",
            r13$n, r13$prob, r13$prev$prob, prec_n(modifyList(s13, list(pooled = FALSE)))$n,
            prec_n(modifyList(s13, list(formulation = "ci")))$n, prec_n(modifyList(s13, list(r = .3)))$n))

cat("\n4. Notebooks\n")
run_nb <- function(txt, dir, data = NULL) {
  dir.create(dir, showWarnings = FALSE)
  writeLines(enc2utf8(txt), file.path(dir, "nb.Rmd"), useBytes = TRUE)
  invisible(knitr::purl(file.path(dir, "nb.Rmd"), file.path(dir, "nb.R"), quiet = TRUE))
  e <- new.env(); old <- setwd(dir); on.exit(setwd(old))
  pdf(NULL); invisible(suppressMessages(capture.output(sys.source(file.path(dir, "nb.R"), envir = e)))); invisible(dev.off())
  e
}
for (ex in list(list(r12, s12, f12, p12, "heart rate", "bpm"), list(r13, s13, f13, p13, "anxiety score", ""))) {
  e <- run_nb(make_precision_ss_qmd(ex[[1]], ex[[2]], ex[[3]], ex[[4]], ex[[5]], ex[[6]], app_dir = app), tempfile("ss"))
  same <- identical(precision_statement(ex[[1]], ex[[2]], ex[[3]], ex[[4]], ex[[5]], ex[[6]], 1),
                    precision_statement(e$res, e$st, e$factors, e$present, e$outcome_name, e$unit, 1))
  cat(sprintf("   sample size notebook (%s): n = %d (app %d), same statement: %s\n", ex[[5]], e$res$n, ex[[1]]$n, same))
  ## analysis notebook: example data, then a filled data template
  d <- tempfile("an"); dir.create(d)
  txt <- make_precision_qmd(ex[[1]], ex[[2]], ex[[3]], ex[[4]], ex[[5]], ex[[6]], "statement")
  e1 <- run_nb(txt, d)
  oc <- outcome_column(ex[[5]])
  tmpl <- make_data_template(ex[[3]], ex[[4]], ex[[1]]$n, FALSE, 1, oc)
  tmpl[[oc]] <- round(rnorm(nrow(tmpl), 600, 40), 1)
  write.csv2(tmpl, file.path(d, paste0(oc, "_data.csv")), row.names = FALSE)
  e2 <- run_nb(txt, d)
  fit_check <- all.equal(unname(e2$s_pooled), sqrt(sum(tapply(tmpl[[oc]], interaction(tmpl[names(ex[[3]])]), function(y) sum((y - mean(y))^2))) /
                                                    (nrow(tmpl) - sum(ex[[4]]))))
  cat(sprintf("   analysis notebook (%s): example data %s (%d rows); real data %s, pooled SD %.3f (direct: %s), %d groups\n",
              ex[[5]], e1$example_data, nrow(e1$dat), !e2$example_data, e2$s_pooled, fit_check, nrow(e2$tab)))
}
