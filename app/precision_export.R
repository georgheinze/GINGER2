## GINGER2 - Precision tab: Quarto notebooks
##   make_precision_ss_qmd(): reproducible sample size calculation
##   make_precision_qmd():    analysis of the data (means, SDs, confidence intervals)

.prec_levels_code <- function(factors)
  paste0("list(", paste(vapply(names(factors), function(f)
    paste0(deparse(f), " = ", .r_vec(factors[[f]])), ""), collapse = ",\n  "), ")")

.prec_fill <- function(txt, repl) {
  for (key in names(repl)) txt <- gsub(key, repl[[key]], txt, fixed = TRUE)
  txt
}

## ---------------------------------------------------------------------------
## reproducible sample size calculation
make_precision_ss_qmd <- function(res, st, factors, present, outcome_name, unit, app_dir = ".") {
  src <- function(f) paste(readLines(file.path(app_dir, f), warn = FALSE), collapse = "\n")
  fun_code <- paste(src("power_functions.R"), src("statements.R"), src("precision_functions.R"), sep = "\n\n")
  groups <- cell_labels(design_cells(factors))
  mean_t <- st$target == "mean"
  sdp <- st$sdp %||% list(source = "large")
  repl <- list(
    "@@TITLE@@" = gsub("'", "''", paste0("Precision: ", design_description(factors, present))),
    "@@DATE@@" = format(Sys.Date()),
    "@@LEVELS@@" = .prec_levels_code(factors),
    "@@PRESENT@@" = paste0("c(", paste(sprintf("%s = %s", vapply(groups, deparse, ""), ifelse(present, "TRUE", "FALSE")),
                                       collapse = ",\n  "), ")"),
    "@@TARGET@@" = deparse(st$target),
    "@@CONF@@" = format(if (mean_t) st$conf else 0.95),
    "@@POOLEDM@@" = if (mean_t && !st$pooled) "FALSE" else "TRUE",
    "@@HWTYPE@@" = deparse(if (mean_t) st$hw_type else "absolute"),
    "@@HWVALUE@@" = format(if (mean_t) st$hw_value else 5),
    "@@MU0@@" = format(if (mean_t && !is.null(st$mu0) && !is.na(st$mu0)) st$mu0 else 50),
    "@@SD@@" = format(if (mean_t && st$hw_type != "sd") st$sigma else 10),
    "@@SDSOURCE@@" = deparse(if (mean_t && identical(sdp$source, "pilot")) "pilot" else "large"),
    "@@NPILOT@@" = format(if (mean_t && identical(sdp$source, "pilot")) sdp$n_pilot else 10),
    "@@CRITERION@@" = deparse(if (mean_t) st$criterion else "assurance"),
    "@@GAMMAM@@" = format(if (mean_t) st$gamma else 0.9),
    "@@POOLEDS@@" = if (!mean_t && !st$pooled) "FALSE" else "TRUE",
    "@@FORMULATION@@" = deparse(if (!mean_t) st$formulation else "probability"),
    "@@R@@" = format(if (!mean_t) st$r else 0.2),
    "@@GAMMAS@@" = format(if (!mean_t) st$gamma else 0.9),
    "@@CONFS@@" = format(if (!mean_t) st$conf else 0.95),
    "@@NAME@@" = deparse(outcome_name %||% "outcome"),
    "@@UNIT@@" = deparse(unit %||% ""),
    "@@N@@" = format(res$n), "@@TOTAL@@" = format(res$total)
  )
  txt <- .prec_fill(.prec_ss_template, repl)
  parts <- strsplit(txt, "@@FUNCTIONS@@", fixed = TRUE)[[1]]
  paste0(parts[1], fun_code, parts[2])
}

.prec_ss_template <- r"---(---
title: '@@TITLE@@'
subtitle: "Reproducible sample size calculation with GINGER2 (Guidance IN sample size for designing multiGroup ExpeRiments, Version 2), Precision tab"
date: "@@DATE@@"
format:
  html:
    toc: true
    embed-resources: true
---

## About this notebook

This notebook reproduces the sample size calculation of the GINGER2 Precision tab
(<https://clinicalbiometrics.shinyapps.io/GINGER2/>) in R. When it was downloaded, the app gave
**@@N@@ animals per group (@@TOTAL@@ in total)**. The design (factors, groups) is fixed; the
assumptions can be changed in the chunk *Assumptions*. The calculations use the GINGER2 functions in
the chunk *GINGER2 functions*, copied from the app. Only the R package **knitr** is needed.

## Design (fixed)

```{r}
#| label: design
factors <- @@LEVELS@@
## groups included in the experiment (TRUE) or not (FALSE)
present <- @@PRESENT@@
G <- sum(present)
```

## Assumptions (editable)

```{r}
#| label: assumptions
target <- @@TARGET@@        # "mean": mean in each group (confidence interval); "sd": standard deviation

## --- target = "mean" ---
conf       <- @@CONF@@      # confidence level of the interval
pooled     <- @@POOLEDM@@   # TRUE: interval uses the pooled SD of all groups; FALSE: the SD of each group
hw_type    <- @@HWTYPE@@    # "absolute", "sd" (multiple of the SD) or "relative" (% of an assumed mean)
hw_value   <- @@HWVALUE@@   # target half-width (in the units given by hw_type)
mu0        <- @@MU0@@       # assumed mean (only for hw_type = "relative")
sd_within  <- @@SD@@        # within-group standard deviation (not used for hw_type = "sd")
sd_source  <- @@SDSOURCE@@  # "large": SD from a large previous study; "pilot": SD from a pilot experiment
n_pilot    <- @@NPILOT@@    # animals in the pilot experiment (only for sd_source = "pilot")
criterion  <- @@CRITERION@@ # "assurance" or "expected" (expected half-width)
gamma_mean <- @@GAMMAM@@    # required probability (assurance)

## --- target = "sd" ---
pooled_sd   <- @@POOLEDS@@     # TRUE: common (pooled) SD of all groups; FALSE: SD in each group
formulation <- @@FORMULATION@@ # "probability": estimate within +/- r of the true SD with probability gamma_sd;
                               # "ci": the CI for the SD deviates by at most r from the estimate
r           <- @@R@@           # relative precision
gamma_sd    <- @@GAMMAS@@      # required probability (formulation = "probability")
conf_sd     <- @@CONFS@@       # confidence level (formulation = "ci")

outcome_name <- @@NAME@@
unit         <- @@UNIT@@
```

## GINGER2 functions

```{r}
#| label: functions
#| code-fold: true
@@FUNCTIONS@@
```

## Sample size

```{r}
#| label: samplesize
if (target == "mean") {
  sdp <- if (hw_type == "sd") list(s = 1, source = "large") else sd_planning(sd_within, sd_source, n_pilot)
  if (is.character(sdp)) stop(sdp)
  w <- switch(hw_type, absolute = hw_value, sd = hw_value, relative = hw_value / 100 * mu0)
  st <- list(target = "mean", G = G, pooled = pooled, conf = conf, gamma = gamma_mean, criterion = criterion,
             w = w, sigma = sdp$s, nu_p = if (sdp$source == "pilot") sdp$df else NA,
             hw_type = hw_type, hw_value = hw_value, mu0 = mu0, sdp = sdp)
} else {
  st <- list(target = "sd", G = G, pooled = pooled_sd, conf = if (formulation == "ci") conf_sd else 0.95,
             gamma = gamma_sd, formulation = formulation, r = r)
}
msg <- prec_check(st); if (!is.null(msg)) stop(msg)
res <- prec_n(st)
if (is.null(res)) stop("More than 2000 animals per group would be required.")
str(res[setdiff(names(res), "prev")], give.head = FALSE)
```

**Sample size: `r res$n` animals per group (`r res$total` in total).**

### Precision as a function of the sample size

```{r}
#| label: curve
#| fig-width: 7
#| fig-height: 4
nn <- unique(pmax(2, round(seq(max(2, res$n / 3), res$n * 2, length.out = 40))))
ev <- lapply(nn, prec_eval, st = st); keep <- !vapply(ev, is.null, TRUE); nn <- nn[keep]; ev <- ev[keep]
if ((target == "mean" && criterion == "assurance") || (target == "sd" && formulation == "probability")) {
  plot(nn, 100 * vapply(ev, `[[`, 0, "prob"), type = "l", lwd = 2, ylim = c(0, 100),
       xlab = "Animals per group", ylab = "Probability (%)"); abline(h = 100 * st$gamma, lty = 2)
} else if (target == "mean") {
  plot(nn, vapply(ev, `[[`, 0, "expected_hw"), type = "l", lwd = 2, xlab = "Animals per group",
       ylab = "Expected half-width"); abline(h = st$w, lty = 2)
} else {
  plot(nn, 100 * vapply(ev, `[[`, 0, "ci_dev"), type = "l", lwd = 2, xlab = "Animals per group",
       ylab = "Largest deviation of CI limits (%)"); abline(h = 100 * r, lty = 2)
}
abline(v = res$n, lty = 3)
```

## Statements

```{r}
#| label: statements
#| results: asis
labels <- c("Style 1: protocol, one paragraph", "Style 2: protocol, list",
            "Style 3: compact (word-limited forms)", "Style 4: methods section (past tense)")
html_chars <- function(x) {
  for (ch in list(c("\u00d7", "&times;"), c("\u2013", "&ndash;"), c("\u2265", "&ge;"), c("\u2264", "&le;"),
                  c("\u00b1", "&plusmn;")))
    x <- gsub(ch[1], ch[2], x, fixed = TRUE)
  x
}
for (s in 1:4) {
  txt <- html_chars(precision_statement(res, st, factors, present, outcome_name, unit, style = s))
  cat("### ", labels[s], "\n\n> ", gsub("\n", "\n>\n> ", txt, fixed = TRUE), "\n\n", sep = "")
}
```

## Session information

```{r}
#| label: session
sessionInfo()
```
)---"

## ---------------------------------------------------------------------------
## analysis notebook
make_precision_qmd <- function(res, st, factors, present, outcome_name, unit, statement = NULL) {
  groups <- cell_labels(design_cells(factors))[present]
  outcome <- outcome_column(outcome_name)
  mean_t <- st$target == "mean"
  plan_sd <- if (mean_t && st$hw_type != "sd") st$sigma else 1
  plan_mean <- if (mean_t && st$hw_type == "relative") st$mu0 else 10 * plan_sd
  repl <- list(
    "@@TITLE@@" = gsub("'", "''", paste0("Analysis: ", outcome_name, " (", design_description(factors, present), ")")),
    "@@DATE@@" = format(Sys.Date()),
    "@@DATAFILE@@" = deparse(paste0(outcome, "_data.csv")),
    "@@OUTCOME@@" = deparse(outcome),
    "@@UNIT@@" = deparse(unit %||% ""),
    "@@FACTORS@@" = .r_vec(names(factors)),
    "@@GROUPS@@" = .r_vec(groups),
    "@@TARGET@@" = deparse(st$target),
    "@@CONF@@" = format(st$conf),
    "@@POOLED@@" = if (st$pooled) "TRUE" else "FALSE",
    "@@W@@" = if (mean_t) format(st$w) else "NA",
    "@@HWSD@@" = if (mean_t && st$hw_type == "sd") "TRUE" else "FALSE",
    "@@R@@" = if (!mean_t) format(st$r) else "NA",
    "@@N@@" = format(res$n),
    "@@PLANSD@@" = format(plan_sd), "@@PLANMEAN@@" = format(plan_mean),
    "@@STATEMENT@@" = if (is.null(statement)) "" else paste0("**Sample size statement:** ", gsub("\n", "  \n", statement))
  )
  .prec_fill(.prec_analysis_template, repl)
}

.prec_analysis_template <- r"---(---
title: '@@TITLE@@'
subtitle: "Pre-specified descriptive analysis, generated by GINGER2 (Precision tab)"
date: "@@DATE@@"
format:
  html:
    toc: true
    embed-resources: true
---

## Planning

@@STATEMENT@@

Adapt `data_file` to the name of your data file. All other settings were taken from the planning.

```{r}
#| label: settings
library(ggplot2)
data_file <- @@DATAFILE@@   # CSV file, one row per measured outcome value
outcome   <- @@OUTCOME@@    # column with the outcome values
unit      <- @@UNIT@@
factors   <- @@FACTORS@@
groups    <- @@GROUPS@@     # groups (combinations of factor levels) of the design
target    <- @@TARGET@@     # planned target: "mean" or "sd"
conf      <- @@CONF@@       # confidence level of the intervals
pooled    <- @@POOLED@@     # TRUE: pooled SD of all groups (linear model); FALSE: SD of each group
target_hw <- @@W@@          # planned half-width of the CI for the means (target = "mean")
hw_in_sd  <- @@HWSD@@       # TRUE: target_hw is a multiple of the SD
target_r  <- @@R@@          # planned relative precision of the SD (target = "sd")
planned_n <- @@N@@
```

## Data

The data file must contain one row per measured outcome value, with one column per factor
(**`r paste(factors, collapse = "**, **")`**) holding the factor levels exactly as specified at the
planning stage, and the column **`r outcome`** with the outcome values. As long as the outcome column
is empty (or the file is missing), the notebook runs on simulated example data.

```{r}
#| label: data
read_data <- function(file) {
  first <- readLines(file, n = 1, warn = FALSE)
  count <- function(ch) sum(gregexpr(ch, first, fixed = TRUE)[[1]] > 0)
  semicolon <- count(";") > count(",")
  d <- read.csv(file, sep = if (semicolon) ";" else ",", dec = if (semicolon) "," else ".",
                check.names = FALSE, stringsAsFactors = FALSE, strip.white = TRUE)
  names(d) <- trimws(sub("^\ufeff", "", names(d)))
  d
}
as_number <- function(x) {
  if (is.numeric(x)) return(x)
  x <- trimws(as.character(x)); x[x == ""] <- NA
  v <- suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE)))
  bad <- !is.na(x) & is.na(v)
  if (any(bad)) stop("Outcome values that are not numbers: ", paste(unique(x[bad]), collapse = ", "))
  v
}
example_data <- TRUE
if (file.exists(data_file)) {
  dat <- read_data(data_file)
  if (!outcome %in% names(dat)) stop("Column '", outcome, "' is missing in the data file. Columns found: ",
                                     paste(names(dat), collapse = ", "))
  dat[[outcome]] <- as_number(dat[[outcome]])
  if (any(!is.na(dat[[outcome]]))) example_data <- FALSE
}
if (example_data) {
  ## simulated example data with the planned sample size (normal distribution, planned SD)
  set.seed(1)
  cells <- do.call(rbind, strsplit(groups, " / ", fixed = TRUE))
  dat <- as.data.frame(cells[rep(seq_along(groups), each = planned_n), , drop = FALSE], stringsAsFactors = FALSE)
  names(dat) <- factors
  true_means <- @@PLANMEAN@@ + seq(-1, 1, length.out = length(groups)) * @@PLANSD@@
  dat[[outcome]] <- rep(true_means, each = planned_n) + rnorm(nrow(dat), 0, @@PLANSD@@)
  message("No outcome values found: SIMULATED EXAMPLE DATA are used.")
}
missing_cols <- setdiff(c(factors, outcome), names(dat))
if (length(missing_cols)) stop("Columns missing in the data: ", paste(missing_cols, collapse = ", "))
dat <- dat[!is.na(dat[[outcome]]), , drop = FALSE]
for (f in factors) dat[[f]] <- trimws(as.character(dat[[f]]))
dat$group <- do.call(paste, c(unname(as.list(dat[factors])), sep = " / "))
unknown <- setdiff(unique(dat$group), groups)
if (length(unknown)) stop("Combinations of factor levels not in the design: ", paste(unknown, collapse = "; "))
dat$group <- factor(dat$group, levels = groups)
dat$y <- dat[[outcome]]
```

`r if (example_data) "**Note: no outcome values were found, the results below are based on SIMULATED EXAMPLE DATA.**" else ""`

## Means with confidence intervals

```{r}
#| label: means
a <- 1 - conf
fit <- lm(y ~ 0 + group, data = dat)              # one mean per group
ci_pooled <- confint(fit, level = conf)
tab <- do.call(rbind, lapply(groups, function(g) {
  y <- dat$y[dat$group == g]; n <- length(y)
  ci_own <- if (n > 1) mean(y) + c(-1, 1) * qt(1 - a / 2, n - 1) * sd(y) / sqrt(n) else c(NA, NA)
  ci <- if (pooled) ci_pooled[paste0("group", g), ] else ci_own
  data.frame(group = g, n = n, mean = mean(y), sd = if (n > 1) sd(y) else NA,
             lower = ci[1], upper = ci[2], half_width = (ci[2] - ci[1]) / 2)
}))
rownames(tab) <- NULL
knitr::kable(tab, digits = 3, col.names = c("Group", "n", "Mean", "SD", paste0("Lower ", 100 * conf, "% CL"),
                                            paste0("Upper ", 100 * conf, "% CL"), "Half-width"))
```

The intervals use `r if (pooled) paste0("the pooled SD of all groups (", fit$df.residual, " degrees of freedom)") else "the SD of the respective group"`.

```{r}
#| label: plot
#| fig-width: 7
#| fig-height: 4.5
ggplot(dat, aes(group, y)) +
  geom_jitter(width = 0.12, alpha = 0.5) +
  geom_pointrange(data = tab, aes(group, mean, ymin = lower, ymax = upper), inherit.aes = FALSE,
                  colour = "firebrick", size = 0.5) +
  labs(x = NULL, y = paste0(outcome, if (nzchar(unit)) paste0(" (", unit, ")") else ""),
       caption = paste0("Means with ", 100 * conf, "% confidence intervals")) +
  theme_minimal()
```

## Standard deviations with confidence intervals

```{r}
#| label: sds
sd_ci <- function(s, df) s * sqrt(df / qchisq(c(1 - a / 2, a / 2), df))
s_pooled <- sigma(fit); df_pooled <- fit$df.residual
sds <- rbind(
  do.call(rbind, lapply(groups, function(g) {
    y <- dat$y[dat$group == g]; n <- length(y)
    ci <- if (n > 1) sd_ci(sd(y), n - 1) else c(NA, NA)
    data.frame(estimate = g, df = n - 1, sd = if (n > 1) sd(y) else NA, lower = ci[1], upper = ci[2])
  })),
  data.frame(estimate = "pooled over all groups", df = df_pooled, sd = s_pooled,
             lower = sd_ci(s_pooled, df_pooled)[1], upper = sd_ci(s_pooled, df_pooled)[2]))
sds$lower_rel <- sds$lower / sds$sd; sds$upper_rel <- sds$upper / sds$sd
knitr::kable(sds, digits = 3, row.names = FALSE,
             col.names = c("SD", "df", "Estimate", paste0("Lower ", 100 * conf, "% CL"), paste0("Upper ", 100 * conf, "% CL"),
                           "Lower / estimate", "Upper / estimate"))
```

## Achieved versus planned precision

```{r}
#| label: achieved
#| results: asis
if (target == "mean") {
  w <- if (hw_in_sd) target_hw * (if (pooled) s_pooled else max(tab$sd, na.rm = TRUE)) else target_hw
  cat("- Planned half-width of the ", 100 * conf, "% confidence intervals: at most ", signif(w, 4),
      if (hw_in_sd) paste0(" (", target_hw, " times the estimated SD)") else "", "\n", sep = "")
  cat("- Achieved half-widths: ", paste(signif(tab$half_width, 4), collapse = ", "),
      " (", sum(tab$half_width <= w, na.rm = TRUE), " of ", nrow(tab), " groups within the target)\n", sep = "")
} else {
  row <- if (pooled) sds[nrow(sds), , drop = FALSE] else sds[-nrow(sds), , drop = FALSE]
  cat("- Planned relative precision of the SD: \u00b1", 100 * target_r, "%\n", sep = "")
  cat("- Achieved ", 100 * conf, "% confidence limits relative to the estimate: ",
      paste0(sprintf("%.3f to %.3f", row$lower_rel, row$upper_rel), collapse = "; "), "\n", sep = "")
}
```

## Session information

```{r}
#| label: session
sessionInfo()
```
)---"
