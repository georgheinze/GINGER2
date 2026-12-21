## GINGER2 design assistant: export of an analysis notebook (Quarto, .qmd) and of a
## data template (CSV) for the planned experiment.
##
## The notebook reads a CSV file with one row per measured outcome value, fits the
## cell-means ANOVA model (with sex and replication run as in the planning),
## tests the pre-specified family of contrasts with the planned multiplicity
## correction (multcomp::glht) and shows the data as boxplots with brackets and
## asterisks for significant comparisons.

## coefficient as R code: integers or simple fractions where possible
.coef_code <- function(x) {
  if (abs(x) < 1e-12) return("0")
  for (q in 1:60) {
    p <- x * q
    if (abs(p - round(p)) < 1e-9) return(if (q == 1) as.character(round(p)) else paste0(round(p), "/", q))
  }
  format(x, digits = 15)
}

.r_string <- function(x) deparse(as.character(x))
.r_vec <- function(x) paste0("c(", paste(vapply(x, .r_string, ""), collapse = ", "), ")")

## column name of the outcome in the data file
outcome_column <- function(name) {
  x <- gsub("[^A-Za-z0-9_]+", "_", trimws(name %||% ""))
  x <- gsub("^_+|_+$", "", x)
  if (x == "" ) "outcome" else if (grepl("^[0-9]", x)) paste0("y_", x) else x
}

## data template: one row per planned measurement, outcome left empty
make_data_template <- function(factors, present, n, sex, runs, outcome) {
  cells <- design_cells(factors)[present, , drop = FALSE]
  rows <- cells[rep(seq_len(nrow(cells)), each = n), , drop = FALSE]
  rownames(rows) <- NULL
  out <- data.frame(animal = seq_len(nrow(rows)), rows, check.names = FALSE, stringsAsFactors = FALSE)
  if (sex) out$sex <- rep(rep(c("female", "male"), length.out = n), nrow(cells))
  if (runs > 1) {
    # within each group: runs balanced, and (if sex) both sexes balanced within runs
    per_run <- n / runs
    out$run <- rep(rep(seq_len(runs), each = per_run), nrow(cells))
    if (sex) out$sex <- rep(rep(rep(c("female", "male"), length.out = per_run), runs), nrow(cells))
  }
  out[[outcome]] <- NA
  out
}

## the notebook
make_qmd <- function(res, fam, questions, factors, present, settings, outcome_name, unit, statement) {
  outcome <- outcome_column(outcome_name)
  groups <- cell_labels(design_cells(factors))[present]
  L <- nrow(fam$C)
  k_rows <- vapply(seq_len(L), function(i)
    paste0("  ", .r_string(fam$labels[i]), " = c(",
           paste(vapply(fam$C[i, ], .coef_code, ""), collapse = ", "), ")"), "")
  levels_code <- paste0("list(", paste(vapply(names(factors), function(f)
    paste0(deparse(f), " = ", .r_vec(factors[[f]])), ""), collapse = ", "), ")")
  qdesc <- vapply(seq_along(questions), function(k)
    paste0(k, ". ", question_description(questions[[k]]), " (smallest relevant difference ",
           questions[[k]]$delta, if (nzchar(unit %||% "")) paste0(" ", unit), ")"), "")
  corr_text <- switch(settings$method, maxt = "simultaneous (maximum-t, single-step)",
                      bonferroni = "Bonferroni", none = "none (each comparison at the nominal level)")
  title <- paste0("Analysis of ", if (nzchar(outcome_name %||% "")) outcome_name else "the outcome", ": ",
                  design_description(factors, present))
  title <- gsub("'", "''", title)
  stmt <- if (is.null(statement) || !nzchar(statement)) "" else
    paste0("**Statement generated at the planning stage:**\n\n> ", gsub("\n", "\n>\n> ", statement, fixed = TRUE), "\n")

  repl <- list(
    "@@TITLE@@" = title,
    "@@DATE@@" = format(Sys.Date()),
    "@@DESIGN@@" = design_description(factors, present),
    "@@GROUPS_MD@@" = paste0(length(groups), " groups: ", paste(groups, collapse = "; ")),
    "@@QUESTIONS_MD@@" = paste(qdesc, collapse = "\n"),
    "@@CORRECTION_MD@@" = corr_text,
    "@@N@@" = as.character(res$n),
    "@@TOTAL@@" = as.character(res$total),
    "@@POWER@@" = as.character(settings$power),
    "@@SD@@" = paste0(format(settings$std), if (nzchar(unit %||% "")) paste0(" ", unit) else "",
                      if (identical(settings$sdp$source, "pilot"))
                        paste0(" (estimated in a pilot experiment with ", settings$sdp$n_pilot,
                               " animals; expected power, averaged over the uncertainty of this estimate)") else ""),
    "@@ALPHA@@" = as.character(settings$sl),
    "@@POWERWORD@@" = if (identical(settings$sdp$source, "pilot")) "expected power" else "power",
    "@@M@@" = as.character(settings$m),
    "@@STATEMENT@@" = stmt,
    "@@UNIT@@" = .r_string(unit %||% ""),
    "@@OUTCOME@@" = .r_string(outcome),
    "@@FACTORS@@" = .r_vec(names(factors)),
    "@@LEVELS@@" = levels_code,
    "@@GROUPS@@" = .r_vec(groups),
    "@@SEX@@" = if (res$sex) "TRUE" else "FALSE",
    "@@SEXINT@@" = if (res$interaction) "TRUE" else "FALSE",
    "@@RUNS@@" = as.character(res$runs),
    "@@METHOD@@" = .r_string(settings$method),
    "@@ALPHA_R@@" = format(settings$sl),
    "@@M_R@@" = as.character(settings$m),
    "@@N_R@@" = as.character(res$n),
    "@@SD_R@@" = format(settings$std),
    "@@K_ROWS@@" = paste(k_rows, collapse = ",\n"),
    "@@DATAFILE@@" = .r_string(paste0(outcome, "_data.csv")),
    "@@DELTAS@@" = paste0("c(", paste(format(fam$delta), collapse = ", "), ")")
  )
  txt <- .qmd_template
  for (key in names(repl)) txt <- gsub(key, repl[[key]], txt, fixed = TRUE)
  txt
}

.qmd_template <- r"---(---
title: '@@TITLE@@'
subtitle: "Analysis notebook generated by the GINGER2 design assistant (Guidance IN sample size for designing multiGroup ExpeRiments, Version 2)"
date: "@@DATE@@"
format:
  html:
    toc: true
    embed-resources: true
execute:
  warning: true
---

## Planning

This notebook analyses an experiment that was planned with the GINGER2 design assistant.

- **Design:** @@DESIGN@@
- **Groups:** @@GROUPS_MD@@
- **Pre-specified comparisons (one family):**

@@QUESTIONS_MD@@

- **Multiplicity correction:** @@CORRECTION_MD@@
- **Planned sample size:** @@N@@ per group (@@TOTAL@@ in total), for @@POWER@@% @@POWERWORD@@ with a within-group standard deviation of @@SD@@
- **Significance level:** @@ALPHA@@ (two-sided), number of outcome variables: @@M@@

@@STATEMENT@@
## Settings

Adapt `data_file` to the name of your data file. All other settings were taken from the planning and
define the pre-specified analysis.

```{r}
#| label: settings
library(multcomp)
library(ggplot2)

data_file  <- @@DATAFILE@@   # CSV file, one row per measured outcome value
outcome    <- @@OUTCOME@@    # column with the outcome values
unit       <- @@UNIT@@
factors    <- @@FACTORS@@
factor_levels <- @@LEVELS@@
groups     <- @@GROUPS@@     # groups (combinations of factor levels) of the design
sex_covariate   <- @@SEX@@   # sex as covariate (column "sex")
sex_interaction <- @@SEXINT@@   # sex-by-group interaction in the model
runs       <- @@RUNS@@       # number of replication runs (column "run")
correction <- @@METHOD@@     # "maxt", "bonferroni" or "none"
alpha      <- @@ALPHA_R@@
n_outcomes <- @@M_R@@
alpha_star <- alpha / n_outcomes   # level for this outcome variable
planned_n  <- @@N_R@@
planned_sd <- @@SD_R@@
relevant_diff <- @@DELTAS@@   # smallest relevant difference of each comparison (rows of K)
simulate_effects <- TRUE   # example data (only used without data): TRUE = effects of the size of
                           # the relevant differences, FALSE = no group differences

## pre-specified contrasts: one row per comparison, one column per group
K <- rbind(
@@K_ROWS@@
)
colnames(K) <- groups
```

## Data

The data file must contain one row per measured outcome value, with one column per factor
(**`r paste(factors, collapse = "**, **")`**) holding the factor levels exactly as specified at the
planning stage, and the column **`r outcome`** with the outcome values.
`r if (sex_covariate) "A column **sex** with two levels (e.g. female, male) is required. " else ""`
`r if (runs > 1) "A column **run** identifies the replication run. " else ""`
Further columns (e.g. an animal identifier) are ignored. The data template downloaded from the
design assistant has this format; it may be edited and saved with a spreadsheet program (comma- or
semicolon-separated, decimal point or comma). As long as the outcome column is empty, the notebook
runs on simulated example data.

```{r}
#| label: data
## read a CSV file with comma or semicolon separator (semicolon: decimal comma, as saved by
## spreadsheet programs with German or Austrian settings)
read_data <- function(file) {
  first <- readLines(file, n = 1, warn = FALSE)
  count <- function(ch) sum(gregexpr(ch, first, fixed = TRUE)[[1]] > 0)
  semicolon <- count(";") > count(",")
  d <- read.csv(file, sep = if (semicolon) ";" else ",", dec = if (semicolon) "," else ".",
                check.names = FALSE, stringsAsFactors = FALSE, strip.white = TRUE)
  names(d) <- trimws(sub("^\ufeff", "", names(d)))   # byte order mark of UTF-8 files
  d
}
## outcome values as numbers (also with decimal comma)
as_number <- function(x) {
  if (is.numeric(x)) return(x)
  x <- trimws(as.character(x)); x[x == ""] <- NA
  v <- suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE)))
  bad <- !is.na(x) & is.na(v)
  if (any(bad)) stop("Outcome values that are not numbers: ", paste(unique(x[bad]), collapse = ", "))
  v
}

example_data <- TRUE
data_note <- paste0("Data file '", data_file, "' not found")
if (file.exists(data_file)) {
  dat <- read_data(data_file)
  if (!outcome %in% names(dat)) stop("Column '", outcome, "' with the outcome values is missing in the data file. ",
                                     "Columns found: ", paste(names(dat), collapse = ", "))
  dat[[outcome]] <- as_number(dat[[outcome]])
  if (all(is.na(dat[[outcome]]))) {
    data_note <- paste0("Data file '", data_file, "' contains no outcome values yet")
  } else example_data <- FALSE
}
if (example_data) {
  ## no data yet: simulated example data with the planned sample size and standard deviation.
  ## True group means: as close as possible (minimum-norm least squares) to a scenario in which every
  ## pre-specified comparison equals its smallest relevant difference, scaled such that the largest
  ## comparison equals its relevant difference (that comparison then has at least the planned power).
  ## If the targets conflict (e.g. all pairwise comparisons), some comparisons are smaller.
  set.seed(1)
  mu <- rep(0, length(groups))
  if (simulate_effects) {
    sv <- svd(K); ok <- sv$d > 1e-8 * max(sv$d)
    mu <- as.vector(sv$v[, ok, drop = FALSE] %*% ((t(sv$u[, ok, drop = FALSE]) %*% relevant_diff) / sv$d[ok]))
    mu <- mu / max(abs(as.vector(K %*% mu) / relevant_diff))
  }
  true_means <- setNames(10 * planned_sd + mu - mean(mu), groups)
  cells <- do.call(rbind, strsplit(groups, " / ", fixed = TRUE))
  dat <- as.data.frame(cells[rep(seq_along(groups), each = planned_n), , drop = FALSE],
                       stringsAsFactors = FALSE)
  names(dat) <- factors
  y <- rep(true_means, each = planned_n)
  if (sex_covariate) {
    dat$sex <- rep(c("female", "male"), length.out = nrow(dat))
    y <- y + 0.5 * planned_sd * (dat$sex == "male")              # sex effect
  }
  if (runs > 1) {
    dat$run <- rep(rep(seq_len(runs), each = planned_n / runs), length(groups))
    y <- y + 0.5 * planned_sd * seq(-1, 1, length.out = runs)[dat$run]   # run effects
  }
  dat[[outcome]] <- y + rnorm(nrow(dat), 0, planned_sd)
  scenario <- data.frame(comparison = rownames(K), relevant_difference = relevant_diff,
                         true_difference = as.vector(K %*% (true_means - mean(true_means))), row.names = NULL)
  message(data_note, ": SIMULATED EXAMPLE DATA are used.")
}

## checks and preparation
needed <- c(factors, outcome, if (sex_covariate) "sex", if (runs > 1) "run")
missing_cols <- setdiff(needed, names(dat))
if (length(missing_cols)) stop("Columns missing in the data: ", paste(missing_cols, collapse = ", "),
                               ". Columns found: ", paste(names(dat), collapse = ", "))
dat <- dat[!is.na(dat[[outcome]]), , drop = FALSE]
for (f in factors) dat[[f]] <- trimws(as.character(dat[[f]]))
dat$group <- do.call(paste, c(unname(as.list(dat[factors])), sep = " / "))
unknown <- setdiff(unique(dat$group), groups)
if (length(unknown)) stop("Combinations of factor levels not in the design: ", paste(unknown, collapse = "; "),
                          ". Factor levels must be written exactly as in the planning.")
dat$group <- factor(dat$group, levels = groups)
n_group <- table(dat$group)
if (any(n_group == 0)) stop("No outcome values for the group(s) ", paste(names(n_group)[n_group == 0], collapse = "; "),
                            ". All groups of the design need data to estimate the pre-specified comparisons.")
if (sex_covariate) {
  dat$sex <- factor(trimws(as.character(dat$sex)))
  if (nlevels(dat$sex) != 2) stop("Column 'sex' must have exactly two levels.")
}
if (runs > 1) {
  dat$run <- factor(trimws(as.character(dat$run)))
  if (nlevels(dat$run) < 2) stop("Column 'run' must identify at least two replication runs.")
}
if (nrow(dat) - length(groups) - (if (sex_covariate) (if (sex_interaction) length(groups) else 1) else 0) -
    (if (runs > 1) nlevels(dat$run) - 1 else 0) < 1)
  stop("Too few observations to estimate the residual standard deviation.")
```

```{r}
#| label: example-warning
#| echo: false
#| results: asis
if (example_data) cat("::: {.callout-warning}\n", data_note, ". All results below are based on ",
                      "**simulated example data** and only illustrate the analysis. ",
                      if (simulate_effects) paste0("The data were simulated with true differences close to the ",
                        "smallest relevant differences (table below)", if (sex_covariate || runs > 1)
                        ", plus effects of sex and replication run" else "", ".") else
                        "The data were simulated without group differences.", "\n:::\n", sep = "")
if (example_data && simulate_effects) {
  cat("\n**True values of the simulation scenario**\n\n")
  print(knitr::kable(scenario, digits = 2, col.names = c("Comparison", "Smallest relevant difference",
                                                         "True difference (simulated)")))
  cat("\n")
  print(knitr::kable(data.frame(group = groups, true_mean = true_means, row.names = NULL), digits = 2,
                     col.names = c("Group", "True mean (simulated)")))
}
```

### Number of observations and descriptive statistics

```{r}
#| label: descriptives
desc <- do.call(rbind, lapply(split(dat[[outcome]], dat$group), function(y)
  data.frame(n = length(y), mean = mean(y), sd = sd(y), median = median(y), min = min(y), max = max(y))))
desc <- data.frame(group = levels(dat$group), planned_n = planned_n, desc, row.names = NULL)
knitr::kable(desc, digits = 2)
if (sex_covariate) knitr::kable(table(group = dat$group, sex = dat$sex), caption = "Observations by sex")
if (runs > 1) knitr::kable(table(group = dat$group, run = dat$run), caption = "Observations by replication run")
```

## ANOVA model

The pre-specified analysis model is the cell-means model with one mean per group`r if (sex_covariate) paste0(", sex", if (sex_interaction) " and the sex-by-group interaction" else " as additive covariate") else ""``r if (runs > 1) ", and replication run as additive factor" else ""`.
With sum-to-zero coding of sex and run, the group coefficients are the group means averaged over sexes
and runs, so that the contrasts refer to these means.

```{r}
#| label: model
options(contrasts = c("contr.sum", "contr.poly"))
rhs <- c("0 + group",
         if (sex_covariate && !sex_interaction) "sex",
         if (sex_covariate && sex_interaction) "group:sex",
         if (runs > 1) "run")
form <- as.formula(paste0("`", outcome, "` ~ ", paste(rhs, collapse = " + ")))
fit <- lm(form, data = dat)
if (any(is.na(coef(fit)))) stop("Some model coefficients cannot be estimated: check the data.")
form
anova(fit)
cat("Residual standard deviation:", format(sigma(fit), digits = 4),
    "on", df.residual(fit), "degrees of freedom (planned standard deviation:", planned_sd, ")\n")
```

```{r}
#| label: residuals
#| fig-width: 8
#| fig-height: 3.5
op <- par(mfrow = c(1, 2), mar = c(4, 4, 2, 1))
plot(fitted(fit), resid(fit), xlab = "Fitted values", ylab = "Residuals", main = "Residuals vs fitted")
abline(h = 0, lty = 2)
qqnorm(resid(fit), main = "Normal Q-Q plot of residuals"); qqline(resid(fit))
par(op)
```

## Pre-specified comparisons

```{r}
#| label: contrasts
## contrast matrix for all model coefficients (group coefficients only)
gcoef <- paste0("group", groups)
K_full <- matrix(0, nrow(K), length(coef(fit)), dimnames = list(rownames(K), names(coef(fit))))
K_full[, gcoef] <- K
g <- glht(fit, linfct = K_full)

set.seed(20261214)   # the single-step (maximum-t) method uses randomized numerical integration
precision <- GenzBretz(maxpts = 1e5, abseps = 1e-4)
## mvtnorm may report that the requested precision (1e-4) of an adjusted p-value was not reached
## exactly; this does not affect the conclusions, so this message is not shown
quiet_mvt <- function(expr) withCallingHandlers(expr, warning = function(w)
  if (grepl("Completion with error", conditionMessage(w), fixed = TRUE)) invokeRestart("muffleWarning"))
test <- switch(correction, maxt = adjusted("single-step", algorithm = precision),
               bonferroni = adjusted("bonferroni"), none = adjusted("none"))
s <- quiet_mvt(summary(g, test = test))
L <- nrow(K); df <- df.residual(fit)
crit <- switch(correction,
               maxt = quiet_mvt(attr(confint(g, level = 1 - alpha_star,
                                   calpha = adjusted_calpha(algorithm = precision))$confint, "calpha")),
               bonferroni = qt(1 - alpha_star / (2 * L), df),
               none = qt(1 - alpha_star / 2, df))
ci <- confint(g, calpha = crit)$confint
stars <- function(p) ifelse(p < alpha_star / 50, "***", ifelse(p < alpha_star / 5, "**",
                     ifelse(p < alpha_star, "*", "")))
results <- data.frame(
  comparison = rownames(K),
  estimate = s$test$coefficients,
  se = s$test$sigma,
  t = s$test$tstat,
  p_adjusted = s$test$pvalues,
  lower = ci[, "lwr"], upper = ci[, "upr"],
  significant = stars(s$test$pvalues),
  row.names = NULL)
knitr::kable(results, digits = c(0, 3, 3, 2, 4, 3, 3, 0),
             col.names = c("Comparison", "Estimate", "SE", "t", "Adjusted p", "Lower CI", "Upper CI", ""))
```

Adjusted p-values and `r round(100 * (1 - alpha_star), 1)`% confidence intervals use the
`r switch(correction, maxt = "single-step (maximum-t) method", bonferroni = "Bonferroni method", none = "nominal level for each comparison (no correction)")`
(critical value `r format(crit, digits = 4)`, `r df` degrees of freedom).
Significance: \* adjusted p < `r signif(alpha_star, 3)`, \*\* < `r signif(alpha_star / 5, 3)`,
\*\*\* < `r signif(alpha_star / 50, 3)`.

## Figures

Brackets with asterisks mark significant comparisons of two single groups. Comparisons that involve more
than two groups (comparisons averaged over factors, or comparisons of treatment effects) are shown in the
second figure.

```{r}
#| label: boxplot
#| fig-width: 9
#| fig-height: 6
ylab <- if (nzchar(unit)) paste0(outcome, " (", unit, ")") else outcome
y <- dat[[outcome]]
rng <- diff(range(y)); if (rng == 0) rng <- 1
p <- ggplot(dat, aes(x = group, y = .data[[outcome]])) +
  geom_boxplot(outlier.shape = NA, fill = "grey92", colour = "grey40", width = 0.6) +
  (if (sex_covariate) geom_point(aes(shape = sex), position = position_jitter(width = 0.12, height = 0, seed = 1),
                                 alpha = 0.7, size = 2)
   else geom_point(position = position_jitter(width = 0.12, height = 0, seed = 1), alpha = 0.7, size = 2)) +
  scale_x_discrete(drop = FALSE, labels = function(x) gsub(" / ", "\n", x, fixed = TRUE)) +
  labs(x = NULL, y = ylab, shape = "Sex") +
  theme_bw(base_size = 12)

## brackets for significant comparisons of two single groups
two <- which(rowSums(K != 0) == 2 & results$significant != "")
if (length(two)) {
  pos <- t(vapply(two, function(i) sort(which(K[i, ] != 0)), numeric(2)))
  ord <- order(pos[, 2] - pos[, 1], pos[, 1])
  top <- max(y); step <- 0.09 * rng; tick <- 0.02 * rng
  for (r in seq_along(ord)) {
    i <- ord[r]; x1 <- pos[i, 1]; x2 <- pos[i, 2]; yy <- top + r * step
    p <- p +
      annotate("segment", x = x1, xend = x2, y = yy, yend = yy) +
      annotate("segment", x = x1, xend = x1, y = yy, yend = yy - tick) +
      annotate("segment", x = x2, xend = x2, y = yy, yend = yy - tick) +
      annotate("text", x = (x1 + x2) / 2, y = yy + 0.2 * tick, label = results$significant[two[i]],
               vjust = 0, size = 5)
  }
  p <- p + expand_limits(y = top + (length(ord) + 0.8) * step)
}
p
```

```{r}
#| label: forest
#| fig-width: 9
#| fig-height: !expr max(2.5, 0.45 * nrow(K) + 1.2)
fr <- results
fr$comparison <- factor(fr$comparison, levels = rev(fr$comparison))
ggplot(fr, aes(x = estimate, y = comparison)) +
  geom_vline(xintercept = 0, linetype = 2, colour = "grey50") +
  geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2) +
  geom_point(size = 2.5) +
  geom_text(aes(x = upper, label = significant), hjust = -0.3, size = 5) +
  scale_x_continuous(expand = expansion(mult = c(0.05, 0.12))) +
  labs(x = paste0("Difference", if (nzchar(unit)) paste0(" (", unit, ")") else "",
                  " with ", round(100 * (1 - alpha_star), 1), "% ",
                  if (correction == "none") "confidence intervals" else "simultaneous confidence intervals"),
       y = NULL) +
  theme_bw(base_size = 12)
```

## Session information

```{r}
#| label: session
sessionInfo()
```
)---"

## ===========================================================================
## Reproducible sample size calculation: Quarto notebook with the design,
## editable assumptions, the GINGER2 functions (copied from the app), the
## results, a power curve and the four statement styles.

## a question as R code (without its relevant difference, which is an assumption)
.question_code <- function(q) {
  keep <- setdiff(names(q), "delta")
  paste0("list(", paste(vapply(keep, function(nm) paste0(nm, " = ", paste(deparse(q[[nm]], width.cutoff = 500L), collapse = "")), ""),
                        collapse = ", "), ")")
}

make_samplesize_qmd <- function(res, fam, questions, factors, present, settings, outcome_name, unit,
                                app_dir = ".") {
  src <- function(f) paste(readLines(file.path(app_dir, f), warn = FALSE), collapse = "\n")
  fun_code <- paste(src("power_functions.R"), src("statements.R"), src("design_functions.R"), sep = "\n\n")
  levels_code <- paste0("list(", paste(vapply(names(factors), function(f)
    paste0(deparse(f), " = ", .r_vec(factors[[f]])), ""), collapse = ",\n  "), ")")
  groups <- cell_labels(design_cells(factors))
  q_code <- paste0("list(\n  ", paste(vapply(questions, .question_code, ""), collapse = ",\n  "), "\n)")
  q_comments <- paste0("#   ", seq_along(questions), ": ", vapply(questions, question_compact, "", factors = factors), collapse = "\n")
  deltas <- vapply(questions, function(q) format(q$delta), "")
  repl <- list(
    "@@TITLE@@" = gsub("'", "''", paste0("Sample size calculation: ", design_description(factors, present))),
    "@@DATE@@" = format(Sys.Date()),
    "@@LEVELS@@" = levels_code,
    "@@PRESENT@@" = paste0("c(", paste(sprintf("%s = %s", vapply(groups, deparse, ""), ifelse(present, "TRUE", "FALSE")),
                                       collapse = ",\n  "), ")"),
    "@@QUESTIONS@@" = q_code,
    "@@QCOMMENTS@@" = q_comments,
    "@@DELTAS@@" = paste0("c(", paste(deltas, collapse = ", "), ")"),
    "@@SD@@" = format((settings$sdp %||% list(s = settings$std))$s),
    "@@SDSOURCE@@" = deparse((settings$sdp %||% list(source = "large"))$source),
    "@@NPILOT@@" = format(if (identical(settings$sdp$source, "pilot")) settings$sdp$n_pilot else 10),
    "@@POWER@@" = format(settings$power),
    "@@ALPHA@@" = format(settings$sl),
    "@@M@@" = format(settings$m),
    "@@METHOD@@" = deparse(settings$method),
    "@@SEX@@" = if (res$sex) "TRUE" else "FALSE",
    "@@SEXINT@@" = if (res$interaction) "TRUE" else "FALSE",
    "@@RUNS@@" = format(res$runs),
    "@@NAME@@" = deparse(outcome_name %||% "outcome"),
    "@@UNIT@@" = deparse(unit %||% ""),
    "@@N@@" = format(res$n), "@@TOTAL@@" = format(res$total), "@@DF@@" = format(res$df)
  )
  txt <- .ss_template
  for (key in names(repl)) txt <- gsub(key, repl[[key]], txt, fixed = TRUE)
  ## the functions last (they may contain any text)
  parts <- strsplit(txt, "@@FUNCTIONS@@", fixed = TRUE)[[1]]
  paste0(parts[1], fun_code, parts[2])
}

.ss_template <- r"---(---
title: '@@TITLE@@'
subtitle: "Reproducible sample size calculation with GINGER2 (Guidance IN sample size for designing multiGroup ExpeRiments, Version 2)"
date: "@@DATE@@"
format:
  html:
    toc: true
    embed-resources: true
    code-fold: false
---

## About this notebook

This notebook reproduces the sample size calculation of the GINGER2 design assistant
(<https://clinicalbiometrics.shinyapps.io/GINGER2/>) in R. When it was downloaded, the design assistant
gave **@@N@@ animals per group (@@TOTAL@@ in total, @@DF@@ error degrees of freedom)**.

- The **design** (factors, groups) and the **comparisons** define the family of comparisons. They are fixed;
  to change them, use the design assistant again.
- The **assumptions** (standard deviation and its source, relevant differences, power, significance level, number of
  outcome variables, multiplicity correction, sex and replication runs) can be changed in the chunk
  *Assumptions*. Then render the notebook again (or run all chunks in RStudio).
- The calculations use the GINGER2 functions in the chunk *GINGER2 functions*, copied from the app, so that
  the results are identical to those of the app. Only the R packages **mvtnorm** and **knitr** are needed.

## Design (fixed)

```{r}
#| label: design
## factors and their levels; the groups are the combinations of factor levels
factors <- @@LEVELS@@

## groups included in the experiment (TRUE) or not (FALSE)
present <- @@PRESENT@@

## pre-specified comparisons, one entry per question:
@@QCOMMENTS@@
questions <- @@QUESTIONS@@
```

## Assumptions (editable)

```{r}
#| label: assumptions
sd_within  <- @@SD@@     # within-group (residual) standard deviation, as estimated
sd_source  <- @@SDSOURCE@@   # "large": SD from a previous large-sample study (taken as the true SD)
                         # "pilot": SD from a pilot experiment; n is based on the expected power
n_pilot    <- @@NPILOT@@      # number of animals in the pilot experiment (only for sd_source = "pilot")
relevant_differences <- @@DELTAS@@   # smallest relevant difference, one per question (see above)
power      <- @@POWER@@     # desired power in percent (for each comparison)
alpha      <- @@ALPHA@@   # two-sided familywise significance level
n_outcomes <- @@M@@      # number of outcome variables (Bonferroni correction of alpha)
correction <- @@METHOD@@   # "maxt" (simultaneous, maximum-t), "bonferroni" or "none"
sex        <- @@SEX@@   # both sexes, sex as covariate in the analysis
sex_interaction <- @@SEXINT@@   # sex-by-group interaction in the analysis model
runs       <- @@RUNS@@      # number of replication runs (1 to 3)
outcome_name <- @@NAME@@   # for the statements
unit       <- @@UNIT@@
```

## GINGER2 functions

These functions are copied from the GINGER2 app (files `power_functions.R`, `statements.R` and
`design_functions.R`).

```{r}
#| label: functions
#| code-fold: true
#| code-summary: "Show the GINGER2 functions"
@@FUNCTIONS@@
```

## Family of comparisons

```{r}
#| label: family
stopifnot(length(relevant_differences) == length(questions), runs %in% 1:3,
          correction %in% c("maxt", "bonferroni", "none"))
for (k in seq_along(questions)) questions[[k]]$delta <- relevant_differences[k]
fam <- build_family(lapply(questions, question_contrasts, factors = factors, present = present), present)
knitr::kable(data.frame(comparison = fam$labels, relevant_difference = fam$delta,
                        sum_sq_coefficients = rowSums(fam$C^2)),
             digits = 3, col.names = c("Comparison", "Smallest relevant difference",
                                       "Sum of squared contrast coefficients"))
```

## Uncertainty of the standard deviation

If the standard deviation $s$ was estimated in a pilot experiment with $n_p$ animals, the true standard
deviation $\sigma$ is uncertain. Its confidence distribution is $\sigma^2 = \nu_p s^2/X$ with
$X \sim \chi^2_{\nu_p}$ and $\nu_p = n_p - 1$. The sample size is then chosen such that the **expected
power**, i.e., the power averaged over this distribution, reaches the target. The average is computed
numerically over 100 quantiles of $X$. The probability that the actual power is below the target is
reported as well.

```{r}
#| label: sd
sdp <- sd_planning(sd_within, sd_source, n_pilot)
if (is.character(sdp)) stop(sdp)
nu_p <- if (sdp$source == "pilot") sdp$df else NA
cat(if (sdp$source == "pilot") paste0("SD ", sd_within, " from a pilot experiment with ", n_pilot,
                                      " animals (", nu_p, " degrees of freedom): expected power is used.") else
      paste0("SD ", sd_within, " from a previous large-sample study: taken as the true SD."), "\n")
```

## Sample size

```{r}
#| label: samplesize
res <- design_n(fam, sigma = sd_within, power = power / 100, alpha = alpha, m = n_outcomes,
                method = correction, sex = sex, interaction = sex && sex_interaction, runs = runs,
                factors = factors, present = present, nu_p = nu_p)
if (is.null(res)) stop("More than 1000 animals per group would be required.")
res$sex <- sex; res$interaction <- sex && sex_interaction; res$runs <- runs
if (is.na(nu_p)) {
  knitr::kable(data.frame(comparison = fam$labels, power = round(100 * res$power, 2),
                          lowest = ifelse(seq_along(res$power) == res$determining, "*", "")),
               col.names = c("Comparison", "Power (%)", "Determines n"))
} else {
  knitr::kable(data.frame(comparison = fam$labels, power = round(100 * res$power, 2),
                          power_s = round(100 * res$power_at_s, 2),
                          lowest = ifelse(seq_along(res$power) == res$determining, "*", "")),
               col.names = c("Comparison", "Expected power (%)", "Power if SD = s (%)", "Determines n"))
}
```

```{r}
#| label: summary
#| results: asis
cat("- **Sample size per group:** ", res$n, " (", res$cells, " groups, ", res$total, " in total)\n", sep = "")
if (res$n_unbalanced < res$n)
  cat("- Without the balancing constraint (sex, runs), ", res$n_unbalanced, " per group would suffice\n", sep = "")
cat("- **Lowest ", if (is.na(nu_p)) "power" else "expected power", ":** ", sprintf("%.2f", 100 * min(res$power)), "% (", fam$labels[res$determining], ")\n", sep = "")
if (!is.na(nu_p))
  cat("- **Probability that the actual power is below ", power, "%:** ", sprintf("%.1f", 100 * res$prob_below),
      "% (for at least one comparison)\n", sep = "")
cat("- **Critical value:** ", sprintf("%.4f", res$crit), " (",
    switch(correction, maxt = if (is.null(res$exact)) "maximum-t method" else paste0("exact, ", res$exact$method, " structure"),
           bonferroni = "Bonferroni", none = "no multiplicity correction"),
    "), error degrees of freedom: ", res$df, "\n", sep = "")
```

### Power curve

Lowest (expected) power among the comparisons for sample sizes around the result (the dashed line is the desired
power; with sex or replication runs, only multiples of the balancing unit are allowed).

```{r}
#| label: power-curve
#| fig-width: 7
#| fig-height: 4
u <- balance_unit(sex, runs)
nn <- seq(max(u, ceiling(res$n / 2 / u) * u), ceiling(res$n * 1.6 / u) * u, by = u)
nn <- nn[ginger_df(nn, res$cells, sex, sex && sex_interaction, runs) >= 1]
pw <- vapply(nn, function(n) {
  df <- ginger_df(n, res$cells, sex, sex && sex_interaction, runs)
  min(family_power(n, fam, sd_within, family_crit(fam, df, alpha / n_outcomes, correction, res$exact, precise = FALSE), df, nu_p))
}, 0)
plot(nn, 100 * pw, type = "b", pch = 19, xlab = "Animals per group", ylab = "Lowest power (%)", ylim = c(0, 100))
abline(h = power, lty = 2); abline(v = res$n, lty = 3)
```

## Statements

The four styles contain the same information.

```{r}
#| label: statements
#| results: asis
settings <- list(sl = alpha, m = n_outcomes, power = power, std = sd_within, sdp = sdp, method = correction)
labels <- c("Style 1: protocol, one paragraph", "Style 2: protocol, list",
            "Style 3: compact (word-limited forms)", "Style 4: methods section (past tense)")
## special characters as HTML entities, so that they are shown correctly in any locale
html_chars <- function(x) {
  for (ch in list(c("\u00d7", "&times;"), c("\u2013", "&ndash;"), c("\u2265", "&ge;"),
                  c("\u03b1", "&alpha;"), c("\u0394", "&Delta;")))
    x <- gsub(ch[1], ch[2], x, fixed = TRUE)
  x
}
for (s in 1:4) {
  txt <- html_chars(design_statement(res, fam, questions, factors, present, settings, outcome_name, unit, style = s))
  cat("### ", labels[s], "\n\n> ", gsub("\n", "\n>\n> ", txt, fixed = TRUE), "\n\n", sep = "")
}
```

## Session information

```{r}
#| label: session
sessionInfo()
```
)---"
