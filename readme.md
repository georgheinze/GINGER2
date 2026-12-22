# GINGER2: Guidance IN sample size for designing multiGroup ExpeRiments, Version 2

GINGER2 is the successor of the GINGER Shiny app (version 1). It is available at
https://clinicalbiometrics.shinyapps.io/GINGER2/. It computes the sample size per group
(or the actual power) for pairwise comparisons in multigroup ANOVA designs with Tukey, Dunnett,
Bonferroni or no multiplicity correction, for 1 to 5 outcome variables.

## What changed compared to GINGER 1.x

1. **Closed-form computations.** The pre-simulated lookup table (`simulated_data.csv`) is
   replaced by closed-form expressions (`app/power_functions.R`). Power is computed from the
   noncentral t distribution, with critical values from the t distribution (none/Bonferroni), the
   studentized range distribution (Tukey) and the equicorrelated multivariate t distribution
   (Dunnett, by numerical integration). Without covariates, results agree with the
   simulated tables of version 1 up to simulation error, and all existing examples give the same
   sample sizes.
2. **Sex as covariate.** If both sexes are used, sex is an additive covariate in the analysis
   (1 error df). Optionally, the sex-by-group interaction is included in the analysis (k error df
   in total for sex and the interaction).
3. **Replication runs.** The experiment can be performed in R = 1, 2 or 3 runs, with run as an
   additive factor (R - 1 error df).
4. **Balanced allocation.** The sample size per group is rounded up to a multiple of 2R (both
   sexes) or R (single sex), so that each group x sex x run cell has the same number of animals.
   Under balance, group contrasts are orthogonal to sex and run, so only the error degrees of
   freedom change:
   `df = k*n - k - s - (R - 1)`, with `s = 0` (single sex), `1` (sex additive) or `k` (with
   interaction).

5. **Comparisons of treatment effects between strata.** Optionally, the k = 2G groups are
   G strata (e.g. genotypes), each with a treated and a control (e.g. vehicle) group. The
   comparisons then refer to the treatment effects d_g = treated_g - control_g
   ("differences of differences", sum of squared contrast coefficients 4 instead of 2, so
   ncp = psi * sqrt(n/4)). Tukey, Dunnett and Bonferroni are applied to the G treatment
   effects (critical values for G "means"), with the error df of the model with k = 2G groups.
6. **Significance level.** Any value between 0.001 and 0.2 can be entered (default 0.05).
7. **Design assistant (new tab).** Users describe up to 4 factors and their levels (full factorial
   or selected combinations, at most 40 groups) and collect comparisons in one family: levels of a
   factor (pairwise or vs reference, within levels of other factors or averaged over them),
   effects of a factor between levels of another factor (interaction contrasts), or two single
   groups, each with its own relevant difference. The analysis model is the cell-means model,
   with sex and runs as in Classic GINGER. The familywise error rate is controlled by the
   maximum-t method (mvtnorm; closed forms for Tukey/Dunnett structures) or by Bonferroni, or
   not at all ("None"). The sample size is the smallest n per group at which every comparison
   reaches the target power. The generated statement describes the analysis model in terms of
   the factors. Families that Classic GINGER supports can be transferred there. The Home tab
   links to the assistant.
8. **Analysis notebook.** After the calculation, the design assistant offers a Quarto notebook
   (.qmd) and a data template (CSV, one row per planned animal). The notebook reads the data (one
   row per measured outcome value), fits the planned cell-means model (sex and run in sum-to-zero
   coding), tests the pre-specified contrasts with the planned correction (multcomp::glht:
   single-step, Bonferroni or none), and shows boxplots with brackets and asterisks for significant
   comparisons of two groups, plus a plot of all comparisons with confidence intervals. Without data
   (no file, or the unfilled template) it runs on simulated example data under a non-null
   scenario close to the relevant differences, and shows that scenario. Rendering needs Quarto and the R packages
   multcomp, ggplot2 and knitr (not needed by the app itself).
9. **Statement styles.** Both tabs generate the statement in four styles with the same
   information: (1) protocol, one paragraph (default); (2) protocol, list; (3) compact, for
   word-limited forms; (4) methods section of a paper, in past tense.
10. **Name.** The app is now called GINGER2, "Guidance IN sample size for designing multiGroup
   ExpeRiments, Version 2", at https://clinicalbiometrics.shinyapps.io/GINGER2/.
11. **Data template format.** Semicolon-separated with decimal comma (csv2, default) or
   comma-separated with decimal point.
12. **Reproducible sample size notebook.** The design assistant exports a Quarto notebook that
   reproduces the sample size calculation in R (design and comparisons fixed; assumptions
   editable; GINGER2 functions embedded; power curve; all four statement styles). Needs the R
   packages mvtnorm and knitr.
13. **Clipboard button.** The "Copy to Clipboard" buttons pass the icon as a named argument;
   with rclipboard >= 0.2 an unnamed icon was taken as the tooltip, which produced the message
   "tooltip must be a character string".

## Structure of the app

Tabs: Home; **Power** with the subtabs *Design assistant* (all designs, any family of
comparisons) and *Classic GINGER* (the calculator of GINGER version 1, extended; kept for
compatibility); **Precision** (descriptive experiments: precision of group means or
standard deviations); Details; Examples.

## Running GINGER2 on your own computer (launcher)

Requirements: R (https://cran.r-project.org/). On the first start, the launcher installs the
missing R packages (shiny, shinyjs, shinyWidgets, rclipboard, mvtnorm) into the user library;
this needs an internet connection once. Keep the folders `app` and `launcher` side by side.
GINGER2 opens in an app window: a maximized Chrome or Edge window without address bar and tabs, so that it looks like a desktop program (Chrome is preferred; Edge is always available on Windows). If neither is installed, the default browser is used. R stops when the GINGER2 window is closed. To always use the default browser instead, set `app_window <- FALSE` in `launcher/launch_GINGER2.R` (or the environment variable `GINGER2_APP_WINDOW=false`).

| System | Start directly | Create a desktop icon (once) |
|---|---|---|
| Windows | double-click `launcher/GINGER2.bat` | double-click `launcher/Windows_create_desktop_shortcut.bat` (desktop and Start menu) |
| macOS | double-click `launcher/GINGER2.command` | double-click `launcher/macOS_create_desktop_app.command` (creates `GINGER2.app` on the desktop and in ~/Applications) |
| Linux | run `launcher/GINGER2.sh` | run `launcher/Linux_create_desktop_shortcut.sh` (desktop and application menu) |

Notes: on macOS, if the first double-click is blocked, right-click the `.command` file and choose
Open. The desktop icon points to the launcher folder; after moving the GINGER2 folder, create the
icon again. `launcher/GINGER2_online.url` opens the online version, and `Rscript
launcher/launch_GINGER2.R` works on every system. The icons (Ginger the gerbil) are in
`launcher/icons` (.ico for Windows, .icns for macOS, .png); the app shows the same picture in the
navigation bar and as browser favicon (`app/www`).

## Files

| Path | Content |
|---|---|
| `app/` | Shiny app (`global.R`, `ui.R`, `server.R`, `files/`, `www/`) |
| `app/power_functions.R` | Power, critical values, degrees of freedom and sample size search |
| `app/design_functions.R` | Design assistant: groups, contrast templates, family critical values, sample size, mapping to Classic GINGER |
| `app/design_assistant.R` | Design assistant: tab UI and server module |
| `app/qmd_export.R` | Design assistant: analysis notebook and sample size notebook (.qmd), data template (CSV) |
| `app/statements.R` | Helpers for the generated statements (Classic GINGER and design assistant) |
| `app/precision_functions.R` | tab Precision: sample size for estimating group means (confidence interval half-width; assurance or expected half-width; SD known or from a pilot) or standard deviations; statements |
| `app/precision.R` | tab Precision: UI and server module |
| `app/precision_export.R` | tab Precision: sample size notebook and analysis notebook |
| `validation/check_precision.R` | tab Precision: simulation checks, Examples 12 and 13, notebooks (output in `precision_output.txt`) |
| `launcher/` | Local start scripts, desktop shortcut creators and icons (see above) |
| `validation/check_against_v1.R` | Compares closed-form power with the GINGER 1 simulated table (needs the v1 `simulated_data.csv`) and Dunnett critical values with `mvtnorm` |
| `validation/simulate_covariates.R` | Monte Carlo check of the formulae with data containing sex and run effects |
| `validation/simulate_effect_contrasts.R` | Monte Carlo check of power for comparisons of treatment effects between strata |
| `validation/check_samplesize_notebook.R` | Runs the generated sample size notebook and compares n, critical values and statements with the app, also after changing assumptions |
| `validation/check_analysis_notebook.R` | Runs the generated analysis notebook on simulated data and compares estimates, df and critical values with direct computations |
| `validation/simulate_design_assistant.R` | Monte Carlo check of the design assistant (familywise error and power, Example 8) |
| `validation/examples.R` | Recomputes all 13 examples of the Examples tab and compares every stated number and quoted statement with the app's results |
| `validation/run_all_validation.R`, `validation/run_validation.bat` | Run all validation scripts (Windows: double-click the .bat); see `validation/README.md` |

The app needs the R packages shiny, shinyjs, shinyWidgets, rclipboard and mvtnorm. The packages plotly,
dplyr and DescTools, and the simulation scripts of version 1, are no longer needed.
