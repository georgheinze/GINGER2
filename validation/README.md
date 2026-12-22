# GINGER2 validation scripts

## Windows

* **All scripts at once:** double-click `run_validation.bat`. It finds R, installs missing
  packages, runs every script in its own R process and writes the output of each script to
  `validation/output/<script>.txt`; a summary (ok/error, minutes) is shown at the end.
* **In RStudio:** open `run_all_validation.R` (or any single script) and click **Source**
  (Ctrl+Shift+S). The scripts find the app folder themselves; if they cannot (e.g. when run
  line by line), set the working directory first: `setwd("C:/.../GINGER2/validation")`.
* **Command line:** `Rscript run_all_validation.R` or `Rscript check_precision.R`
  (in a terminal opened in the `validation` folder; `Rscript.exe` is in `C:\Program Files\R\R-x.y.z\bin`).

## Options (top of `run_all_validation.R`)

* `include_simulations <- FALSE`: skip the Monte Carlo simulations (`simulate_*.R`, several
  minutes each) for a quick run of about 2-5 minutes.
* `v1_file <- "C:/.../simulated_data.csv"`: also run `check_against_v1.R`, which needs the
  simulated table of GINGER version 1. Run alone, that script asks for the file in a dialog.

## Required R packages

shiny, shinyWidgets, mvtnorm, multcomp, ggplot2, knitr (installed automatically by
`run_all_validation.R` if missing).

## Scripts

| Script | Checks |
|---|---|
| `examples.R` | Recomputes all 13 examples of the Examples tab: every stated number (86 checks) and every quoted statement is compared with the app's results |
| `check_samplesize_notebook.R` | Sample size notebook reproduces n, critical values and statements of the app |
| `check_analysis_notebook.R` | Analysis notebook: estimates, df and critical values vs. direct computations |
| `check_pilot_sd.R` | SD from a pilot experiment: expected power, probability of power below target, notebooks |
| `check_precision.R` | Precision tab: assurance, expected half-width, SD precision (simulation), Examples 12-13, notebooks |
| `simulate_covariates.R` | Monte Carlo: sex and run effects |
| `simulate_effect_contrasts.R` | Monte Carlo: comparisons of treatment effects between strata |
| `simulate_design_assistant.R` | Monte Carlo: familywise error and power of the design assistant |
| `check_against_v1.R` | Closed-form power vs. the simulated table of GINGER version 1 |
