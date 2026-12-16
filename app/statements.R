## GINGER2 - helpers for the generated statements (used by the Compute tab and the design assistant)

## generated statement for comparisons of treatment effects between strata
effects_statement <- function(out, sl, m, power, diff, std, name, unit){
  G <- out$G
  corr <- if(m > 1) paste0(", corrected for ", m, " outcome variables to ", signif(sl/m, 3)) else ""
  family <- switch(out$method,
    Tukey      = paste0("pairwise comparisons of the treatment effects of ", G, " strata using Tukey's HSD correction"),
    Dunnett    = paste0("comparisons of the treatment effects of ", G - 1, " strata with the treatment effect of a reference stratum using Dunnett's correction"),
    Bonferroni = paste0(out$j, " comparisons of treatment effects between ", G, " strata using Bonferroni's correction"),
    None       = "a single comparison of the treatment effects of two strata without correction")
  verb <- if(out$method == "None" || (out$method == "Bonferroni" && out$j == 1) || G == 2) " has " else " have "
  if(G == 2 && out$method != "None") family <- sub("^pairwise comparisons of|^comparisons of|^1 comparisons of", "a comparison of", family)
  paste0("With a two-sided significance level of ", sl, corr, ", ", family, ", with ", out$samplesize,
         " subjects in each of the ", out$k, " groups (", G, " strata, each with a treated and a control group),", verb,
         power, "% power to detect a difference of ", diff, " ", unit,
         " between the treatment effects (mean difference between the treated and the control group) of two strata in the primary outcome variable ",
         name, " if the within-group standard deviation is ", std, " ", unit, ", corresponding to an effect size of ",
         abs(round(diff/std, 3)), ".", covariate_text(out),
         " The GINGER2 tool of the Institute of Clinical Biometrics at the Medical University of Vienna, available at https://clinicalbiometrics.shinyapps.io/GINGER2/, was used for sample size calculations.")
}

## sentence describing the covariate model in the generated statement
covariate_text <- function(out){
  if(!(out$sex || out$runs > 1)) return("")
  and_join <- function(x) if(length(x) == 1) x else paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
  terms <- c("group", if(out$sex) "sex", if(out$interaction) "the group-by-sex interaction",
             if(out$runs > 1) paste0("replication run (", out$runs, " runs", if(out$interaction) ", additive", ")"))
  n <- out$samplesize
  alloc <- if(out$sex && out$runs > 1) paste0(n/(2*out$runs), " animals of each sex in each replication run") else
           if(out$sex) paste0(n/2, " animals of each sex") else paste0(n/out$runs, " animals in each replication run")
  within <- and_join(c("group", if(out$sex) "sex", if(out$runs > 1) "replication run"))
  paste0(" The calculation assumes that the outcome is analysed by a linear model including ", and_join(terms),
         if(out$interaction) "" else " as additive effects",
         ", with a balanced allocation of ", alloc, " per group, and that the standard deviation refers to the residual standard deviation within ",
         within, "; the model has ", out$df, " error degrees of freedom.")
}
