## GINGER2 design assistant - computations
##
## The groups of the experiment are the cells of a (full or incomplete) factorial
## design. The analysis model is the cell-means model (one mean per cell, i.e.
## all interactions), optionally with sex and replication run as covariates as
## in the main app. Every comparison of interest is a contrast c between cell
## means; its estimate has variance sigma^2 * sum(c^2) / n under equal n per cell.
## All contrasts form one family; the familywise error rate is controlled by the
## maximum-|t| method (multivariate t with the correlation matrix of the
## contrasts, Hothorn, Bretz & Westfall 2008) or by the Bonferroni method.
## Power is computed per contrast (noncentral t); the sample size is the
## smallest n per cell such that every contrast reaches the target power.

## ---------------------------------------------------------------------------
## cells of the design

## factors: named list of character vectors (levels); first factor varies fastest
design_cells <- function(factors) {
  expand.grid(factors, stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
}

cell_labels <- function(cells) {
  apply(cells, 1, function(r) paste(r, collapse = " / "))
}

## rows of `cells` matching the values in `fixed` (named character vector)
.match_rows <- function(cells, fixed) {
  ok <- rep(TRUE, nrow(cells))
  for (f in names(fixed)) ok <- ok & cells[[f]] == fixed[[f]]
  which(ok)
}

## pairs of levels: all pairs, or every level against the reference level
.level_pairs <- function(levels, pairs = c("all", "reference"), ref = levels[1]) {
  pairs <- match.arg(pairs)
  if (pairs == "all") {
    cb <- utils::combn(levels, 2)
    lapply(seq_len(ncol(cb)), function(i) cb[, i])
  } else {
    lapply(setdiff(levels, ref), function(l) c(l, ref))
  }
}

## combinations of the levels of the conditioning factors (or one empty combination)
.within_combos <- function(factors, within) {
  if (length(within) == 0) return(list(character(0)))
  g <- expand.grid(factors[within], stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
  lapply(seq_len(nrow(g)), function(i) setNames(unlist(g[i, , drop = TRUE]), within))
}

.within_label <- function(fixed, averaged) {
  parts <- c(if (length(fixed)) paste(paste(names(fixed), "=", fixed), collapse = ", "),
             if (length(averaged)) paste("averaged over", paste(averaged, collapse = ", ")))
  if (length(parts)) paste0(" (", paste(parts, collapse = "; "), ")") else ""
}

## coefficient vector for the mean over the present cells matching `fixed`;
## NULL if not all cells needed for the average are present in the design
.mean_coef <- function(cells, present, fixed) {
  rows <- .match_rows(cells, fixed)
  if (length(rows) == 0 || !all(present[rows])) return(NULL)
  cf <- numeric(nrow(cells)); cf[rows] <- 1 / length(rows)
  cf
}

## ---------------------------------------------------------------------------
## contrast templates; each returns list(C = matrix over ALL cells, labels, skipped)

## 1) compare the levels of factor `f` (pairwise or against a reference),
##    within each level combination of the factors in `within`, averaged over
##    all other factors
contrasts_levels <- function(factors, present, f, pairs = "all", ref = NULL, within = character(0)) {
  cells <- design_cells(factors)
  if (is.null(ref)) ref <- factors[[f]][1]
  within <- setdiff(within, f)
  averaged <- setdiff(names(factors), c(f, within))
  rows <- list(); labs <- character(0); skipped <- character(0)
  for (w in .within_combos(factors, within)) {
    for (p in .level_pairs(factors[[f]], pairs, ref)) {
      a <- .mean_coef(cells, present, c(setNames(p[1], f), w))
      b <- .mean_coef(cells, present, c(setNames(p[2], f), w))
      lab <- paste0(f, ": ", p[1], " vs ", p[2], .within_label(w, averaged))
      if (is.null(a) || is.null(b)) { skipped <- c(skipped, lab); next }
      rows[[length(rows) + 1]] <- a - b; labs <- c(labs, lab)
    }
  }
  list(C = if (length(rows)) do.call(rbind, rows) else NULL, labels = labs, skipped = skipped)
}

## 2) compare the effect of factor `f` (each level vs reference level `ref_f`)
##    between the levels of factor `h` (pairwise or against reference `ref_h`):
##    differences of differences (interaction contrasts)
contrasts_interaction <- function(factors, present, f, ref_f = NULL, h, pairs = "all", ref_h = NULL,
                                  within = character(0)) {
  cells <- design_cells(factors)
  if (is.null(ref_f)) ref_f <- factors[[f]][1]
  if (is.null(ref_h)) ref_h <- factors[[h]][1]
  within <- setdiff(within, c(f, h))
  averaged <- setdiff(names(factors), c(f, h, within))
  rows <- list(); labs <- character(0); skipped <- character(0)
  for (w in .within_combos(factors, within)) {
    for (a in setdiff(factors[[f]], ref_f)) {
      for (p in .level_pairs(factors[[h]], pairs, ref_h)) {
        eff <- function(hl) {
          x <- .mean_coef(cells, present, c(setNames(a, f), setNames(hl, h), w))
          y <- .mean_coef(cells, present, c(setNames(ref_f, f), setNames(hl, h), w))
          if (is.null(x) || is.null(y)) NULL else x - y
        }
        e1 <- eff(p[1]); e2 <- eff(p[2])
        lab <- paste0("Effect of ", f, " (", a, " vs ", ref_f, "): ", h, " ", p[1], " vs ", p[2],
                      .within_label(w, averaged))
        if (is.null(e1) || is.null(e2)) { skipped <- c(skipped, lab); next }
        rows[[length(rows) + 1]] <- e1 - e2; labs <- c(labs, lab)
      }
    }
  }
  list(C = if (length(rows)) do.call(rbind, rows) else NULL, labels = labs, skipped = skipped)
}

## 3) compare two single cells (indices into design_cells(factors))
contrasts_cells <- function(factors, present, i, j) {
  cells <- design_cells(factors); lab <- cell_labels(cells)
  lb <- paste0(lab[i], " vs ", lab[j])
  if (i == j || !present[i] || !present[j]) return(list(C = NULL, labels = character(0), skipped = lb))
  cf <- numeric(nrow(cells)); cf[i] <- 1; cf[j] <- -1
  list(C = matrix(cf, nrow = 1), labels = lb, skipped = character(0))
}

## ---------------------------------------------------------------------------
## family of contrasts from a list of questions
## questions: list of list(C, labels, delta, description)
## returns contrast matrix over the PRESENT cells, labels, delta per contrast,
## question index; duplicated contrasts (also with reversed sign) are kept once,
## with the smallest relevant difference
build_family <- function(questions, present) {
  C <- NULL; labs <- character(0); delta <- numeric(0); q <- integer(0)
  for (k in seq_along(questions)) {
    Q <- questions[[k]]
    if (is.null(Q$C)) next
    for (r in seq_len(nrow(Q$C))) {
      cr <- Q$C[r, present]
      dup <- if (is.null(C)) integer(0) else
        which(apply(C, 1, function(x) isTRUE(all.equal(x, cr)) || isTRUE(all.equal(x, -cr))))
      if (length(dup)) { delta[dup[1]] <- min(delta[dup[1]], Q$delta); next }
      C <- rbind(C, cr); labs <- c(labs, Q$labels[r]); delta <- c(delta, Q$delta); q <- c(q, k)
    }
  }
  if (!is.null(C)) rownames(C) <- NULL
  list(C = C, labels = labs, delta = delta, question = q)
}

## ---------------------------------------------------------------------------
## critical value of the family

## maximum-|t| critical value; computed with a fixed seed (mvtnorm uses
## randomized quasi-Monte Carlo) without changing the user's random numbers
maxt_crit <- function(R, df, alpha, abseps = 1e-4) {
  if (nrow(R) == 1) return(qt(1 - alpha / 2, df))
  if (exists(".Random.seed", envir = globalenv())) {
    old <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", old, envir = globalenv()))
  } else on.exit(rm(".Random.seed", envir = globalenv()))
  set.seed(20261214)
  mvtnorm::qmvt(1 - alpha, tail = "both.tails", df = df, corr = R,
                abseps = abseps, maxpts = if (abseps < 1e-3) 1e5 else 25000)$quantile
}

## exact: list(method = "Tukey"/"Dunnett", units = number of compared means) if
## the family has Tukey or Dunnett structure (closed-form critical value), else NULL
family_crit <- function(fam, df, alpha, method = c("maxt", "bonferroni", "none"), exact = NULL,
                        precise = TRUE) {
  method <- match.arg(method)
  L <- nrow(fam$C)
  if (method == "none") return(qt(1 - alpha / 2, df))   # no correction: per-comparison level
  if (method == "bonferroni" || L == 1) return(qt(1 - alpha / (2 * L), df))
  if (!is.null(exact)) return(ginger_crit(exact$method, alpha, exact$units, df))
  maxt_crit(stats::cov2cor(fam$C %*% t(fam$C)), df, alpha, abseps = if (precise) 1e-4 else 1e-3)
}

## ---------------------------------------------------------------------------
## power and sample size

## power of each contrast; nu_p: degrees of freedom of a pilot SD -> expected power
family_power <- function(n, fam, sigma, crit, df, nu_p = NA) {
  v <- rowSums(fam$C^2)
  ncp <- abs(fam$delta) / sigma * sqrt(n / v)
  if (is.na(nu_p)) t_power(crit, df, ncp) else t_power_expected(crit, df, ncp, nu_p)
}

## smallest n per cell with power >= target for every contrast
## factors/present: used to detect Tukey/Dunnett structure (exact critical values)
## nu_p: degrees of freedom of an SD from a pilot experiment (n_pilot - 1); if given,
## the expected power over the confidence distribution of the SD is used
design_n <- function(fam, sigma, power, alpha = 0.05, m = 1, method = "maxt",
                     sex = FALSE, interaction = FALSE, runs = 1, n_min = 3, n_max = 1000,
                     factors = NULL, present = NULL, nu_p = NA) {
  ncell <- ncol(fam$C)
  a <- alpha / m
  dfun <- function(n) ginger_df(n, ncell, sex, interaction, runs)   # cells play the role of groups
  exact <- NULL
  if (method == "maxt" && !is.null(factors)) {
    mp <- main_app_mapping(fam, factors, present, "maxt", equal_delta = FALSE)
    if (!is.null(mp) && mp$method %in% c("Tukey", "Dunnett"))
      exact <- list(method = mp$method, units = if (mp$effects) mp$G else mp$k)
  }
  # fast (abseps 1e-3) critical values during the search, precise (1e-4) for the result
  cache <- new.env(); cache_p <- new.env()
  crit <- function(df) {
    key <- as.character(df)
    if (is.null(cache[[key]])) cache[[key]] <- family_crit(fam, df, a, method, exact, precise = FALSE)
    cache[[key]]
  }
  crit_p <- function(df) {
    key <- as.character(df)
    if (is.null(cache_p[[key]])) cache_p[[key]] <- family_crit(fam, df, a, method, exact, precise = TRUE)
    cache_p[[key]]
  }
  pmin_n <- function(n, cr = NULL) {
    df <- dfun(n); if (df < 1) return(0)
    min(family_power(n, fam, sigma, if (is.null(cr)) crit(df) else cr(df), df, nu_p))
  }
  n0 <- n_min; while (dfun(n0) < 1) n0 <- n0 + 1
  bisect <- function(f) {
    if (f(n0) >= power) return(n0)
    if (f(n_max) < power) return(NA)
    lo <- n0; hi <- n_max
    while (hi - lo > 1) { mid <- (lo + hi) %/% 2; if (f(mid) >= power) hi <- mid else lo <- mid }
    hi
  }
  # bounds: no correction (lower) and Bonferroni (upper); the max-t value lies in between
  n_lo <- bisect(function(n) pmin_n(n, function(df) qt(1 - a / 2, df)))
  if (is.na(n_lo)) return(NULL)
  n_hi <- bisect(function(n) pmin_n(n, function(df) qt(1 - a / (2 * nrow(fam$C)), df)))
  if (is.na(n_hi)) n_hi <- n_max
  n_raw <- NA
  for (n in n_lo:n_hi) if (pmin_n(n) >= power) { n_raw <- n; break }
  if (is.na(n_raw)) return(NULL)
  # confirm with the precise critical value
  # (only near the boundary, where the fast approximation could matter)
  if (is.null(exact) && method == "maxt") {
    tol <- 0.002
    if (pmin_n(n_raw) < power + tol)
      while (n_raw < n_max && pmin_n(n_raw, crit_p) < power) n_raw <- n_raw + 1
    if (n_raw > n_lo && pmin_n(n_raw - 1) > power - tol)
      while (n_raw > n_lo && pmin_n(n_raw - 1, crit_p) >= power) n_raw <- n_raw - 1
  }
  u <- balance_unit(sex, runs)
  n <- u * ceiling(n_raw / u)
  df <- dfun(n); cr <- crit_p(df)
  pw <- family_power(n, fam, sigma, cr, df, nu_p)      # expected power if nu_p is given
  res <- list(n = n, n_unbalanced = n_raw, unit = u, df = df, crit = cr, cells = ncell,
              total = ncell * n, power = pw, determining = which.min(pw), v = rowSums(fam$C^2),
              exact = exact, nu_p = nu_p)
  if (!is.na(nu_p)) {
    res$power_at_s <- family_power(n, fam, sigma, cr, df)    # power if sigma = s
    ncp <- abs(fam$delta) / sigma * sqrt(n / res$v)
    res$prob_below <- prob_power_below(cr, df, ncp, power, nu_p)
  }
  res
}

## ---------------------------------------------------------------------------
## can the family be computed in the main app? Returns NULL or a list of
## main-app settings (method, effects, k or G, j)
main_app_mapping <- function(fam, factors, present, method = "maxt", equal_delta = TRUE) {
  C <- fam$C; L <- nrow(C)
  if (is.null(C)) return(NULL)
  if (equal_delta && length(unique(round(fam$delta, 10))) != 1) return(NULL)
  pres <- which(present); ncell <- length(pres)
  cells <- design_cells(factors)[pres, , drop = FALSE]
  key <- function(a, b) paste(sort(c(a, b)), collapse = "-")
  star_center <- function(pairs) {          # common element of all pairs, if any
    common <- Reduce(intersect, lapply(pairs, identity)); if (length(common) == 1) common else NULL
  }
  classify <- function(pairs, units) {      # pairs: list of 2-element vectors over units 1..units
    keys <- unique(vapply(pairs, function(p) key(p[1], p[2]), ""))
    if (length(keys) != length(pairs)) return(NULL)
    if (L == 1) return(list(method = "None", j = 1))
    if (method == "none") return(NULL)        # several uncorrected comparisons: not in the Compute tab
    if (method == "bonferroni") return(list(method = "Bonferroni", j = L))
    if (length(keys) == units * (units - 1) / 2) return(list(method = "Tukey", j = L))
    ctr <- star_center(pairs)
    if (!is.null(ctr) && length(keys) == units - 1) return(list(method = "Dunnett", j = L))
    NULL
  }
  nz <- apply(C, 1, function(r) sum(abs(r) > 1e-12))
  # (a) every contrast compares two single cells
  if (all(nz == 2) && all(abs(abs(C[abs(C) > 1e-12]) - 1) < 1e-9)) {
    if (ncell > 20) return(NULL)
    pairs <- lapply(seq_len(L), function(i) which(abs(C[i, ]) > 1e-12))
    r <- classify(pairs, ncell)
    if (is.null(r)) return(NULL)
    return(c(r, list(effects = FALSE, k = ncell)))
  }
  # (b) every contrast is a difference of two treatment effects between strata
  if (all(nz == 4) && all(abs(abs(C[abs(C) > 1e-12]) - 1) < 1e-9) && all(present)) {
    for (f in names(factors)) {
      if (length(factors[[f]]) != 2) next
      others <- setdiff(names(factors), f)
      if (length(others) == 0) next
      stratum <- if (length(others) == 1) cells[[others]] else do.call(paste, c(cells[others], sep = "/"))
      strata <- unique(stratum); G <- length(strata)
      if (G < 2 || G > 10) next
      pairs <- list(); ok <- TRUE
      for (i in seq_len(L)) {
        idx <- which(abs(C[i, ]) > 1e-12)
        s <- unique(stratum[idx])
        if (length(s) != 2) { ok <- FALSE; break }
        # within each stratum: one cell of each level of f, opposite signs
        for (ss in s) {
          ii <- idx[stratum[idx] == ss]
          if (length(ii) != 2 || length(unique(cells[[f]][ii])) != 2 || sum(C[i, ii]) != 0) ok <- FALSE
        }
        if (!ok) break
        pairs[[i]] <- match(s, strata)
      }
      if (!ok) next
      r <- classify(pairs, G)
      if (!is.null(r)) return(c(r, list(effects = TRUE, G = G, k = 2 * G, factor = f)))
    }
  }
  NULL
}

## ---------------------------------------------------------------------------
## contrasts of a stored question for the current design
question_contrasts <- function(q, factors, present) {
  cl <- cell_labels(design_cells(factors))
  need <- c(q$f, q$h, q$within)
  if (!all(need %in% names(factors))) stop("factor no longer in the design")
  res <- switch(q$type,
    levels = contrasts_levels(factors, present, q$f, q$pairs, q$ref, q$within),
    interaction = contrasts_interaction(factors, present, q$f, q$ref_f, q$h, q$pairs, q$ref_h, q$within),
    cells = {
      i <- match(q$cell_i, cl); j <- match(q$cell_j, cl)
      if (is.na(i) || is.na(j)) stop("group no longer in the design")
      contrasts_cells(factors, present, i, j)
    })
  res$delta <- q$delta
  res
}
