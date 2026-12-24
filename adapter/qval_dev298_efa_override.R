# QVal engine - psychometric validation engine for QVal Desktop
# Copyright (C) 2026 the QVal authors listed in engine/AUTHORS
#
# This program is free software: you can redistribute it and/or modify it
# under the terms of the GNU General Public License as published by the Free
# Software Foundation, either version 3 of the License, or (at your option)
# any later version.
#
# This program is distributed in the hope that it will be useful, but WITHOUT
# ANY WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
# FOR A PARTICULAR PURPOSE. See the GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License along with
# this program (engine/LICENSE). If not, see <https://www.gnu.org/licenses/>.


# dev.322: variance accounted for by each rotated factor (psych::fa definition).
# SS loadings = diag(Phi %*% t(Lambda) %*% Lambda); for orthogonal or one-factor
# solutions this equals colSums(Lambda^2). Proportions refer to the total
# standardized variance of the analysed items; their sum equals mean h2.
qv322_efa_variance_table <- function(fit, L, Phi = NULL) {
  nf <- ncol(L)
  if (is.null(Phi) || !all(dim(Phi) == c(nf, nf))) Phi <- diag(nf)
  ss <- tryCatch(as.numeric(diag(Phi %*% t(L) %*% L)), error = function(e) rep(NA_real_, nf))
  p <- nrow(L)
  prop <- ss / p
  data.frame(Factor = paste0("F", seq_len(nf)),
             SS_Loadings = round(ss, 3),
             Proportion_Variance = round(prop, 3),
             Cumulative_Variance = round(cumsum(prop), 3),
             Proportion_Common_Variance = round(ss / sum(ss), 3),
             stringsAsFactors = FALSE)
}
# ==============================================================================
# QuestionnaireValidator - Module 4: Exploratory Factor Analysis (EFA)
# ==============================================================================
# Questions answered:
#   1) How many common factors are plausible in the development sample?
#   2) How do nearby candidate solutions behave?
#   3) Which items require review for weak loading, cross-loading, low
#      communality, or conflict with the provisional content map?
#
# Design principle:
#   The independent CFA sample remains untouched. Factor retention is informed
#   primarily by parallel analysis, then checked against neighboring EFA
#   solutions and substantive interpretability. No item is removed automatically.
# ==============================================================================


# Candidate factor-count generator.
# v1.14.1 removes the legacy hard ceiling of eight factors. Parallel Analysis
# may legitimately suggest more than eight dimensions in long instruments, so
# QVal attempts the suggested solution and its immediate neighbours whenever
# mathematically possible (1 .. number of items - 1).
qv_efa_candidate_counts <- function(pa_n, n_items) {
  pa_n <- suppressWarnings(as.integer(pa_n[1]))
  n_items <- suppressWarnings(as.integer(n_items[1]))
  if (!is.finite(pa_n) || !is.finite(n_items) || n_items < 2L) return(integer())
  max_estimable <- max(1L, n_items - 1L)
  pa_n <- max(1L, min(pa_n, max_estimable))
  out <- sort(unique(c(max(1L, pa_n - 1L), pa_n, min(max_estimable, pa_n + 1L))))
  out[out >= 1L & out <= max_estimable]
}

# dev.315: honest stop for a non-positive-definite EFA matrix ------------------
# QVal does not smooth a non-positive-definite (NPD) matrix for EFA: with SMC-
# reduced parallel analysis, the suggested number of factors then depends on the
# arbitrary smoothing tolerance. Instead, EFA stops and names the likely causes
# so that the analyst can revise the item set. Defined identically in the
# factorability and EFA overlays (whichever is loaded first wins; same body).
qv315_npd_diagnosis <- function(R, item_data = NULL) {
  R <- as.matrix(R); p <- ncol(R)
  items <- colnames(R); if (is.null(items)) items <- rownames(R)
  if (is.null(items)) items <- paste0("Item", seq_len(p))
  ev <- tryCatch(eigen((R + t(R)) / 2, symmetric = TRUE), error = function(e) NULL)
  min_eig <- if (!is.null(ev)) min(ev$values) else NA_real_
  nonpos <- if (!is.null(ev)) which(ev$values <= 1e-8) else integer()
  involved <- character()
  if (length(nonpos)) {
    share <- rowSums(ev$vectors[, nonpos, drop = FALSE]^2) / length(nonpos)
    ord <- order(share, decreasing = TRUE)
    involved <- items[ord][share[ord] >= 0.10]
  }
  pair_txt <- character()
  if (p >= 2L) for (i in 1:(p - 1L)) for (j in (i + 1L):p) {
    r <- R[i, j]
    if (is.finite(r) && abs(r) >= .90) pair_txt <- c(pair_txt, sprintf("%s-%s (r = %.2f)", items[i], items[j], r))
  }
  sparse <- character(); min_pair_n <- NA_integer_
  if (!is.null(item_data) && all(items %in% names(item_data))) {
    d <- item_data[, items, drop = FALSE]
    for (it in items) {
      x <- suppressWarnings(as.numeric(d[[it]])); x <- x[is.finite(x)]
      if (length(x) && length(unique(x)) <= 10L) {
        tab <- table(x)
        if (min(tab) < 5L || min(tab) / length(x) < .03) sparse <- c(sparse, it)
      }
    }
    ok <- !is.na(as.matrix(d)); pn <- crossprod(ok)
    min_pair_n <- as.integer(min(pn[upper.tri(pn)]))
  }
  msg <- paste0(
    "EFA stopped: the inter-item correlation matrix is not positive definite (minimum eigenvalue = ",
    formatC(min_eig, format = "f", digits = 4), "; ", length(nonpos), " non-positive eigenvalue(s)). ",
    "QVal does not smooth the matrix for EFA, because the number of factors suggested by parallel analysis ",
    "would then depend on an arbitrary smoothing threshold.",
    if (length(involved)) paste0(" Items most involved: ", paste(involved, collapse = ", "), ".") else "",
    if (length(pair_txt)) paste0(" Near-duplicate pairs (|r| >= .90): ", paste(pair_txt, collapse = "; "), ".") else "",
    if (length(sparse)) paste0(" Items with sparse response categories (< 5 responses or < 3%): ", paste(sparse, collapse = ", "), ".") else "",
    if (is.finite(min_pair_n)) paste0(" Smallest pairwise N = ", min_pair_n, ".") else "")
  action <- paste0(
    "Review the listed items: keep one item from each redundant pair (or justify keeping both), ",
    "consider merging sparse adjacent categories if this is substantively defensible, ",
    "check for pairwise missingness patterns, then rerun. A larger development sample also helps.")
  list(message = msg, action = action, min_eig = min_eig, n_nonpos = length(nonpos),
       involved = involved, near_duplicates = pair_txt, sparse = sparse, min_pair_n = min_pair_n)
}

qv_run_efa <- function() {
  if (is.null(QV$item_analysis_sample) || nrow(QV$item_analysis_sample) == 0L ||
      is.null(QV$item_cor_matrix) || length(QV$item_cor_matrix) == 0L) {
    qv_log("CANNOT ANALYSE", "EFA", "Module 4 prerequisites",
           "EFA could not start because the development sample or item correlation matrix is unavailable.",
           "Complete Modules 1-3 first.")
    qv_set_module("Exploratory factor analysis", "CANNOT ANALYSE", "Required development-sample results are unavailable.", "")
    return(FALSE)
  }

  if (!is.null(QV$factorability_decision) && length(QV$factorability_decision) &&
      identical(QV$factorability_decision[1], "CANNOT ANALYSE")) {
    npd <- QV$efa_npd_diagnosis
    qv_log("CANNOT ANALYSE", "EFA", "Factorability gate",
           if (!is.null(npd)) npd$message else "Module 3 concluded that the correlation matrix is not currently suitable for EFA.",
           if (!is.null(npd)) npd$action else "Resolve factorability problems before fitting exploratory factor models.")
    qv_set_module("Exploratory factor analysis", "CANNOT ANALYSE", "Factorability decision blocked EFA.", "")
    return(FALSE)
  }

  R <- if (!is.null(QV$efa_analysis_matrix) && length(QV$efa_analysis_matrix) > 0L) {
    as.matrix(QV$efa_analysis_matrix)
  } else {
    as.matrix(QV$item_cor_matrix)
  }
  R <- (R + t(R)) / 2
  diag(R) <- 1
  n_obs <- nrow(QV$item_analysis_sample)
  item_names <- rownames(R)
  if (is.null(item_names)) item_names <- paste0("Item", seq_len(nrow(R)))

  # Use the primary correlation matrix whenever numerically admissible.
  eig <- tryCatch(eigen(R, symmetric = TRUE, only.values = TRUE)$values, error = function(e) NA_real_)
  R_efa <- R
  matrix_note <- if (!is.null(QV$efa_analysis_matrix_note) && nzchar(QV$efa_analysis_matrix_note)) {
    QV$efa_analysis_matrix_note
  } else {
    "Primary development-sample inter-item correlation matrix"
  }
  if (any(!is.finite(eig)) || min(eig, na.rm = TRUE) <= 1e-8) {
    # dev.315: honest stop instead of smoothing (see qv315_npd_diagnosis).
    sample_items <- NULL
    scored <- paste0(item_names, "__SCORED")
    if (all(scored %in% names(QV$item_analysis_sample))) {
      sample_items <- QV$item_analysis_sample[, scored, drop = FALSE]; names(sample_items) <- item_names
    }
    npd <- qv315_npd_diagnosis(R, sample_items)
    QV$efa_npd_diagnosis <- npd
    qv_log("CANNOT ANALYSE", "EFA", "Non-positive-definite correlation matrix", npd$message, npd$action)
    qv_set_module("Exploratory factor analysis", "CANNOT ANALYSE",
                  "Correlation matrix is not positive definite; EFA stopped without smoothing.", "")
    return(FALSE)
  }
  QV$efa_matrix_note <- matrix_note

  # ---------------------------------------------------------------------------
  # 1. Parallel analysis: identical estimator, simulation and 95th-percentile
  #    extraction in Guided and Manual. The table and recommendation are
  #    generated from the same return object (no independent reporting path).
  # ---------------------------------------------------------------------------
  if (!exists('qv_efa_shared_parallel',mode='function')) {
    qv_log('CANNOT ANALYSE','EFA','Shared parallel-analysis function',
           'The required shared parallel-analysis module was not loaded.',
           'Verify the installed QVal engine package.')
    qv_set_module('Exploratory factor analysis','CANNOT ANALYSE',
                  'Shared parallel-analysis module unavailable.','')
    return(FALSE)
  }
  pa_seed <- suppressWarnings(as.integer(qv_get_setting('Random_Seed','2026')))
  pa_iterations <- 1000L
  # Record the matrix actually used; no silent substitution of a different
  # PA matrix. Factor extraction below uses precisely this matrix as well.
  # Source the method label from the actual computed correlation matrix;
  # metadata guesses could mislabel ordinal/mixed analyses.
  pa_correlation_label <- if (is.null(QV$item_cor_method) || !length(QV$item_cor_method)) '' else tolower(as.character(QV$item_cor_method[[1]]))
  pa_types <- if(grepl('mixed|polyserial|biserial',pa_correlation_label)) 'mixed'
    else if(grepl('tetrachoric',pa_correlation_label)) 'tetrachoric'
    else if(grepl('polychoric',pa_correlation_label)) 'polychoric'
    else if(grepl('spearman',pa_correlation_label)) 'spearman'
    else 'pearson'
  pa <- tryCatch(qv_efa_shared_parallel(R_efa,n_obs=n_obs,niter=pa_iterations,
                                         seed=pa_seed,correlation=pa_types),
                 error=function(e)e)
  if (inherits(pa,'error')) {
    qv_log('CANNOT ANALYSE','EFA','Parallel analysis',
           paste0('Unified parallel analysis failed: ',conditionMessage(pa)),
           'Review the sample size and correlation matrix; no alternative method was substituted.')
    qv_set_module('Exploratory factor analysis','CANNOT ANALYSE',
                  'Parallel analysis failed.','')
    return(FALSE)
  }
  pa_n <- as.integer(pa$suggested_factors)
  QV$efa_parallel_n <- pa_n
  QV$efa_parallel <- pa$table
  QV$efa_parallel_basis <- pa$basis
  QV$efa_parallel_iterations <- pa_iterations
  QV$efa_parallel_seed <- pa_seed
  if (!is.finite(pa_n) || pa_n < 0L || pa_n >= nrow(R_efa)) {
    qv_log('REVIEW','EFA','Parallel analysis retention',
           paste0('Parallel analysis reported an unavailable/out-of-range factor count: ',pa_n,'.'),
           'Inspect eigenvalues; do not force a factor count from this result.')
    qv_set_module('Exploratory factor analysis','COMPLETED',
                  'Parallel analysis retained for review; no candidate extraction performed.','')
    return(TRUE)
  }
  if(pa_n==0L){
    qv_log('REVIEW','EFA','Parallel analysis retention',
           'Parallel analysis did not support retention of any common factors.',
           'No EFA factor model was estimated automatically. Review the eigenvalues and the substantive basis for further analysis.')
    QV$efa_decision <- 'LOW FACTORABILITY — NO FACTORS RETAINED'
    qv_set_module('Exploratory factor analysis','COMPLETED',
                  'Zero factors retained by parallel analysis; results are exploratory and no factor model was fitted.','')
    return(TRUE)
  }
  qv_log('PASS','EFA','Unified parallel analysis',
         paste0('Shared common-factor PA suggested ',pa_n,
                ' factor(s) using 1000 simulations and the 95th percentile.'),
         paste0('Interpret alongside neighboring solutions. ',pa$basis))

  # ---------------------------------------------------------------------------
  # 2. Fit the suggested and neighboring solutions
  # ---------------------------------------------------------------------------
  candidate_n <- qv_efa_candidate_counts(pa_n, nrow(R_efa))

  candidate_rows <- list()
  solutions <- list()

  get_loadings <- function(fit, nf) {
    L <- tryCatch(as.matrix(unclass(fit$loadings)), error = function(e) NULL)
    if (is.null(L)) return(NULL)
    if (ncol(L) != nf) L <- L[, seq_len(min(ncol(L), nf)), drop = FALSE]
    colnames(L) <- paste0("F", seq_len(ncol(L)))
    L
  }

  for (nf in candidate_n) {
    fit <- tryCatch(
      suppressWarnings(qv366_fa(R_efa, nfactors = nf, n.obs = n_obs,
                                 fm = "minres", rotate = if (nf > 1L) "oblimin" else "none",
                                 SMC = FALSE, residuals = TRUE)),
      error = function(e) e
    )

    if (inherits(fit, "error")) {
      candidate_rows[[length(candidate_rows) + 1L]] <- data.frame(
        Factors = nf, Converged = FALSE, Admissible = "NOT ASSESSED", Admissibility_Reason = conditionMessage(fit), Admissibility_Checks_JSON = "[]", RMSR = NA_real_, RMSEA = NA_real_, TLI = NA_real_,
        Weak_Primary_Loadings_lt_40 = NA_integer_, Cross_Loadings_ge_30 = NA_integer_,
        Low_Communality_lt_30 = NA_integer_, Factors_with_lt_3_Salient_Items = NA_integer_,
        Max_Absolute_Factor_Correlation = NA_real_, Technical_Note = conditionMessage(fit),
        stringsAsFactors = FALSE
      )
      next
    }

    L <- get_loadings(fit, nf)
    if (is.null(L)) next
    h2 <- if (!is.null(fit$communality)) as.numeric(fit$communality) else rowSums(L^2)
    absL <- abs(L)
    primary <- apply(absL, 1, max, na.rm = TRUE)
    second <- if (ncol(absL) >= 2L) apply(absL, 1, function(x) sort(x, decreasing = TRUE)[2]) else rep(0, nrow(absL))
    primary_factor <- apply(absL, 1, which.max)
    second_factor <- if (ncol(absL) >= 2L) apply(absL, 1, function(x) order(x, decreasing = TRUE)[2]) else rep(NA_integer_, nrow(absL))
    cross <- primary >= .30 & second >= .30
    weak <- primary < .40
    low_h2 <- h2 < .40
    salient_counts <- tabulate(primary_factor[primary >= .40], nbins = nf)
    small_factors <- sum(salient_counts < 3L)

    Phi <- if (!is.null(fit$Phi)) as.matrix(fit$Phi) else diag(nf)
    max_phi <- if (nf > 1L && all(is.finite(Phi))) max(abs(Phi[upper.tri(Phi)]), na.rm = TRUE) else 0
    rmsea <- if (!is.null(fit$RMSEA) && length(fit$RMSEA)) as.numeric(fit$RMSEA[1]) else NA_real_
    tli <- if (!is.null(fit$TLI)) as.numeric(fit$TLI) else NA_real_
    rmsr <- if (!is.null(fit$rms)) as.numeric(fit$rms) else NA_real_

    solutions[[as.character(nf)]] <- list(fit = fit, loadings = L, h2 = h2, u2 = 1 - h2,
                                           primary = primary, second = second,
                                           primary_factor = primary_factor, second_factor = second_factor,
                                           cross = cross, weak = weak, low_h2 = low_h2,
                                           salient_counts = salient_counts, Phi = Phi,
                                           variance = qv322_efa_variance_table(fit, L, Phi))

    candidate_rows[[length(candidate_rows) + 1L]] <- data.frame(
      Factors = nf,
      Converged = if(is.null(fit$qval_convergence$converged)) NA else fit$qval_convergence$converged,
      Admissible = if(exists("qv307_efa_admissibility",mode="function"))qv307_efa_admissibility(fit,L,h2,Phi)$status else "UNKNOWN",
      Admissibility_Reason = if(exists("qv307_efa_admissibility",mode="function"))qv307_efa_admissibility(fit,L,h2,Phi)$reason else "Diagnostic helper unavailable",
      Admissibility_Checks_JSON = if(exists("qv307_efa_admissibility",mode="function"))as.character(jsonlite::toJSON(qv307_efa_admissibility(fit,L,h2,Phi)$checks,auto_unbox=TRUE)) else "[]",
      Admissibility_Findings_JSON = if(exists("qv307_efa_admissibility",mode="function"))as.character(jsonlite::toJSON(qv307_efa_admissibility(fit,L,h2,Phi)$findings,auto_unbox=TRUE,digits=NA,na="null")) else "[]",
      RMSR = round(rmsr, 4),
      RMSEA = round(rmsea, 4),
      TLI = round(tli, 4),
      Weak_Primary_Loadings_lt_40 = sum(weak, na.rm = TRUE),
      Cross_Loadings_ge_30 = sum(cross, na.rm = TRUE),
      Low_Communality_lt_30 = sum(low_h2, na.rm = TRUE),
      Factors_with_lt_3_Salient_Items = small_factors,
      Max_Absolute_Factor_Correlation = round(max_phi, 3),
      Technical_Note = paste0(fit$qval_convergence$detail, " MINRES with oblique rotation; fit indices are descriptive, not sole retention criteria."),
      stringsAsFactors = FALSE
    )
  }

  candidate_summary <- if (length(candidate_rows)) do.call(rbind, candidate_rows) else data.frame()
  QV$efa_candidate_summary <- candidate_summary
  QV$efa_solutions <- solutions

  if (!as.character(pa_n) %in% names(solutions)) {
    failed_row <- if (is.data.frame(candidate_summary) && nrow(candidate_summary)) {
      candidate_summary[candidate_summary$Factors == pa_n, , drop = FALSE]
    } else data.frame()
    attempted <- nrow(failed_row) > 0L
    technical_note <- if (attempted && "Technical_Note" %in% names(failed_row)) {
      paste(na.omit(as.character(failed_row$Technical_Note)), collapse = " | ")
    } else ""
    if (attempted) {
      qv_log("CANNOT ANALYSE", "EFA", "Suggested solution",
             paste0("The ", pa_n, "-factor solution suggested by parallel analysis was attempted but could not be estimated."),
             "Review the neighboring converged solutions and the technical note before deciding whether the structure is estimable.",
             technical_note)
      qv_set_module("Exploratory factor analysis", "CANNOT ANALYSE", "Suggested EFA solution was attempted but failed to estimate.", technical_note)
    } else {
      qv_log("CANNOT ANALYSE", "EFA", "Suggested solution",
             paste0("The ", pa_n, "-factor solution suggested by parallel analysis was not attempted because it was outside the available candidate set."),
             "Review the candidate-generation diagnostics before proceeding.")
      qv_set_module("Exploratory factor analysis", "CANNOT ANALYSE", "Suggested EFA solution was not attempted.", "")
    }
    return(FALSE)
  }

  # ---------------------------------------------------------------------------
  # 3. Primary solution diagnostics
  # ---------------------------------------------------------------------------
  primary_n <- pa_n
  sol <- solutions[[as.character(primary_n)]]
  L <- sol$loadings
  QV$efa_primary_n <- primary_n

  item_meta <- QV$items
  item_meta$Item <- as.character(item_meta$Item)
  domains <- setNames(as.character(item_meta$Domain), item_meta$Item)
  provisional_domain <- domains[rownames(L)]

  loading_table <- if (qv_is_adaptation()) {
    data.frame(Item = rownames(L), Domain = as.character(provisional_domain), stringsAsFactors = FALSE)
  } else {
    # NEW workflow is intentionally theory-neutral at the exploratory stage.
    # Source/provisional domain labels are not displayed or used to define the
    # exploratory solution because the purpose of EFA is to discover structure.
    data.frame(Item = rownames(L), stringsAsFactors = FALSE)
  }
  for (j in seq_len(ncol(L))) loading_table[[paste0("F", j)]] <- round(L[, j], 3)
  loading_table$Communality_h2 <- round(sol$h2, 3)
  loading_table$Uniqueness_u2 <- round(sol$u2, 3)
  loading_table$Primary_Factor <- paste0("F", sol$primary_factor)
  loading_table$Primary_Absolute_Loading <- round(sol$primary, 3)
  loading_table$Second_Factor <- ifelse(sol$cross, paste0("F", sol$second_factor), NA_character_)
  loading_table$Second_Absolute_Loading <- ifelse(sol$cross, round(sol$second, 3), NA_real_)
  loading_table$Loading_Gap <- round(sol$primary - sol$second, 3)
  loading_table$Weak_Loading_lt_40 <- sol$weak
  loading_table$Cross_Loading_ge_30 <- sol$cross
  loading_table$Low_Communality_lt_30 <- sol$low_h2
  QV$efa_primary_loadings <- loading_table

  Phi <- sol$Phi
  phi_long <- list()
  kk <- 0L
  if (primary_n > 1L) {
    for (i in seq_len(primary_n - 1L)) for (j in (i + 1L):primary_n) {
      kk <- kk + 1L
      phi_long[[kk]] <- data.frame(Factor_1 = paste0("F", i), Factor_2 = paste0("F", j),
                                   Correlation = round(Phi[i, j], 3), stringsAsFactors = FALSE)
    }
  }
  QV$efa_primary_factor_correlations <- if (length(phi_long)) do.call(rbind, phi_long) else data.frame(
    Factor_1 = character(), Factor_2 = character(), Correlation = numeric(), stringsAsFactors = FALSE)

  # Factor labels and item-level review signals. In NEW, factors remain neutral
  # (Factor 1, Factor 2, ...); substantive names are investigator decisions.
  if (qv_is_adaptation()) {
    domain_levels <- unique(na.omit(as.character(provisional_domain)))
    factor_domain <- rep(NA_character_, primary_n)
    if (length(domain_levels)) {
      score_mat <- matrix(0, nrow = primary_n, ncol = length(domain_levels),
                          dimnames = list(paste0("F", seq_len(primary_n)), domain_levels))
      for (f in seq_len(primary_n)) for (d in domain_levels) {
        idx <- which(provisional_domain == d)
        if (length(idx)) score_mat[f, d] <- sum(abs(L[idx, f]), na.rm = TRUE)
      }
      factor_domain <- apply(score_mat, 1, function(x) names(which.max(x))[1])
    }
    QV$efa_factor_domain_map <- data.frame(
      Factor=paste0("F", seq_len(primary_n)),
      Interpreted_Domain=as.character(factor_domain), stringsAsFactors=FALSE)
    assigned_domain <- factor_domain[sol$primary_factor]
    domain_mismatch <- !is.na(provisional_domain) & !is.na(assigned_domain) & provisional_domain != assigned_domain
  } else {
    factor_domain <- paste0("Factor ", seq_len(primary_n))
    QV$efa_factor_domain_map <- data.frame(
      Factor=paste0("F", seq_len(primary_n)),
      Interpreted_Domain=factor_domain, stringsAsFactors=FALSE)
    assigned_domain <- factor_domain[sol$primary_factor]
    domain_mismatch <- rep(FALSE, nrow(L))
  }

  item_diag <- loading_table
  item_diag$Assigned_Factor_Label <- assigned_domain
  item_diag$Provisional_Domain_Mismatch <- domain_mismatch
  item_diag$Review <- item_diag$Weak_Loading_lt_40 | item_diag$Cross_Loading_ge_30 |
    item_diag$Low_Communality_lt_30 | (qv_is_adaptation() & item_diag$Provisional_Domain_Mismatch)
  item_diag$EFA_Reason <- vapply(seq_len(nrow(item_diag)), function(i) {
    flags <- character()
    if (item_diag$Weak_Loading_lt_40[i]) flags <- c(flags, "primary loading < .40")
    if (item_diag$Cross_Loading_ge_30[i]) flags <- c(flags, "two loadings >= .30")
    if (item_diag$Low_Communality_lt_30[i]) flags <- c(flags, "communality < .40")
    if (qv_is_adaptation() && item_diag$Provisional_Domain_Mismatch[i]) flags <- c(flags, "primary factor differs from provisional domain mapping")
    if (length(flags)) paste(flags, collapse = "; ") else "No major EFA item-level review trigger."
  }, character(1))
  QV$efa_item_diagnostics <- item_diag

  # ---------------------------------------------------------------------------
  # 4. Cumulative recommendation engine
  # ---------------------------------------------------------------------------
  prior <- QV$item_recommendations
  rec <- merge(prior, item_diag[, c("Item", "Primary_Factor", "Primary_Absolute_Loading", "Second_Absolute_Loading",
                                    "Communality_h2", "Weak_Loading_lt_40", "Cross_Loading_ge_30",
                                    "Low_Communality_lt_30", "Provisional_Domain_Mismatch", "EFA_Reason")],
               by = "Item", all.x = TRUE, sort = FALSE)

  rec$EFA_Recommendation <- vapply(seq_len(nrow(rec)), function(i) {
    major <- sum(c(isTRUE(rec$Weak_Loading_lt_40[i]), isTRUE(rec$Cross_Loading_ge_30[i]),
                   isTRUE(rec$Low_Communality_lt_30[i]), isTRUE(rec$Provisional_Domain_Mismatch[i])))
    prior_strong <- identical(as.character(rec$Recommendation[i]), "STRONG REVIEW")
    if (prior_strong && major >= 1L) "STRONG REVIEW"
    else if (major >= 2L) "STRONG REVIEW"
    else if (major == 1L || as.character(rec$Recommendation[i]) == "REVIEW") "REVIEW"
    else "NO MAJOR FLAG"
  }, character(1))
  rec$Combined_Reason <- vapply(seq_len(nrow(rec)), function(i) {
    p <- as.character(rec$Reasons[i]); e <- as.character(rec$EFA_Reason[i])
    parts <- c(if (!is.na(p) && !grepl("No major", p)) p else character(),
               if (!is.na(e) && !grepl("No major", e)) e else character())
    if (length(parts)) paste(unique(parts), collapse = "; ") else "No major review trigger through EFA."
  }, character(1))
  QV$efa_recommendations <- rec

  # ---------------------------------------------------------------------------
  # 5. Overall teaching decision
  # ---------------------------------------------------------------------------
  primary_row <- candidate_summary[candidate_summary$Factors == primary_n & candidate_summary$Converged %in% TRUE, , drop = FALSE]
  small_factor_n <- if (nrow(primary_row)) primary_row$Factors_with_lt_3_Salient_Items[1] else NA_integer_
  cross_n <- sum(item_diag$Cross_Loading_ge_30, na.rm = TRUE)
  weak_n <- sum(item_diag$Weak_Loading_lt_40, na.rm = TRUE)
  low_h2_n <- sum(item_diag$Low_Communality_lt_30, na.rm = TRUE)

  decision <- if (is.finite(small_factor_n) && small_factor_n > 0L) {
    "PARALLEL-ANALYSIS SOLUTION REQUIRES SUBSTANTIVE REVIEW"
  } else if ((cross_n + weak_n + low_h2_n) > 0L) {
    "PARALLEL-ANALYSIS SOLUTION RECOMMENDED FOR SUBSTANTIVE REVIEW"
  } else {
    "PARALLEL-ANALYSIS SOLUTION SHOWS A CLEAN PRELIMINARY STRUCTURE"
  }
  if (is.character(QV$factorability_decision) &&
      grepl("LOW FACTORABILITY", QV$factorability_decision[1], fixed = TRUE)) {
    decision <- paste0("LOW FACTORABILITY — EXPLORATORY ONLY; ", decision)
  }
  QV$efa_decision <- decision

  QV$efa_summary <- data.frame(
    Metric = c(
      "Analysis sample", "Participants", "Items entered", "Correlation matrix",
      "Extraction", "Rotation", "Parallel-analysis iterations", "Parallel-analysis quantile",
      "Parallel-analysis suggested factors", "Candidate solutions fitted",
      "Primary solution used for item diagnostics", "Weak primary loadings < .40",
      "Cross-loading items (two loadings >= .30)", "Low communalities h2 < .40",
      "Factors with <3 salient items (loading >= .40)", "Overall EFA teaching decision"
    ),
    Value = c(
      QV$item_analysis_sample_label, n_obs, nrow(R_efa), matrix_note,
      "MINRES", if (primary_n > 1L) "Oblimin (oblique)" else "None (one-factor)", 1000, ".95",
      pa_n, paste(candidate_n, collapse = ", "), primary_n,
      weak_n, cross_n, low_h2_n,
      if (nrow(primary_row)) primary_row$Factors_with_lt_3_Salient_Items[1] else NA,
      decision
    ),
    Interpretation = c(
      "Development/EFA sample only; independent CFA cases remain unused.",
      "Rows available for exploratory modelling.",
      "Included questionnaire items entered into the EFA.",
      "Uses the development-sample ordinal correlation structure from earlier modules; smoothing is reported if required.",
      "Minimum residual common-factor extraction.",
      "Oblique rotation allows substantive factors to correlate.",
      "Random comparison datasets used for factor retention.",
      "Observed factor eigenvalues are compared with the 95th percentile of simulated values.",
      "Primary statistical retention suggestion, not a final truth claim.",
      "Neighboring solutions are fitted to make factor-retention uncertainty visible.",
      "The parallel-analysis solution is the default diagnostic solution unless it fails to estimate.",
      "Review trigger; theory/content remain decisive.",
      "Cross-loading review requires at least two absolute loadings >= .30.",
      "Low communality suggests limited common-factor representation.",
      "Factors defined by very few salient items can be unstable or difficult to interpret.",
      "The program recommends a solution for human substantive review; it never declares a uniquely true factor structure."
    ),
    stringsAsFactors = FALSE
  )

  qv_set_module("Exploratory factor analysis", "COMPLETED",
                paste0("Parallel analysis suggested ", pa_n, " factor(s); neighboring solutions were compared."),
                paste0("n=", n_obs, "; primary=", primary_n, " factors; decision=", decision))
  TRUE
}
