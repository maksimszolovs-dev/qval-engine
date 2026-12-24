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

# ==============================================================================
# QuestionnaireValidator - Module 5: Item Reduction Decision Engine + Refined EFA
# ==============================================================================
# Purpose:
#   Build transparent, reversible item-reduction sensitivity scenarios after EFA.
#   No item is deleted from the workbook or processed dataset. Each scenario is a
#   temporary analytical view used to show how factor retention and item
#   diagnostics change when cumulative evidence is acted on.
# ==============================================================================

qv_pick_redundant_item_to_review <- function(item1, item2, already_removed = character()) {
  # Prefer reviewing/removing the weaker member of a redundant pair while
  # protecting domain coverage. This is a deterministic sensitivity rule, not
  # a final scientific deletion decision.
  stats <- QV$item_statistics
  efa <- QV$efa_item_diagnostics
  meta <- QV$items

  getv <- function(dat, item, col, default = NA_real_) {
    if (is.null(dat) || nrow(dat) == 0L || !col %in% names(dat)) return(default)
    z <- dat[as.character(dat$Item) == item, col, drop = TRUE]
    if (!length(z)) default else suppressWarnings(as.numeric(z[1]))
  }
  get_domain <- function(item) {
    z <- meta[as.character(meta$Item) == item, "Domain", drop = TRUE]
    if (!length(z) || is.na(z[1])) NA_character_ else as.character(z[1])
  }
  domain_count_after <- function(domain, remove_item) {
    included <- meta[toupper(as.character(meta$Include)) == "YES", , drop = FALSE]
    items <- as.character(included$Item)
    dom <- as.character(included$Domain)
    keep <- !(items %in% unique(c(already_removed, remove_item)))
    sum(dom[keep] == domain, na.rm = TRUE)
  }

  d1 <- get_domain(item1); d2 <- get_domain(item2)
  protect1 <- !is.na(d1) && domain_count_after(d1, item1) < 3L
  protect2 <- !is.na(d2) && domain_count_after(d2, item2) < 3L
  if (protect1 && !protect2) return(item2)
  if (protect2 && !protect1) return(item1)

  citc1 <- getv(stats, item1, "Provisional_Domain_CITC")
  citc2 <- getv(stats, item2, "Provisional_Domain_CITC")
  if (is.finite(citc1) && is.finite(citc2) && abs(citc1 - citc2) >= .03) {
    return(if (citc1 < citc2) item1 else item2)
  }

  h21 <- getv(efa, item1, "Communality_h2")
  h22 <- getv(efa, item2, "Communality_h2")
  if (is.finite(h21) && is.finite(h22) && abs(h21 - h22) >= .05) {
    return(if (h21 < h22) item1 else item2)
  }

  l1 <- getv(efa, item1, "Primary_Absolute_Loading")
  l2 <- getv(efa, item2, "Primary_Absolute_Loading")
  if (is.finite(l1) && is.finite(l2) && abs(l1 - l2) >= .03) {
    return(if (l1 < l2) item1 else item2)
  }

  # Stable final tie-break: review the second item in the reported pair.
  item2
}

qv_refined_fit_one_scenario <- function(items_keep, scenario_id, scenario_label,
                                        items_removed, removal_rationale, n_obs,
                                        provisional_domains, seed_offset = 0L) {
  R0 <- as.matrix(QV$item_cor_matrix)
  items_keep <- intersect(items_keep, rownames(R0))
  if (length(items_keep) < 4L) {
    return(list(summary = data.frame(
      Scenario = scenario_id, Label = scenario_label, Items_Retained = length(items_keep),
      Items_Removed = length(items_removed), Removed_Items = paste(items_removed, collapse = ", "),
      Removal_Rationale = removal_rationale, PA_Suggested_Factors = NA_integer_,
      Provisional_Domains = length(provisional_domains), Factor_Count_Matches_Provisional = NA,
      Weak_Loadings_lt_40 = NA_integer_, Cross_Loadings_ge_30 = NA_integer_,
      Low_Communality_lt_30 = NA_integer_, Factors_with_lt_3_Salient_Items = NA_integer_,
      Very_High_Pairs_ge_90 = NA_integer_, RMSR = NA_real_, RMSEA = NA_real_, TLI = NA_real_,
      Max_Absolute_Factor_Correlation = NA_real_, Status = "CANNOT ANALYSE",
      Note = "Fewer than four items remained in this sensitivity scenario.",
      stringsAsFactors = FALSE
    )))
  }

  R <- R0[items_keep, items_keep, drop = FALSE]
  R <- (R + t(R)) / 2
  diag(R) <- 1
  eig <- tryCatch(eigen(R, symmetric = TRUE, only.values = TRUE)$values, error = function(e) NA_real_)
  matrix_note <- "Primary scenario correlation submatrix"
  if (any(!is.finite(eig)) || min(eig, na.rm = TRUE) <= 1e-8) {
    sm <- NULL  # dev.315: no smoothing for EFA; non-positive-definite scenario matrices stop honestly
    if (is.null(sm) || any(!is.finite(sm))) {
      return(list(summary = data.frame(
        Scenario = scenario_id, Label = scenario_label, Items_Retained = length(items_keep),
        Items_Removed = length(items_removed), Removed_Items = paste(items_removed, collapse = ", "),
        Removal_Rationale = removal_rationale, PA_Suggested_Factors = NA_integer_,
        Provisional_Domains = length(provisional_domains), Factor_Count_Matches_Provisional = NA,
        Weak_Loadings_lt_40 = NA_integer_, Cross_Loadings_ge_30 = NA_integer_,
        Low_Communality_lt_30 = NA_integer_, Factors_with_lt_3_Salient_Items = NA_integer_,
        Very_High_Pairs_ge_90 = NA_integer_, RMSR = NA_real_, RMSEA = NA_real_, TLI = NA_real_,
        Max_Absolute_Factor_Correlation = NA_real_, Status = "CANNOT ANALYSE",
        Note = "Scenario correlation matrix is not positive definite; QVal does not smooth it for EFA. Review near-duplicate items and sparse categories.", stringsAsFactors = FALSE
      )))
    }
    R <- sm
    matrix_note <- "Smoothed scenario correlation matrix"
  }

  set.seed(qv_num(qv_get_setting("Random_Seed", "2026")) + as.integer(seed_offset))
  pa <- tryCatch(
    suppressWarnings(psych::fa.parallel(
      R, n.obs = n_obs, fm = "minres", fa = "fa", n.iter = 1000,
      plot = FALSE, quant = .95, error.bars = FALSE, SMC = FALSE
    )),
    error = function(e) e
  )
  if (inherits(pa, "error") || is.null(pa$nfact) || !is.finite(pa$nfact)) {
    return(list(summary = data.frame(
      Scenario = scenario_id, Label = scenario_label, Items_Retained = length(items_keep),
      Items_Removed = length(items_removed), Removed_Items = paste(items_removed, collapse = ", "),
      Removal_Rationale = removal_rationale, PA_Suggested_Factors = NA_integer_,
      Provisional_Domains = length(provisional_domains), Factor_Count_Matches_Provisional = NA,
      Weak_Loadings_lt_40 = NA_integer_, Cross_Loadings_ge_30 = NA_integer_,
      Low_Communality_lt_30 = NA_integer_, Factors_with_lt_3_Salient_Items = NA_integer_,
      Very_High_Pairs_ge_90 = NA_integer_, RMSR = NA_real_, RMSEA = NA_real_, TLI = NA_real_,
      Max_Absolute_Factor_Correlation = NA_real_, Status = "CANNOT ANALYSE",
      Note = if (inherits(pa, "error")) conditionMessage(pa) else "Parallel analysis failed.",
      stringsAsFactors = FALSE
    )))
  }

  nf <- max(1L, min(as.integer(pa$nfact), nrow(R) - 1L))
  fit <- tryCatch(
    suppressWarnings(psych::fa(R, nfactors = nf, n.obs = n_obs, fm = "minres",
                               rotate = if (nf > 1L) "oblimin" else "none",
                               SMC = FALSE, residuals = TRUE)),
    error = function(e) e
  )
  if (inherits(fit, "error")) {
    return(list(summary = data.frame(
      Scenario = scenario_id, Label = scenario_label, Items_Retained = length(items_keep),
      Items_Removed = length(items_removed), Removed_Items = paste(items_removed, collapse = ", "),
      Removal_Rationale = removal_rationale, PA_Suggested_Factors = nf,
      Provisional_Domains = length(provisional_domains),
      Factor_Count_Matches_Provisional = if (length(provisional_domains) >= 2L) nf == length(provisional_domains) else NA,
      Weak_Loadings_lt_40 = NA_integer_, Cross_Loadings_ge_30 = NA_integer_,
      Low_Communality_lt_30 = NA_integer_, Factors_with_lt_3_Salient_Items = NA_integer_,
      Very_High_Pairs_ge_90 = NA_integer_, RMSR = NA_real_, RMSEA = NA_real_, TLI = NA_real_,
      Max_Absolute_Factor_Correlation = NA_real_, Status = "CANNOT ANALYSE",
      Note = conditionMessage(fit), stringsAsFactors = FALSE
    )))
  }

  L <- tryCatch(as.matrix(unclass(fit$loadings)), error = function(e) NULL)
  if (is.null(L)) return(list(summary = data.frame()))
  colnames(L) <- paste0("F", seq_len(ncol(L)))
  absL <- abs(L)
  primary <- apply(absL, 1, max, na.rm = TRUE)
  second <- if (ncol(absL) >= 2L) apply(absL, 1, function(x) sort(x, decreasing = TRUE)[2]) else rep(0, nrow(absL))
  primary_factor <- apply(absL, 1, which.max)
  h2 <- if (!is.null(fit$communality)) as.numeric(fit$communality) else rowSums(L^2)
  u2 <- 1 - h2
  weak <- primary < .40
  cross <- primary >= .30 & second >= .30
  low_h2 <- h2 < .40  # dev.343: same h2 flag as Guided EFA (column name kept for compatibility)
  salient_counts <- tabulate(primary_factor[primary >= .40], nbins = nf)
  small_factors <- sum(salient_counts < 3L)
  upper <- abs(R[upper.tri(R)])
  very_high <- sum(is.finite(upper) & upper >= .90)
  Phi <- if (!is.null(fit$Phi)) as.matrix(fit$Phi) else diag(nf)
  max_phi <- if (nf > 1L && all(is.finite(Phi))) max(abs(Phi[upper.tri(Phi)]), na.rm = TRUE) else 0
  rmsea <- if (!is.null(fit$RMSEA) && length(fit$RMSEA)) as.numeric(fit$RMSEA[1]) else NA_real_
  tli <- if (!is.null(fit$TLI)) as.numeric(fit$TLI) else NA_real_
  rmsr <- if (!is.null(fit$rms)) as.numeric(fit$rms) else NA_real_

  loadings <- data.frame(Item = rownames(L), stringsAsFactors = FALSE)
  for (j in seq_len(ncol(L))) loadings[[paste0("F", j)]] <- round(L[, j], 3)
  loadings$Primary_Factor <- paste0("F", primary_factor)
  loadings$Primary_Absolute_Loading <- round(primary, 3)
  loadings$Second_Absolute_Loading <- round(second, 3)
  loadings$Communality_h2 <- round(h2, 3)
  loadings$Uniqueness_u2 <- round(u2, 3)
  loadings$Weak_Loading_lt_40 <- weak
  loadings$Cross_Loading_ge_30 <- cross
  loadings$Low_Communality_lt_30 <- low_h2

  pa_tab <- data.frame(
    Factor = seq_len(min(length(pa$fa.values), length(pa$fa.sim))),
    Observed_Factor_Eigenvalue = round(as.numeric(pa$fa.values)[seq_len(min(length(pa$fa.values), length(pa$fa.sim)))], 4),
    Simulated_95th_Percentile = round(as.numeric(pa$fa.sim)[seq_len(min(length(pa$fa.values), length(pa$fa.sim)))], 4),
    stringsAsFactors = FALSE
  )

  summary <- data.frame(
    Scenario = scenario_id, Label = scenario_label,
    Items_Retained = length(items_keep), Items_Removed = length(items_removed),
    Removed_Items = if (length(items_removed)) paste(items_removed, collapse = ", ") else "None",
    Removal_Rationale = removal_rationale,
    PA_Suggested_Factors = nf,
    Provisional_Domains = length(provisional_domains),
    Factor_Count_Matches_Provisional = if (length(provisional_domains) >= 2L) nf == length(provisional_domains) else NA,
    Weak_Loadings_lt_40 = sum(weak, na.rm = TRUE),
    Cross_Loadings_ge_30 = sum(cross, na.rm = TRUE),
    Low_Communality_lt_30 = sum(low_h2, na.rm = TRUE),
    Factors_with_lt_3_Salient_Items = small_factors,
    Very_High_Pairs_ge_90 = very_high,
    RMSR = round(rmsr, 4), RMSEA = round(rmsea, 4), TLI = round(tli, 4),
    Max_Absolute_Factor_Correlation = round(max_phi, 3),
    Status = "ESTIMATED",
    Note = paste0("", matrix_note, "; MINRES + ", if (nf > 1L) "oblimin" else "no rotation", "."),
    stringsAsFactors = FALSE
  )

  list(summary = summary, loadings = loadings, fit = fit, parallel = pa_tab, matrix = R)
}

qv_run_item_reduction_refined_efa <- function() {
  # v1.12.1-dev04: NEW no longer performs automatic item reduction. EFA review
  # signals are reported, but every included item is carried forward to CFA.
  # The legacy sensitivity/refinement engine remains available only for an
  # explicitly authorized ADAPTATION redevelopment pathway.
  if (!qv_is_adaptation()) {
    if (is.null(QV$efa_primary_loadings) || !nrow(QV$efa_primary_loadings)) {
      qv_log("CANNOT ANALYSE", "EFA-to-CFA hand-off", "EFA structure unavailable",
             "The NEW workflow could not create the confirmatory specification because the primary EFA solution is unavailable.",
             "Complete EFA before independent confirmation.")
      qv_set_module("Item reduction & refined EFA", "CANNOT ANALYSE", "Primary EFA solution unavailable.", "")
      return(FALSE)
    }
    all_items <- as.character(QV$efa_primary_loadings$Item)
    QV$item_reduction_preferred_scenario <- "EFA_FULL"
    QV$item_reduction_preferred_loadings <- QV$efa_primary_loadings
    QV$item_reduction_preferred_parallel <- QV$efa_parallel
    QV$item_reduction_results <- list(EFA_FULL=list(
      loadings=QV$efa_primary_loadings,
      parallel=QV$efa_parallel,
      summary=data.frame(Scenario="EFA_FULL", Items_Retained=length(all_items), Items_Removed=0L,
                         Removed_Items="None", PA_Suggested_Factors=QV$efa_parallel_n,
                         Status="EFA-DERIVED STRUCTURE FOR CFA", stringsAsFactors=FALSE)))
    QV$item_reduction_scenarios <- data.frame(
      Scenario="EFA_FULL", Label="Full EFA-derived item set", Items_Retained=length(all_items),
      Items_Removed=0L, Removed_Items="None", PA_Suggested_Factors=QV$efa_parallel_n,
      Status="NO AUTOMATIC ITEM REDUCTION", Note="All items are forwarded to CFA using their primary EFA factor assignment.",
      stringsAsFactors=FALSE)
    d <- QV$efa_item_diagnostics
    QV$item_reduction_item_decisions <- data.frame(
      Item=as.character(d$Item), Primary_Factor=as.character(d$Primary_Factor),
      Primary_Absolute_Loading=as.numeric(d$Primary_Absolute_Loading),
      Second_Absolute_Loading=as.numeric(d$Second_Absolute_Loading),
      Communality_h2=as.numeric(d$Communality_h2), Review_Signal=as.character(d$EFA_Reason),
      Decision_Status="RETAINED FOR INDEPENDENT CFA — INVESTIGATOR REVIEW ONLY",
      stringsAsFactors=FALSE)
    QV$item_reduction_decision <- "NO AUTOMATIC ITEM REDUCTION — ALL ITEMS FORWARDED TO CFA"
    QV$item_reduction_summary <- data.frame(
      Metric=c("Workflow rule","Items forwarded to CFA","Items automatically removed","CFA factor assignment","Researcher responsibility"),
      Value=c("NEW: EFA discovery followed by independent confirmation",length(all_items),0,
              "Primary EFA factor assignment","Any removal/reassignment requires a new manually revised analysis"),
      stringsAsFactors=FALSE)
    qv_set_module("Item reduction & refined EFA", "COMPLETED",
                  "NEW workflow: no automatic item reduction; full EFA-derived structure fixed for independent CFA.",
                  paste0("items=",length(all_items),"; factors=",QV$efa_primary_n))
    return(TRUE)
  }

  if (is.null(QV$efa_recommendations) || nrow(QV$efa_recommendations) == 0L ||
      is.null(QV$item_cor_matrix) || length(QV$item_cor_matrix) == 0L) {
    qv_log("CANNOT ANALYSE", "Item reduction", "Module 5 prerequisites",
           "Item-reduction sensitivity analysis could not start because EFA recommendations or the development correlation matrix are unavailable.",
           "Complete Modules 1-4 first.")
    qv_set_module("Item reduction & refined EFA", "CANNOT ANALYSE", "Required EFA results are unavailable.", "")
    return(FALSE)
  }

  all_items <- rownames(QV$item_cor_matrix)
  if (is.null(all_items)) all_items <- as.character(QV$items$Item[toupper(as.character(QV$items$Include)) == "YES"])
  n_obs <- nrow(QV$item_analysis_sample)
  included_meta <- QV$items[as.character(QV$items$Item) %in% all_items, , drop = FALSE]
  provisional_domains <- unique(na.omit(as.character(included_meta$Domain)))

  # Scenario S1: items with convergent strong statistical review through EFA.
  strong_items <- as.character(QV$efa_recommendations$Item[QV$efa_recommendations$EFA_Recommendation == "STRONG REVIEW"])
  strong_items <- intersect(strong_items, all_items)

  # Scenario S2: S1 plus one weaker member from each very-high redundancy pair.
  red <- QV$redundant_pairs
  if (!is.null(red) && nrow(red) > 0L) {
    red <- red[is.finite(red$Absolute_Correlation) & red$Absolute_Correlation >= .90, , drop = FALSE]
  }
  redundancy_remove <- character()
  redundancy_choices <- list()
  if (!is.null(red) && nrow(red) > 0L) {
    for (i in seq_len(nrow(red))) {
      a <- as.character(red$Item_1[i]); b <- as.character(red$Item_2[i])
      if (a %in% strong_items || b %in% strong_items) next
      pick <- qv_pick_redundant_item_to_review(a, b, already_removed = unique(c(strong_items, redundancy_remove)))
      redundancy_remove <- unique(c(redundancy_remove, pick))
      redundancy_choices[[length(redundancy_choices) + 1L]] <- data.frame(
        Pair = paste0(a, "–", b), Correlation = red$Correlation[i], Candidate_for_Removal = pick,
        Rationale = "Weaker member selected by domain-protection, CITC, communality/loading, then stable tie-break. Sensitivity analysis only.",
        stringsAsFactors = FALSE
      )
    }
  }
  QV$item_reduction_redundancy_choices <- if (length(redundancy_choices)) do.call(rbind, redundancy_choices) else data.frame(
    Pair = character(), Correlation = numeric(), Candidate_for_Removal = character(), Rationale = character(), stringsAsFactors = FALSE)

  # Scenario S3: add structurally ambiguous items only when supported by both a
  # pre-EFA cross-domain cue and EFA mismatch/cross-loading evidence.
  rec <- QV$efa_recommendations
  structural_candidates <- as.character(rec$Item[
    (isTRUE(FALSE) | (!is.na(rec$Provisional_Domain_Mismatch) & rec$Provisional_Domain_Mismatch)) &
      (!is.na(rec$Cross_Domain_Review) & rec$Cross_Domain_Review)
  ])
  # If the merged table does not retain Cross_Domain_Review under that name,
  # recover it from the Module 2 recommendation table.
  if (!"Cross_Domain_Review" %in% names(rec)) {
    m2 <- QV$item_recommendations
    structural_candidates <- intersect(
      as.character(QV$efa_item_diagnostics$Item[QV$efa_item_diagnostics$Provisional_Domain_Mismatch | QV$efa_item_diagnostics$Cross_Loading_ge_30]),
      as.character(m2$Item[m2$Cross_Domain_Review])
    )
  }
  structural_candidates <- setdiff(intersect(structural_candidates, all_items), unique(c(strong_items, redundancy_remove)))

  scenarios <- list(
    list(id = "S0", label = "Original item set", remove = character(),
         rationale = "Reference model: no item excluded."),
    list(id = "S1", label = "Strong-review cleanup", remove = strong_items,
         rationale = "Temporarily excludes items classified STRONG REVIEW after cumulative item-analysis + EFA evidence."),
    list(id = "S2", label = "Strong-review + redundancy cleanup", remove = unique(c(strong_items, redundancy_remove)),
         rationale = "Adds one weaker member from each very-high (|r| >= .90) redundant pair while protecting domain coverage."),
    list(id = "S3", label = "Structural sensitivity", remove = unique(c(strong_items, redundancy_remove, structural_candidates)),
         rationale = "Additionally excludes items with convergent cross-domain pre-EFA cue plus EFA mismatch/cross-loading evidence.")
  )

  # Mark duplicate scenarios but retain them in the decision table for teaching.
  keys <- vapply(scenarios, function(s) paste(sort(unique(s$remove)), collapse = "|"), character(1))
  first_key <- !duplicated(keys)
  scenario_results <- list()
  summaries <- list()
  for (i in seq_along(scenarios)) {
    s <- scenarios[[i]]
    if (!first_key[i]) {
      prev_idx <- match(keys[i], keys[seq_len(i - 1L)])
      duplicate_of <- scenarios[[prev_idx]]$id
      summaries[[i]] <- data.frame(
        Scenario = s$id, Label = s$label, Items_Retained = length(all_items) - length(unique(s$remove)),
        Items_Removed = length(unique(s$remove)), Removed_Items = if (length(s$remove)) paste(sort(unique(s$remove)), collapse = ", ") else "None",
        Removal_Rationale = s$rationale, PA_Suggested_Factors = NA_integer_, Provisional_Domains = length(provisional_domains),
        Factor_Count_Matches_Provisional = NA, Weak_Loadings_lt_40 = NA_integer_, Cross_Loadings_ge_30 = NA_integer_,
        Low_Communality_lt_30 = NA_integer_, Factors_with_lt_3_Salient_Items = NA_integer_, Very_High_Pairs_ge_90 = NA_integer_,
        RMSR = NA_real_, RMSEA = NA_real_, TLI = NA_real_, Max_Absolute_Factor_Correlation = NA_real_,
        Status = "DUPLICATE SCENARIO", Note = paste0("Same item set as ", duplicate_of, "; not re-estimated."), stringsAsFactors = FALSE
      )
      next
    }
    keep <- setdiff(all_items, unique(s$remove))
    res <- qv_refined_fit_one_scenario(keep, s$id, s$label, unique(s$remove), s$rationale,
                                       n_obs, provisional_domains, seed_offset = i * 100L)
    scenario_results[[s$id]] <- res
    summaries[[i]] <- res$summary
  }
  comparison <- do.call(rbind, summaries)
  rownames(comparison) <- NULL
  QV$item_reduction_scenarios <- comparison
  QV$item_reduction_results <- scenario_results

  # Rank only estimated sensitivity scenarios. Preference is explicitly
  # pedagogic/parsimony-oriented, not an automatic final model-selection rule.
  est <- comparison[comparison$Status == "ESTIMATED", , drop = FALSE]
  est$Issue_Count <- with(est, Weak_Loadings_lt_40 + Cross_Loadings_ge_30 + Low_Communality_lt_30 +
                            Factors_with_lt_3_Salient_Items + Very_High_Pairs_ge_90)
  est$Structural_Concordance <- if (length(provisional_domains) >= 2L) est$Factor_Count_Matches_Provisional else NA
  candidates <- est[est$Scenario != "S0", , drop = FALSE]
  if (nrow(candidates) == 0L) candidates <- est

  good <- candidates[candidates$Factors_with_lt_3_Salient_Items == 0 & candidates$Very_High_Pairs_ge_90 == 0, , drop = FALSE]
  if (length(provisional_domains) >= 2L && nrow(good) > 0L) {
    concordant <- good[good$Factor_Count_Matches_Provisional %in% TRUE, , drop = FALSE]
    if (nrow(concordant) > 0L) good <- concordant
  }
  pool <- if (nrow(good) > 0L) good else candidates
  if (nrow(pool) > 0L) {
    ord <- order(pool$Items_Removed, pool$Issue_Count, pool$RMSEA, na.last = TRUE)
    preferred_id <- as.character(pool$Scenario[ord[1]])
  } else {
    preferred_id <- "S0"
  }
  QV$item_reduction_preferred_scenario <- preferred_id
  preferred <- scenario_results[[preferred_id]]
  QV$item_reduction_preferred_loadings <- if (!is.null(preferred$loadings)) preferred$loadings else data.frame()
  QV$item_reduction_preferred_parallel <- if (!is.null(preferred$parallel)) preferred$parallel else data.frame()

  # Item-level decision table: recommendations, not deletions.
  item_decision <- QV$efa_recommendations
  item_decision$Strong_Review_Scenario <- item_decision$Item %in% strong_items
  item_decision$Redundancy_Scenario <- item_decision$Item %in% redundancy_remove
  item_decision$Structural_Sensitivity_Scenario <- item_decision$Item %in% structural_candidates
  item_decision$Preferred_Scenario_Temporarily_Excludes <- item_decision$Item %in%
    scenarios[[match(preferred_id, vapply(scenarios, `[[`, character(1), "id"))]]$remove
  item_decision$Decision_Status <- ifelse(
    item_decision$Preferred_Scenario_Temporarily_Excludes,
    "CANDIDATE FOR HUMAN REVIEW / TEMPORARY EXCLUSION IN SENSITIVITY EFA",
    "RETAINED IN PREFERRED SENSITIVITY EFA"
  )
  QV$item_reduction_item_decisions <- item_decision

  original_row <- comparison[comparison$Scenario == "S0" & comparison$Status == "ESTIMATED", , drop = FALSE]
  pref_row <- comparison[comparison$Scenario == preferred_id & comparison$Status == "ESTIMATED", , drop = FALSE]
  if (nrow(pref_row) == 0L && nrow(original_row)) pref_row <- original_row

  decision <- "SENSITIVITY ANALYSES COMPLETE — HUMAN ITEM-RETENTION DECISION REQUIRED"
  QV$item_reduction_decision <- decision
  QV$item_reduction_summary <- data.frame(
    Metric = c("Analysis sample", "Original items", "Sensitivity scenarios defined", "Unique scenarios estimated",
               "Provisional content domains", "Original PA factor suggestion", "Preferred sensitivity scenario for substantive review",
               "Preferred scenario temporarily removed items", "Preferred scenario PA factor suggestion",
               "Preferred scenario small factors", "Preferred scenario very-high pairs >= .90", "Module decision"),
    Value = c(QV$item_analysis_sample_label, length(all_items), length(scenarios), sum(comparison$Status == "ESTIMATED"),
              length(provisional_domains), if (nrow(original_row)) original_row$PA_Suggested_Factors[1] else NA,
              preferred_id,
              if (nrow(pref_row)) pref_row$Removed_Items[1] else NA,
              if (nrow(pref_row)) pref_row$PA_Suggested_Factors[1] else NA,
              if (nrow(pref_row)) pref_row$Factors_with_lt_3_Salient_Items[1] else NA,
              if (nrow(pref_row)) pref_row$Very_High_Pairs_ge_90[1] else NA,
              decision),
    Interpretation = c(
      "Development/EFA sample only; independent CFA sample remains unused.",
      "Original included item count before any sensitivity exclusion.",
      "Original, strong-review cleanup, redundancy cleanup and structural sensitivity.",
      "Duplicate item sets are not re-estimated unnecessarily.",
      "Used only as a substantive concordance reference, not as a forced factor count.",
      "Parallel-analysis result before item-reduction sensitivity analyses.",
      "Most parsimonious sensitivity scenario meeting the programmed diagnostic preference; not a final deletion decision.",
      "Temporary analytical exclusions only; source workbook and processed data are unchanged.",
      "Parallel-analysis suggestion after temporary sensitivity exclusions.",
      "Factors with fewer than three salient items in the preferred sensitivity EFA.",
      "Residual very-high item associations after sensitivity exclusions.",
      "The researcher must integrate content evidence, cognitive evidence, domain coverage and these sensitivity results before specifying CFA."
    ), stringsAsFactors = FALSE
  )

  qv_set_module("Item reduction & refined EFA", "COMPLETED",
                "Transparent sensitivity scenarios compared without altering source data.",
                paste0("preferred for review=", preferred_id, "; scenarios estimated=", sum(comparison$Status == "ESTIMATED")))
  TRUE
}
