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
# QuestionnaireValidator - Module 7: Final Scoring Structure + Internal Consistency
# ==============================================================================
# Principles:
#   * Final subscale scoring follows structural evidence from development + CFA.
#   * Source items are never deleted; final status is stored in an audit table.
#   * A total score is NOT created merely because alpha/omega are high.
#   * Total-score eligibility is assessed separately with a higher-order CFA.
# ==============================================================================

qv_fs_setting_num <- function(name, default) {
  x <- suppressWarnings(as.numeric(qv_get_setting(name, as.character(default))))
  if (!is.finite(x)) default else x
}

qv_fs_final_candidate_items <- function() {
  base <- as.character(QV$cfa_retained_items)
  base <- base[!is.na(base) & nzchar(base)]
  if (!length(base)) return(list(items = character(), targeted_excluded = character(), rationale = character()))

  targeted_excluded <- character()
  rationale <- character()

  # No automated item deletion is permitted. NEW forwards every EFA item to CFA,
  # and ADAPTATION preserves the prespecified/revised source item set. Any item
  # removal or reassignment is an investigator decision implemented in a new run.
  if (qv_is_revised_posthoc()) return(list(items = base, targeted_excluded = character(), rationale = "REVISED_POST_HOC workflow: researcher-specified retained item set; no automatic item removal."))
  if (!qv_is_adaptation()) return(list(items = base, targeted_excluded = character(), rationale = "NEW workflow: no automatic item removal."))
  if (qv_is_adaptation()) return(list(items = base, targeted_excluded = character(), rationale = character()))

  # AUTO_TEACHING continues with a targeted item only when ambiguity was declared
  # before/within the primary CFA and a prespecified sensitivity model is materially cleaner.
  mode <- toupper(qv_get_setting("Final_Scoring_Mode", "AUTO_TEACHING"))
  if (mode == "AUTO_TEACHING" && !is.null(QV$cfa_targeted_review) && nrow(QV$cfa_targeted_review) > 0L &&
      !is.null(QV$cfa_sensitivity_summary) && nrow(QV$cfa_sensitivity_summary) > 0L &&
      !is.null(QV$cfa_fit_summary) && nrow(QV$cfa_fit_summary) > 0L) {

    p <- QV$cfa_fit_summary[1, , drop = FALSE]
    s <- QV$cfa_sensitivity_summary[1, , drop = FALSE]
    d_cfi <- if (is.finite(p$CFI) && is.finite(s$CFI)) s$CFI - p$CFI else NA_real_
    d_tli <- if (is.finite(p$TLI) && is.finite(s$TLI)) s$TLI - p$TLI else NA_real_
    d_rmsea <- if (is.finite(p$RMSEA) && is.finite(s$RMSEA)) p$RMSEA - s$RMSEA else NA_real_
    d_srmr <- if (is.finite(p$SRMR) && is.finite(s$SRMR)) p$SRMR - s$SRMR else NA_real_

    for (i in seq_len(nrow(QV$cfa_targeted_review))) {
      it <- as.character(QV$cfa_targeted_review$Item[i])
      top_mi <- suppressWarnings(as.numeric(QV$cfa_targeted_review$Top_MI_Involving_Item[i]))
      independent_signal <- is.finite(top_mi) && top_mi >= 10
      material_improvement <- any(c(
        is.finite(d_cfi) && d_cfi >= .01,
        is.finite(d_tli) && d_tli >= .01,
        is.finite(d_rmsea) && d_rmsea >= .01,
        is.finite(d_srmr) && d_srmr >= .01
      ))
      if (it %in% base && independent_signal && material_improvement) {
        targeted_excluded <- unique(c(targeted_excluded, it))
        rationale <- c(rationale, paste0(
          it, ": development-stage structural ambiguity was independently reproduced (top MI=",
          round(top_mi,1), ") and the prespecified sensitivity CFA materially improved descriptive fit."
        ))
      }
    }
  }

  list(items = setdiff(base, targeted_excluded), targeted_excluded = targeted_excluded, rationale = rationale)
}

qv_fs_build_decision_log <- function(final_items, targeted_excluded) {
  all_items <- as.character(QV$items$Item[toupper(as.character(QV$items$Include)) == "YES"])
  primary_items <- as.character(QV$cfa_retained_items)
  pref <- qv_value(QV$item_reduction_preferred_scenario)
  dev_removed <- setdiff(all_items, primary_items)

  rows <- lapply(all_items, function(it) {
    status <- if (it %in% final_items) { if(qv_is_revised_posthoc()) "RETAINED — REVISED POST-HOC CANDIDATE" else "RETAINED — FINAL CANDIDATE" } else if(qv_is_revised_posthoc() && it %in% dev_removed) {
      "EXCLUDED BY RESEARCHER — REVISED_POST_HOC"
    } else if (it %in% targeted_excluded) {
      "EXCLUDED AFTER TARGETED CFA SENSITIVITY"
    } else if (it %in% dev_removed) {
      "EXCLUDED BEFORE PRIMARY CFA"
    } else "REVIEW / NOT IN FINAL CANDIDATE"

    evidence <- character()
    if (!is.null(QV$item_recommendations) && nrow(QV$item_recommendations) && it %in% QV$item_recommendations$Item) {
      rr <- QV$item_recommendations[QV$item_recommendations$Item == it, , drop = FALSE]
      if ("Reasons" %in% names(rr) && nzchar(as.character(rr$Reasons[1]))) evidence <- c(evidence, as.character(rr$Reasons[1]))
    }
    if (!is.null(QV$efa_recommendations) && nrow(QV$efa_recommendations) && it %in% QV$efa_recommendations$Item) {
      rr <- QV$efa_recommendations[QV$efa_recommendations$Item == it, , drop = FALSE]
      if ("Combined_Reason" %in% names(rr) && nzchar(as.character(rr$Combined_Reason[1]))) evidence <- c(evidence, as.character(rr$Combined_Reason[1]))
    }
    if (it %in% targeted_excluded && !is.null(QV$cfa_targeted_review) && nrow(QV$cfa_targeted_review)) {
      rr <- QV$cfa_targeted_review[QV$cfa_targeted_review$Item == it, , drop = FALSE]
      if (nrow(rr)) evidence <- c(evidence, paste0("Independent CFA targeted review; top MI=", rr$Top_MI_Involving_Item[1], "."))
    }
    if (!length(evidence)) evidence <- "No major cumulative exclusion signal; retained according to the final structural candidate."

    meta <- QV$items[match(it, as.character(QV$items$Item)), , drop = FALSE]
    data.frame(
      Item = it,
      Domain = if (nrow(meta)) as.character(meta$Domain[1]) else NA_character_,
      Final_Status = status,
      Development_Preferred_Scenario = pref,
      Evidence_Summary = paste(unique(evidence), collapse = " | "),
      Source_Data_Changed = "NO",
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}

qv_fs_fit_final_correlated <- function(final_items) {
  use_residual_covariances <- !isTRUE(QV$cfa_posthoc_residual_refinement) || identical(QV$cfa_refinement_active_model,"REFINED")
  model <- qv_cfa_build_model(final_items, include_residual_covariances = use_residual_covariances)
  scored <- paste0(final_items, "__SCORED")
  dat <- QV$cfa_sample[, scored, drop = FALSE]
  names(dat) <- final_items
  dat[] <- lapply(dat, qv_safe_numeric)
  fit <- qv_cfa_fit_one(dat, model$model, final_items)
  list(fit = fit, model = model, data = dat)
}

qv_fs_higher_order_check <- function(final_fit_obj, final_items) {
  model_obj <- final_fit_obj$model
  dat <- final_fit_obj$data
  factors <- as.character(model_obj$map$Factor)
  if (length(factors) == 1L) {
    return(list(
      status = "SUPPORTED — UNIDIMENSIONAL SCALE SCORE",
      fit = NULL,
      fit_summary = data.frame(),
      loadings = data.frame(),
      syntax = NA_character_,
      reason = "A higher-order CFA is not applicable because the final measurement model contains one first-order factor. The unit-weighted scale score is supported directly by the first-order unidimensional CFA."
    ))
  }
  if (length(factors) < 3L) {
    return(list(status = "NOT JUSTIFIED — USE SUBSCALES", fit = NULL, fit_summary = data.frame(), loadings = data.frame(), syntax = NA_character_, reason = "Fewer than three first-order factors are available; a higher-order general factor is not sufficiently identified for automatic total-score authorization."))
  }

  syntax <- paste(model_obj$model, paste0("General =~ ", paste(factors, collapse = " + ")), sep = "\n")
  fit <- qv_cfa_fit_one(dat, syntax, final_items)
  if (inherits(fit, "error") || !inherits(fit, "lavaan") || !isTRUE(tryCatch(lavaan::lavInspect(fit, "converged"), error=function(e) FALSE))) {
    return(list(status = "NOT JUSTIFIED — USE SUBSCALES", fit = fit, fit_summary = data.frame(), loadings = data.frame(), syntax = syntax, reason = "Higher-order model did not converge."))
  }

  fitrow <- qv_cfa_extract_fit(fit, "Higher-order total-score structural check", length(final_items))
  pe <- tryCatch(lavaan::parameterEstimates(fit, standardized = TRUE), error=function(e) data.frame())
  ho <- pe[pe$op == "=~" & pe$lhs == "General", c("lhs","rhs","est","se","z","pvalue","std.lv","std.all"), drop=FALSE]
  if (nrow(ho)) {
    names(ho) <- c("Higher_Order_Factor","First_Order_Factor","Estimate","SE","z","p","Std_lv","Standardized_Loading")
    ho$Standardized_Loading <- round(as.numeric(ho$Standardized_Loading),4)
  }
  min_loading <- if (nrow(ho)) min(abs(ho$Standardized_Loading), na.rm=TRUE) else NA_real_
  assessment <- qv_cfa_model_assessment(fitrow)

  strong <- assessment == "SUPPORTED / STRONG DESCRIPTIVE FIT" && is.finite(min_loading) && min_loading >= .50
  acceptable <- assessment %in% c("SUPPORTED / STRONG DESCRIPTIVE FIT", "SUPPORTED WITH REVIEW") && is.finite(min_loading) && min_loading >= .40
  status <- if (strong) "PROVISIONALLY SUPPORTED" else if (acceptable) "REVIEW — SUBSCALES PRIMARY" else "NOT JUSTIFIED — USE SUBSCALES"
  reason <- paste0("Higher-order CFA assessment: ", assessment, "; minimum absolute second-order loading=", ifelse(is.finite(min_loading), round(min_loading,3), "NA"), ".")
  list(status=status, fit=fit, fit_summary=fitrow, loadings=ho, syntax=syntax, reason=reason)
}

qv_fs_alpha <- function(dat) {
  out <- tryCatch(suppressMessages(suppressWarnings(psych::alpha(dat, check.keys=FALSE, warnings=FALSE, delete=FALSE, use="pairwise"))), error=function(e) NULL)
  if (is.null(out)) return(list(raw=NA_real_, std=NA_real_, mean_r=NA_real_, item=data.frame()))
  item <- data.frame()
  if (!is.null(out$item.stats) && !is.null(out$alpha.drop)) {
    nms <- rownames(out$item.stats)
    item <- data.frame(
      Item = nms,
      Corrected_Item_Rest = if ("r.drop" %in% names(out$item.stats)) round(as.numeric(out$item.stats[nms,"r.drop"]),4) else NA_real_,
      Alpha_if_Deleted = if ("raw_alpha" %in% names(out$alpha.drop)) round(as.numeric(out$alpha.drop[nms,"raw_alpha"]),4) else NA_real_,
      stringsAsFactors=FALSE
    )
  }
  list(
    raw = as.numeric(out$total$raw_alpha),
    std = as.numeric(out$total$std.alpha),
    mean_r = as.numeric(out$total$average_r),
    item = item
  )
}

qv_fs_ordinal_alpha <- function(dat) {
  p <- tryCatch(suppressWarnings(psych::polychoric(dat, correct=.5)), error=function(e) NULL)
  if (is.null(p) || is.null(p$rho)) return(list(alpha=NA_real_, mean_r=NA_real_, matrix=NULL))
  R <- as.matrix(p$rho)
  k <- ncol(R)
  rr <- R[upper.tri(R)]
  rbar <- mean(rr[is.finite(rr)], na.rm=TRUE)
  a <- if (k >= 2L && is.finite(rbar)) k*rbar/(1+(k-1)*rbar) else NA_real_
  list(alpha=a, mean_r=rbar, matrix=R)
}

qv_fs_omega_onefactor <- function(dat, items) {
  model <- paste0("F =~ ", paste(items, collapse=" + "))
  fit <- qv_cfa_fit_one(dat, model, items)
  if (inherits(fit,"error") || !inherits(fit,"lavaan") || !isTRUE(tryCatch(lavaan::lavInspect(fit,"converged"), error=function(e) FALSE))) return(NA_real_)
  pe <- tryCatch(lavaan::parameterEstimates(fit, standardized=TRUE), error=function(e) data.frame())
  ld <- pe[pe$op=="=~" & pe$lhs=="F", "std.all", drop=TRUE]
  ld <- as.numeric(ld[is.finite(ld)])
  if (length(ld) < 2L) return(NA_real_)
  theta <- pmax(0, 1-ld^2)
  (sum(ld)^2)/(sum(ld)^2 + sum(theta))
}

qv_fs_cr_from_multifactor <- function(fit, factor_name, primary_items = NULL) {
  pe <- tryCatch(lavaan::parameterEstimates(fit, standardized=TRUE), error=function(e) data.frame())
  if (!nrow(pe)) return(NA_real_)
  z <- pe[pe$op=="=~" & pe$lhs==factor_name, c("rhs","std.all"), drop=FALSE]
  # Composite reliability for a scored subscale must correspond to the same
  # primary item set that defines that unit-weighted score. Researcher-specified
  # targeted secondary loadings remain part of the structural CFA estimation,
  # but they do not make an item a scored member of two subscales.
  if (!is.null(primary_items) && length(primary_items)) {
    z <- z[as.character(z$rhs) %in% as.character(primary_items), , drop=FALSE]
  }
  ld <- suppressWarnings(as.numeric(z$std.all))
  ld <- ld[is.finite(ld)]
  if (length(ld) < 2L) return(NA_real_)
  theta <- pmax(0, 1-ld^2)
  (sum(ld)^2)/(sum(ld)^2 + sum(theta))
}

qv_fs_score_domain <- function(dat, items, method="MEAN", min_prop=.80) {
  qv_score_items_with_eligibility(dat, items, method=method, min_prop=min_prop, scored_suffix=TRUE)
}


qv_run_final_scoring_reliability <- function() {
  if (is.null(QV$cfa_fit) || !inherits(QV$cfa_fit,"lavaan") || is.null(QV$cfa_retained_items) || !length(QV$cfa_retained_items)) {
    qv_log("CANNOT ANALYSE","Final scoring & reliability","Module 7 prerequisites","Final scoring could not start because the independent CFA results are unavailable.","Complete Module 6 before final scoring.")
    qv_set_module("Final scoring & internal consistency","CANNOT ANALYSE","Independent CFA unavailable.","")
    return(FALSE)
  }

  candidate <- qv_fs_final_candidate_items()
  final_items <- candidate$items
  if (length(final_items) < 4L) {
    qv_log("CANNOT ANALYSE","Final scoring & reliability","Final item set","The automatic teaching candidate contains too few retained items.","Review the development/CFA decision trail manually.")
    return(FALSE)
  }
  QV$final_items <- final_items
  QV$final_targeted_excluded <- candidate$targeted_excluded
  QV$final_decision_log <- qv_fs_build_decision_log(final_items, candidate$targeted_excluded)

  fit_obj <- qv_fs_fit_final_correlated(final_items)
  if (inherits(fit_obj$fit,"error") || !inherits(fit_obj$fit,"lavaan") || !isTRUE(tryCatch(lavaan::lavInspect(fit_obj$fit,"converged"),error=function(e) FALSE))) {
    qv_log("CANNOT ANALYSE","Final scoring & reliability","Final correlated CFA","The final candidate correlated-factor model could not be estimated.","Do not calculate final reliability until the final structural model is estimable.")
    return(FALSE)
  }
  QV$final_cfa_fit <- fit_obj$fit
  QV$final_cfa_model <- fit_obj$model
  QV$final_cfa_summary <- qv_cfa_extract_fit(fit_obj$fit,if (qv_is_revised_posthoc()) { if (length(fit_obj$model$map$Factor)==1L) "Provisional revised post-hoc one-factor diagnostic model" else "Provisional revised post-hoc correlated-factor diagnostic model" } else if (qv_adaptation_revised_phase()) { if (length(fit_obj$model$map$Factor)==1L) "Revised adaptation one-factor scoring model" else "Revised adaptation correlated-factor scoring model" } else if (qv_is_adaptation() && isTRUE(QV$adaptation_full_diagnostic_mode)) { if (length(fit_obj$model$map$Factor)==1L) "Provisional original one-factor diagnostic model" else "Provisional original correlated-factor diagnostic model" } else if (qv_is_adaptation()) { if (length(fit_obj$model$map$Factor)==1L) "Retained original one-factor scoring model" else "Retained original correlated-factor scoring model" } else { if (length(fit_obj$model$map$Factor)==1L) "Final candidate one-factor model" else "Final candidate correlated-factor model" },length(final_items))

  # Total-score logic is workflow-aware. In ADAPTATION, a new general/total score
  # must never be invented when the source instrument did not prespecify one.
  n_first_order <- if (!is.null(fit_obj$model$map) && nrow(fit_obj$model$map)) nrow(fit_obj$model$map) else 0L
  original_total_status <- toupper(trimws(qv_get_setting("Original_Total_Score_Status", "UNKNOWN")))
  if (qv_is_revised_posthoc() && n_first_order > 1L) {
    first_order_assessment <- qv_cfa_model_assessment(QV$final_cfa_summary)
    ho <- list(
      status = "NOT AUTHORIZED — PROVISIONAL SUBSCALES ONLY", fit = NULL, fit_summary = data.frame(),
      loadings = data.frame(), syntax = NA_character_,
      reason = paste0(
        "REVISED_POST_HOC does not authorize a new total score from the same dataset used for structural refinement. First-order post-hoc assessment: ",
        first_order_assessment,
        ". Provisional subscale diagnostics may be calculated, but a total score requires independent structural support and substantive justification."
      )
    )
  } else if (!qv_is_adaptation() && n_first_order > 1L) {
    first_order_assessment <- qv_cfa_model_assessment(QV$final_cfa_summary)
    ho <- list(
      status = "OPTIONAL — NOT RUN AUTOMATICALLY", fit = NULL, fit_summary = data.frame(),
      loadings = data.frame(), syntax = NA_character_,
      reason = paste0(
        "NEW workflow does not run higher-order CFA automatically. First-order structural assessment: ",
        first_order_assessment,
        ". A general-factor/total-score model should be considered only as a separate investigator-requested analysis after adequate first-order structural support."
      )
    )
  } else if (qv_is_adaptation() && n_first_order > 1L && original_total_status == "NO") {
    ho <- list(
      status = "NOT PART OF ORIGINAL SCORING — SUBSCALES ONLY", fit = NULL, fit_summary = data.frame(),
      loadings = data.frame(), syntax = NA_character_,
      reason = "The established source instrument explicitly does not define a total score. QuestionnaireValidator therefore retained the original subscale scoring structure and did not fit a new higher-order total-score model."
    )
  } else if (qv_is_adaptation() && n_first_order > 1L && original_total_status != "YES") {
    ho <- list(
      status = "NOT PRESPECIFIED — NO NEW TOTAL SCORE INFERRED", fit = NULL, fit_summary = data.frame(),
      loadings = data.frame(), syntax = NA_character_,
      reason = "The source instrument's total-score status was not prespecified as YES. In an adaptation workflow, QuestionnaireValidator does not infer or create a new total score from the adaptation data."
    )
  } else {
    ho <- qv_fs_higher_order_check(fit_obj, final_items)
  }
  QV$total_score_status <- ho$status
  QV$higher_order_fit <- ho$fit
  QV$higher_order_summary <- ho$fit_summary
  QV$higher_order_loadings <- ho$loadings
  QV$higher_order_syntax <- ho$syntax
  QV$higher_order_reason <- ho$reason
  QV$adaptation_original_total_score_status <- if (qv_is_adaptation()) original_total_status else NA_character_

  meta <- QV$items[match(final_items,as.character(QV$items$Item)),,drop=FALSE]
  if (qv_is_revised_posthoc()) {
    score_domain <- as.character(QV$revised_posthoc_map$Revised_Factor[match(final_items, QV$revised_posthoc_map$Item)])
  } else if (!qv_is_adaptation()) {
    efa_map <- QV$efa_primary_loadings
    pf <- as.character(efa_map$Primary_Factor[match(final_items, efa_map$Item)])
    nfac <- suppressWarnings(as.integer(sub("^F", "", pf)))
    score_domain <- ifelse(is.finite(nfac), paste0("Factor ", nfac), pf)
  } else if (qv_adaptation_revised_phase() && !is.null(QV$adaptation_revised_item_map) && nrow(QV$adaptation_revised_item_map)) {
    score_domain <- as.character(QV$adaptation_revised_item_map$Revised_Domain[match(final_items,QV$adaptation_revised_item_map$Item)])
  } else score_domain <- as.character(meta$Domain)
  domains <- unique(score_domain)
  domains <- domains[!is.na(domains) & nzchar(domains)]
  map_rows <- lapply(domains,function(d){
    its <- final_items[score_domain==d]
    data.frame(Domain=d,Factor=qv_cfa_safe_name(d),N_Items=length(its),Items=paste(its,collapse=", "),stringsAsFactors=FALSE)
  })
  QV$final_score_map <- do.call(rbind,map_rows)
  QV$unidimensional_scale <- is.data.frame(QV$final_score_map) && nrow(QV$final_score_map) == 1L
  QV$conditional_final_items <- qv_conditional_items(final_items)
  QV$conditional_scoring_design <- length(QV$conditional_final_items) > 0L
  if (QV$conditional_scoring_design) {
    QV$conditional_domains <- unique(as.character(QV$items$Domain[match(QV$conditional_final_items, as.character(QV$items$Item))]))
    QV$total_score_status_structural_only <- QV$total_score_status
    QV$total_score_status <- "NOT AUTOMATICALLY JUSTIFIED — CONDITIONAL DOMAIN PRESENT"
    QV$higher_order_reason <- paste0(QV$higher_order_reason, " A common total score was not authorized because at least one domain is structurally conditional and therefore not applicable to every participant.")
  } else {
    QV$conditional_domains <- character()
  }

  method <- if (qv_is_adaptation()) {
    toupper(qv_get_setting("Original_Scoring_Method", qv_get_setting("Final_Score_Method", qv_get_setting("Provisional_Score_Method","Mean"))))
  } else {
    toupper(qv_get_setting("Final_Score_Method", qv_get_setting("Provisional_Score_Method","Mean")))
  }
  if (qv_is_adaptation() && method == "OTHER") {
    qv_log("CANNOT ANALYSE","Final scoring & reliability","Original scoring method",
           "The source instrument uses an Original_Scoring_Method that is not automatically implemented.",
           "Specify MEAN or SUM only when that matches the source scoring manual; otherwise score manually and do not let the program invent a substitute scoring rule.",
           "Original_Scoring_Method=Other")
    qv_set_module("Final scoring & internal consistency","CANNOT ANALYSE","Original scoring method not automated.","ADAPTATION")
    return(FALSE)
  }
  if (!method %in% c("MEAN","SUM")) method <- "MEAN"
  min_prop <- qv_fs_setting_num("Minimum_Domain_Completion", qv_fs_setting_num("Minimum_Item_Completion",.80))
  min_prop <- min(max(min_prop,.50),1)
  transform100 <- toupper(qv_get_setting("Transform_Subscales_0_100","NO"))=="YES"
  total_mode <- toupper(qv_get_setting("Total_Score_Mode","AUTO"))

  # Reliability is estimated in the workflow-appropriate CFA sample. In REVISED_POST_HOC this is provisional diagnostic evidence from the same full dataset used for refinement.
  rel_rows <- list(); item_rows <- list()
  for (i in seq_len(nrow(QV$final_score_map))) {
    d <- QV$final_score_map$Domain[i]; f <- QV$final_score_map$Factor[i]
    its <- strsplit(QV$final_score_map$Items[i],", ",fixed=TRUE)[[1]]
    cols <- paste0(its,"__SCORED")
    elig_domain <- qv_joint_eligibility_mask(its, QV$cfa_sample)
    dd <- as.data.frame(QV$cfa_sample[elig_domain,cols,drop=FALSE]); names(dd)<-its; dd[]<-lapply(dd,qv_safe_numeric)
    a <- qv_fs_alpha(dd)
    continuous_mode <- identical(qv_response_mode(its), "CONTINUOUS")
    oa <- if (continuous_mode) list(alpha=NA_real_, mean_r=NA_real_, matrix=NULL) else qv_fs_ordinal_alpha(dd)
    # dev.315: alpha, ordinal alpha and omega come from the ONE shared definition
    # (00_cfa_shared.R) used by Guided CFA and Manual; complete cases throughout.
    rel <- qv_cfa_shared_construct_reliability(dd, ordinal=!continuous_mode,
      item_types=setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))[its])
    a$raw <- rel$alpha; a$std <- rel$standardized_alpha
    a$item <- qv_cfa_shared_item_diagnostics(dd)
    oa$alpha <- if (continuous_mode) NA_real_ else rel$ordinal_alpha
    om <- rel$omega
    cr <- qv_fs_cr_from_multifactor(QV$final_cfa_fit,f,its)
    vals <- c(a$raw, om, cr)
    review_hi <- any(is.finite(vals) & vals > .95)
    review_lo <- any(is.finite(vals) & vals < .70)
    assess <- if (review_hi) "REVIEW — VERY HIGH RELIABILITY / POSSIBLE REDUNDANCY" else if (review_lo) "REVIEW — ONE OR MORE COEFFICIENTS < .70" else "ADEQUATE / GOOD INTERNAL CONSISTENCY"
    rel_rows[[i]] <- data.frame(Domain=d,N_Items=length(its),CFA_Sample_N=nrow(dd),Eligibility_Population=ifelse(any(its %in% QV$conditional_final_items),"ELIGIBLE PARTICIPANTS ONLY","ALL PARTICIPANTS"),Cronbach_Alpha=round(a$raw,4),Standardized_Alpha=round(a$std,4),Ordinal_Alpha=round(oa$alpha,4),McDonalds_Omega=round(om,4),Omega_Latent_Response=round(rel$omega_latent,4),Reliability_N=rel$n_complete,Omega_Method=rel$omega_method,Composite_Reliability_CR=round(cr,4),Mean_Interitem_r_Pearson=round(a$mean_r,4),Mean_Interitem_r_Polychoric=round(oa$mean_r,4),Assessment=assess,stringsAsFactors=FALSE)
    if (nrow(a$item)) { a$item$Domain <- d; item_rows[[length(item_rows)+1L]] <- a$item }
  }
  QV$final_reliability <- do.call(rbind,rel_rows)
  QV$final_item_if_deleted <- if (length(item_rows)) do.call(rbind,item_rows) else data.frame()

  # Final unit-weighted scores are generated for the full participant dataset.
  scores <- data.frame(ID=QV$main_scored[[qv_get_setting("ID_Variable","ID")]],stringsAsFactors=FALSE)
  dist_rows <- list()
  for (i in seq_len(nrow(QV$final_score_map))) {
    d <- QV$final_score_map$Domain[i]; its <- strsplit(QV$final_score_map$Items[i],", ",fixed=TRUE)[[1]]
    ss <- qv_fs_score_domain(QV$main_scored,its,method,min_prop)
    nm <- paste0("Score_",qv_cfa_safe_name(d))
    scores[[nm]] <- round(ss$score,4)
    if (transform100) {
      mins <- suppressWarnings(as.numeric(QV$items$Min_Value[match(its,as.character(QV$items$Item))])); maxs <- suppressWarnings(as.numeric(QV$items$Max_Value[match(its,as.character(QV$items$Item))]))
      minv <- min(mins,na.rm=TRUE); maxv <- max(maxs,na.rm=TRUE)
      if (method=="MEAN" && is.finite(minv) && is.finite(maxv) && maxv>minv) scores[[paste0(nm,"_0_100")]] <- round(100*(ss$score-minv)/(maxv-minv),3)
    }
    x <- ss$score; vv <- x[is.finite(x)]
    n_app_people <- sum(ss$n_applicable > 0L)
    req_label <- if(length(unique(ss$required[ss$n_applicable>0L]))==1L) as.character(unique(ss$required[ss$n_applicable>0L])) else "Participant-specific based on applicable items"
    dist_rows[[length(dist_rows)+1L]] <- data.frame(Score=nm,Domain=d,N_Eligible=length(vv),N_Domain_Applicable=n_app_people,Percent_Eligible=round(100*length(vv)/length(x),2),Eligibility_Population=ifelse(any(its %in% QV$conditional_final_items),"ELIGIBLE PARTICIPANTS ONLY","ALL PARTICIPANTS"),Required_Items=req_label,Total_Items=length(its),Mean=round(mean(vv),3),SD=round(sd(vv),3),Median=round(median(vv),3),Q1=round(as.numeric(quantile(vv,.25)),3),Q3=round(as.numeric(quantile(vv,.75)),3),Min=round(min(vv),3),Max=round(max(vv),3),stringsAsFactors=FALSE)
  }

  # Total score is generated only when higher-order structure is provisionally supported AND AUTO permits it.
  # For multidimensional higher-order instruments the default is equal weighting of eligible subscale scores,
  # not item-weighting. All final subscales must themselves satisfy their completion rule.
  allow_total <- QV$total_score_status == "PROVISIONALLY SUPPORTED" && total_mode == "AUTO" && !isTRUE(QV$conditional_scoring_design) && !(qv_is_adaptation() && isTRUE(QV$adaptation_full_diagnostic_mode))
  total_weighting <- toupper(qv_get_setting("Total_Score_Weighting","EQUAL_DOMAINS"))
  if (!total_weighting %in% c("EQUAL_DOMAINS","ITEM_WEIGHTED")) total_weighting <- "EQUAL_DOMAINS"
  if (allow_total) {
    domain_score_cols <- paste0("Score_", vapply(QV$final_score_map$Domain, qv_cfa_safe_name, character(1)))
    if (total_weighting == "ITEM_WEIGHTED") {
      # Optional alternative retained for questionnaires whose scoring manual explicitly weights every item equally.
      ss <- qv_fs_score_domain(QV$main_scored,final_items,method,min_prop)
      all_domain_ok <- apply(as.data.frame(scores[,domain_score_cols,drop=FALSE]),1,function(z) all(is.finite(as.numeric(z))))
      total_vec <- ss$score
      total_vec[!all_domain_ok] <- NA_real_
      total_required_label <- paste0("All ",length(domain_score_cols)," subscales + ",ss$required,"/",length(final_items)," items")
    } else {
      dm <- as.data.frame(scores[,domain_score_cols,drop=FALSE]); dm[] <- lapply(dm,qv_safe_numeric)
      # Equal-domain weighting is defined on subscale means even if the user reports subscale sums.
      # This prevents a 7-item domain from receiving more total-score weight than a 6-item domain.
      if (method == "SUM") {
        for (jj in seq_len(ncol(dm))) dm[[jj]] <- dm[[jj]] / QV$final_score_map$N_Items[jj]
      }
      all_domain_ok <- apply(dm,1,function(z) all(is.finite(z)))
      total_vec <- rep(NA_real_,nrow(dm))
      total_vec[all_domain_ok] <- rowMeans(dm[all_domain_ok,,drop=FALSE])
      total_required_label <- paste0("All ",length(domain_score_cols)," eligible subscales; equal weight by subscale mean")
    }
    scores$Score_Total <- round(total_vec,4)
    x<-total_vec; vv<-x[is.finite(x)]
    dist_rows[[length(dist_rows)+1L]] <- data.frame(Score="Score_Total",Domain="Higher-order total",N_Eligible=length(vv),N_Domain_Applicable=length(vv),Percent_Eligible=round(100*length(vv)/length(x),2),Eligibility_Population="ALL PARTICIPANTS WITH ALL REQUIRED SUBSCALES",Required_Items=total_required_label,Total_Items=length(final_items),Mean=round(mean(vv),3),SD=round(sd(vv),3),Median=round(median(vv),3),Q1=round(as.numeric(quantile(vv,.25)),3),Q3=round(as.numeric(quantile(vv,.75)),3),Min=round(min(vv),3),Max=round(max(vv),3),stringsAsFactors=FALSE)
  }
  QV$final_scores <- scores
  QV$final_score_distributions <- do.call(rbind,dist_rows)

  QV$final_scoring_rules <- data.frame(
    Rule=c("Final scoring mode","Final retained items","Final excluded items",if(isTRUE(QV$unidimensional_scale)) "Final score structure" else "Final subscales","Score method","Minimum domain completion","0–100 transformation",if(isTRUE(QV$unidimensional_scale)) "Scale-score structural status" else "Total-score structural status","Total score generated","Total score weighting","Total score completeness rule"),
    Value=c(qv_get_setting("Final_Scoring_Mode","AUTO_TEACHING"),length(final_items),paste(setdiff(as.character(QV$items$Item[toupper(as.character(QV$items$Include))=="YES"]),final_items),collapse=", "),if(isTRUE(QV$unidimensional_scale)) "Unidimensional scale" else nrow(QV$final_score_map),method,paste0(round(100*min_prop,1),"%"),ifelse(transform100,"YES","NO"),QV$total_score_status,ifelse(allow_total,"YES","NO"),if(isTRUE(QV$unidimensional_scale)) "Not applicable — single scale score" else total_weighting,if(isTRUE(QV$unidimensional_scale)) "Uses the single scale's configured item-completion rule" else ifelse(allow_total,total_required_label,"Not applicable — total score not generated")),
    stringsAsFactors=FALSE
  )

  if (isTRUE(QV$conditional_scoring_design)) {
    QV$conditional_scoring_summary <- data.frame(
      Conditional_Items=paste(QV$conditional_final_items,collapse=", "),
      Conditional_Domains=paste(QV$conditional_domains,collapse=", "),
      Completion_Denominator="Participant-specific applicable items only",
      Common_Total_Score="NOT GENERATED AUTOMATICALLY",
      Reason="At least one final domain is structurally not applicable to some participants; scores for that domain are restricted to its eligible population.",
      stringsAsFactors=FALSE)
  } else QV$conditional_scoring_summary <- data.frame()

  if (qv_adaptation_revised_phase()) {
    QV$adaptation_original_scoring_retained <- FALSE
    QV$adaptation_revised_scoring_established <- TRUE
  } else if (qv_is_adaptation()) {
    QV$adaptation_original_scoring_retained <- !isTRUE(QV$adaptation_full_diagnostic_mode)
    QV$adaptation_revised_scoring_established <- FALSE
  }

  QV$final_scoring_summary <- data.frame(
    Metric=c("Final candidate items",if(isTRUE(QV$unidimensional_scale)) "Final score structure" else "Final subscales","Items excluded before primary CFA","Items excluded after targeted CFA sensitivity",if(isTRUE(QV$unidimensional_scale)) "Final one-factor CFA assessment" else "Final correlated CFA assessment",if(isTRUE(QV$unidimensional_scale)) "Scale-score status" else "Total-score status","Reliability sample","Automatic item deletion"),
    Value=c(length(final_items),if(isTRUE(QV$unidimensional_scale)) "Unidimensional scale" else nrow(QV$final_score_map),paste(setdiff(as.character(QV$items$Item[toupper(as.character(QV$items$Include))=="YES"]),as.character(QV$cfa_retained_items)),collapse=", "),paste(candidate$targeted_excluded,collapse=", "),qv_cfa_model_assessment(QV$final_cfa_summary),QV$total_score_status,paste0(QV$cfa_sample_label," (n=",nrow(QV$cfa_sample),")"),"None — final candidate follows transparent accumulated decision rules"),
    stringsAsFactors=FALSE
  )

  if (isTRUE(QV$conditional_scoring_design)) {
    qv_log("REVIEW","Final scoring & reliability","Conditional-domain scoring",
           paste0("Conditional scoring detected for domain(s): ",paste(QV$conditional_domains,collapse=", "),". Domain scores use participant-specific applicability denominators; a common total score was not generated automatically."),
           "Report conditional-domain scores only for eligible participants and state the eligible N. Define any alternative total-score rule substantively before use.")
  }

  if (isTRUE(QV$unidimensional_scale)) {

    qv_log("PASS","Final scoring & reliability","Unidimensional scale score","The final first-order CFA supports one latent factor; the unit-weighted scale score is therefore interpreted directly without a higher-order CFA.","Use the single scale score according to the configured mean/sum and completion rule.",QV$higher_order_reason)
  } else if (QV$total_score_status != "PROVISIONALLY SUPPORTED") {
    qv_log("REVIEW","Final scoring & reliability","Total score","A unit-weighted total score was not automatically authorized by the higher-order structural check.","Use the validated subscales as the primary scores; treat a total score only as exploratory unless stronger general-factor evidence is obtained.",QV$higher_order_reason)
  }
  if (any(grepl("REVIEW",QV$final_reliability$Assessment))) {
    qv_log("REVIEW","Final scoring & reliability","Internal consistency","At least one final subscale has an internal-consistency coefficient requiring review.","Inspect the reliability table and item-if-deleted diagnostics; do not remove items solely to maximize reliability.")
  }

  if (qv_is_adaptation() && isTRUE(QV$adaptation_full_diagnostic_mode)) {
    QV$final_structure_status <- "PROVISIONAL DIAGNOSTIC — ORIGINAL STRUCTURE NOT ADEQUATELY SUPPORTED"
    qv_log("REVIEW","Final scoring & reliability","Provisional adaptation diagnostics",
           "Reliability and score diagnostics were calculated for the prespecified original structure even though its CFA fit requires review.",
           "Use alpha/ordinal alpha/omega/CR/score distributions as diagnostic evidence only. Do not describe this as a validated final scoring structure unless structural support is established.")
    qv_set_module("Final scoring & internal consistency","REVIEW",
                  "Internal-consistency and score diagnostics calculated on the prespecified original structure; interpretation is provisional because structural validity was not adequately supported.",
                  if (isTRUE(QV$unidimensional_scale)) paste0("items=",length(final_items),"; diagnostic scale=1") else paste0("items=",length(final_items),"; diagnostic subscales=",nrow(QV$final_score_map)))
  } else if (qv_is_revised_posthoc()) {
    QV$final_structure_status <- if(length(QV$revised_posthoc_status)) QV$revised_posthoc_status else "PROVISIONAL REVISED POST-HOC STRUCTURE"
    qv_set_module("Final scoring & internal consistency","REVIEW",
                  "Reliability and scoring diagnostics were calculated for the researcher-specified revised post-hoc structure. These diagnostics remain provisional because the model was informed by prior analyses of the same overall dataset.",
                  paste0("items=",length(final_items),"; revised factors=",nrow(QV$final_score_map),"; independent confirmation required"))
  } else if (!qv_is_adaptation() && !is.null(QV$cfa_fit_summary) && nrow(QV$cfa_fit_summary) &&
             !qv_cfa_model_assessment(QV$cfa_fit_summary) %in% c("SUPPORTED / STRONG DESCRIPTIVE FIT","SUPPORTED WITH REVIEW")) {
    QV$final_structure_status <- "CANDIDATE ONLY — INDEPENDENT CFA REQUIRES REVIEW"
    qv_set_module("Final scoring & internal consistency","REVIEW",
                  "Reliability and score diagnostics calculated for the EFA-derived candidate structure; it is not a final scoring structure because independent CFA requires review.",
                  paste0("items=",length(final_items),"; candidate factors=",nrow(QV$final_score_map)))
  } else {
    QV$final_structure_status <- "ESTABLISHED FOR CURRENT WORKFLOW"
    qv_set_module("Final scoring & internal consistency","AVAILABLE",paste0("Scoring structure supported for the current workflow; ",if(isTRUE(QV$unidimensional_scale)) "scale-score" else "total-score"," status: ",QV$total_score_status,"."),if (isTRUE(QV$unidimensional_scale)) paste0("items=",length(final_items),"; unidimensional scale=1") else paste0("items=",length(final_items),"; factors=",nrow(QV$final_score_map)))
  }
  TRUE
}
