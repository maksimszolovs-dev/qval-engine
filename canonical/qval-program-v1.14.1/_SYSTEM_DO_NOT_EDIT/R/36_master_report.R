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
# QuestionnaireValidator v1.6.1 - Master reporting data assembly
# ==============================================================================

qv_master_first <- function(x, default = NA_character_) {
  if (is.null(x) || !length(x)) return(default)
  y <- as.character(x[1]); if (is.na(y) || !nzchar(y)) default else y
}

qv_master_metric <- function(df, metric, default = NA_character_) {
  if (is.null(df) || !is.data.frame(df) || !nrow(df) || !all(c("Metric","Value") %in% names(df))) return(default)
  z <- df$Value[as.character(df$Metric) == metric]
  qv_master_first(z, default)
}


qv_master_is_unidimensional <- function() {
  !is.null(QV$final_score_map) && is.data.frame(QV$final_score_map) && nrow(QV$final_score_map) == 1L
}

qv_master_decision_table <- function() {
  mi_txt <- if (!is.null(QV$mi_summary) && nrow(QV$mi_summary) && all(c("Group_Variable","Overall_Decision") %in% names(QV$mi_summary))) {
    paste(paste0(QV$mi_summary$Group_Variable, ": ", QV$mi_summary$Overall_Decision), collapse = "; ")
  } else qv_master_first(QV$mi_decision, "Not available")
  dif_txt <- if (!is.null(QV$dif_summary) && nrow(QV$dif_summary) && all(c("Group_Variable","Overall_Decision") %in% names(QV$dif_summary))) {
    paste(paste0(QV$dif_summary$Group_Variable, ": ", QV$dif_summary$Overall_Decision), collapse = "; ")
  } else qv_master_first(QV$dif_decision, "Not available")
  excluded <- if (!is.null(QV$final_decision_log) && nrow(QV$final_decision_log) && all(c("Item","Final_Status") %in% names(QV$final_decision_log))) {
    x <- QV$final_decision_log$Item[grepl("EXCLUDED", QV$final_decision_log$Final_Status, ignore.case=TRUE)]
    if (length(x)) paste(x, collapse=", ") else "None"
  } else "Not available"
  out <- data.frame(
    Stage = c(
      "Input/data quality", "Item analysis", "Factorability", "Exploratory factor analysis",
      if(qv_is_adaptation()) "Item reduction / refined EFA" else "EFA-to-CFA hand-off", "Independent CFA", "Final scoring / reliability",
      "Construct validity", "Criterion validity", "Known-groups validity", "Test-retest / agreement",
      "Measurement invariance", "Differential item functioning", "Longitudinal responsiveness", "Interpretability"
    ),
    Decision = c(
      ifelse(qv_core_blocked(), qv_blocking_input_status(), ifelse(any(QV$issues$Severity %in% c("REVIEW","CANNOT ANALYSE")), "READY WITH REVIEW ITEMS", "READY")),
      qv_master_metric(QV$item_analysis_summary, "Items with CITC < .30", "Completed"),
      qv_master_first(QV$factorability_decision, "Not available"),
      qv_master_first(QV$efa_decision, "Not available"),
      qv_master_first(QV$item_reduction_decision, "Not available"),
      qv_master_first(QV$cfa_decision, "Not available"),
      if(qv_master_is_unidimensional()) paste0(length(QV$final_items), " retained items; unidimensional scale score: ", qv_master_first(QV$total_score_status, "not evaluated")) else paste0(length(QV$final_items), " retained items; total score: ", qv_master_first(QV$total_score_status, "not evaluated")),
      qv_master_first(QV$construct_decision, "Not available"),
      qv_master_first(QV$criterion_decision, "Not available"),
      qv_master_first(QV$known_groups_decision, "Not available"),
      qv_master_first(QV$test_retest_decision, "Not available"),
      mi_txt, dif_txt,
      qv_master_first(QV$responsiveness_decision, "Not available"),
      qv_master_first(QV$interpretability_decision, "Not available")
    ),
    Key_Evidence = c(
      paste0("N=", nrow(QV$main_raw), "; final data-quality review signals retained in module reports"),
      if (!is.null(QV$item_recommendations) && nrow(QV$item_recommendations)) paste0(sum(grepl("REVIEW", QV$item_recommendations$Recommendation, ignore.case=TRUE), na.rm=TRUE), " item-level review signals") else "Item diagnostics completed",
      if (!is.null(QV$factorability_summary) && nrow(QV$factorability_summary)) paste(QV$factorability_summary$Metric, QV$factorability_summary$Value, collapse="; ") else "KMO/Bartlett/matrix diagnostics completed",
      paste0("Parallel analysis suggestion=", qv_master_first(QV$efa_parallel_n, "NA"), "; candidate solutions compared"),
      if(qv_is_adaptation()) paste0("Preferred scenario=", qv_master_first(QV$item_reduction_preferred_scenario, "NA"), "; exclusions tested analytically, not deleted from source data") else "No automatic item reduction; all items forwarded using primary EFA factor assignments",
      if (!is.null(QV$cfa_fit_summary) && nrow(QV$cfa_fit_summary)) paste0("CFI=", sprintf("%.3f", QV$cfa_fit_summary$CFI[1]), "; RMSEA=", sprintf("%.3f", QV$cfa_fit_summary$RMSEA[1]), "; SRMR=", sprintf("%.3f", QV$cfa_fit_summary$SRMR[1])) else "Independent CFA completed",
      paste0("Excluded after development: ", excluded),
      if (!is.null(QV$construct_ave_cr) && nrow(QV$construct_ave_cr)) if(qv_master_is_unidimensional()) paste0("AVE=",sprintf("%.3f",QV$construct_ave_cr$AVE[1]),"; HTMT/Fornell-Larcker not applicable to one factor") else paste0("AVE range ", sprintf("%.3f", min(QV$construct_ave_cr$AVE, na.rm=TRUE)), "-", sprintf("%.3f", max(QV$construct_ave_cr$AVE, na.rm=TRUE)), "; HTMT evaluated") else "Hypothesis-driven construct validity completed",
      if (!is.null(QV$criterion_results) && nrow(QV$criterion_results)) paste0(sum(QV$criterion_results$Hypothesis_Result=="SUPPORTED",na.rm=TRUE), "/", sum(QV$criterion_results$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED")), " confirmatory hypotheses supported") else "Criterion module unavailable",
      if (!is.null(QV$known_groups_results) && nrow(QV$known_groups_results)) paste0(sum(QV$known_groups_results$Hypothesis_Result=="SUPPORTED", na.rm=TRUE), "/", nrow(QV$known_groups_results), " hypotheses supported") else "Known-groups module unavailable",
      if (!is.null(QV$test_retest_reliability) && nrow(QV$test_retest_reliability)) paste0("ICC range ", sprintf("%.2f", min(QV$test_retest_reliability$ICC, na.rm=TRUE)), "-", sprintf("%.2f", max(QV$test_retest_reliability$ICC, na.rm=TRUE))) else "Test-retest reliability unavailable",
      mi_txt, dif_txt,
      if (!is.null(QV$responsiveness_mic) && nrow(QV$responsiveness_mic)) paste0(sum(QV$responsiveness_mic$Responsiveness_Assessment=="SUPPORTED", na.rm=TRUE), "/", nrow(QV$responsiveness_mic), " scores met primary responsiveness rule") else "Longitudinal responsiveness summary unavailable",
      "Empirical percentiles and invariant-group descriptive reference values; no normative or clinical labels generated"
    ),
    stringsAsFactors = FALSE
  )
  if (exists("qv_master_factor_distinctness_review", mode="function") && isTRUE(qv_master_factor_distinctness_review())) {
    cix0 <- match("Independent CFA", out$Stage)
    if (is.finite(cix0)) out$Key_Evidence[cix0] <- paste0(out$Key_Evidence[cix0], "; FACTOR DISTINCTNESS REQUIRES REVIEW: latent factor correlation >= .85; no automatic factor merging")
  }
  cix_rc <- match("Independent CFA", out$Stage)
  if(is.finite(cix_rc)) {
    nrc <- if(!is.null(QV$cfa_residual_covariance_review) && is.data.frame(QV$cfa_residual_covariance_review)) nrow(QV$cfa_residual_covariance_review) else 0L
    nap <- if(!is.null(QV$cfa_applied_residual_covariances) && is.data.frame(QV$cfa_applied_residual_covariances)) nrow(QV$cfa_applied_residual_covariances) else 0L
    ncl <- if(!is.null(QV$cfa_applied_targeted_cross_loadings) && is.data.frame(QV$cfa_applied_targeted_cross_loadings)) nrow(QV$cfa_applied_targeted_cross_loadings) else 0L
    out$Key_Evidence[cix_rc] <- paste0(out$Key_Evidence[cix_rc],"; documented residual covariances applied=",nap,"; targeted cross-loadings applied=",ncl,"; data-suggested residual-covariance review pairs=",nrc)
    if(isTRUE(QV$cfa_posthoc_residual_refinement)) out$Decision[cix_rc] <- paste0(out$Decision[cix_rc],"; POST-HOC LOCAL MODEL REFINEMENT — RECONFIRMATION RECOMMENDED")
  }
  if (qv_is_adaptation() && !qv_core_blocked()) {
    revised_path <- isTRUE(QV$adaptation_revised_scoring_established) || qv_adaptation_revised_phase()
    cix <- match("Independent CFA", out$Stage)
    if (revised_path) {
      if (is.finite(cix)) {
        out$Stage[cix] <- "Revised-model independent CFA"
        out$Key_Evidence[cix] <- if (!is.null(QV$cfa_fit_summary) && nrow(QV$cfa_fit_summary)) paste0("Redeveloped candidate; CFI=",sprintf("%.3f",QV$cfa_fit_summary$CFI[1]),"; RMSEA=",sprintf("%.3f",QV$cfa_fit_summary$RMSEA[1]),"; SRMR=",sprintf("%.3f",QV$cfa_fit_summary$SRMR[1])) else "Revised candidate independently evaluated"
      }
      os <- QV$adaptation_original_cfa_fit_summary
      orow <- data.frame(Stage="Original-model CFA", Decision=qv_master_first(QV$adaptation_original_cfa_decision,"MODEL REQUIRES REVIEW"), Key_Evidence=if(!is.null(os)&&nrow(os)) paste0("01_ITEMS Domain model; CFI=",sprintf("%.3f",os$CFI[1]),"; RMSEA=",sprintf("%.3f",os$RMSEA[1]),"; SRMR=",sprintf("%.3f",os$SRMR[1])) else "Original model evaluated in development subset", stringsAsFactors=FALSE)
      drow <- data.frame(Stage="Structural diagnostic review", Decision=qv_master_first(QV$adaptation_redevelopment_decision,"Completed"), Key_Evidence=qv_master_first(QV$adaptation_diagnostic_reason,"Structural redevelopment authorized after diagnostic review."), stringsAsFactors=FALSE)
      out <- rbind(out[1:2,,drop=FALSE], orow, drow, out[3:nrow(out),,drop=FALSE])
    } else {
      ix <- match(c("Factorability","Exploratory factor analysis",if(qv_is_adaptation()) "Item reduction / refined EFA" else "EFA-to-CFA hand-off"), out$Stage)
      ix <- ix[is.finite(ix)]
      out$Decision[ix] <- "NOT RUN — ADAPTATION CONFIRM-FIRST"
      out$Key_Evidence[ix] <- "The established original measurement model was evaluated by CFA before any exploratory redevelopment."
      if (is.finite(cix)) {
        out$Stage[cix] <- "Original-model CFA"
        out$Key_Evidence[cix] <- if (!is.null(QV$cfa_fit_summary) && nrow(QV$cfa_fit_summary)) paste0("01_ITEMS Domain model; CFI=",sprintf("%.3f",QV$cfa_fit_summary$CFI[1]),"; RMSEA=",sprintf("%.3f",QV$cfa_fit_summary$RMSEA[1]),"; SRMR=",sprintf("%.3f",QV$cfa_fit_summary$SRMR[1])) else "Prespecified original model evaluated first"
      }
      if (!is.null(QV$adaptation_diagnostic_summary) && nrow(QV$adaptation_diagnostic_summary)) {
        drow <- data.frame(Stage="Structural diagnostic review", Decision=qv_master_first(QV$adaptation_redevelopment_decision,"Completed"), Key_Evidence=qv_master_first(QV$adaptation_diagnostic_reason,"Original-model misfit localized without automatic model modification."), stringsAsFactors=FALSE)
        if (is.finite(cix) && cix < nrow(out)) out <- rbind(out[seq_len(cix),,drop=FALSE], drow, out[(cix+1L):nrow(out),,drop=FALSE]) else out <- rbind(out,drow)
      }
    }
  }
  if (qv_core_blocked()) {
    out$Decision[-1] <- "NOT RUN — CORE INPUT BLOCKED"
    out$Key_Evidence[-1] <- "No psychometric result available because input validation blocked the core analysis."
  }
  out
}

qv_master_core_metrics <- function() {
  out <- list()
  add <- function(section, df) if (!is.null(df) && is.data.frame(df) && nrow(df)) data.frame(Section=section, df, check.names=FALSE, stringsAsFactors=FALSE) else NULL
  if (qv_is_adaptation()) {
    if (isTRUE(QV$adaptation_revised_scoring_established) || qv_adaptation_revised_phase()) {
      out[[1]] <- add("Original-model CFA", QV$adaptation_original_cfa_fit_summary)
      out[[2]] <- add("Revised-model independent CFA", QV$cfa_fit_summary)
      out[[3]] <- add("Revised final CFA", QV$final_cfa_summary)
    } else out[[1]] <- add("Original-model CFA", QV$cfa_fit_summary)
    if (!qv_master_is_unidimensional() && toupper(qv_get_setting("Original_Total_Score_Status","UNKNOWN")) == "YES") out[[4]] <- add("Prespecified total-score structural check", QV$higher_order_summary)
  } else {
    out[[1]] <- add("Independent CFA", QV$cfa_fit_summary)
    out[[2]] <- add("Final CFA", QV$final_cfa_summary)
    if(qv_is_adaptation() && !qv_master_is_unidimensional()) out[[3]] <- add("Higher-order CFA", QV$higher_order_summary)
  }
  keep <- out[!vapply(out,is.null,logical(1))]
  if(!length(keep)) return(data.frame())
  do.call(rbind, keep)
}

qv_master_validity_table <- function() {
  rows <- list(); k <- 0L
  if (!is.null(QV$construct_external) && nrow(QV$construct_external)) {k<-k+1; rows[[k]]<-data.frame(Block="Construct validity - external hypotheses",QV$construct_external,check.names=FALSE)}
  if (!is.null(QV$construct_ave_cr) && nrow(QV$construct_ave_cr)) {k<-k+1; rows[[k]]<-data.frame(Block="Construct validity - AVE/CR",QV$construct_ave_cr,check.names=FALSE)}
  if (!is.null(QV$criterion_results) && nrow(QV$criterion_results)) {k<-k+1; rows[[k]]<-data.frame(Block="Criterion validity",QV$criterion_results,check.names=FALSE)}
  if (!is.null(QV$known_groups_results) && nrow(QV$known_groups_results)) {k<-k+1; rows[[k]]<-data.frame(Block="Known-groups validity",QV$known_groups_results,check.names=FALSE)}
  if (!length(rows)) return(data.frame(Message="Validity outputs unavailable."))
  # Different schemas cannot be row-bound safely: return compact decision summary instead.
  data.frame(
    Validity_Block=c("Construct validity","Criterion validity","Known-groups validity"),
    Decision=c(qv_master_first(QV$construct_decision,"Not available"),qv_master_first(QV$criterion_decision,"Not available"),qv_master_first(QV$known_groups_decision,"Not available")),
    Detail=c(
      if(!is.null(QV$construct_external)&&nrow(QV$construct_external)) paste0(sum(QV$construct_external$Hypothesis_Result=="SUPPORTED",na.rm=TRUE),"/",nrow(QV$construct_external)," external hypotheses supported") else "Not available",
      if(!is.null(QV$criterion_results)&&nrow(QV$criterion_results))paste0(sum(QV$criterion_results$Hypothesis_Result=="SUPPORTED",na.rm=TRUE),"/",sum(QV$criterion_results$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED"))," confirmatory hypotheses supported") else "Not available",
      if(!is.null(QV$known_groups_results)&&nrow(QV$known_groups_results)) paste0(sum(QV$known_groups_results$Hypothesis_Result=="SUPPORTED",na.rm=TRUE),"/",nrow(QV$known_groups_results)," hypotheses supported") else "Not available"
    ), stringsAsFactors=FALSE)
}

qv_master_build <- function() {
  QV$master_decisions <- qv_master_decision_table()
  QV$master_core_metrics <- qv_master_core_metrics()
  QV$master_validity <- qv_master_validity_table()
  QV$master_summary <- data.frame(
    Metric=c("Study","Instrument","Participants in main dataset","Initial included items","Final retained items","Final score structure","Scale/total score status","Independent CFA decision","Construct validity","Criterion validity","Known-groups validity","Test-retest reliability","Measurement invariance","DIF","Longitudinal responsiveness","Interpretability"),
    Value=c(
      qv_get_setting("Study_Name","Questionnaire validation study"),
      qv_get_setting("Instrument_Name",qv_get_setting("Instrument_Acronym","Questionnaire")),
      nrow(QV$main_raw),
      if(!is.null(QV$items)&&nrow(QV$items))sum(toupper(as.character(QV$items$Include))=="YES",na.rm=TRUE) else NA,
      length(QV$final_items),
      if(qv_master_is_unidimensional()) "Unidimensional scale" else if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)) paste0(nrow(QV$final_score_map)," subscales") else NA,
      qv_master_first(QV$total_score_status,"Not evaluated"), qv_master_first(QV$cfa_decision,"Not available"),
      qv_master_first(QV$construct_decision,"Not available"), qv_master_first(QV$criterion_decision,"Not available"),
      qv_master_first(QV$known_groups_decision,"Not available"), qv_master_first(QV$test_retest_decision,"Not available"),
      qv_master_first(QV$mi_decision,"Not available"), qv_master_first(QV$dif_decision,"Not available"),
      qv_master_first(QV$responsiveness_decision,"Not available"), qv_master_first(QV$interpretability_decision,"Not available")
    ), stringsAsFactors=FALSE)
  qv_set_module("Master final report", "AVAILABLE", "Master reporting layer assembled from completed module objects; no statistics were recalculated.", paste0("final items=",length(QV$final_items)))
  TRUE
}

# ==============================================================================
# QuestionnaireValidator v1.7.4 - upstream-gate-aware Master reporting
# ============================================================================== 

qv_master_module_row <- function(module) {
  if (is.null(QV$modules) || !is.data.frame(QV$modules) || !nrow(QV$modules)) return(data.frame())
  z <- QV$modules[QV$modules$Module == module, , drop = FALSE]
  if (nrow(z)) z[nrow(z), , drop = FALSE] else data.frame()
}

qv_master_module_status <- function(module, default = "NOT RUN") {
  z <- qv_master_module_row(module)
  if (!nrow(z)) return(default)
  qv_master_first(z$Status, default)
}

qv_master_module_reason <- function(module, default = "") {
  z <- qv_master_module_row(module)
  if (!nrow(z)) return(default)
  qv_master_first(z$Reason, default)
}

qv_master_cfa_spec_blocker_text <- function() {
  if (is.null(QV$issues) || !is.data.frame(QV$issues) || !nrow(QV$issues)) return("")
  z <- QV$issues[QV$issues$Severity == "CANNOT ANALYSE" & QV$issues$Module == "CFA specification", , drop = FALSE]
  if (!nrow(z)) return("")
  parts <- vapply(seq_len(nrow(z)), function(i) {
    chk <- qv_master_first(z$Check[i], "Residual covariance specification")
    msg <- qv_master_first(z$Message[i], "Invalid residual-covariance specification.")
    paste0(chk, ": ", msg)
  }, character(1))
  paste(unique(parts), collapse = " | " )
}

qv_master_structural_input_blocker_text <- function() {
  if (is.null(QV$issues) || !is.data.frame(QV$issues) || !nrow(QV$issues)) return("")
  z <- QV$issues[QV$issues$Severity == "CANNOT ANALYSE" & QV$issues$Module == "Structural analyses", , drop = FALSE]
  if (!nrow(z)) return("")
  parts <- vapply(seq_len(nrow(z)), function(i) {
    chk <- qv_master_first(z$Check[i], "Structural-sample specification")
    msg <- qv_master_first(z$Message[i], "Invalid structural-sample specification.")
    detail <- qv_master_first(z$Details[i], "")
    paste0(chk, ": ", msg, if (nzchar(detail)) paste0(" ", detail) else "")
  }, character(1))
  paste(unique(parts), collapse = " | " )
}

qv_master_input_status <- function() {
  if (qv_core_blocked()) return(qv_blocking_input_status())
  core_modules <- c("Workbook", "Setup", "Item metadata", "Main data", "Optional modules")
  has_review <- !is.null(QV$issues) && nrow(QV$issues) && any(
    QV$issues$Severity == "REVIEW" & QV$issues$Module %in% core_modules
  )
  if (has_review) "READY WITH REVIEW ITEMS" else "READY"
}

qv_master_stop_info <- function() {
  if (qv_core_blocked()) {
    reason <- if (qv_cfa_spec_blocked()) {
      detail <- qv_master_cfa_spec_blocker_text()
      if (nzchar(detail))
        paste0("Input validation identified an invalid advanced-CFA residual-covariance specification: ", detail, " Correct the specification before CFA can start.")
      else
        "Input validation identified an invalid advanced-CFA residual-covariance specification. Correct it before CFA can start."
    } else {
      structural_detail <- qv_master_structural_input_blocker_text()
      if (nzchar(structural_detail))
        paste0("Input validation identified a blocking structural-sample specification problem: ", structural_detail, " Correct 03_EFA_CFA_SAMPLES (or choose AUTO_SPLIT) and rerun.")
      else
        "Core workbook/setup/item/main-data validation identified blocking problems."
    }
    return(list(code="INPUT BLOCKED", rank=0L, reason=reason))
  }

  fa_status <- qv_master_module_status("Factorability", "NOT RUN")
  fa_dec <- qv_master_first(QV$factorability_decision, "")
  if (identical(toupper(fa_status), "CANNOT ANALYSE") || identical(toupper(fa_dec), "CANNOT ANALYSE")) {
    return(list(code="FACTORABILITY BLOCKED", rank=3L,
                reason="Factorability diagnostics did not support proceeding to exploratory factor analysis."))
  }

  efa_status <- qv_master_module_status("Exploratory factor analysis", "NOT RUN")
  if (identical(toupper(efa_status), "CANNOT ANALYSE")) {
    return(list(code="EFA FAILED", rank=4L,
                reason=qv_master_module_reason("Exploratory factor analysis", "Exploratory factor analysis could not be estimated defensibly.")))
  }

  ir_status <- qv_master_module_status("Item reduction & refined EFA", "NOT RUN")
  if (identical(toupper(ir_status), "CANNOT ANALYSE")) {
    return(list(code="EFA REFINEMENT FAILED", rank=5L,
                reason=qv_master_module_reason("Item reduction & refined EFA", "The refined-EFA/item-reduction stage could not be completed.")))
  }

  cfa_status <- qv_master_module_status("Confirmatory factor analysis", "NOT RUN")
  if (identical(toupper(cfa_status), "CANNOT ANALYSE")) {
    cfa_reason <- qv_master_module_reason("Confirmatory factor analysis", "Independent confirmatory factor analysis could not be completed.")
    if (isTRUE(QV$cfa_mixed_indicator_block)) {
      return(list(code="MIXED-INDICATOR CFA NOT AUTOMATED", rank=6L, reason=cfa_reason))
    }
    if (isTRUE(QV$cfa_not_feasible) || grepl("NOT FEASIBLE|NOT ELIGIBLE|FEASIBILITY", toupper(qv_master_first(QV$cfa_decision, "")))) {
      return(list(code="CFA NOT FEASIBLE", rank=6L, reason=cfa_reason))
    }
    return(list(code="CFA FAILED", rank=6L, reason=cfa_reason))
  }

  if (qv_is_adaptation() && isTRUE(QV$adaptation_original_model) && !isTRUE(QV$adaptation_original_model_supported) && !isTRUE(QV$adaptation_revised_model_supported) && !isTRUE(QV$adaptation_full_diagnostic_mode)) {
    d <- qv_master_first(QV$adaptation_redevelopment_decision, "")
    r <- qv_master_first(QV$adaptation_diagnostic_reason, "The prespecified original model was not adequately supported for direct downstream scoring.")
    if (grepl("NOT AUTHORIZED", d, fixed=TRUE)) return(list(code="ORIGINAL MODEL NOT SUPPORTED — REDEVELOPMENT NOT AUTHORIZED", rank=6L, reason=r))
    if (grepl("AUTHORIZED", d, fixed=TRUE) && isTRUE(QV$adaptation_redevelopment_authorized)) return(list(code="REVISED CFA NOT YET SUPPORTED — SCORING NOT ESTABLISHED", rank=6L, reason=r))
    if (grepl("HUMAN DECISION REQUIRED", d, fixed=TRUE)) return(list(code="EXPLORATORY REDEVELOPMENT ELIGIBLE — HUMAN DECISION REQUIRED", rank=6L, reason=r))
    if (grepl("RESOLVE DATA / ESTIMATION", d, fixed=TRUE)) return(list(code="ORIGINAL MODEL NOT SUPPORTED — RESOLVE DATA / ESTIMATION FIRST", rank=6L, reason=r))
    if (grepl("NOT JUSTIFIED", d, fixed=TRUE)) return(list(code="ORIGINAL MODEL NOT SUPPORTED — REDEVELOPMENT NOT JUSTIFIED", rank=6L, reason=r))
    return(list(code="ORIGINAL MODEL NOT SUPPORTED — DIAGNOSTIC REVIEW", rank=6L, reason=r))
  }

  fs_status <- qv_master_module_status("Final scoring & internal consistency", "NOT RUN")
  if (identical(toupper(fs_status), "CANNOT ANALYSE") ||
      (cfa_status %in% c("AVAILABLE","COMPLETED") && !length(QV$final_items))) {
    return(list(code="SCORING NOT ESTABLISHED", rank=7L,
                reason=qv_master_module_reason("Final scoring & internal consistency", "A defensible final scoring structure was not established.")))
  }

  list(code="COMPLETE", rank=99L, reason="The core structural/scoring pipeline completed.")
}

qv_master_factorability_evidence <- function() {
  if (is.null(QV$factorability_summary) || !nrow(QV$factorability_summary)) return("Factorability diagnostics were unavailable.")
  block <- qv_master_metric(QV$factorability_summary, "Blocking reason", NA_character_)
  if (!is.na(block) && nzchar(block)) return(block)
  kmo <- suppressWarnings(as.numeric(qv_master_metric(QV$factorability_summary, "Overall KMO", NA_character_)))
  kmo_source <- qv_master_metric(QV$factorability_summary, "Decision KMO source", NA_character_)
  low <- suppressWarnings(as.numeric(qv_master_metric(QV$factorability_summary, "Items with MSA < .50", NA_character_)))
  nitems <- suppressWarnings(as.numeric(qv_master_metric(QV$factorability_summary, "Included items", NA_character_)))
  bp <- suppressWarnings(as.numeric(qv_master_metric(QV$factorability_summary, "Bartlett p-value", NA_character_)))
  bchi <- suppressWarnings(as.numeric(qv_master_metric(QV$factorability_summary, "Bartlett chi-square", NA_character_)))
  bdf <- suppressWarnings(as.numeric(qv_master_metric(QV$factorability_summary, "Bartlett df", NA_character_)))
  parts <- character()
  if (is.finite(kmo)) parts <- c(parts, paste0("decision KMO=", sprintf("%.3f", kmo), if (!is.na(kmo_source) && nzchar(kmo_source)) paste0(" [", kmo_source, "]") else ""))
  if (is.finite(low) && is.finite(nitems)) parts <- c(parts, paste0(as.integer(low), "/", as.integer(nitems), " items with MSA<.50"))
  if (is.finite(bchi) && is.finite(bdf) && is.finite(bp)) parts <- c(parts, paste0("Bartlett chi-square(", as.integer(bdf), ")=", sprintf("%.2f", bchi), ", p=", format.pval(bp, digits=3, eps=.001)))
  if (!length(parts)) "Factorability diagnostics did not support EFA." else paste(parts, collapse="; ")
}

qv_master_stage_rank <- function(stage) {
  ranks <- c(
    "Input/data quality"=1L, "Item analysis"=2L, "Factorability"=3L,
    "Exploratory factor analysis"=4L, if(qv_is_adaptation()) "Item reduction / refined EFA" else "EFA-to-CFA hand-off"=5L,
    "Independent CFA"=6L, "Final scoring / reliability"=7L,
    "Construct validity"=8L, "Criterion validity"=9L, "Known-groups validity"=9L,
    "Test-retest / agreement"=10L, "Measurement invariance"=11L,
    "Differential item functioning"=12L, "Longitudinal responsiveness"=13L,
    "Interpretability"=14L
  )
  unname(ranks[stage])
}

qv_master_decision_table <- function() {
  stop <- qv_master_stop_info()
  mi_txt <- if (!is.null(QV$mi_summary) && nrow(QV$mi_summary) && all(c("Group_Variable","Overall_Decision") %in% names(QV$mi_summary))) {
    paste(paste0(QV$mi_summary$Group_Variable, ": ", QV$mi_summary$Overall_Decision), collapse = "; ")
  } else qv_master_first(QV$mi_decision, "Not available")
  dif_txt <- if (!is.null(QV$dif_summary) && nrow(QV$dif_summary) && all(c("Group_Variable","Overall_Decision") %in% names(QV$dif_summary))) {
    paste(paste0(QV$dif_summary$Group_Variable, ": ", QV$dif_summary$Overall_Decision), collapse = "; ")
  } else qv_master_first(QV$dif_decision, "Not available")
  excluded <- if (!is.null(QV$final_decision_log) && nrow(QV$final_decision_log) && all(c("Item","Final_Status") %in% names(QV$final_decision_log))) {
    x <- QV$final_decision_log$Item[grepl("EXCLUDED", QV$final_decision_log$Final_Status, ignore.case=TRUE)]
    if (length(x)) paste(x, collapse=", ") else "None"
  } else "Not available"

  stages <- c(
    "Input/data quality", "Item analysis", "Factorability", "Exploratory factor analysis",
    if(qv_is_adaptation()) "Item reduction / refined EFA" else "EFA-to-CFA hand-off", "Independent CFA", "Final scoring / reliability",
    "Construct validity", "Criterion validity", "Known-groups validity", "Test-retest / agreement",
    "Measurement invariance", "Differential item functioning", "Longitudinal responsiveness", "Interpretability"
  )
  decisions <- c(
    qv_master_input_status(),
    if(!is.null(QV$item_analysis_summary)&&nrow(QV$item_analysis_summary)) paste0(qv_master_metric(QV$item_analysis_summary,"Items with CITC < .30","0")," items with CITC < .30") else qv_master_module_status("Item analysis","Not available"),
    qv_master_first(QV$factorability_decision, qv_master_module_status("Factorability","Not available")),
    qv_master_first(QV$efa_decision, qv_master_module_status("Exploratory factor analysis","Not available")),
    qv_master_first(QV$item_reduction_decision, qv_master_module_status("Item reduction & refined EFA","Not available")),
    qv_master_first(QV$cfa_decision, qv_master_module_status("Confirmatory factor analysis","Not available")),
    if(length(QV$final_items)) paste0(length(QV$final_items)," retained items; total score: ",qv_master_first(QV$total_score_status,"not evaluated")) else qv_master_module_status("Final scoring & internal consistency","Not established"),
    qv_master_first(QV$construct_decision, qv_master_module_status("Construct validity","Not available")),
    qv_master_first(QV$criterion_decision, qv_master_module_status("Criterion & known-groups validity","Not available")),
    qv_master_first(QV$known_groups_decision, qv_master_module_status("Criterion & known-groups validity","Not available")),
    qv_master_first(QV$test_retest_decision, qv_master_module_status("Test-retest reliability & agreement","Not available")),
    mi_txt, dif_txt,
    qv_master_first(QV$responsiveness_decision, qv_master_module_status("Responsiveness & change interpretation","Not available")),
    qv_master_first(QV$interpretability_decision, qv_master_module_status("Score interpretability & reference values","Not available"))
  )
  evidence <- c(
    paste0("N=",nrow(QV$main_raw),"; workbook and core metadata passed input checks"),
    if(!is.null(QV$item_recommendations)&&nrow(QV$item_recommendations))paste0(sum(grepl("REVIEW",QV$item_recommendations$Recommendation,ignore.case=TRUE),na.rm=TRUE)," item-level review signals") else "Item diagnostics unavailable",
    qv_master_factorability_evidence(),
    if(!is.null(QV$efa_parallel_n)&&length(QV$efa_parallel_n)&&is.finite(QV$efa_parallel_n))paste0("Parallel analysis suggestion=",QV$efa_parallel_n) else "Not run",
    if(length(QV$item_reduction_preferred_scenario))if(qv_is_adaptation()) paste0("Preferred scenario=",QV$item_reduction_preferred_scenario) else "All items retained; EFA-derived factor assignments fixed before CFA" else "Not run",
    if(!is.null(QV$cfa_fit_summary)&&nrow(QV$cfa_fit_summary))paste0("CFI=",sprintf("%.3f",QV$cfa_fit_summary$CFI[1]),"; RMSEA=",sprintf("%.3f",QV$cfa_fit_summary$RMSEA[1]),"; SRMR=",sprintf("%.3f",QV$cfa_fit_summary$SRMR[1])) else if(isTRUE(QV$cfa_not_feasible)) qv_master_first(QV$cfa_sample_reason,"Not feasible") else "Not run",
    if(length(QV$final_items))paste0("Excluded after development: ",excluded) else "Not run",
    if(!is.null(QV$construct_external)&&nrow(QV$construct_external))paste0(nrow(QV$construct_external)," external hypotheses evaluated") else "Not run",
    if(!is.null(QV$criterion_results)&&nrow(QV$criterion_results))paste0(sum(QV$criterion_results$Hypothesis_Result=="SUPPORTED",na.rm=TRUE),"/",sum(QV$criterion_results$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED"))," confirmatory hypotheses supported") else "Not available",
    if(!is.null(QV$known_groups_results)&&nrow(QV$known_groups_results))paste0(sum(QV$known_groups_results$Hypothesis_Result=="SUPPORTED",na.rm=TRUE),"/",nrow(QV$known_groups_results)," hypotheses supported") else "Not run",
    if(!is.null(QV$test_retest_reliability)&&nrow(QV$test_retest_reliability))paste0("ICC range ",sprintf("%.2f",min(QV$test_retest_reliability$ICC,na.rm=TRUE)),"-",sprintf("%.2f",max(QV$test_retest_reliability$ICC,na.rm=TRUE))) else "Not run / optional unavailable",
    mi_txt, dif_txt,
    if(!is.null(QV$responsiveness_mic)&&nrow(QV$responsiveness_mic))paste0(nrow(QV$responsiveness_mic)," scores evaluated") else "Not run / optional unavailable",
    if(!is.null(QV$interpretability_distributions)&&nrow(QV$interpretability_distributions))paste0(nrow(QV$interpretability_distributions)," score distributions summarized") else "Not run"
  )
  out <- data.frame(Stage=stages,Decision=decisions,Key_Evidence=evidence,stringsAsFactors=FALSE)

  if (stop$code != "COMPLETE") {
    for (i in seq_len(nrow(out))) {
      r <- qv_master_stage_rank(out$Stage[i])
      if (is.finite(r) && r > stop$rank) {
        out$Decision[i] <- "NOT RUN — UPSTREAM GATE"
        out$Key_Evidence[i] <- paste0("Stopped earlier: ", stop$code, ".")
      }
    }
    if (stop$code == "INPUT BLOCKED") {
      out$Decision[1] <- qv_blocking_input_status()
    }
  }
  out
}

qv_master_build <- function() {
  stop <- qv_master_stop_info()
  QV$master_stop_stage <- stop$code
  QV$master_stop_reason <- stop$reason
  QV$master_decisions <- qv_master_decision_table()
  QV$master_core_metrics <- qv_master_core_metrics()
  QV$master_validity <- qv_master_validity_table()
  final_n <- if(length(QV$final_items)) length(QV$final_items) else NA_integer_
  sub_n <- if(!is.null(QV$final_score_map)&&is.data.frame(QV$final_score_map)&&nrow(QV$final_score_map)) nrow(QV$final_score_map) else NA_integer_
  QV$master_summary <- data.frame(
    Metric=c("Study","Instrument","Participants in main dataset","Initial included items","Final retained items","Final subscales","Stop stage","Stop reason","Total score status","Independent CFA decision","Construct validity","Criterion validity","Known-groups validity","Test-retest reliability","Measurement invariance","DIF","Longitudinal responsiveness","Interpretability"),
    Value=c(
      qv_get_setting("Study_Name","Questionnaire validation study"),
      qv_get_setting("Instrument_Name",qv_get_setting("Instrument_Acronym","Questionnaire")),
      nrow(QV$main_raw),
      if(!is.null(QV$items)&&nrow(QV$items))sum(toupper(as.character(QV$items$Include))=="YES",na.rm=TRUE) else NA,
      final_n, sub_n, stop$code, stop$reason,
      qv_master_first(QV$total_score_status,"Not evaluated"), qv_master_first(QV$cfa_decision,"Not available"),
      qv_master_first(QV$construct_decision,"Not available"), qv_master_first(QV$criterion_decision,"Not available"),
      qv_master_first(QV$known_groups_decision,"Not available"), qv_master_first(QV$test_retest_decision,"Not available"),
      qv_master_first(QV$mi_decision,"Not available"), qv_master_first(QV$dif_decision,"Not available"),
      qv_master_first(QV$responsiveness_decision,"Not available"), qv_master_first(QV$interpretability_decision,"Not available")
    ), stringsAsFactors=FALSE)
  qv_set_module("Master final report", "AVAILABLE", paste0("Master reporting layer assembled; stop stage: ",stop$code,"."), paste0("final items=",ifelse(is.na(final_n),0,final_n)))
  TRUE
}

# ==============================================================================
# QuestionnaireValidator v1.12.0 - master decision integration for pilot evidence
# ==============================================================================
qv_master_decision_table_v190 <- qv_master_decision_table
qv_master_decision_table <- function() {
  out <- qv_master_decision_table_v190()
  cog_dec <- if(qv_core_blocked()) "NOT RUN — UPSTREAM GATE" else qv_master_first(QV$cognitive_pretest_decision,qv_master_module_status("Cognitive Pretest (Pilot Study)","Not available"))
  cog_ev <- if(!is.null(QV$cognitive_pretest_summary)&&nrow(QV$cognitive_pretest_summary)) {
    sc <- QV$cognitive_pretest_summary; a <- sc$Value[sc$Metric=="Overall comprehension percent"]
    paste0("Cognitive Pretest (Pilot Study) analysed; overall comprehension=",if(length(a))as.character(a[1]) else "NA","%")
  } else "Cognitive Pretest (Pilot Study) analysis not available"
  early <- data.frame(Stage="Cognitive Pretest (Pilot Study)",Decision=cog_dec,Key_Evidence=cog_ev,stringsAsFactors=FALSE)
  if(nrow(out)>=1L) out <- rbind(out[1,,drop=FALSE],early,out[-1,,drop=FALSE]) else out <- early
  rownames(out)<-NULL
  out
}

qv_master_build_v190 <- qv_master_build
qv_master_build <- function() {
  ans <- qv_master_build_v190()
  if(!is.null(QV$master_summary)&&is.data.frame(QV$master_summary)&&nrow(QV$master_summary)) {
    extra <- data.frame(Metric="Cognitive Pretest (Pilot Study)",Value=qv_master_first(QV$cognitive_pretest_decision,"Not available"),stringsAsFactors=FALSE)
    QV$master_summary <- rbind(QV$master_summary,extra)
  }
  ans
}

# ==============================================================================
# QuestionnaireValidator v1.12.1-dev13 - ESEM master-decision integration
# ==============================================================================
qv_master_decision_table_vdev07 <- qv_master_decision_table
qv_master_decision_table <- function() {
  out <- qv_master_decision_table_vdev07()
  if(!qv_is_adaptation()) {
    dec <- qv_master_first(QV$esem_decision,qv_master_module_status("ESEM structural sensitivity","Not run"))
    ev <- if(!is.null(QV$esem_fit_summary)&&is.data.frame(QV$esem_fit_summary)&&nrow(QV$esem_fit_summary)) {
      paste0("CFI=",sprintf("%.3f",QV$esem_fit_summary$CFI[1]),"; RMSEA=",sprintf("%.3f",QV$esem_fit_summary$RMSEA[1]),"; SRMR=",sprintf("%.3f",QV$esem_fit_summary$SRMR[1]))
    } else qv_master_first(QV$esem_eligibility_reason,"ESEM not run")
    row <- data.frame(Stage="Advanced structural sensitivity (ESEM)",Decision=dec,Key_Evidence=ev,stringsAsFactors=FALSE)
    i <- which(out$Stage=="Independent CFA")
    if(length(i)) out <- rbind(out[seq_len(i[1]),,drop=FALSE],row,out[(i[1]+1L):nrow(out),,drop=FALSE]) else out <- rbind(out,row)
    rownames(out)<-NULL
  }
  out
}

qv_master_build_vdev07 <- qv_master_build
qv_master_build <- function() {
  ans <- qv_master_build_vdev07()
  if(!qv_is_adaptation() && !is.null(QV$master_summary)&&is.data.frame(QV$master_summary)&&nrow(QV$master_summary)) {
    extra <- data.frame(Metric="Advanced structural sensitivity (ESEM)",Value=qv_master_first(QV$esem_decision,qv_master_first(QV$esem_eligibility_status,"Not run")),stringsAsFactors=FALSE)
    QV$master_summary <- rbind(QV$master_summary,extra)
  }
  ans
}
