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
# QuestionnaireValidator v1.14.1-rc1 - Master report outputs (Excel/TXT/DOCX)
# ==============================================================================


# ------------------------------------------------------------------------------
# v1.12.0 reviewer-facing reporting helpers
# ------------------------------------------------------------------------------
qv_master_package_version <- function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) return(NA_character_)
  as.character(utils::packageVersion(pkg))
}

qv_master_used_packages <- function(input_file = NULL) {
  analysis <- character()
  reporting <- character()

  # Analysis packages are included only when the corresponding procedure
  # produced results in the current run.
  if ((!is.null(QV$factorability_summary) && is.data.frame(QV$factorability_summary) && nrow(QV$factorability_summary)) ||
      (!is.null(QV$efa_parallel) && is.data.frame(QV$efa_parallel) && nrow(QV$efa_parallel)) ||
      (!is.null(QV$final_reliability) && is.data.frame(QV$final_reliability) && nrow(QV$final_reliability))) {
    analysis <- c(analysis, "psych")
  }
  if (!is.null(QV$cfa_fit_summary) && is.data.frame(QV$cfa_fit_summary) && nrow(QV$cfa_fit_summary)) {
    analysis <- c(analysis, "lavaan")
  }
  if (!is.null(QV$mi_summary) && is.data.frame(QV$mi_summary) && nrow(QV$mi_summary)) {
    analysis <- c(analysis, "semTools")
  }
  if (!is.null(QV$dif_summary) && is.data.frame(QV$dif_summary) && nrow(QV$dif_summary) &&
      !qv_master_all_continuous()) {
    analysis <- c(analysis, "ordinal")
  }

  # Input/reporting packages actually used by this run/output layer.
  reporting <- c(reporting, "readxl")
  if (identical(toupper(qv_get_setting("Create_Excel_Results", "YES")), "YES")) reporting <- c(reporting, "openxlsx")
  if (identical(toupper(qv_get_setting("Create_Word_Report", "YES")), "YES")) reporting <- c(reporting, "officer", "flextable")
  if (identical(toupper(qv_get_setting("Create_Figures", "YES")), "YES")) {
    figdir <- if (!is.null(input_file)) file.path(qv_output_dir(input_file), "Figures") else NA_character_
    if (is.character(figdir) && length(figdir) == 1L && dir.exists(figdir) && length(list.files(figdir, pattern = "\\.png$", ignore.case = TRUE)) > 0L) {
      reporting <- c(reporting, "ggplot2")
    }
  }

  analysis <- unique(analysis)
  reporting <- unique(reporting)
  analysis_order <- c("psych", "lavaan", "semTools", "ordinal")
  reporting_order <- c("readxl", "openxlsx", "ggplot2", "officer", "flextable")
  list(
    analysis = analysis_order[analysis_order %in% analysis],
    reporting = reporting_order[reporting_order %in% reporting]
  )
}

qv_master_format_english_list <- function(x) {
  x <- unique(as.character(x))
  x <- x[!is.na(x) & nzchar(x)]
  if (!length(x)) return("")
  if (length(x) == 1L) return(x)
  if (length(x) == 2L) return(paste(x, collapse = " and "))
  paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)])
}

qv_master_software_sentence <- function(input_file = NULL) {
  pk <- qv_master_used_packages(input_file)

  # R.version$minor may itself contain a dot (e.g., "5.2"). Keeping it
  # intact reports the full installed R version (e.g., 4.5.2).
  rv <- paste(R.version$major, R.version$minor, sep = ".")

  # Keep manuscript-facing package order stable while still including only
  # packages actually used in this run.
  analysis_order <- c("psych", "lavaan", "semTools", "ordinal")
  reporting_order <- c("readxl", "openxlsx", "ggplot2", "officer", "flextable")
  pk$analysis <- analysis_order[analysis_order %in% pk$analysis]
  pk$reporting <- reporting_order[reporting_order %in% pk$reporting]

  analysis_txt <- qv_master_format_english_list(pk$analysis)
  reporting_txt <- qv_master_format_english_list(pk$reporting)
  if (!nzchar(reporting_txt)) reporting_txt <- "base R"

  if (length(pk$analysis)) {
    paste0("Statistical analyses were performed in R version ", rv, " and used the ", analysis_txt,
           " packages; general statistical procedures used base R stats. Data import and reporting used ",
           reporting_txt, ".")
  } else {
    paste0("Statistical analyses were performed in R version ", rv,
           "; general statistical procedures used base R stats. Data import and reporting used ",
           reporting_txt, ".")
  }
}

qv_master_software_session <- function(input_file = NULL) {
  pk <- qv_master_used_packages(input_file)
  packages <- unique(c(pk$analysis, pk$reporting))
  rows <- data.frame(
    Component = "R",
    Version = paste(R.version$major, R.version$minor, sep = "."),
    Role = "Statistical computing environment",
    stringsAsFactors = FALSE
  )
  if (length(packages)) {
    roles <- vapply(packages, function(x) {
      if (x %in% pk$analysis) "Statistical analysis" else "Data import / reporting"
    }, character(1))
    rows <- rbind(rows, data.frame(
      Component = packages,
      Version = vapply(packages, qv_master_package_version, character(1)),
      Role = roles,
      stringsAsFactors = FALSE
    ))
  }
  rows
}

qv_master_clean_names <- function(x) gsub("_", " ", as.character(x), fixed=TRUE)
qv_master_all_binary <- function() {
  if (is.null(QV$final_items) || !length(QV$final_items) || is.null(QV$items) || !nrow(QV$items)) return(FALSE)
  z <- QV$items[as.character(QV$items$Item) %in% QV$final_items, , drop=FALSE]
  nrow(z) == length(QV$final_items) && all(toupper(as.character(z$Response_Type)) == "BINARY")
}
qv_master_all_continuous <- function() {
  if (is.null(QV$final_items) || !length(QV$final_items) || is.null(QV$items) || !nrow(QV$items)) return(FALSE)
  z <- QV$items[as.character(QV$items$Item) %in% QV$final_items, , drop=FALSE]
  nrow(z) == length(QV$final_items) && all(toupper(as.character(z$Response_Type)) == "CONTINUOUS")
}
qv_master_mixed_categorical <- function() {
  if (is.null(QV$final_items) || !length(QV$final_items)) return(FALSE)
  tt <- qv_response_type_set(QV$final_items)
  all(tt %in% c("ORDINAL", "BINARY")) && all(c("ORDINAL", "BINARY") %in% tt)
}
qv_master_efa_rotation_phrase <- function() {
  nf <- if (!is.null(QV$efa_parallel) && is.data.frame(QV$efa_parallel) && nrow(QV$efa_parallel) && "Suggested_Factors" %in% names(QV$efa_parallel)) {
    suppressWarnings(as.integer(QV$efa_parallel$Suggested_Factors[1]))
  } else if (!is.null(QV$cfa_factor_map) && is.data.frame(QV$cfa_factor_map)) {
    nrow(QV$cfa_factor_map)
  } else NA_integer_
  if (is.finite(nf) && nf <= 1L) "MINRES extraction without rotation" else "MINRES extraction with oblimin rotation"
}
qv_master_factor_distinctness_review <- function() {
  fc <- QV$cfa_factor_correlations
  if (is.null(fc) || !is.data.frame(fc) || !nrow(fc)) return(FALSE)
  if ("High_Factor_Correlation_ge_85" %in% names(fc)) return(any(fc$High_Factor_Correlation_ge_85, na.rm = TRUE))
  if ("Standardized_Correlation" %in% names(fc)) return(any(abs(suppressWarnings(as.numeric(fc$Standardized_Correlation))) >= .85, na.rm = TRUE))
  FALSE
}
qv_master_structure_interpretation <- function() {
  if (qv_master_adaptation_provisional()) return("PROVISIONAL DIAGNOSTIC REPRESENTATION — STRUCTURAL VALIDITY REQUIRES REVIEW")
  if (qv_master_factor_distinctness_review()) "FACTOR DISTINCTNESS REQUIRES REVIEW" else "Supported"
}
qv_master_posthoc_refinement_supported <- function() {
  identical(qv_master_first(QV$cfa_residual_specification_status, ""),
            "POST-HOC REFINEMENT SUPPORTED — INDEPENDENT RECONFIRMATION RECOMMENDED")
}
qv_master_cfa_interpretation <- function() {
  base <- qv_master_first(QV$cfa_decision, "REVIEW")
  if (qv_master_posthoc_refinement_supported()) paste0(base, " — POST-HOC REFINED") else base
}
qv_master_cfa_provenance_sentence <- function() {
  if (!qv_master_posthoc_refinement_supported()) return("")
  "The supported CFA includes a data-informed residual covariance; independent reconfirmation is recommended."
}
qv_master_original_residual_covariance <- function() {
  if (!qv_is_adaptation() || qv_master_adaptation_revised()) return(FALSE)
  z <- QV$cfa_applied_residual_covariances
  if (is.null(z) || !is.data.frame(z) || !nrow(z)) return(FALSE)
  pre <- if ("Prespecified" %in% names(z)) toupper(as.character(z$Prespecified)) else rep("",nrow(z))
  phase <- if ("Applied_Phase" %in% names(z)) toupper(as.character(z$Applied_Phase)) else rep("ORIGINAL",nrow(z))
  any(pre == "YES" & phase == "ORIGINAL", na.rm = TRUE)
}
qv_master_original_residual_sentence <- function() {
  if (!qv_master_original_residual_covariance()) return("")
  "The original-model CFA includes a prespecified residual covariance documented as part of the established source-model specification; it is not a post-hoc refinement and does not itself trigger an independent-reconfirmation warning."
}
qv_master_factor_distinctness_sentence <- function() {
  if (!qv_master_factor_distinctness_review()) return("")
  " Structural interpretation requires review because at least one latent factor correlation was >= .85; strong global CFA fit does not by itself establish sufficiently distinct subscales. Factors were not merged automatically."
}
qv_master_unidimensional <- function() {
  !is.null(QV$final_score_map) && is.data.frame(QV$final_score_map) && nrow(QV$final_score_map) == 1L
}
qv_master_conditional <- function() { isTRUE(QV$conditional_scoring_design) || qv_has_conditional_items(if(!is.null(QV$final_items)) QV$final_items else NULL) }
qv_master_adaptation_revised <- function() { qv_is_adaptation() && (isTRUE(QV$adaptation_revised_scoring_established) || qv_adaptation_revised_phase()) }
qv_master_adaptation_provisional <- function() { qv_is_adaptation() && isTRUE(QV$adaptation_full_diagnostic_mode) }
qv_master_structure_label <- function() {
  if(qv_is_revised_posthoc()) {
    k <- if(!is.null(QV$final_score_map)&&is.data.frame(QV$final_score_map)&&nrow(QV$final_score_map)) nrow(QV$final_score_map) else if(!is.null(QV$revised_posthoc_map)&&nrow(QV$revised_posthoc_map)) length(unique(QV$revised_posthoc_map$Revised_Factor)) else NA
    return(paste0(length(QV$final_items)," items / ",k," researcher-specified factors (provisional post-hoc)"))
  }
  if(!qv_is_adaptation()) {
    k <- if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)) nrow(QV$final_score_map) else qv_master_first(QV$efa_primary_n,NA)
    status <- qv_master_first(QV$final_structure_status,"CANDIDATE")
    return(paste0(length(QV$final_items)," items / ",k," EFA-derived factors (",tolower(status),")"))
  }
  if(qv_master_unidimensional()) paste0(length(QV$final_items),"-item unidimensional scale") else paste0(length(QV$final_items)," items / ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map)else NA," correlated subscales")
}

qv_master_fmt <- function(x, digits=3) ifelse(is.finite(suppressWarnings(as.numeric(x))), format(round(as.numeric(x),digits),nsmall=digits,trim=TRUE), as.character(x))

qv_master_text <- function() {
  study <- qv_get_setting("Study_Name","Questionnaire validation study")
  inst <- qv_get_setting("Instrument_Name",qv_get_setting("Instrument_Acronym","Questionnaire"))
  if (qv_core_blocked()) {
    blockers <- if(!is.null(QV$issues)&&nrow(QV$issues)) QV$issues[QV$issues$Severity=="CANNOT ANALYSE",,drop=FALSE] else data.frame()
    btxt <- if(nrow(blockers)) paste(paste0("- ",blockers$Section," / ",blockers$Check,": ",blockers$Finding),collapse="\n") else "- Core input validation was blocked."
    return(paste0(
      "MASTER PSYCHOMETRIC VALIDATION REPORT — ANALYSIS NOT COMPLETED\n",
      "==============================================================\n\n",
      "Study: ",study,"\nInstrument: ",inst,"\n\n",
      paste0("STATUS\n", qv_blocking_input_status(), ". Psychometric modules were not completed and no structural, reliability, validity, invariance, DIF, responsiveness, or interpretability conclusions are available from this run.\n\n"),
      "BLOCKING INPUT ISSUES\n",btxt,"\n\n",
      "ACTION\nCorrect the blocking input issues and rerun QuestionnaireValidator. The master report intentionally does not infer or reuse conclusions from another dataset.\n"
    ))
  }
  excluded <- if(!is.null(QV$final_decision_log)&&nrow(QV$final_decision_log)) paste(QV$final_decision_log$Item[grepl("EXCLUDED",QV$final_decision_log$Final_Status,ignore.case=TRUE)],collapse=", ") else ""
  cfa <- if(!is.null(QV$cfa_fit_summary)&&nrow(QV$cfa_fit_summary)) paste0("CFI=",sprintf("%.3f",qv_master_cap01(QV$cfa_fit_summary$CFI[1])),", TLI=",sprintf("%.3f",qv_master_cap01(QV$cfa_fit_summary$TLI[1])),", RMSEA=",sprintf("%.3f",QV$cfa_fit_summary$RMSEA[1]),", SRMR=",sprintf("%.3f",QV$cfa_fit_summary$SRMR[1])) else "not available"
  rel <- if(!is.null(QV$final_reliability)&&nrow(QV$final_reliability)) paste(vapply(seq_len(nrow(QV$final_reliability)),function(i)paste0(QV$final_reliability$Domain[i]," omega=",sprintf("%.2f",QV$final_reliability$McDonalds_Omega[i])),character(1)),collapse="; ") else "not available"
  mi <- if(!is.null(QV$mi_summary)&&nrow(QV$mi_summary)) paste(paste0(QV$mi_summary$Group_Variable,": ",QV$mi_summary$Overall_Decision),collapse="; ") else "not available"
  binary_mode <- qv_master_all_binary()
  continuous_mode <- qv_master_all_continuous()
  adaptation_mode <- qv_is_adaptation()
  revised_mode <- qv_master_adaptation_revised()
  methods_bits <- c(
    if(revised_mode) paste0("This run used the ADAPTATION confirm-first workflow. The prespecified original model was evaluated first in the development-labelled subset because exploratory redevelopment had been explicitly authorized and the independent CFA-labelled subset was reserved for confirmation. After the original model was not adequately supported, structural diagnostic review confirmed redevelopment eligibility. Authorized factorability, EFA and refined-EFA sensitivity analyses were then completed in development data, and the revised candidate structure was evaluated in the untouched independent CFA subset. Only after the revised model was adequately supported did scoring and downstream validation proceed.") else if(adaptation_mode) paste0("This run used the ADAPTATION confirm-first workflow. The prespecified original factor structure defined by the Domain assignments in 01_ITEMS was evaluated before any exploratory factor analysis or item-reduction procedure. ", if(continuous_mode) "Continuous indicators were estimated with MLR/FIML." else "Categorical indicators were estimated with WLSMV.", " Because the original model was adequately supported, the original scoring structure was retained and downstream validation proceeded; no exploratory redevelopment was undertaken.") else if(continuous_mode) paste0("Continuous/VAS items were screened using range, missingness, boundary, variance and continuous item-distribution diagnostics; unique observed values were not treated as response categories. Factorability/EFA used Pearson associations with parallel analysis and ", qv_master_efa_rotation_phrase(), ". The selected structure was evaluated in an independent CFA sample using robust maximum likelihood (MLR) with FIML for missing continuous responses. Reliability was interpreted only after structural validation. Construct validity was hypothesis-driven; criterion and known-groups validity used effect magnitude and confidence intervals rather than p values alone.") else if(binary_mode) "Binary items were screened using endpoint-prevalence and item-level diagnostics rather than the >15% ordinal floor/ceiling heuristic. Factorability was evaluated before EFA. Parallel analysis, MINRES extraction and oblimin rotation informed exploratory structure. No item was removed automatically; all items were assigned to their primary EFA factor and the fixed EFA-derived structure was evaluated in an independent CFA sample with WLSMV. Reliability was interpreted as diagnostic when structural validity remained unresolved." else paste0(if(qv_master_mixed_categorical()) "Categorical (ordinal and binary) items" else "Ordinal items", " were screened for response quality and item-level problems, and factorability was evaluated before EFA. Parallel analysis and ", qv_master_efa_rotation_phrase(), " informed exploratory structure. No item was removed automatically; all items were assigned to their primary EFA factor and the fixed EFA-derived structure was evaluated in an independent CFA sample with WLSMV. Reliability and validity outputs remain diagnostic when the CFA structure requires review."),
    if(!is.null(QV$cognitive_pretest_items)&&nrow(QV$cognitive_pretest_items)) "Cognitive Pretest (Pilot Study) evidence was summarized using item-level comprehension, wording/response-option problems, revision flags and retained comments; review thresholds prompted investigator attention but did not automatically rewrite items." else NULL,
    if(qv_master_test_retest_available()) "Test-retest analysis separated ICC reliability, SEM/MDC95 measurement error and Bland-Altman agreement." else NULL,
    if(continuous_mode) "Continuous measurement invariance used multi-group MLR with configural, metric, scalar and strict models; response-category support auditing was not used. Continuous DIF used nested linear regression with FDR and incremental R2 effect-size screening." else if(binary_mode) "Binary measurement invariance used theta parameterization with Wu-Estabrook identification and category-support auditing. The ordinary ordinal threshold/metric/scalar/strict ladder was not forced; thresholds, loadings and intercepts were tested jointly for binary indicators, and strict invariance was not labelled independently established. DIF used ordinal logistic regression with FDR and effect-size screening." else paste0(if(qv_master_mixed_categorical()) "Categorical (ordinal + binary) measurement invariance" else "Ordinal measurement invariance", " used theta parameterization with Wu-Estabrook identification and category-support auditing before multi-group testing. DIF used ordinal logistic regression with FDR and effect-size screening."),
    if(qv_master_responsiveness_available()) "Responsiveness combined distribution-based and anchor-based evidence and compared candidate MIC with independently estimated MDC95." else NULL,
    if(qv_master_conditional()) "Conditional-item eligibility metadata separated structurally not-applicable responses from ordinary missingness. Completion rules used participant-specific applicable-item denominators; group-invariance and DIF analyses were restricted to participants eligible for every final item." else NULL,
    if(!is.null(QV$cfa_applied_residual_covariances) && is.data.frame(QV$cfa_applied_residual_covariances) && nrow(QV$cfa_applied_residual_covariances)) paste0(nrow(QV$cfa_applied_residual_covariances)," documented residual covariance(s) were included in the CFA specification; data-suggested residual covariances were not added automatically.") else "Residual-covariance diagnostics used MI, standardized EPC and standardized residual correlations; data-suggested residual covariances were not added automatically.",
    "Reference percentiles were treated as descriptive study-sample values rather than norms or clinical thresholds."
  )
  paste0(
    "MASTER PSYCHOMETRIC VALIDATION REPORT\n",
    "=====================================\n\n",
    "Study: ",study,"\nInstrument: ",inst,"\n\n",
    "EXECUTIVE DECISION SUMMARY\n",
    if(qv_is_revised_posthoc()) "Workflow: REVISED_POST_HOC — researcher-specified post-hoc developmental evaluation; independent confirmation is still required.\n" else if(adaptation_mode) "Workflow: ADAPTATION — the established original measurement model was evaluated first.\n" else "Workflow: NEW — exploratory development preceded independent confirmation.\n",
    if(qv_master_unidimensional()) paste0("The automated validation pipeline processed the available psychometric modules using a prespecified sequence. The final scoring candidate is a ",length(QV$final_items),"-item unidimensional scale. Excluded items: ",ifelse(nzchar(excluded),excluded,"none"),". Scale-score status: ",qv_master_first(QV$total_score_status,"not evaluated"),".",qv_master_factor_distinctness_sentence(),"\n\n") else paste0("The automated validation pipeline processed the psychometric modules that were available in the current input, using a prespecified sequence and explicit SKIPPED states for unavailable optional analyses. The final scoring candidate retained ",length(QV$final_items)," items across ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else NA," subscales. Excluded items: ",ifelse(nzchar(excluded),excluded,"none"),". Total-score status: ",qv_master_first(QV$total_score_status,"not evaluated"),".",qv_master_factor_distinctness_sentence(),"\n\n"),
    "METHODS SUMMARY\n",
    paste(methods_bits, collapse=" "),"\n\n",
    "RESULTS SUMMARY\n",
    if(!is.null(QV$cognitive_pretest_items)&&nrow(QV$cognitive_pretest_items)) paste0("Cognitive Pretest (Pilot Study): ",qv_master_first(QV$cognitive_pretest_decision,"not available"),". ") else "",
    if(revised_mode) "Revised-model independent CFA: " else if(adaptation_mode) "Original-model CFA: " else "Independent CFA: ",cfa,"; decision: ",qv_master_first(QV$cfa_decision,"not available"),if(qv_master_factor_distinctness_review()) ". Structural interpretation: FACTOR DISTINCTNESS REQUIRES REVIEW" else "",paste0(". Residual-covariance specification: ",qv_master_first(QV$cfa_residual_specification_status,"NONE"),"; data-suggested review pairs=",if(!is.null(QV$cfa_residual_covariance_review)&&is.data.frame(QV$cfa_residual_covariance_review))nrow(QV$cfa_residual_covariance_review) else 0),if(qv_master_unidimensional()) ". Scale reliability: " else ". Final subscale reliability: ",rel,". Construct validity: ",qv_master_first(QV$construct_decision,"not available"),". Criterion validity: ",qv_master_first(QV$criterion_decision,"not available"),". Known-groups validity: ",qv_master_first(QV$known_groups_decision,"not available"),". Test-retest reliability: ",qv_master_first(QV$test_retest_decision,"not available"),". Measurement invariance: ",mi,". DIF: ",qv_master_first(QV$dif_decision,"not available"),". Longitudinal responsiveness: ",qv_master_first(QV$responsiveness_decision,"not available"),". Interpretability: ",qv_master_first(QV$interpretability_decision,"not available"),".\n\n",
    "FINAL SCIENTIFIC DECISION\n",
    "The master report summarizes the accumulated evidence but does not override investigator judgement. No source response was overwritten, no response category was collapsed automatically, and no item or model parameter was modified solely because a statistical threshold was crossed. The Word report is a manuscript-ready Methods/Results foundation, not a complete journal article: literature-based Introduction and Discussion still require scientific authorship and external sources.\n"
  )
}

qv_master_ft <- function(df, font_size=8.5) {
  if (is.null(df) || !is.data.frame(df) || !nrow(df)) df <- data.frame(Message="Not available")
  z <- df
  for (nm in names(z)) if (is.numeric(z[[nm]])) z[[nm]] <- round(z[[nm]],3)
  ft <- flextable::flextable(z)
  ft <- flextable::theme_booktabs(ft)
  ft <- flextable::fontsize(ft, size=font_size, part="all")
  ft <- flextable::bold(ft, part="header")
  ft <- flextable::bg(ft, bg="#EAF3F8", part="header")
  ft <- flextable::color(ft, color="#123A63", part="header")
  ft <- flextable::align(ft, align="left", part="all")
  ft <- flextable::valign(ft, valign="top", part="all")
  ft <- flextable::autofit(ft)
  ft
}

qv_master_add_table <- function(doc, title, df, max_rows=40, font_size=8.5) {
  doc <- officer::body_add_par(doc, title, style="heading 2")
  if (is.null(df) || !is.data.frame(df) || !nrow(df)) return(officer::body_add_par(doc,"Not available.",style="Normal"))
  z <- utils::head(df,max_rows)
  doc <- flextable::body_add_flextable(doc, value = qv_master_ft(z,font_size))
  if(nrow(df)>max_rows) doc <- officer::body_add_par(doc,paste0("Table truncated to first ",max_rows," rows in the Word report; complete results are available in the module Excel files."),style="Normal")
  doc
}

qv_master_add_figure <- function(doc, path, caption) {
  if (!file.exists(path)) return(doc)
  doc <- officer::body_add_img(doc, src=path, width=6.4, height=4.2)
  doc <- officer::body_add_par(doc, caption, style="Normal")
  doc
}

qv_master_methods_paragraphs <- function() {
  if (qv_master_adaptation_revised()) return(c(
    "Data preparation and item analysis. Raw responses were preserved and item-level diagnostics were reviewed without automatic item removal.",
    paste0("Original-model confirmation and diagnostic review. The source structure defined by the Domain assignments in 01_ITEMS was evaluated first in development data because redevelopment had been explicitly authorized and the independent CFA subset was reserved for revised confirmation. ", if(qv_master_all_continuous()) "Continuous indicators used MLR/FIML." else "Ordered categorical indicators used WLSMV.", " The failed original model was diagnosed without automatic parameter freeing or item deletion."),
    "Authorized redevelopment. Factorability, EFA, and refined-EFA sensitivity analyses were completed only after the diagnostic review established structural redevelopment eligibility and explicit investigator authorization. Source data were not modified.",
    "Independent revised-model confirmation and scoring. The revised factor assignment/item set was fixed from development evidence and then tested in the untouched CFA subset. Revised scoring and downstream validation proceeded only after that independent CFA was adequately supported.",
    "Validity and group analyses. Construct, criterion/known-groups, test-retest, measurement invariance, DIF, responsiveness and interpretability used the same response-type-aware safeguards as the QA-qualified core."
  ))
  if (qv_is_adaptation()) return(c(
    "Data preparation and item analysis. Raw responses were preserved and item-level diagnostics were reviewed without automatic item removal.",
    paste0("Original-model confirmatory analysis. The established source structure defined by the Domain assignments in 01_ITEMS was evaluated before any EFA. ", if(qv_master_all_continuous()) "Continuous indicators used MLR with FIML." else "Ordered categorical indicators used WLSMV.", " Modification indices/EPC were diagnostic only."),
    "Scoring and reliability. Because the original model was adequately supported, the original domain/scoring structure was retained. Reliability was interpreted after structural confirmation.",
    "Validity and group analyses. Construct, criterion/known-groups, test-retest, measurement invariance, DIF, responsiveness and interpretability used the same response-type-aware safeguards as the QA-qualified core. No exploratory redevelopment was undertaken."
  ))
  c(
  if(qv_master_all_continuous()) "Data preparation and item analysis. Raw responses were preserved. Continuous/VAS items retained their numeric metric; unique values were not treated as categories. Missingness, range/boundary behaviour, variance, corrected item-rest correlations and Pearson associations were reviewed without automatic deletion." else if(qv_master_all_binary()) "Data preparation and item analysis. Raw responses were preserved. Declared missing codes and reverse-scoring metadata were applied only in analysis copies. Binary endpoint prevalence, missingness, corrected item-rest correlations and inter-item associations were reviewed using transparent heuristic flags; the >15% ordinal floor/ceiling heuristic was not applied and no item was removed automatically." else "Data preparation and item analysis. Raw responses were preserved. Declared missing codes and reverse-scoring metadata were applied only in analysis copies. Item distributions, missingness, floor/ceiling behaviour, corrected item-rest correlations and inter-item associations were reviewed using transparent heuristic flags; no item was removed automatically.",
  if(qv_master_all_continuous()) "Structural development. Factorability was assessed using KMO/MSA, Bartlett's test and Pearson matrix diagnostics. EFA used the prespecified development sample, 1000-iteration parallel analysis, MINRES extraction and oblimin rotation. No items were removed automatically; primary EFA assignments were fixed before independent CFA." else if(qv_master_all_binary()) "Structural development. Factorability was assessed using KMO/MSA, Bartlett's test and matrix diagnostics. Exploratory factor analysis used the prespecified development sample, latent-response associations for binary items, 1000-iteration parallel analysis, MINRES extraction and oblimin rotation. Neighboring factor solutions and item diagnostics were compared. No items were removed automatically; all items were forwarded to CFA using their primary EFA factor assignment." else "Structural development. Factorability was assessed using KMO/MSA, Bartlett's test and matrix diagnostics. Exploratory factor analysis used the prespecified development sample, polychoric associations for ordinal items, 1000-iteration parallel analysis, MINRES extraction and oblimin rotation. Neighboring factor solutions and item diagnostics were compared. No items were removed automatically; all items were forwarded to CFA using their primary EFA factor assignment.",
  if(qv_master_all_continuous()) "Confirmatory structural validity. The preferred development model was evaluated for the first time in the independent CFA sample. Continuous indicators were fitted with robust maximum likelihood (MLR) and FIML for missing continuous responses. Model fit was summarized with chi-square, CFI, TLI, RMSEA with confidence interval and SRMR. Modification indices/EPC were diagnostic only and did not trigger automatic model modification." else "Confirmatory structural validity. The preferred development model was evaluated for the first time in the independent CFA sample. Ordered indicators were fitted with WLSMV. Model fit was summarized with chi-square, CFI, TLI, RMSEA with confidence interval and SRMR. Modification indices/EPC were diagnostic only and did not trigger automatic model modification.",
  if(qv_master_all_continuous()) "Final scoring and internal consistency. Candidate factor-score diagnostics were interpreted after first-order structural evaluation. Internal consistency was summarized with Cronbach's alpha, McDonald's omega and composite reliability; ordinal alpha was not calculated for continuous indicators. In NEW, higher-order CFA is not run automatically and total-score evaluation is a separate optional analysis after adequate first-order support." else "Final scoring and internal consistency. Candidate factor-score diagnostics were interpreted after first-order structural evaluation. Internal consistency was summarized with Cronbach's alpha, ordinal alpha, McDonald's omega and composite reliability. In NEW, higher-order CFA is not run automatically and total-score evaluation is a separate optional analysis after adequate first-order support.",
  "Validity. External convergent and discriminant validity were evaluated using prespecified correlation hypotheses with bootstrap confidence intervals. AVE, HTMT and Fornell-Larcker were reported as complementary internal-structure diagnostics. Criterion validity used the prespecified DATA + PLAN specification with ROC/AUC for binary criteria, Spearman association for ordinal criteria, and Pearson association with supplementary regression diagnostics for continuous criteria; sample-dependent Youden thresholds were not interpreted as clinical cut-offs. Known-groups validity used the prespecified DATA + PLAN specification: binary groups used a two-group test/effect-size branch, nominal groups used an omnibus multi-group branch, and ordinal groups used an ordered trend branch.",
  "Reliability over time and agreement. Test-retest reliability used ICC(A,1)/ICC(2,1), two-way random-effects absolute agreement for single measurements. SEM and MDC95 quantified measurement error, while Bland-Altman analyses evaluated systematic change and limits of agreement separately.",
  if(qv_master_all_continuous()) "Group equivalence and DIF. Continuous measurement invariance used multi-group MLR with configural, metric, scalar and strict models. Category-support auditing was not applicable. Continuous DIF used nested linear regression with domain rest-score matching, FDR correction and incremental R2 screening." else if(qv_master_all_binary()) "Group equivalence and DIF. Before binary measurement-invariance testing, both response categories were audited within each group; categories were never collapsed automatically. Multi-group WLSMV used theta parameterization with Wu-Estabrook categorical identification. Binary strong invariance was evaluated with a joint thresholds + loadings + intercepts constraint rather than a misleading ordinal threshold/metric/scalar ladder; strict invariance was not claimed as an independently tested level. DIF was evaluated item-by-item with cumulative-logit ordinal regression, FDR correction and McFadden pseudo-R2 effect-size screening using domain rest scores and one transparent purification pass." else "Group equivalence and DIF. Before ordinal measurement-invariance testing, observed response-category support was audited within each group; categories were never collapsed automatically. Multi-group WLSMV used theta parameterization with Wu-Estabrook categorical identification. Practical changes in CFI/RMSEA/SRMR were primary diagnostics, with robust chi-square difference tests supplementary. DIF was evaluated item-by-item with cumulative-logit ordinal regression, FDR correction and McFadden pseudo-R2 effect-size screening using domain rest scores and one transparent purification pass.",
  "Responsiveness and interpretability. Longitudinal responsiveness combined effect size, SRM, anchor correlation and ROC discrimination of minimally improved versus stable participants. Candidate MIC was compared with independent MDC95. Empirical reference percentiles and invariant-group descriptive summaries were reported as study-sample references only; no qualitative, normative or clinical labels were created automatically."
  )
}

qv_master_results_paragraphs <- function() {
  p <- character()
  if(!is.null(QV$data_quality_summary)&&nrow(QV$data_quality_summary)) p<-c(p,paste0("Data-quality screening was completed for ",nrow(QV$main_raw)," participants and ",if(!is.null(QV$items))sum(toupper(as.character(QV$items$Include))=="YES",na.rm=TRUE) else NA," initially included items. Review flags were carried forward rather than treated as automatic exclusion rules."))
  if(length(QV$efa_decision)) p<-c(p,paste0("Exploratory structural analysis yielded: ",QV$efa_decision,". In NEW, no automatic item-reduction stage was used; all items were forwarded to CFA according to their primary EFA factor assignment."))
  if(!is.null(QV$cfa_fit_summary)&&nrow(QV$cfa_fit_summary)) p<-c(p,paste0(if(qv_master_adaptation_revised()) "The independently confirmed revised-model CFA showed " else if(qv_is_adaptation()) "The prespecified original-model CFA showed " else "The independent CFA showed ",QV$cfa_decision," (CFI=",sprintf("%.3f",QV$cfa_fit_summary$CFI[1]),", TLI=",sprintf("%.3f",QV$cfa_fit_summary$TLI[1]),", RMSEA=",sprintf("%.3f",QV$cfa_fit_summary$RMSEA[1]),", SRMR=",sprintf("%.3f",QV$cfa_fit_summary$SRMR[1]),")."))
  if(!is.null(QV$final_reliability)&&nrow(QV$final_reliability)) p<-c(p,paste0("The final ",length(QV$final_items),"-item structure contained ",nrow(QV$final_score_map)," subscales. Omega ranged from ",sprintf("%.3f",min(QV$final_reliability$McDonalds_Omega,na.rm=TRUE))," to ",sprintf("%.3f",max(QV$final_reliability$McDonalds_Omega,na.rm=TRUE)),". Total-score status was ",QV$total_score_status,"."))
  p<-c(p,paste0("Construct validity was ",qv_master_first(QV$construct_decision,"not available"),"; criterion validity was ",qv_master_first(QV$criterion_decision,"not available"),"; known-groups validity was ",qv_master_first(QV$known_groups_decision,"not available"),"."))
  if(!is.null(QV$test_retest_reliability)&&nrow(QV$test_retest_reliability)) p<-c(p,paste0("Test-retest ICC values ranged from ",sprintf("%.3f",min(QV$test_retest_reliability$ICC,na.rm=TRUE))," to ",sprintf("%.3f",max(QV$test_retest_reliability$ICC,na.rm=TRUE)),"; SEM/MDC95 and Bland-Altman limits were interpreted separately from ICC."))
  if(!is.null(QV$mi_summary)&&nrow(QV$mi_summary)) p<-c(p,paste0(if(qv_master_all_binary()) "Binary measurement-invariance conclusions were: " else "Ordinal measurement-invariance conclusions were: ",paste(paste0(QV$mi_summary$Group_Variable,": ",QV$mi_summary$Overall_Decision),collapse="; "),". DIF conclusion: ",qv_master_first(QV$dif_decision,"not available"),"."))
  p<-c(p,paste0("Responsiveness was ",qv_master_first(QV$responsiveness_decision,"not available"),". Interpretability output was ",qv_master_first(QV$interpretability_decision,"not available"),"."))
  p
}

qv_write_master_excel <- function(input_file) {
  out <- file.path(qv_output_dir(input_file),"16_Master_Decision_Summary.xlsx")
  wb <- openxlsx::createWorkbook(creator="QuestionnaireValidator", title="Master psychometric validation summary")
  qv_add_styled_sheet(wb,"00_Executive_Summary",QV$master_summary,"#123A63")
  qv_add_styled_sheet(wb,"01_Module_Decisions",QV$master_decisions,"#178F8F")
  qv_add_styled_sheet(wb,"02_Final_Scoring",QV$final_score_map,"#1F6FB2")
  qv_add_styled_sheet(wb,"03_Item_Decision_Log",QV$final_decision_log,"#B26A00")
  qv_add_styled_sheet(wb,"04_CFA_Core_Fit",QV$master_core_metrics,"#2D6A7A")
  qv_add_styled_sheet(wb,"05_Reliability",QV$final_reliability,"#2D6A7A")
  qv_add_styled_sheet(wb,"06_Validity_Summary",QV$master_validity,"#6B5B95")
  qv_add_styled_sheet(wb,"07_Test_Retest",QV$test_retest_reliability,"#6B5B95")
  qv_add_styled_sheet(wb,"08_Invariance",QV$mi_summary,"#6B5B95")
  qv_add_styled_sheet(wb,"09_DIF",QV$dif_summary,"#B65345")
  qv_add_styled_sheet(wb,"10_Responsiveness",QV$responsiveness_mic,"#B65345")
  qv_add_styled_sheet(wb,"11_Interpretability",QV$interpretability_distributions,"#178F8F")
  qv_add_styled_sheet(wb,"12_Software_Session",qv_master_software_session(input_file),"#2D6A7A")
  qv_add_styled_sheet(wb,"13_Reporting_Guardrails",data.frame(Principle=c("No automatic item deletion","No automatic category collapsing","No MI-driven CFA modification","Percentiles are not norms","ROC/MIC thresholds are sample-dependent","Master report does not replace scientific authorship"),Meaning=c("Final exclusions are documented scientific decisions supported by accumulated evidence.","Sparse/absent ordinal categories are reported; recoding must be prespecified and justified.","Modification indices and EPC localize possible misspecification only.","Study-sample reference values cannot be labelled normal/abnormal without external norms.","Diagnostic and change thresholds require independent external validation.","The DOCX is a manuscript-ready Methods/Results foundation; literature-based Introduction/Discussion require authorship and sources."),stringsAsFactors=FALSE),"#123A63")
  openxlsx::saveWorkbook(wb,out,overwrite=TRUE)
  out
}

qv_master_blank_table_ms <- function(columns,n=3L) {
  out <- as.data.frame(matrix("",nrow=n,ncol=length(columns)),stringsAsFactors=FALSE)
  names(out) <- columns
  out
}

qv_master_adaptation_residual_display_ms <- function() {
  z <- QV$adaptation_residual_candidates
  cols <- c("Item_1","Item_2","Factor_1","Factor_2","MI","Standardized_EPC","Standardized_Residual_r","Diagnostic_Pattern")
  if(!is.null(z)&&is.data.frame(z)&&nrow(z)&&"Diagnostic_Pattern"%in%names(z)) {
    z <- z[z$Diagnostic_Pattern %in% c("LOCAL DEPENDENCE CANDIDATE","CROSS-FACTOR RESIDUAL TENSION"),,drop=FALSE]
    if(nrow(z)) return(head(z[,intersect(cols,names(z)),drop=FALSE],7L))
  }
  qv_master_blank_table_ms(cols,3L)
}
qv_master_adaptation_crossloading_display_ms <- function() {
  z <- QV$adaptation_crossloading_candidates
  cols <- c("Item","Prespecified_Factor","Candidate_Secondary_Factor","Target_Loading","Secondary_Loading","Diagnostic_Pattern")
  if(!is.null(z)&&is.data.frame(z)&&nrow(z)) return(z[,intersect(cols,names(z)),drop=FALSE])
  qv_master_blank_table_ms(cols,3L)
}
qv_master_adaptation_reassignment_display_ms <- function() {
  z <- QV$adaptation_reassignment_candidates
  cols <- c("Item","Current_Factor","Alternative_Factor","Current_Loading","Alternative_Loading","Alternative_Minus_Current","Diagnostic_Pattern")
  if(!is.null(z)&&is.data.frame(z)&&nrow(z)) return(z[,intersect(cols,names(z)),drop=FALSE])
  qv_master_blank_table_ms(cols,3L)
}
qv_master_revised_residual_display_ms <- function() {
  z <- QV$revised_residual_candidates
  cols <- c("Item_1","Item_2","Factor_1","Factor_2","MI","Standardized_EPC","Standardized_Residual_r","Diagnostic_Pattern")
  if(!is.null(z)&&is.data.frame(z)&&nrow(z)&&"Diagnostic_Pattern"%in%names(z)) {
    z <- z[z$Diagnostic_Pattern %in% c("LOCAL DEPENDENCE CANDIDATE","CROSS-FACTOR RESIDUAL TENSION"),,drop=FALSE]
    if(nrow(z)) return(head(z[,intersect(cols,names(z)),drop=FALSE],7L))
  }
  qv_master_blank_table_ms(cols,3L)
}
qv_master_revised_crossloading_display_ms <- function() {
  z <- QV$revised_crossloading_candidates
  cols <- c("Item","Prespecified_Factor","Candidate_Secondary_Factor","Target_Loading","Secondary_Loading","Diagnostic_Pattern")
  if(!is.null(z)&&is.data.frame(z)&&nrow(z)) return(z[,intersect(cols,names(z)),drop=FALSE])
  qv_master_blank_table_ms(cols,3L)
}
qv_master_revised_reassignment_display_ms <- function() {
  z <- QV$revised_reassignment_candidates
  cols <- c("Item","Current_Factor","Alternative_Factor","Current_Loading","Alternative_Loading","Alternative_Minus_Current","Diagnostic_Pattern")
  if(!is.null(z)&&is.data.frame(z)&&nrow(z)) return(z[,intersect(cols,names(z)),drop=FALSE])
  qv_master_blank_table_ms(cols,3L)
}

qv_master_low_reliability_domains_ms <- function() {
  z <- QV$final_reliability
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(character())
  cols <- intersect(c("Cronbach_Alpha","Ordinal_Alpha","McDonalds_Omega","Composite_Reliability_CR"),names(z))
  if(!length(cols)) return(character())
  low <- apply(z[,cols,drop=FALSE],1,function(r){x<-suppressWarnings(as.numeric(r)); any(is.finite(x)&x<.70)})
  as.character(z$Domain[low])
}
qv_master_item_deleted_ms <- function() {
  low <- qv_master_low_reliability_domains_ms()
  z <- QV$final_item_if_deleted
  if(!length(low)||is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame())
  z <- z[as.character(z$Domain)%in%low,,drop=FALSE]
  if(!nrow(z)) return(data.frame())
  cur <- QV$final_reliability[,intersect(c("Domain","Cronbach_Alpha"),names(QV$final_reliability)),drop=FALSE]
  z$Current_Cronbach_Alpha <- cur$Cronbach_Alpha[match(z$Domain,cur$Domain)]
  z$Change_if_Deleted <- round(suppressWarnings(as.numeric(z$Alpha_if_Deleted))-suppressWarnings(as.numeric(z$Current_Cronbach_Alpha)),4)
  z$Diagnostic_Note <- ifelse(is.finite(z$Change_if_Deleted)&z$Change_if_Deleted>.02,"Alpha would increase by >0.02; review item content and structural evidence.","Deletion does not materially improve alpha.")
  keep <- intersect(c("Domain","Item","Corrected_Item_Rest","Current_Cronbach_Alpha","Alpha_if_Deleted","Change_if_Deleted","Diagnostic_Note"),names(z))
  z[,keep,drop=FALSE]
}

qv_write_master_docx <- function(input_file) {
  outdir <- qv_output_dir(input_file)
  target <- file.path(outdir,"16_Master_Scientific_Report.docx")
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, qv_get_setting("Instrument_Name","Questionnaire"), style="heading 1")
  doc <- officer::body_add_par(doc, "Master Psychometric Validation Report", style="heading 2")
  doc <- officer::body_add_par(doc, paste0(qv_get_setting("Study_Name","Validation study"), " | QuestionnaireValidator v1.14.1-rc1"), style="Normal")
  doc <- officer::body_add_par(doc, "Purpose", style="heading 1")
  doc <- officer::body_add_par(doc, "This automatically generated document consolidates the completed psychometric pipeline into a manuscript-ready Methods/Results foundation and a transparent decision trail. It does not recalculate statistics and does not replace scientific authorship, literature review or journal-specific reporting requirements.", style="Normal")
  doc <- qv_master_add_table(doc,"Executive decision summary",QV$master_summary,50,9)
  doc <- qv_master_add_table(doc,"Module-by-module decision trail",QV$master_decisions,50,8)
  doc <- officer::body_add_break(doc)
  doc <- officer::body_add_par(doc,"Methods",style="heading 1")
  doc <- officer::body_add_par(doc,"Statistical software",style="heading 2")
  doc <- officer::body_add_par(doc,qv_master_software_sentence(input_file),style="Normal")
  for (x in qv_master_methods_paragraphs()) doc <- officer::body_add_par(doc,x,style="Normal")
  doc <- officer::body_add_par(doc,"Results",style="heading 1")
  for (x in qv_master_results_paragraphs()) doc <- officer::body_add_par(doc,x,style="Normal")
  doc <- qv_master_add_table(doc,"Final scoring structure",QV$final_score_map,40,8.5)
  doc <- qv_master_add_table(doc,"Final item decision log",QV$final_decision_log,50,7.5)
  doc <- qv_master_add_table(doc,"Independent/final CFA fit",QV$master_core_metrics,20,8)
  doc <- qv_master_add_table(doc,"Internal consistency",QV$final_reliability,20,8)
  doc <- qv_master_add_table(doc,"Construct validity: AVE and CR",QV$construct_ave_cr,20,8)
  doc <- qv_master_add_table(doc,"Criterion validity",QV$criterion_results,20,7.5)
  doc <- qv_master_add_table(doc,"Known-groups validity",QV$known_groups_results,20,7.5)
  doc <- qv_master_add_table(doc,"Test-retest reliability and measurement error",QV$test_retest_reliability,20,7.5)
  doc <- qv_master_add_table(doc,"Measurement invariance",QV$mi_summary,20,7.5)
  doc <- qv_master_add_table(doc,"Differential item functioning",QV$dif_summary,20,7.5)
  doc <- qv_master_add_table(doc,"Responsiveness and MIC/MDC context",QV$responsiveness_mic,20,7.5)
  doc <- qv_master_add_table(doc,"Score interpretability",QV$interpretability_distributions,20,7.5)
  doc <- officer::body_add_par(doc,"Selected figures",style="heading 1")
  figdir <- file.path(outdir,"Figures")
  figs <- c("Figure_19_CFA_Standardized_Loadings.png","Figure_23_Final_Reliability_Profile.png","Figure_38_Measurement_Invariance_Fit_Changes.png","Figure_40_DIF_Effect_Sizes.png","Figure_42_Responsiveness_Anchor_Profile.png","Figure_46_Final_Score_Distributions.png")
  caps <- c(if(qv_is_revised_posthoc()) "Figure 1. Standardized loadings in the post-hoc developmental CFA." else "Figure 1. Standardized loadings in the independent CFA.","Figure 2. Internal-consistency profile of candidate factors.","Figure 3. Practical fit changes across measurement-invariance levels.","Figure 4. DIF effect-size screening.","Figure 5. Change scores across global-change anchor groups.","Figure 6. Final score distributions in the study sample.")
  for(i in seq_along(figs)) doc <- qv_master_add_figure(doc,file.path(figdir,figs[i]),caps[i])
  doc <- officer::body_add_par(doc,"Scientific interpretation and guardrails",style="heading 1")
  guards <- c(
    "The final model is supported by accumulated evidence across development and validation stages; no single threshold determined item retention.",
    "A statistically significant diagnostic does not automatically imply a practically important psychometric problem. Effect magnitude, precision and convergence of evidence remain central.",
    "Group-specific descriptive reference values are reported only when sufficient measurement invariance was established.",
    "Candidate ROC and MIC thresholds are sample-dependent and require independent validation before clinical use.",
    "Empirical percentiles describe this study sample only; they are not population norms or clinical categories.",
    "This report intentionally contains no literature-based Discussion. Scientific interpretation against prior research should be written by the investigator using appropriate external sources."
  )
  for(g in guards) doc <- officer::body_add_par(doc,paste0("• ",g),style="Normal")
  print(doc,target=target)
  target
}

qv_write_master_docx_fallback <- function(input_file, technical_error="") {
  # Last-resort fail-soft Word output. This function intentionally uses only
  # simple officer paragraphs/tables so a reporting edge case can never make
  # 16_Master_Scientific_Report.docx disappear after analyses completed.
  outdir <- qv_output_dir(input_file)
  target <- file.path(outdir,"16_Master_Scientific_Report.docx")
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc,paste0(qv_get_setting("Instrument_Name","Questionnaire")," — psychometric validation report"),style="heading 1")
  doc <- officer::body_add_par(doc,"Fail-soft scientific reporting summary",style="heading 2")
  doc <- officer::body_add_par(doc,"The analytical modules completed, but the full manuscript renderer encountered a technical reporting error. The results below are drawn from the current run only; no statistics were recalculated.",style="Normal")
  if(nzchar(technical_error)) doc <- officer::body_add_par(doc,paste0("Reporting diagnostic: ",technical_error),style="Normal")
  if(!is.null(QV$master_summary)&&is.data.frame(QV$master_summary)&&nrow(QV$master_summary)) doc <- flextable::body_add_flextable(doc,qv_master_ft_ms(QV$master_summary,8.5))
  if(!is.null(QV$criterion_results)&&is.data.frame(QV$criterion_results)&&nrow(QV$criterion_results)) {
    doc <- officer::body_add_par(doc,"Criterion validity",style="heading 2")
    doc <- officer::body_add_par(doc,paste0("Overall decision: ",qv_master_first(QV$criterion_decision,"Not available")),style="Normal")
    doc <- flextable::body_add_flextable(doc,qv_master_ft_ms(qv_master_criterion_ms(),7.8))
  }
  if(!is.null(QV$known_groups_results)&&is.data.frame(QV$known_groups_results)&&nrow(QV$known_groups_results)) {
    doc <- officer::body_add_par(doc,"Known-groups validity",style="heading 2")
    doc <- flextable::body_add_flextable(doc,qv_master_ft_ms(qv_master_known_groups_ms(),7.8))
  }
  doc <- officer::body_add_par(doc,"Complete module-level Excel and TXT outputs remain the authoritative technical record for this run.",style="Normal")
  print(doc,target=target)
  target
}


qv_master_integrated_structural_review_ms <- function() {
  if(qv_is_adaptation() || qv_is_revised_posthoc()) return(data.frame())
  er <- qv_master_esem_reassignment_candidates_ms()
  items <- unique(c(
    if(!is.null(QV$efa_recommendations)&&is.data.frame(QV$efa_recommendations)&&nrow(QV$efa_recommendations)) as.character(QV$efa_recommendations$Item) else character(),
    if(is.data.frame(er)&&nrow(er)&&"Item"%in%names(er)) as.character(er$Item) else character()
  ))
  rr_top <- data.frame()
  if(!is.null(QV$cfa_residual_covariance_review) && is.data.frame(QV$cfa_residual_covariance_review) && nrow(QV$cfa_residual_covariance_review)) {
    rr_top <- QV$cfa_residual_covariance_review
    if("MI"%in%names(rr_top)) rr_top <- rr_top[order(-suppressWarnings(as.numeric(rr_top$MI))),,drop=FALSE]
    rr_top <- utils::head(rr_top,7L)
    items <- unique(c(items,as.character(rr_top$Item_1),as.character(rr_top$Item_2)))
  }
  items <- items[!is.na(items)&nzchar(items)]
  if(!length(items)) return(data.frame())
  rows <- lapply(items,function(it){
    efa <- "—"; cfa <- "—"; esem <- "—"; hits <- 0L
    if(!is.null(QV$efa_recommendations)&&is.data.frame(QV$efa_recommendations)&&nrow(QV$efa_recommendations)&&it%in%QV$efa_recommendations$Item){
      r<-QV$efa_recommendations[QV$efa_recommendations$Item==it,,drop=FALSE]
      efa<-if("Combined_Reason"%in%names(r))as.character(r$Combined_Reason[1]) else if("Recommendation"%in%names(r))as.character(r$Recommendation[1]) else "EFA review signal"
      hits<-hits+1L
    }
    pairs <- character()
    if(is.data.frame(rr_top)&&nrow(rr_top)) {
      rr<-rr_top
      for(j in seq_len(nrow(rr))) {
        if(as.character(rr$Item_1[j])==it) pairs<-c(pairs,as.character(rr$Item_2[j]))
        if(as.character(rr$Item_2[j])==it) pairs<-c(pairs,as.character(rr$Item_1[j]))
      }
    }
    if(length(pairs)){cfa<-paste0("Local-dependence pair with ",paste(unique(pairs),collapse=", "));hits<-hits+1L}
    if(is.data.frame(er)&&nrow(er)&&it%in%er$Item){
      r<-er[er$Item==it,,drop=FALSE]
      esem<-paste0(as.character(r$Reassignment_candidates[1]),"; ",sub(" —.*$","",as.character(r$Interpretation[1])))
      hits<-hits+1L
    }
    interpretation <- if(hits>=3)"Converging EFA, CFA and ESEM evidence; high-priority structural review" else if(hits==2)"Two structural diagnostics converge; substantive review recommended" else "Single-method review signal; interpret with item content and factor meaning"
    priority <- if(hits>=2)"High" else "Moderate"
    data.frame(Item=it,`EFA signal`=efa,`CFA signal`=cfa,`ESEM signal`=esem,`Integrated interpretation`=interpretation,`Review priority`=priority,check.names=FALSE,stringsAsFactors=FALSE)
  })
  out<-do.call(rbind,rows)
  out<-out[order(match(out$`Review priority`,c("High","Moderate")),out$Item),,drop=FALSE]
  rownames(out)<-NULL
  out
}

qv_master_revised_stability_model_ms <- function() {
  z<-QV$revised_posthoc_model_stability
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame())
  count_rows <- grepl("model fits$",z$Metric)
  data.frame(Metric=z$Metric,Median=as.character(z$Median),`10th-90th percentile`=ifelse(count_rows,"—",paste0(z$P10," - ",z$P90)),Interpretation=z$Interpretation,check.names=FALSE,stringsAsFactors=FALSE)
}
qv_master_revised_admissibility_ms <- function() {
  z<-QV$revised_posthoc_admissibility_summary
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame())
  data.frame(Diagnostic=z$Diagnostic,Count=z$Count,Percent=paste0(sprintf("%.1f",z$Percent),"%"),check.names=FALSE,stringsAsFactors=FALSE)
}
qv_master_revised_factor_correlation_ms <- function() {
  z<-QV$revised_posthoc_factor_correlation_review
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame())
  data.frame(`Factor 1`=z$Factor_1,`Factor 2`=z$Factor_2,Correlation=sprintf("%.3f",as.numeric(z$Standardized_Correlation)),Interpretation=z$Interpretation,check.names=FALSE,stringsAsFactors=FALSE)
}
qv_master_revised_stability_item_ms <- function() {
  z<-QV$revised_posthoc_item_stability
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame())
  data.frame(Item=z$Item,Factor=z$Factor,`Median loading`=sprintf("%.3f",z$Median_Loading),`10th-90th percentile`=paste0(sprintf("%.3f",z$P10)," - ",sprintf("%.3f",z$P90)),`Admissible models with |loading| >= .40 (%)`=sprintf("%.1f",z$Models_Loading_ge_40_Percent),Interpretation=z$Interpretation,check.names=FALSE,stringsAsFactors=FALSE)
}
qv_write_master_report <- function(input_file) {
  outdir <- qv_output_dir(input_file)
  dir.create(outdir, showWarnings = FALSE, recursive = TRUE)

  result <- list(excel_file = NA_character_, text_file = NA_character_, word_file = NA_character_)
  errors <- character()

  txt <- file.path(outdir, "16_Master_Final_Report.txt")
  tryCatch({
    writeLines(qv_master_text(), txt, useBytes = TRUE)
    if (!file.exists(txt) || file.info(txt)$size <= 0) stop("TXT file was not created correctly.")
    result$text_file <- txt
  }, error = function(e) errors <<- c(errors, paste0("TXT: ", conditionMessage(e))))

  tryCatch({
    xlsx <- qv_write_master_excel(input_file)
    if (!file.exists(xlsx) || file.info(xlsx)$size <= 0) stop("Excel file was not created correctly.")
    result$excel_file <- xlsx
  }, error = function(e) errors <<- c(errors, paste0("Excel: ", conditionMessage(e))))

  tryCatch({
    docx <- qv_write_master_docx(input_file)
    if (!file.exists(docx) || file.info(docx)$size <= 0) stop("Word file was not created correctly.")
    result$word_file <- docx
  }, error = function(e) {
    primary_msg <- conditionMessage(e)
    # A reporting edge case must not make the Scientific Report disappear.
    # Attempt a deliberately simple fail-soft Word report before returning.
    fb <- tryCatch(qv_write_master_docx_fallback(input_file,primary_msg),error=function(e2) e2)
    if(is.character(fb) && length(fb)==1L && file.exists(fb) && file.info(fb)$size>0) {
      result$word_file <<- fb
      errors <<- c(errors,paste0("Word full-renderer fallback used: ",primary_msg))
    } else {
      fb_msg <- if(inherits(fb,"error")) conditionMessage(fb) else "fallback Word file was not created correctly"
      errors <<- c(errors,paste0("Word: ",primary_msg," | fallback: ",fb_msg))
    }
  })

  result$errors <- errors
  result$all_created <- all(vapply(result[c("excel_file","text_file","word_file")], function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && file.exists(x) && file.info(x)$size > 0
  }, logical(1)))

  if (length(errors)) {
    warning(
      paste0(
        "Master reporting completed with output error(s):
- ",
        paste(errors, collapse = "
- "),
        "
Successfully created master files remain available in: ", outdir
      ),
      call. = FALSE
    )
  }

  result
}

# ==============================================================================
# QuestionnaireValidator v1.7.12 - manuscript-level Master Scientific Report
# Curated article-style Methods/Results output. Full technical audit remains in
# 16_Master_Decision_Summary.xlsx and module Excel workbooks.
# ==============================================================================

qv_master_main_n <- function() {
  candidates <- c(
    if(!is.null(QV$data_quality_summary) && "Participants" %in% names(QV$data_quality_summary)) QV$data_quality_summary$Participants[1] else NA,
    if(!is.null(QV$input_summary) && "N" %in% names(QV$input_summary)) QV$input_summary$N[1] else NA,
    if(!is.null(QV$main_raw) && is.data.frame(QV$main_raw)) nrow(QV$main_raw) else NA
  )
  x <- suppressWarnings(as.numeric(candidates))
  x <- x[is.finite(x) & x > 0]
  if(length(x)) as.integer(x[1]) else NA_integer_
}

qv_master_efa_n <- function() {
  z <- suppressWarnings(as.numeric(qv_master_metric(QV$efa_summary, "Participants", NA_character_)))
  if(is.finite(z)) return(as.integer(z))
  if(!is.null(QV$item_analysis_sample) && is.data.frame(QV$item_analysis_sample)) return(nrow(QV$item_analysis_sample))
  NA_integer_
}

qv_master_cap01 <- function(x) {
  y <- suppressWarnings(as.numeric(x))
  ifelse(is.finite(y), pmin(1, pmax(0, y)), y)
}

qv_master_known_groups_prespecified <- function() {
  plan <- QV$input_v22$known_groups_plan
  !is.null(plan) && is.data.frame(plan) && nrow(plan) > 0L
}

qv_master_internal_consistency_decision <- function() {
  if(is.null(QV$final_reliability) || !nrow(QV$final_reliability)) return("not available")
  if("Assessment" %in% names(QV$final_reliability) && any(grepl("REVIEW", QV$final_reliability$Assessment, ignore.case=TRUE), na.rm=TRUE)) return("REVIEW")
  "SUPPORTED / ADEQUATE TO GOOD"
}

qv_master_test_retest_available <- function() {
  !is.null(QV$test_retest_reliability) && is.data.frame(QV$test_retest_reliability) && nrow(QV$test_retest_reliability) > 0 &&
    !grepl("^SKIPPED", qv_master_first(QV$test_retest_decision, ""), ignore.case=TRUE)
}

qv_master_responsiveness_available <- function() {
  !is.null(QV$responsiveness_mic) && is.data.frame(QV$responsiveness_mic) && nrow(QV$responsiveness_mic) > 0 &&
    !grepl("^SKIPPED", qv_master_first(QV$responsiveness_decision, ""), ignore.case=TRUE)
}

qv_master_test_retest_agreement_review <- function() {
  a <- QV$test_retest_agreement
  if(is.null(a) || !is.data.frame(a) || !nrow(a) || !"Proportional_Bias_Assessment" %in% names(a)) return(FALSE)
  any(grepl("REVIEW", as.character(a$Proportional_Bias_Assessment), ignore.case=TRUE), na.rm=TRUE)
}

qv_master_test_retest_interpretation <- function() {
  d <- qv_master_first(QV$test_retest_decision, "REVIEW")
  if(grepl("^SUPPORTED$", d, ignore.case=TRUE) && qv_master_test_retest_agreement_review()) return("SUPPORTED — AGREEMENT REVIEW SIGNAL PRESENT")
  d
}

qv_master_display_score <- function(x) {
  y <- sub("^Score_", "", as.character(x))
  gsub("_", " ", y, fixed=TRUE)
}

qv_master_higher_score_sentence <- function() {
  x <- trimws(qv_get_setting("Higher_Score_Meaning", ""))
  if(!nzchar(x)) return("Higher scores indicate more of the measured construct.")
  if(grepl("^higher scores?", x, ignore.case=TRUE)) {
    x <- sub("^[Hh]igher scores?\\s*=\\s*", "Higher scores indicate ", x)
    if(!grepl("[.!?]$", x)) x <- paste0(x, ".")
    return(x)
  }
  x <- sub("^[Bb]etter functioning$", "better functioning", x)
  paste0("Higher scores indicate ", tolower(substr(x,1,1)), substr(x,2,nchar(x)), if(grepl("[.!?]$",x)) "" else ".")
}

qv_master_reliability_narrative <- function() {
  d <- qv_master_first(QV$test_retest_decision, "not available")
  if(is.null(QV$test_retest_reliability) || !nrow(QV$test_retest_reliability)) return("Test-retest reliability was not available for this run.")
  rr <- range(QV$test_retest_reliability$ICC, na.rm=TRUE)
  nn <- range(QV$test_retest_reliability$N_Paired, na.rm=TRUE)
  n_txt <- if(length(nn) && all(is.finite(nn)) && nn[1]==nn[2]) paste0("Paired T1-T2 data were available for n=",as.integer(nn[1])," participants. ") else "Paired T1-T2 sample sizes are reported by score. "
  agreement_txt <- if(qv_master_test_retest_agreement_review()) " At least one score showed a proportional-bias review signal; this does not negate the ICC result but requires agreement-focused interpretation." else ""
  paste0(n_txt,"Test-retest ICC values ranged from ", sprintf("%.2f",rr[1]), " to ", sprintf("%.2f",rr[2]), ". Overall test-retest reliability decision: ", d, ".",agreement_txt," ICC quantified relative reliability, while SEM and MDC95 quantified absolute measurement error. Mean T2-T1 change and Bland-Altman limits of agreement described systematic and individual-level agreement. Proportional bias was screened using regression of the T2-T1 difference on the participant mean, with slope, 95% CI and p value reported separately from ICC.")
}

qv_master_module_reason <- function(module, default = "") {
  m <- QV$modules
  if (is.null(m) || !is.data.frame(m) || !nrow(m) || !all(c("Module","Status","Reason") %in% names(m))) return(default)
  z <- m[as.character(m$Module) == module, , drop = FALSE]
  if (!nrow(z)) return(default)
  status <- trimws(as.character(z$Status[nrow(z)]))
  reason <- trimws(as.character(z$Reason[nrow(z)]))
  detail <- if ("N_or_Detail" %in% names(z)) trimws(as.character(z$N_or_Detail[nrow(z)])) else ""
  parts <- c(if(nzchar(status)) status else NULL, if(nzchar(reason)) reason else NULL, if(nzchar(detail)) detail else NULL)
  if (!length(parts)) return(default)
  paste(parts, collapse = " — ")
}

qv_master_invariance_dif_narrative <- function() {
  if(!is.null(QV$mi_summary) && is.data.frame(QV$mi_summary) && nrow(QV$mi_summary)) {
    mi <- paste(paste0(QV$mi_summary$Group_Variable, ": ", QV$mi_summary$Overall_Decision), collapse="; ")
    return(paste0("Measurement-invariance results were: ",mi,". The table below reports the fit indices and practical changes used for the sequential decision; robust chi-square difference tests remain supplementary in the technical workbook."))
  }
  module_reason <- qv_master_module_reason("Measurement invariance")
  decision <- qv_master_first(QV$mi_decision, "not available")
  if (!is.na(module_reason) && nzchar(module_reason)) {
    return(paste0("Measurement invariance was not available for confirmatory interpretation in this run. Program diagnostic: ", module_reason, ". No partial-invariance rescue or automatic category merging was attempted."))
  }
  paste0("Measurement invariance was not available for confirmatory interpretation in this run. Program decision: ", decision, ".")
}


qv_master_fmt_num <- function(x,d=3) {
  y <- suppressWarnings(as.numeric(x))
  ifelse(is.finite(y),format(round(y,d),nsmall=d,trim=TRUE),as.character(x))
}

# Publication-report language helpers. Avoid machine-like forms such as
# "1 factor(s)" and keep generated prose manuscript-ready.
qv_master_plural <- function(n, singular, plural=paste0(singular, "s")) {
  n <- suppressWarnings(as.integer(n))
  if (!is.finite(n)) return(plural)
  if (n == 1L) singular else plural
}
qv_master_count <- function(n, singular, plural=paste0(singular, "s")) {
  paste0(n, " ", qv_master_plural(n, singular, plural))
}

qv_master_display_text <- function(x) {
  y <- as.character(x)
  y <- gsub("p\\s*=\\s*<\\s*", "p < ", y, perl=TRUE, ignore.case=TRUE)
  y <- gsub("p\\s*=\\s*>\\s*", "p > ", y, perl=TRUE, ignore.case=TRUE)
  y <- gsub(">=", "≥", y, fixed=TRUE)
  y <- gsub("<=", "≤", y, fixed=TRUE)
  y <- gsub("(^|[^0-9])\\.([0-9]+)", "\\10.\\2", y, perl=TRUE)
  # Repair common plain-text statistical symbols before Word rendering.
  y <- gsub("\\bchi[- ]?square(d)?\\b", "χ²", y, perl=TRUE, ignore.case=TRUE)
  y <- gsub("\\bomega\\b", "ω", y, perl=TRUE, ignore.case=TRUE)
  y <- gsub("\\balpha\\b", "α", y, perl=TRUE, ignore.case=TRUE)
  y
}

qv_master_body <- function(doc,text,bold=FALSE,italic=FALSE,size=10.5,align="left",keep=FALSE,space_after=5) {
  officer::body_add_fpar(
    doc,
    officer::fpar(
      officer::ftext(qv_master_display_text(text),officer::fp_text(font.family="Times New Roman",hansi.family="Times New Roman",font.size=size,bold=bold,italic=italic,color="#000000")),
      fp_p=officer::fp_par(text.align=align,line_spacing=1.08,padding.bottom=space_after,keep_with_next=keep)
    )
  )
}

# Compact student/reviewer-facing interpretation note placed directly below a table.
qv_master_note <- function(doc,text) {
  officer::body_add_fpar(
    doc,
    officer::fpar(
      officer::ftext("Note: ",officer::fp_text(font.family="Times New Roman",hansi.family="Times New Roman",font.size=8.8,bold=TRUE,italic=TRUE,color="#333333")),
      officer::ftext(qv_master_display_text(text),officer::fp_text(font.family="Times New Roman",hansi.family="Times New Roman",font.size=8.8,italic=TRUE,color="#333333")),
      # Keep the Note visually attached to its table, then leave roughly one
      # manuscript line before the next logical block.
      fp_p=officer::fp_par(text.align="left",line_spacing=1.0,padding.top=0,padding.bottom=15)
    )
  )
}

qv_master_fmt_p <- function(x) {
  y <- suppressWarnings(as.numeric(x))
  vapply(y,function(v) {
    if(!is.finite(v)) return(NA_character_)
    if(v < .001) return("< 0.001")
    sprintf("%.3f",v)
  },character(1))
}

qv_master_floor_ceiling_reference <- function() {
  "Floor or ceiling effects >15% at a score boundary are flagged for review."
}

qv_master_h1 <- function(doc,text) {
  officer::body_add_fpar(doc,officer::fpar(
    officer::ftext(text,officer::fp_text(font.family="Times New Roman",hansi.family="Times New Roman",font.size=14,bold=TRUE,color="#000000")),
    fp_p=officer::fp_par(padding.top=9,padding.bottom=5,keep_with_next=TRUE)
  ))
}
qv_master_h2 <- function(doc,text) {
  officer::body_add_fpar(doc,officer::fpar(
    officer::ftext(text,officer::fp_text(font.family="Times New Roman",hansi.family="Times New Roman",font.size=11.5,bold=TRUE,color="#000000")),
    fp_p=officer::fp_par(padding.top=7,padding.bottom=3,keep_with_next=TRUE)
  ))
}
qv_master_caption <- function(doc,prefix,text,center=FALSE) {
  officer::body_add_fpar(doc,officer::fpar(
    officer::ftext(prefix,officer::fp_text(font.family="Times New Roman",hansi.family="Times New Roman",font.size=9,bold=TRUE)),
    officer::ftext(qv_master_display_text(text),officer::fp_text(font.family="Times New Roman",hansi.family="Times New Roman",font.size=9)),
    # Table title remains attached to the table itself, but is separated from
    # preceding narrative/Note/table by approximately one manuscript line.
    # Figure captions remain attached directly to the figure.
    fp_p=officer::fp_par(text.align=if(center)"center" else "left",padding.top=if(center)0 else 17,padding.bottom=if(center)15 else 1,keep_with_next=!center)
  ))
}

qv_master_ft_ms <- function(df,font_size=8.3,widths=NULL) {
  if(is.null(df)||!is.data.frame(df)||!nrow(df)) df <- data.frame(Message="Not available",stringsAsFactors=FALSE)
  z <- df
  names(z) <- qv_master_display_text(gsub("_"," ",names(z),fixed=TRUE))
  for(nm in names(z)) {
    if(is.numeric(z[[nm]])) z[[nm]] <- format(round(z[[nm]],3),nsmall=3,trim=TRUE)
    else if(is.character(z[[nm]])) z[[nm]] <- qv_master_display_text(z[[nm]])
  }
  ft <- flextable::flextable(z)
  ft <- flextable::theme_booktabs(ft)
  ft <- flextable::font(ft,fontname="Times New Roman",part="all")
  ft <- flextable::fontsize(ft,size=font_size,part="all")
  ft <- flextable::bold(ft,part="header")
  # Publication-facing tables deliberately avoid spreadsheet-style zebra striping
  # and strong fills. A very light blue-grey header is retained as the QVal accent.
  ft <- flextable::bg(ft,bg="#EEF3F6",part="header")
  ft <- flextable::color(ft,color="#1F2933",part="header")
  ft <- flextable::align(ft,align="center",part="header")
  nm_low <- tolower(names(z))
  narrative <- grepl("interpretation|what to review|suggested.*action|review signal|rationale|reason|evidence|message|note|description|details|items$|item pair|model$|property|metric|diagnostic|criterion|hypothesis|method|population",nm_low)
  center_cols <- names(z)[!narrative]
  left_cols <- names(z)[narrative]
  if(length(center_cols)) ft <- flextable::align(ft,j=center_cols,align="center",part="body")
  if(length(left_cols)) ft <- flextable::align(ft,j=left_cols,align="left",part="body")
  ft <- flextable::valign(ft,valign="top",part="all")
  ft <- flextable::padding(ft,padding.top=3,padding.bottom=3,padding.left=3,padding.right=3,part="all")
  ft <- flextable::set_table_properties(ft,layout="autofit",width=1,opts_word=list(split=FALSE,repeat_headers=TRUE,keep_with_next=FALSE))
  if(!is.null(widths) && length(widths)==ncol(z)) {
    for(j in seq_along(widths)) ft <- flextable::width(ft,j=j,width=widths[j])
  } else ft <- flextable::autofit(ft)
  ft
}


qv_master_add_table_ms <- function(doc,n,title,df,font_size=8.3,widths=NULL,max_rows=10000) {
  doc <- qv_master_caption(doc,paste0("Table ",n,". "),title,FALSE)
  if(is.null(df)||!is.data.frame(df)||!nrow(df)) return(qv_master_body(doc,"Not available.",size=9))
  z <- utils::head(df,max_rows)
  doc <- flextable::body_add_flextable(doc,qv_master_ft_ms(z,font_size,widths))
  if(nrow(df)>max_rows) doc <- qv_master_body(doc,paste0("Only the first ",max_rows," rows are shown; complete output is available in the module Excel workbook."),italic=TRUE,size=9)
  doc
}

qv_master_add_figure_ms <- function(doc,path,n,caption,width=6.15,height=4.0) {
  if(!file.exists(path)||is.na(file.info(path)$size)||file.info(path)$size<=0) return(doc)
  doc <- officer::body_add_img(doc,src=path,width=width,height=height)
  qv_master_caption(doc,paste0("Figure ",n,". "),caption,TRUE)
}

qv_master_focus_items_ms <- function() {
  if (!qv_is_adaptation()) {
    z <- QV$efa_item_diagnostics
    if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame(Message="EFA item-review signals are unavailable."))
    keep <- z$Weak_Loading_lt_40 %in% TRUE | z$Cross_Loading_ge_30 %in% TRUE | z$Low_Communality_lt_30 %in% TRUE
    z <- z[keep,,drop=FALSE]
    if(!nrow(z)) return(data.frame(Message="No EFA item-level review signals were detected. All items were forwarded to CFA."))
    sec_factor <- if("Second_Factor" %in% names(z)) z$Second_Factor else rep(NA_character_,nrow(z))
    near_equal <- z$Cross_Loading_ge_30 %in% TRUE &
      is.finite(suppressWarnings(as.numeric(z$Primary_Absolute_Loading))) &
      is.finite(suppressWarnings(as.numeric(z$Second_Absolute_Loading))) &
      abs(suppressWarnings(as.numeric(z$Primary_Absolute_Loading)) - suppressWarnings(as.numeric(z$Second_Absolute_Loading))) < .10
    action <- vapply(seq_len(nrow(z)), function(i) {
      weak <- isTRUE(z$Weak_Loading_lt_40[i]); cross <- isTRUE(z$Cross_Loading_ge_30[i]); lowh <- isTRUE(z$Low_Communality_lt_30[i]); ne <- isTRUE(near_equal[i])
      if(ne && weak) "High-priority review: reassignment, revision, or removal."
      else if(ne) "High-priority factor-assignment review."
      else if(weak && cross) "High-priority review: reassignment, revision, or removal."
      else if(lowh && (weak || cross)) "High-priority review of item relevance and assignment."
      else if(weak) "Review content; consider revision or removal."
      else if(cross) "Review factor assignment / conceptual ambiguity."
      else if(lowh) "Review item relevance to the factor solution."
      else "No action required."
    }, character(1))
    review_signal <- as.character(z$EFA_Reason)
    review_signal[near_equal] <- ifelse(grepl("primary loading",review_signal[near_equal],ignore.case=TRUE),
      "primary loading < 0.40; near-equal cross-loading", "near-equal cross-loading")
    out <- data.frame(
      Item=z$Item,
      Primary_Factor=z$Primary_Factor,
      Primary_Loading=z$Primary_Absolute_Loading,
      Secondary_Factor=ifelse(z$Cross_Loading_ge_30 %in% TRUE,sec_factor,"—"),
      Secondary_Loading=ifelse(z$Cross_Loading_ge_30 %in% TRUE,z$Second_Absolute_Loading,NA_real_),
      Communality_h2=z$Communality_h2,
      Review_Signal=review_signal,
      Suggested_Investigator_Action=action,
      stringsAsFactors=FALSE
    )
    pf_num <- suppressWarnings(as.integer(gsub("[^0-9]","",as.character(out$Primary_Factor))))
    ord <- order(pf_num, -suppressWarnings(as.numeric(out$Primary_Loading)), as.character(out$Item), na.last=TRUE)
    out <- out[ord,,drop=FALSE]; rownames(out) <- NULL
    return(out)
  }
  if(is.null(QV$final_decision_log)||!nrow(QV$final_decision_log)) return(data.frame(Message="Not available"))
  z <- QV$final_decision_log
  keep <- grepl("EXCLUDED|REVIEW", z$Final_Status, ignore.case=TRUE) |
    grepl("redund|weak|communal|missing|floor|ceiling|cross|ambigu|sparse", z$Evidence_Summary, ignore.case=TRUE)
  z <- z[keep,,drop=FALSE]
  if(!nrow(z)) return(data.frame(Message="No focused item-level review signals remained after final scoring."))
  data.frame(Item=z$Item,Domain=z$Domain,Evidence=z$Evidence_Summary,Final_Decision=z$Final_Status,stringsAsFactors=FALSE)
}

qv_master_metric_value <- function(tab, metric, default=NA_character_) {
  if(is.null(tab) || !is.data.frame(tab) || !nrow(tab) || !all(c("Metric","Value") %in% names(tab))) return(default)
  i <- match(metric, as.character(tab$Metric))
  if(is.na(i)) return(default)
  as.character(tab$Value[i])
}

qv_master_cfa_ms <- function() {
  z <- QV$master_core_metrics
  if(is.null(z)||!nrow(z)) return(data.frame(Message="Not available"))
  if("Section" %in% names(z)) {
    z <- z[!z$Section %in% c("Final CFA","Revised final CFA"),,drop=FALSE]
    if(!qv_is_adaptation()) z <- z[!grepl("Higher-order",z$Section,ignore.case=TRUE),,drop=FALSE]
  }
  if("Model" %in% names(z) && !qv_is_adaptation()) z <- z[!grepl("Higher-order",z$Model,ignore.case=TRUE),,drop=FALSE]
  cols <- intersect(c("Section","Model","N","Items","CFI","TLI","RMSEA","RMSEA_90CI_Low","RMSEA_90CI_High","SRMR","Converged"),names(z))
  out <- z[,cols,drop=FALSE]
  if("CFI" %in% names(out)) out$CFI <- qv_master_cap01(out$CFI)
  if("TLI" %in% names(out)) out$TLI <- qv_master_cap01(out$TLI)
  if(all(c("RMSEA","RMSEA_90CI_Low","RMSEA_90CI_High") %in% names(out))) {
    out$RMSEA_90CI <- ifelse(is.finite(out$RMSEA), paste0(sprintf("%.3f",out$RMSEA)," [",sprintf("%.3f",out$RMSEA_90CI_Low),", ",sprintf("%.3f",out$RMSEA_90CI_High),"]"), NA_character_)
    out$RMSEA <- NULL; out$RMSEA_90CI_Low <- NULL; out$RMSEA_90CI_High <- NULL
  }
  assessment <- vapply(seq_len(nrow(z)), function(i) {
    rr <- z[i,,drop=FALSE]
    a <- tryCatch(qv_cfa_model_assessment(rr),error=function(e) "MODEL REQUIRES REVIEW")
    if(a=="SUPPORTED / STRONG DESCRIPTIVE FIT") "Good fit — structure supported"
    else if(a=="SUPPORTED WITH REVIEW") "Acceptable fit — structure supported with review"
    else if(a=="CANNOT ANALYSE") "Model could not be evaluated"
    else "Poor fit — candidate structure not confirmed"
  }, character(1))
  if("Converged" %in% names(out)) out$Converged <- NULL
  if(!qv_is_adaptation() && "Section" %in% names(out)) out$Section <- NULL
  if(!qv_is_adaptation() && "Model" %in% names(out)) {
    if(qv_is_revised_posthoc()) {
      k <- if(!is.null(QV$revised_posthoc_map)&&nrow(QV$revised_posthoc_map)) length(unique(QV$revised_posthoc_map$Revised_Factor)) else NA_integer_
      out$Model <- if(is.finite(k)) paste0("Researcher-specified revised ",k,"-factor CFA") else "Researcher-specified revised CFA"
    } else {
      k <- if(!is.null(QV$efa_parallel_n) && is.finite(suppressWarnings(as.numeric(QV$efa_parallel_n)))) as.integer(QV$efa_parallel_n) else NA_integer_
      out$Model <- if(is.finite(k)) paste0("EFA-derived ",k,"-factor CFA") else "EFA-derived CFA"
    }
  }
  out$Interpretation <- assessment
  preferred <- intersect(c("Model","N","Items","CFI","TLI","RMSEA_90CI","SRMR","Interpretation"),names(out))
  if(!qv_is_adaptation() && length(preferred)) out <- out[,preferred,drop=FALSE]
  out
}


qv_master_esem_fit_ms <- function() {
  z <- QV$esem_fit_summary
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame(Message="ESEM fit unavailable."))
  k_esem <- if(qv_is_revised_posthoc()) length(unique(QV$revised_posthoc_map$Revised_Factor)) else if(is.finite(suppressWarnings(as.numeric(QV$efa_primary_n))))as.integer(QV$efa_primary_n)else as.integer(QV$efa_parallel_n)
  data.frame(
    Model=if(qv_is_revised_posthoc()) paste0("Target-rotated ",k_esem,"-factor post-hoc ESEM") else paste0("Target-rotated ",k_esem,"-factor ESEM"),
    N=z$N,Items=z$Items,
    CFI=qv_master_cap01(z$CFI),TLI=qv_master_cap01(z$TLI),
    RMSEA_90CI=paste0(sprintf("%.3f",z$RMSEA)," [",sprintf("%.3f",z$RMSEA_90CI_Low),", ",sprintf("%.3f",z$RMSEA_90CI_High),"]"),
    SRMR=z$SRMR,
    Interpretation=qv_esem_fit_assessment(z),
    stringsAsFactors=FALSE
  )
}

qv_master_esem_loadings_ms <- function() {
  z <- QV$esem_loadings
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame(Message="ESEM loadings unavailable."))
  fnum <- qv_esem_factor_number(z$Factor)
  z <- z[order(fnum,-abs(as.numeric(z$Primary_Loading)),as.character(z$Item),na.last=TRUE),,drop=FALSE]
  data.frame(
    Factor=as.character(z$Factor),Item=as.character(z$Item),
    Primary_Loading=ifelse(is.finite(z$Primary_Loading),sprintf("%.3f",z$Primary_Loading),"NA"),
    Primary_95CI=as.character(z$Primary_95CI),
    Secondary_Factor=ifelse(is.na(z$Secondary_Factor)|!nzchar(as.character(z$Secondary_Factor)),"—",as.character(z$Secondary_Factor)),
    Secondary_Loading=ifelse(is.finite(z$Secondary_Loading),sprintf("%.3f",z$Secondary_Loading),"—"),
    Review=ifelse(is.na(z$Review),"",as.character(z$Review)),
    stringsAsFactors=FALSE
  )
}

qv_master_esem_reassignment_candidates_ms <- function() {
  if(qv_is_revised_posthoc()) return(data.frame())
  z <- QV$esem_loadings
  e <- QV$efa_primary_loadings
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame())

  # A reassignment candidate is defined within the independent ESEM model:
  # the strongest non-target loading exceeds the loading on the EFA-target factor.
  esem_target <- suppressWarnings(as.numeric(z$Primary_Loading))
  esem_strongest <- suppressWarnings(as.numeric(z$Secondary_Loading))
  keep <- is.finite(esem_strongest) & is.finite(esem_target) &
    abs(esem_strongest) > abs(esem_target)
  z <- z[keep,,drop=FALSE]
  if(!nrow(z)) return(data.frame())

  # Recompute after filtering so all report columns have identical row counts.
  esem_target <- suppressWarnings(as.numeric(z$Primary_Loading))
  esem_strongest <- suppressWarnings(as.numeric(z$Secondary_Loading))

  # Development-sample EFA loading that originally defined the target assignment.
  efa_loading <- rep(NA_real_,nrow(z))
  if(!is.null(e)&&is.data.frame(e)&&nrow(e) &&
     all(c("Item","Primary_Absolute_Loading") %in% names(e))) {
    jj <- match(as.character(z$Item),as.character(e$Item))
    ok <- !is.na(jj)
    efa_loading[ok] <- suppressWarnings(as.numeric(e$Primary_Absolute_Loading[jj[ok]]))
  }

  from_fac <- gsub("^Factor_","F",as.character(z$Factor))
  to_fac <- gsub("^Factor_","F",as.character(z$Secondary_Factor))
  direction <- paste0(from_fac," → ",to_fac)

  # Severity is based only on the independent ESEM contrast between the
  # strongest non-target loading and the EFA-target-factor loading.
  delta <- abs(esem_strongest) - abs(esem_target)
  severity <- ifelse(delta >= .20,"Strong reassignment signal",
                     ifelse(delta >= .10,"Moderate reassignment signal",
                            "Possible reassignment signal"))
  interpretation <- paste0(
    severity," — in the independent ESEM, ",to_fac," (",sprintf("%.3f",esem_strongest),
    ") exceeds the target-factor loading on ",from_fac," (",sprintf("%.3f",esem_target),
    "). Review item content before changing the model."
  )

  fnum <- suppressWarnings(as.integer(gsub("[^0-9]","",from_fac)))
  out <- data.frame(
    Item=as.character(z$Item),
    Reassignment_candidates=direction,
    EFA_loading=ifelse(is.finite(efa_loading),sprintf("%.3f",efa_loading),"NA"),
    ESEM_target_loading=ifelse(is.finite(esem_target),sprintf("%.3f",esem_target),"NA"),
    Strongest_ESEM_loading=ifelse(is.finite(esem_strongest),sprintf("%.3f",esem_strongest),"NA"),
    Interpretation=interpretation,
    stringsAsFactors=FALSE
  )
  out <- out[order(fnum,-delta,as.character(out$Item),na.last=TRUE),,drop=FALSE]
  rownames(out) <- NULL
  out
}

qv_master_esem_comparison_ms <- function() {
  z <- QV$esem_comparison
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame(Message="CFA/ESEM comparison unavailable."))
  out <- z
  cfa_num <- suppressWarnings(as.numeric(out$CFA)); esem_num <- suppressWarnings(as.numeric(out$ESEM))
  out$CFA <- ifelse(is.finite(cfa_num),sprintf("%.3f",cfa_num),as.character(out$CFA))
  out$ESEM <- ifelse(is.finite(esem_num),sprintf("%.3f",esem_num),as.character(out$ESEM))
  ix <- which(as.character(out$Metric)=="Meaningful cross-loadings")
  if(length(ix)) { out$CFA[ix] <- "Fixed to 0"; out$ESEM[ix] <- ifelse(is.finite(esem_num[ix]),as.character(as.integer(round(esem_num[ix]))),out$ESEM[ix]) }
  out
}

qv_master_residual_spec_ms <- function() {
  z <- QV$cfa_applied_residual_covariances
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame())
  data.frame(
    Item_Pair=paste0(z$Item_1," – ",z$Item_2),
    Prespecified=z$Prespecified,
    Rationale=ifelse(is.na(z$Rationale)|!nzchar(z$Rationale),"Not documented",z$Rationale),
    stringsAsFactors=FALSE
  )
}

qv_master_residual_review_ms <- function(max_pairs=3L) {
  z <- QV$cfa_residual_covariance_review
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame())
  if("MI" %in% names(z)) z <- z[order(-suppressWarnings(as.numeric(z$MI))),,drop=FALSE]
  z <- utils::head(z, max_pairs)
  if(!qv_is_adaptation()) {
    same <- if("Same_Factor" %in% names(z)) as.character(z$Same_Factor) else rep(NA_character_,nrow(z))
    what <- ifelse(toupper(same)=="YES",
      "Review shared wording/content or other local dependence within the factor.",
      "Review cross-factor item overlap; this may indicate broader model misspecification.")
    return(data.frame(
      Item_Pair=paste0(z$Item_1," – ",z$Item_2),
      MI=round(suppressWarnings(as.numeric(z$MI)),3),
      Residual_r=round(suppressWarnings(as.numeric(z$Standardized_Residual_r)),3),
      Same_Factor=same,
      What_to_review=what,
      stringsAsFactors=FALSE
    ))
  }
  z$Priority <- if(nrow(z)) c("PRIMARY", rep("Secondary", max(0L,nrow(z)-1L))) else character()
  cols <- intersect(c("Item_1","Item_2","MI","Standardized_EPC","Standardized_Residual_r","Same_Factor","Priority","Status"),names(z))
  z[,cols,drop=FALSE]
}

qv_master_mi_top10_ms <- function(max_pairs=10L) {
  mi <- QV$cfa_modification_indices_reporting
  if(is.null(mi)||!is.data.frame(mi)||!nrow(mi)) mi <- QV$cfa_modification_indices
  if(is.null(mi)||!is.data.frame(mi)||!nrow(mi)) return(data.frame())
  z <- mi[mi$op == "~~" & mi$lhs != mi$rhs,,drop=FALSE]
  if(!nrow(z)) return(data.frame())
  z <- z[order(-suppressWarnings(as.numeric(z$mi))),,drop=FALSE]
  z <- utils::head(z,max_pairs)
  rr <- QV$cfa_residual_long_reporting
  if(is.null(rr)||!is.data.frame(rr)||!nrow(rr)) rr <- QV$cfa_residual_long
  pair_key <- function(a,b) paste(pmin(as.character(a),as.character(b)),pmax(as.character(a),as.character(b)),sep="||")
  resid <- rep(NA_real_,nrow(z))
  if(!is.null(rr)&&is.data.frame(rr)&&nrow(rr)) {
    j <- match(pair_key(z$lhs,z$rhs),pair_key(rr$Item_1,rr$Item_2))
    ok <- !is.na(j); resid[ok] <- suppressWarnings(as.numeric(rr$Residual_Correlation[j[ok]]))
  }
  mi_val <- suppressWarnings(as.numeric(z$mi))
  std_epc <- if("sepc.all"%in%names(z)) suppressWarnings(as.numeric(z$sepc.all)) else rep(NA_real_,nrow(z))
  mi_gate <- is.finite(mi_val) & mi_val >= 10
  epc_gate <- is.finite(std_epc) & abs(std_epc) >= .10
  resid_gate <- is.finite(resid) & abs(resid) >= .10
  combined <- mi_gate & (epc_gate | resid_gate)
  data.frame(
    Item_Pair=paste0(z$lhs," – ",z$rhs), MI=round(mi_val,3),
    Standardized_EPC=round(std_epc,3), Standardized_Residual_r=round(resid,3),
    `MI ≥ 10`=ifelse(mi_gate,"YES","NO"),
    `|Std. EPC| ≥ 0.10`=ifelse(epc_gate,"YES","NO"),
    `|Residual r| ≥ 0.10`=ifelse(resid_gate,"YES","NO"),
    Combined_Review_Signal=ifelse(combined,"REVIEW","NO"),
    check.names=FALSE,stringsAsFactors=FALSE
  )
}

qv_master_residual_refinement_ms <- function() {
  b <- QV$cfa_refinement_baseline_fit_summary
  r <- QV$cfa_refined_fit_summary
  c <- QV$cfa_refinement_comparison
  if(is.null(b)||!is.data.frame(b)||!nrow(b)||is.null(r)||!is.data.frame(r)||!nrow(r)||is.null(c)||!is.data.frame(c)||!nrow(c)) return(data.frame())
  fmt <- function(x,d=3) ifelse(is.finite(as.numeric(x)),sprintf(paste0("%.",d,"f"),as.numeric(x)),NA_character_)
  data.frame(
    Model=c("Baseline revised CFA","Current post-hoc refined candidate"),
    CFI=c(fmt(b$CFI),fmt(r$CFI)), TLI=c(fmt(b$TLI),fmt(r$TLI)),
    RMSEA=c(fmt(b$RMSEA),fmt(r$RMSEA)), SRMR=c(fmt(b$SRMR),fmt(r$SRMR)),
    Converged=c(ifelse(isTRUE(b$Converged[1]),"YES","NO"),ifelse(isTRUE(r$Converged[1]),"YES","NO")),
    Admissibility=c("Reference",ifelse(isTRUE(c$Inadmissibility_Warning[1]),"WARNING / REVIEW","No flagged final-solution warning")),
    Interpretation=c(as.character(c$Baseline_Assessment[1]),as.character(c$Outcome[1])),
    stringsAsFactors=FALSE
  )
}


qv_master_esem_complexity_ms <- function(max_items=12L) {
  z <- QV$esem_loadings
  cols <- c("Item","Target factor","Target loading","Strongest secondary factor","Strongest secondary loading","Target-secondary difference","Structural complexity signal")
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) {
    out <- as.data.frame(matrix("",nrow=3,ncol=length(cols)),stringsAsFactors=FALSE); names(out)<-cols; return(out)
  }
  prim <- suppressWarnings(as.numeric(z$Primary_Loading))
  sec <- if("Strongest_Secondary_Loading_All"%in%names(z)) suppressWarnings(as.numeric(z$Strongest_Secondary_Loading_All)) else suppressWarnings(as.numeric(z$Secondary_Loading))
  sf <- if("Strongest_Secondary_Factor_All"%in%names(z)) as.character(z$Strongest_Secondary_Factor_All) else as.character(z$Secondary_Factor)
  tf <- as.character(z$Factor)
  ap <- abs(prim); as <- abs(sec); gap <- ap-as
  signal <- rep("No material cross-loading signal",nrow(z))
  signal[is.finite(ap)&ap<.40] <- "Weak target loading; not cross-loading evidence by itself"
  signal[is.finite(as)&as>=.20&as<.30&is.finite(ap)&ap>=.40] <- "Modest secondary loading — monitor"
  signal[is.finite(as)&as>=.30&is.finite(ap)&ap>=.40] <- "Meaningful cross-loading complexity"
  signal[is.finite(as)&as>=.30&is.finite(ap)&ap>=.40&abs(gap)<.10] <- "Near-equal cross-loading complexity"
  signal[is.finite(as)&is.finite(ap)&(((as-ap)>=.15&as>=.30)|(ap<.40&as>=.40))] <- "Alternative factor stronger — reassignment tension"
  keep <- is.finite(ap)&ap<.40 | is.finite(as)&as>=.20
  if(!any(keep,na.rm=TRUE)) {
    out <- as.data.frame(matrix("",nrow=3,ncol=length(cols)),stringsAsFactors=FALSE); names(out)<-cols; return(out)
  }
  out <- data.frame(
    Item=as.character(z$Item[keep]),
    `Target factor`=tf[keep],
    `Target loading`=ifelse(is.finite(prim[keep]),sprintf("%.3f",prim[keep]),"—"),
    `Strongest secondary factor`=ifelse(is.na(sf[keep])|!nzchar(sf[keep]),"—",sf[keep]),
    `Strongest secondary loading`=ifelse(is.finite(sec[keep]),sprintf("%.3f",sec[keep]),"—"),
    `Target-secondary difference`=ifelse(is.finite(gap[keep]),sprintf("%.3f",gap[keep]),"—"),
    `Structural complexity signal`=signal[keep],
    check.names=FALSE,stringsAsFactors=FALSE
  )
  ord <- order(-abs(sec[keep]),abs(gap[keep]),na.last=TRUE)
  out <- out[ord,,drop=FALSE]
  utils::head(out,max_items)
}

qv_master_structural_model_summary_ms <- function() {
  fmt <- function(x) ifelse(is.finite(suppressWarnings(as.numeric(x))),sprintf("%.3f",as.numeric(x)),"—")
  fitval <- function(z,nm) if(is.null(z)||!is.data.frame(z)||!nrow(z)||!nm%in%names(z)) NA_real_ else suppressWarnings(as.numeric(z[[nm]][1]))
  current <- if(!is.null(QV$cfa_refined_fit_summary)&&is.data.frame(QV$cfa_refined_fit_summary)&&nrow(QV$cfa_refined_fit_summary)) QV$cfa_refined_fit_summary else QV$cfa_fit_summary
  baseline <- QV$cfa_refinement_baseline_fit_summary
  has_base <- !is.null(baseline)&&is.data.frame(baseline)&&nrow(baseline)
  esem <- QV$esem_fit_summary
  has_esem <- !is.null(esem)&&is.data.frame(esem)&&nrow(esem)
  stab <- QV$revised_posthoc_model_stability
  stabcell <- function(metric) {
    if(is.null(stab)||!is.data.frame(stab)||!nrow(stab)||!all(c("Metric","Median","P10","P90")%in%names(stab))) return("—")
    r <- stab[as.character(stab$Metric)==metric,,drop=FALSE]
    if(!nrow(r)) return("—")
    med <- suppressWarnings(as.numeric(r$Median[1])); p10 <- suppressWarnings(as.numeric(r$P10[1])); p90 <- suppressWarnings(as.numeric(r$P90[1]))
    if(!is.finite(med)) return(as.character(r$Median[1]))
    if(is.finite(p10)&&is.finite(p90)) paste0(sprintf("%.3f",med)," [",sprintf("%.3f",p10),"–",sprintf("%.3f",p90),"]") else sprintf("%.3f",med)
  }
  data.frame(
    `Evidence layer`=c(
      "Revised CFA before additional refinements",
      "Current post-hoc refined CFA candidate",
      "Post-hoc ESEM (Exploratory Structural Equation Modeling)",
      "Repeated-split CFA internal stability"
    ),
    CFI=c(if(has_base)fmt(fitval(baseline,"CFI")) else "Not applicable",fmt(fitval(current,"CFI")),if(has_esem)fmt(fitval(esem,"CFI")) else "Not available",stabcell("CFI")),
    TLI=c(if(has_base)fmt(fitval(baseline,"TLI")) else "Not applicable",fmt(fitval(current,"TLI")),if(has_esem)fmt(fitval(esem,"TLI")) else "Not available",stabcell("TLI")),
    RMSEA=c(if(has_base)fmt(fitval(baseline,"RMSEA")) else "Not applicable",fmt(fitval(current,"RMSEA")),if(has_esem)fmt(fitval(esem,"RMSEA")) else "Not available",stabcell("RMSEA")),
    SRMR=c(if(has_base)fmt(fitval(baseline,"SRMR")) else "Not applicable",fmt(fitval(current,"SRMR")),if(has_esem)fmt(fitval(esem,"SRMR")) else "Not available",stabcell("SRMR")),
    Role=c(
      if(has_base) "Pre-refinement comparator" else "No separate pre-refinement model was required",
      "Full-sample fit of the current researcher-specified CFA candidate",
      "Sensitivity analysis for cross-loading / simple-structure complexity",
      "Internal resampling stability of the current CFA candidate"
    ),
    `How to use this evidence`=c(
      "Comparator only; documents what changed after additional researcher-specified refinements.",
      "Primary full-sample CFA fit for the current post-hoc candidate; interpret together with ESEM complexity and stability evidence.",
      "Do not choose it merely because fit is better. Use it to judge whether allowing secondary loadings changes the structural interpretation.",
      "Not a competing final model. Use the median and 10th–90th percentile range to judge internal reproducibility across random half-samples."
    ),
    check.names=FALSE,stringsAsFactors=FALSE
  )
}

qv_master_rel_ms <- function() {
  z <- QV$final_reliability; if(is.null(z)||!nrow(z)) return(data.frame(Message="Not available"))
  cols <- intersect(c("Domain","N_Items","CFA_Sample_N","Eligibility_Population","Cronbach_Alpha","Ordinal_Alpha","McDonalds_Omega","Composite_Reliability_CR"),names(z)); out <- z[,cols,drop=FALSE]
  if(!qv_is_adaptation() && "Domain" %in% names(out)) names(out)[names(out)=="Domain"] <- "Factor"
  names(out)[names(out)=="Composite_Reliability_CR"] <- "CR"
  out
}

qv_master_efa_ms <- function() {
  if(qv_is_adaptation() && !qv_master_adaptation_revised()) return(data.frame())
  fs <- QV$factorability_summary; es <- QV$efa_summary
  n <- suppressWarnings(as.numeric(qv_master_metric_value(es,"Participants",NA_character_)))
  kmo <- suppressWarnings(as.numeric(qv_master_metric_value(fs,"Overall KMO",NA_character_)))
  bchi <- suppressWarnings(as.numeric(qv_master_metric_value(fs,"Bartlett chi-square",NA_character_)))
  bdf <- suppressWarnings(as.numeric(qv_master_metric_value(fs,"Bartlett df",NA_character_)))
  bp <- suppressWarnings(as.numeric(qv_master_metric_value(fs,"Bartlett p-value",NA_character_)))
  pa <- suppressWarnings(as.numeric(qv_master_metric_value(es,"Parallel-analysis suggested factors",NA_character_)))
  retained <- suppressWarnings(as.numeric(qv_master_metric_value(es,"Primary solution used for item diagnostics",NA_character_)))
  cross <- suppressWarnings(as.numeric(qv_master_metric_value(es,"Cross-loading items (two loadings >= .30)",NA_character_)))
  lrange <- "Not available"
  if(!is.null(QV$efa_primary_loadings)&&nrow(QV$efa_primary_loadings)&&"Primary_Absolute_Loading"%in%names(QV$efa_primary_loadings)) {
    x <- qv_safe_numeric(QV$efa_primary_loadings$Primary_Absolute_Loading); x <- x[is.finite(x)]
    if(length(x)) lrange <- paste0(sprintf("%.3f",min(x)),"–",sprintf("%.3f",max(x)))
  }
  data.frame(
    N=if(is.finite(n))n else NA,
    Correlation=qv_master_metric_value(fs,"Correlation matrix","Not available"),
    KMO=if(is.finite(kmo))kmo else NA,
    Bartlett=if(is.finite(bchi))paste0("χ²=",sprintf("%.1f",bchi),"; df=",sprintf("%.0f",bdf),"; ",if(is.finite(bp)&&bp<.001)"p < 0.001" else if(is.finite(bp))paste0("p = ",formatC(bp,format="f",digits=3)) else "p = NA") else "Not available",
    Parallel_Analysis=if(is.finite(pa))paste0(pa," ",qv_master_plural(pa,"factor")) else "Not available",
    Retained_Factors=if(is.finite(retained))retained else NA,
    Primary_Loading_Range=lrange,
    Cross_Loading_Items=if(is.finite(cross))cross else NA,
    stringsAsFactors=FALSE
  )
}

qv_master_construct_convergent_ms <- function() {
  z <- QV$construct_ave_cr
  if(is.null(z)||!nrow(z)) return(data.frame(Message="Not available"))
  out <- data.frame(Factor=as.character(z$Factor),stringsAsFactors=FALSE)
  if(qv_is_adaptation() && !is.null(QV$final_score_map)&&nrow(QV$final_score_map)&&all(c("Factor","Domain")%in%names(QV$final_score_map))) {
    out$Domain <- as.character(QV$final_score_map$Domain[match(out$Factor,QV$final_score_map$Factor)])
  }
  out$Loading_Range <- "Not available"
  if(!is.null(QV$cfa_loadings)&&nrow(QV$cfa_loadings)&&all(c("Factor","Standardized_Loading")%in%names(QV$cfa_loadings))) {
    for(i in seq_len(nrow(out))) {
      # Match the primary scored indicator set used for AVE/CR. Secondary
      # structural parameters must not lower the displayed primary range.
      keep <- QV$cfa_loadings$Factor == out$Factor[i]
      if(!is.null(QV$final_score_map) && nrow(QV$final_score_map) &&
         all(c("Factor","Items") %in% names(QV$final_score_map))) {
        j <- match(out$Factor[i],as.character(QV$final_score_map$Factor))
        primary_items <- if(!is.na(j)) trimws(strsplit(as.character(QV$final_score_map$Items[j]),",",fixed=TRUE)[[1]]) else character()
        keep <- keep & QV$cfa_loadings$Item %in% primary_items
      } else if("Assigned_Factor_Label" %in% names(QV$cfa_loadings)) {
        keep <- keep & !is.na(QV$cfa_loadings$Assigned_Factor_Label) &
          QV$cfa_loadings$Assigned_Factor_Label == out$Factor[i]
      }
      x <- abs(qv_safe_numeric(QV$cfa_loadings$Standardized_Loading[which(keep)])); x <- x[is.finite(x)]
      if(length(x)) out$Loading_Range[i] <- paste0(sprintf("%.3f",min(x)),"–",sprintf("%.3f",max(x)))
    }
  }
  out$AVE <- z$AVE
  out$AVE_Reference <- "≥ .50"
  out$AVE_Check <- ifelse(is.finite(z$AVE)&z$AVE>=.50,"MEETS","REVIEW")
  out$CR <- z$CR
  out$CR_Reference <- "≥ .70"
  out$CR_Check <- ifelse(is.finite(z$CR)&z$CR>=.70,"MEETS","REVIEW")
  out
}

qv_master_construct_discriminant_ms <- function() {
  if(qv_master_unidimensional()) return(data.frame(Message="Not applicable — single factor"))
  fl <- QV$construct_fornell
  ht <- QV$construct_htmt
  if(is.null(fl)||!nrow(fl)) return(data.frame(Message="Not available"))
  pair_key <- function(a,b) paste(pmin(as.character(a),as.character(b)),pmax(as.character(a),as.character(b)),sep="||")
  kfl <- pair_key(fl$Factor_1,fl$Factor_2)
  kht <- if(!is.null(ht)&&nrow(ht)) pair_key(ht$Factor_1,ht$Factor_2) else character()
  hidx <- if(length(kht)) match(kfl,kht) else rep(NA_integer_,nrow(fl))
  dom <- NULL
  if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)&&all(c("Factor","Domain")%in%names(QV$final_score_map))) dom <- setNames(as.character(QV$final_score_map$Domain),as.character(QV$final_score_map$Factor))
  label <- function(f) if(!is.null(dom) && as.character(f)%in%names(dom)) dom[as.character(f)] else as.character(f)
  data.frame(
    Factor_Pair=paste(vapply(fl$Factor_1,label,character(1)),vapply(fl$Factor_2,label,character(1)),sep=" – "),
    Abs_Factor_r=fl$Abs_Factor_Correlation,
    Factor_r_Reference="< 0.85",
    Factor_r_Check=ifelse(is.finite(fl$Abs_Factor_Correlation)&fl$Abs_Factor_Correlation<.85,"MEETS","REVIEW"),
    HTMT=if(length(hidx)) ifelse(!is.na(hidx),ht$HTMT[hidx],NA_real_) else NA_real_,
    HTMT_Reference="< 0.85",
    HTMT_Check=if(length(hidx)) ifelse(!is.na(hidx),as.character(ht$Assessment[hidx]),"UNAVAILABLE") else "UNAVAILABLE",
    Sqrt_AVE_1=fl$Sqrt_AVE_Factor_1,
    Sqrt_AVE_2=fl$Sqrt_AVE_Factor_2,
    Fornell_Larcker=fl$Result,
    stringsAsFactors=FALSE
  )
}

qv_master_construct_external_ms <- function() {
  z <- QV$construct_external
  if(is.null(z)||!nrow(z)) return(data.frame(Message="No external construct-validity variable was supplied."))
  fmt_num <- function(x) {
    y <- suppressWarnings(as.numeric(x))
    ifelse(is.finite(y), sprintf("%.3f", y), "Not evaluated")
  }
  ci_txt <- vapply(seq_len(nrow(z)), function(i) {
    lo <- suppressWarnings(as.numeric(z$CI95_Low[i])); hi <- suppressWarnings(as.numeric(z$CI95_High[i]))
    if(is.finite(lo) && is.finite(hi)) paste0("[",sprintf("%.3f",lo),", ",sprintf("%.3f",hi),"]") else "Not evaluated"
  }, character(1))
  reason <- if("Review_Reason" %in% names(z)) as.character(z$Review_Reason) else rep("", nrow(z))
  out <- data.frame(
    Family=z$Family,
    Score=qv_master_display_score(z$Final_Score),
    External_Measure=z$External_Variable,
    Method=z$Correlation_Method,
    Coefficient=fmt_num(z$Estimate),
    CI95=ci_txt,
    Reference=gsub("\\s*teaching heuristic\\s*", "", as.character(z$Magnitude_Rule), ignore.case=TRUE),
    Result=z$Hypothesis_Result,
    Review_Reason=ifelse(is.na(reason)|!nzchar(reason),"",reason),
    stringsAsFactors=FALSE
  )
  out
}

qv_master_criterion_ms <- function() {
  z <- QV$criterion_results
  if(is.null(z)||!nrow(z)) return(data.frame(Message="Criterion validity was not assessed."))

  # Fail-soft manuscript rendering: a planned criterion hypothesis can be
  # legitimately NOT EVALUATED (for example, invalid binary coding).  Keep
  # that diagnostic visible as text rather than sending columns containing
  # only NA numeric values into the Word table layer.
  fmt_num <- function(x, digits=3L) {
    y <- suppressWarnings(as.numeric(x))
    ifelse(is.finite(y), sprintf(paste0("%.",digits,"f"), y), "Not evaluated")
  }
  ci_txt <- vapply(seq_len(nrow(z)), function(i) {
    lo <- suppressWarnings(as.numeric(z$CI95_Low[i])); hi <- suppressWarnings(as.numeric(z$CI95_High[i]))
    if(is.finite(lo) && is.finite(hi)) paste0("[",sprintf("%.3f",lo),", ",sprintf("%.3f",hi),"]") else "Not evaluated"
  }, character(1))
  n_txt <- vapply(seq_len(nrow(z)), function(i) {
    nn <- suppressWarnings(as.numeric(z$N[i])); if(is.finite(nn)) as.character(as.integer(nn)) else "Not evaluated"
  }, character(1))
  reason <- if("Review_Reason" %in% names(z)) as.character(z$Review_Reason) else rep("",nrow(z))
  result <- as.character(z$Hypothesis_Result)
  result[is.na(result)|!nzchar(result)] <- "NOT EVALUATED"

  data.frame(
    Score=vapply(seq_len(nrow(z)),function(i) {
      a <- as.character(z$Questionnaire_Score[i]);
      if(!is.na(a) && nzchar(a)) a else qv_master_display_score(z$Final_Score[i])
    },character(1)),
    Criterion=as.character(z$Criterion_Variable),
    Type=as.character(z$Criterion_Type),
    Method=as.character(z$Method),
    N=n_txt,
    Estimate=fmt_num(z$Estimate),
    CI95=ci_txt,
    Expected_Direction=as.character(z$Expected_Direction),
    Reference=gsub("\\s*teaching heuristic\\s*", "", as.character(z$Reference), ignore.case=TRUE),
    Result=result,
    Review_Reason=ifelse(is.na(reason)|!nzchar(reason),"",reason),
    stringsAsFactors=FALSE
  )
}

qv_master_known_groups_ms <- function() {
  z <- QV$known_groups_results
  if(is.null(z)||!nrow(z)) return(data.frame(Message="Known-groups validity was not assessed."))
  data.frame(
    Score=vapply(seq_len(nrow(z)),function(i) if(nzchar(as.character(z$Questionnaire_Score[i])))as.character(z$Questionnaire_Score[i]) else qv_master_display_score(z$Final_Score[i]),character(1)),
    Grouping_Variable=z$Grouping_Variable,
    Group_Type=z$Group_Type,
    Expected_Pattern=z$Expected_Pattern,
    Method=z$Method,
    N=z$N,
    Groups=z$Groups_Observed,
    p=qv_master_fmt_p(z$p_value),
    Effect=vapply(seq_len(nrow(z)),function(i) if(is.finite(z$Effect_Size[i]))paste0(z$Effect_Size_Type[i],"=",sprintf("%.3f",z$Effect_Size[i])," [",sprintf("%.3f",z$Effect_CI95_Low[i]),", ",sprintf("%.3f",z$Effect_CI95_High[i]),"]") else "Not evaluated",character(1)),
    Reference=gsub("\\s*teaching heuristic\\s*", "", as.character(z$Magnitude_Rule), ignore.case=TRUE),
    Result=z$Hypothesis_Result,
    Review_Reason=ifelse(is.na(z$Review_Reason)|!nzchar(as.character(z$Review_Reason)),"",as.character(z$Review_Reason)),
    stringsAsFactors=FALSE
  )
}

qv_master_test_retest_reliability_ms <- function() {
  z <- QV$test_retest_reliability
  if(is.null(z)||!nrow(z)) return(data.frame(Message="Not available"))
  data.frame(
    Score=qv_master_display_score(z$Score),
    Paired_n=z$N_Paired,
    T1_Mean_SD=paste0(sprintf("%.3f",z$T1_Mean)," ± ",sprintf("%.3f",z$T1_SD)),
    T2_Mean_SD=paste0(sprintf("%.3f",z$T2_Mean)," ± ",sprintf("%.3f",z$T2_SD)),
    ICC_95CI=paste0(sprintf("%.3f",z$ICC)," [",sprintf("%.3f",z$ICC_CI95_Low),", ",sprintf("%.3f",z$ICC_CI95_High),"]"),
    ICC_Assessment=z$ICC_Assessment,
    SEM=z$SEM,
    MDC95=z$MDC95,
    stringsAsFactors=FALSE
  )
}

qv_master_test_retest_agreement_ms <- function() {
  a <- QV$test_retest_agreement
  if(is.null(a)||!nrow(a)) return(data.frame(Message="Not available"))
  slope_ci <- if(all(c("Proportional_Bias_Slope","Proportional_Bias_CI95_Low","Proportional_Bias_CI95_High") %in% names(a)))
    paste0(sprintf("%.3f",a$Proportional_Bias_Slope)," [",sprintf("%.3f",a$Proportional_Bias_CI95_Low),", ",sprintf("%.3f",a$Proportional_Bias_CI95_High),"]") else rep("NA",nrow(a))
  data.frame(
    Score=qv_master_display_score(a$Score),
    Paired_n=a$N_Paired,
    Mean_Change_95CI=paste0(sprintf("%.3f",a$Mean_Change_T2_minus_T1)," [",sprintf("%.3f",a$Change_CI95_Low),", ",sprintf("%.3f",a$Change_CI95_High),"]"),
    Bland_Altman_LoA=paste0("[",sprintf("%.3f",a$Lower_LoA),", ",sprintf("%.3f",a$Upper_LoA),"]"),
    Proportional_Bias_Slope_95CI=slope_ci,
    Proportional_Bias_p=if("Proportional_Bias_p"%in%names(a)) qv_master_fmt_p(a$Proportional_Bias_p) else NA_character_,
    Proportional_Bias_Assessment=if("Proportional_Bias_Assessment"%in%names(a))a$Proportional_Bias_Assessment else NA_character_,
    stringsAsFactors=FALSE
  )
}

qv_master_mi_fit_ms <- function() {
  fit <- QV$mi_fit_sequence
  if(is.null(fit)||!nrow(fit)) return(data.frame(Message="Measurement invariance was not assessed."))
  ch <- QV$mi_fit_changes
  out <- data.frame(
    Grouping_Variable=fit$Group_Variable,
    Model=fit$Model,
    CFI=fit$CFI,
    RMSEA=fit$RMSEA,
    SRMR=fit$SRMR,
    Delta_CFI=NA_real_,Delta_RMSEA=NA_real_,Delta_SRMR=NA_real_,
    Decision=ifelse(fit$Converged,"BASELINE / CONVERGED","FAILED"),
    stringsAsFactors=FALSE
  )
  if(!is.null(ch)&&nrow(ch)) {
    key <- paste(out$Grouping_Variable,out$Model,sep="||"); ckey <- paste(ch$Group_Variable,ch$Stage,sep="||"); j <- match(key,ckey); ok <- !is.na(j)
    out$Delta_CFI[ok] <- ch$Delta_CFI[j[ok]]; out$Delta_RMSEA[ok] <- ch$Delta_RMSEA[j[ok]]; out$Delta_SRMR[ok] <- ch$Delta_SRMR[j[ok]]; out$Decision[ok] <- as.character(ch$Practical_Fit_Decision[j[ok]])
  }
  out
}

qv_master_dif_flagged_ms <- function() {
  z <- QV$dif_final
  if(is.null(z)||!nrow(z)) return(data.frame(Message="DIF was not assessed."))
  keep <- z$DIF_Decision %in% c("LOCAL DIF REVIEW","MATERIAL DIF")
  z <- z[keep,,drop=FALSE]
  if(!nrow(z)) return(data.frame(Message="No items met the prespecified FDR and effect-size criteria for local or material DIF."))
  q <- rep(NA_real_,nrow(z)); dr <- rep(NA_real_,nrow(z))
  for(i in seq_len(nrow(z))) {
    if(z$DIF_Type[i]=="UNIFORM") {q[i]<-z$Uniform_FDR[i]; dr[i]<-z$Delta_R2_Uniform[i]}
    else if(z$DIF_Type[i]=="NON-UNIFORM") {q[i]<-z$Nonuniform_FDR[i]; dr[i]<-z$Delta_R2_Nonuniform[i]}
    else {q[i]<-suppressWarnings(min(c(z$Uniform_FDR[i],z$Nonuniform_FDR[i]),na.rm=TRUE)); dr[i]<-suppressWarnings(max(c(z$Delta_R2_Uniform[i],z$Delta_R2_Nonuniform[i]),na.rm=TRUE)); if(!is.finite(q[i]))q[i]<-NA_real_; if(!is.finite(dr[i]))dr[i]<-NA_real_}
  }
  out <- data.frame(Grouping_Variable=z$Group_Variable,Item=z$Item,DIF_Type=z$DIF_Type,FDR_q=q,Delta_R2=dr,Effect_Magnitude=z$Effect_Magnitude,Material_DIF=ifelse(z$DIF_Decision=="MATERIAL DIF","YES","NO"),Decision=z$DIF_Decision,stringsAsFactors=FALSE)
  names(out)[names(out)=="Delta_R2"] <- if(isTRUE(QV$dif_continuous_mode)) "Delta_R2" else "Delta_McFadden_R2"
  out
}

qv_master_longitudinal_change_ms <- function() {
  o <- QV$responsiveness_overall
  if(is.null(o)||!nrow(o)) return(data.frame(Message="Not available"))
  data.frame(
    Score=qv_master_display_score(o$Score),
    Paired_n=o$N_Paired,
    Baseline_Mean_SD=paste0(sprintf("%.3f",o$Baseline_Mean)," ± ",sprintf("%.3f",o$Baseline_SD)),
    Followup_Mean_SD=paste0(sprintf("%.3f",o$Followup_Mean)," ± ",sprintf("%.3f",o$Followup_SD)),
    Mean_Change_95CI=paste0(sprintf("%.3f",o$Mean_Raw_Change)," [",sprintf("%.3f",o$Change_CI95_Low),", ",sprintf("%.3f",o$Change_CI95_High),"]"),
    Effect_Size_ES=o$Effect_Size_ES,
    SRM=o$Standardized_Response_Mean_SRM,
    stringsAsFactors=FALSE
  )
}

qv_master_longitudinal_anchor_ms <- function() {
  m <- QV$responsiveness_mic
  if(is.null(m)||!nrow(m)) return(data.frame(Message="Anchor-based MIC analysis was not available."))
  fmt_ci <- function(est,lo,hi,d=3) {
    ifelse(is.finite(est),paste0(sprintf(paste0("%.",d,"f"),est),ifelse(is.finite(lo)&is.finite(hi),paste0(" [",sprintf(paste0("%.",d,"f"),lo),", ",sprintf(paste0("%.",d,"f"),hi),"]"),"")),NA_character_)
  }
  data.frame(
    Score=qv_master_display_score(m$Score),
    Stable_n=if("N_Stable"%in%names(m))m$N_Stable else NA_integer_,
    Minimally_Improved_n=if("N_Minimally_Improved"%in%names(m))m$N_Minimally_Improved else NA_integer_,
    Anchor_r=m$Anchor_Spearman_r,
    AUC_95CI=fmt_ci(m$AUC_Minimal_vs_Stable,m$AUC_CI95_Low,m$AUC_CI95_High),
    Candidate_MIC_95CI=fmt_ci(m$Candidate_MIC,if("MIC_CI95_Low"%in%names(m))m$MIC_CI95_Low else NA_real_,if("MIC_CI95_High"%in%names(m))m$MIC_CI95_High else NA_real_),
    Sensitivity_95CI=fmt_ci(m$Sensitivity,if("Sensitivity_CI95_Low"%in%names(m))m$Sensitivity_CI95_Low else NA_real_,if("Sensitivity_CI95_High"%in%names(m))m$Sensitivity_CI95_High else NA_real_),
    Specificity_95CI=fmt_ci(m$Specificity,if("Specificity_CI95_Low"%in%names(m))m$Specificity_CI95_Low else NA_real_,if("Specificity_CI95_High"%in%names(m))m$Specificity_CI95_High else NA_real_),
    Responsiveness=m$Responsiveness_Assessment,
    stringsAsFactors=FALSE
  )
}

qv_master_mic_interpretation_ms <- function() {
  m <- QV$responsiveness_mic
  if(is.null(m)||!nrow(m)) return(data.frame(Message="Candidate MIC interpretation was not available."))
  data.frame(
    Score=qv_master_display_score(m$Score),
    Candidate_MIC=m$Candidate_MIC,
    Nominal_Minimum_Increment=if("Nominal_Minimum_Score_Increment"%in%names(m))m$Nominal_Minimum_Score_Increment else NA_real_,
    Granularity=if("MIC_Granularity_Assessment"%in%names(m))m$MIC_Granularity_Assessment else NA_character_,
    MDC95=m$MDC95,
    Individual_Change=if("Individual_Change_Interpretation"%in%names(m))m$Individual_Change_Interpretation else NA_character_,
    MIC_Threshold_Utility=if("MIC_Threshold_Utility"%in%names(m))m$MIC_Threshold_Utility else NA_character_,
    stringsAsFactors=FALSE
  )
}

qv_master_item_descriptives_from_sample_ms <- function(dat, item_names=NULL) {
  if(is.null(dat)||!is.data.frame(dat)||!nrow(dat)) return(data.frame(Message="Item-level descriptive statistics were not available."))
  meta <- QV$items
  if(is.null(meta)||!is.data.frame(meta)||!nrow(meta)) return(data.frame(Message="Item metadata were not available."))

  included <- meta[toupper(as.character(meta$Include))=="YES",,drop=FALSE]
  if(is.null(item_names)||!length(item_names)) item_names <- as.character(included$Item)
  item_names <- unique(as.character(item_names))
  item_names <- item_names[item_names %in% names(dat) & item_names %in% as.character(included$Item)]
  if(!length(item_names)) return(data.frame(Message="No scored questionnaire items were available in this analytical sample."))

  rows <- vector("list",length(item_names))
  for(i in seq_along(item_names)) {
    item <- item_names[i]
    m <- included[match(item,as.character(included$Item)),,drop=FALSE]
    x <- suppressWarnings(as.numeric(dat[[item]]))
    valid <- x[is.finite(x)]
    n_valid <- length(valid)
    miss <- 100*mean(!is.finite(x))
    minv <- if("Min_Value_num"%in%names(m)) suppressWarnings(as.numeric(m$Min_Value_num[1])) else if("Min_Value"%in%names(m)) suppressWarnings(as.numeric(m$Min_Value[1])) else NA_real_
    maxv <- if("Max_Value_num"%in%names(m)) suppressWarnings(as.numeric(m$Max_Value_num[1])) else if("Max_Value"%in%names(m)) suppressWarnings(as.numeric(m$Max_Value[1])) else NA_real_
    domain <- if("Domain_Analysis"%in%names(m) && !is.na(m$Domain_Analysis[1]) && nzchar(as.character(m$Domain_Analysis[1]))) as.character(m$Domain_Analysis[1]) else as.character(m$Domain[1])
    q1 <- if(n_valid) stats::quantile(valid,.25,names=FALSE,type=2) else NA_real_
    q3 <- if(n_valid) stats::quantile(valid,.75,names=FALSE,type=2) else NA_real_
    floor_pct <- if(n_valid && is.finite(minv)) 100*sum(valid==minv)/n_valid else NA_real_
    ceil_pct <- if(n_valid && is.finite(maxv)) 100*sum(valid==maxv)/n_valid else NA_real_
    rows[[i]] <- data.frame(
      Item=item, Domain=domain,
      `Valid (N)`=n_valid,
      `Missing (%)`=round(miss,2),
      Mean=if(n_valid)round(mean(valid),3) else NA_real_,
      SD=if(n_valid>=2)round(stats::sd(valid),3) else NA_real_,
      Median=if(n_valid)round(stats::median(valid),3) else NA_real_,
      Q1=round(q1,3), Q3=round(q3,3),
      `Floor (%)`=round(floor_pct,2), `Ceiling (%)`=round(ceil_pct,2),
      check.names=FALSE, stringsAsFactors=FALSE
    )
  }
  do.call(rbind,rows)
}

qv_master_efa_item_descriptives_ms <- function() {
  # Reuse Module 2 statistics when available because they are calculated only
  # in the protected development/EFA sample and exactly match the item-review
  # evidence used before CFA.
  z <- QV$item_statistics
  needed <- c("Item","Domain","N_Valid","Missing_Percent","Mean_Scored","SD_Scored","Median_Scored","Q1","Q3","Floor_Percent","Ceiling_Percent")
  if(!is.null(z)&&is.data.frame(z)&&nrow(z)&&all(needed%in%names(z))) {
    out <- data.frame(
      Item=z$Item, `Valid (N)`=z$N_Valid, `Missing (%)`=z$Missing_Percent,
      Mean=z$Mean_Scored, SD=z$SD_Scored, Median=z$Median_Scored, Q1=z$Q1, Q3=z$Q3,
      `Floor (%)`=z$Floor_Percent, `Ceiling (%)`=z$Ceiling_Percent,
      check.names=FALSE, stringsAsFactors=FALSE
    )
    if (qv_is_adaptation()) out <- cbind(Item=z$Item, Domain=z$Domain, out[,-1,drop=FALSE])
    return(out)
  }
  qv_master_item_descriptives_from_sample_ms(QV$item_analysis_sample)
}

qv_master_cfa_item_descriptives_ms <- function() {
  items <- if(!is.null(QV$cfa_retained_items)&&length(QV$cfa_retained_items)) QV$cfa_retained_items else if(!is.null(QV$final_items)&&length(QV$final_items)) QV$final_items else NULL
  z <- qv_master_item_descriptives_from_sample_ms(QV$cfa_sample,items)
  if(!qv_is_adaptation() && is.data.frame(z) && "Domain" %in% names(z)) z$Domain <- NULL
  z
}

qv_master_interp_ms <- function() {
  z <- QV$interpretability_distributions; if(is.null(z)||!nrow(z)) return(data.frame(Message="Not available"))
  cols <- intersect(c("Score","N","Eligibility_Population","Mean","SD","Median","Q1","Q3","Floor_Percent","Ceiling_Percent"),names(z)); z <- z[,cols,drop=FALSE]
  if("Score" %in% names(z)) z$Score <- qv_master_display_score(z$Score)
  z
}

qv_write_master_docx <- function(input_file) {
  outdir <- qv_output_dir(input_file); target <- file.path(outdir,"16_Master_Scientific_Report.docx"); figdir <- file.path(outdir,"Figures")
  doc <- officer::read_docx()

  # Apply manuscript-style section: A4/near-A4 portrait, restrained header/footer and page numbering.
  hdr <- officer::block_list(officer::fpar(officer::ftext(paste0(qv_get_setting("Instrument_Acronym","Questionnaire")," psychometric validation"),officer::fp_text(font.family="Times New Roman",font.size=8,color="#777777")),fp_p=officer::fp_par(text.align="right")))
  ftr <- officer::block_list(officer::fpar(officer::run_word_field("PAGE",prop=officer::fp_text(font.family="Times New Roman",font.size=8)),fp_p=officer::fp_par(text.align="center")))
  sect <- officer::prop_section(page_size=officer::page_size(orient="portrait",width=8.27,height=11.69),page_margins=officer::page_mar(top=.75,bottom=.70,left=.80,right=.80,header=.35,footer=.35),header_default=hdr,footer_default=ftr,header_first=officer::block_list(officer::fpar("")),footer_first=officer::block_list(officer::fpar("")))

  # Title page
  doc <- qv_master_body(doc,"",space_after=45)
  doc <- qv_master_body(doc,paste0(qv_get_setting("Instrument_Name","Questionnaire"),if(nzchar(qv_get_setting("Instrument_Acronym","")))paste0(" (",qv_get_setting("Instrument_Acronym",""),")") else ""),bold=TRUE,size=20,align="center",space_after=5)
  doc <- qv_master_body(doc,"Psychometric validation report",bold=TRUE,size=15,align="center",space_after=3)
  doc <- qv_master_body(doc,"Manuscript-ready Methods and Results summary",italic=TRUE,size=11,align="center",space_after=18)
  main_n <- qv_master_main_n()
  meta_names <- if(qv_is_revised_posthoc()) c("Study","Instrument","Main sample","Post-hoc CFA sample","Initial item pool","Revised candidate structure","Scientific status","Software") else if(qv_master_adaptation_revised()) c("Study","Instrument","Main sample","Development / redevelopment sample","Independent revised-CFA sample","Initial item pool","Revised scoring structure","Software") else if(qv_is_adaptation()) c("Study","Instrument","Main sample","EFA/CFA split","Original-model CFA sample","Initial item pool",if(qv_master_adaptation_provisional()) "Provisional diagnostic scoring representation" else "Retained original scoring structure","Software") else c("Study","Instrument","Main sample","Development / EFA sample","Independent CFA sample","Initial item pool","Candidate factor structure","Software")
  meta_values <- if(qv_is_revised_posthoc()) c(qv_get_setting("Study_Name","Validation study"),qv_get_setting("Instrument_Name","Questionnaire"),if(is.finite(main_n))paste0("N = ",main_n) else "Not available",if(!is.null(QV$cfa_fit_summary)&&nrow(QV$cfa_fit_summary)&&"N"%in%names(QV$cfa_fit_summary))paste0("n = ",QV$cfa_fit_summary$N[1]) else "Not available",paste0(if(!is.null(QV$items)&&nrow(QV$items))sum(toupper(as.character(QV$items$Include))=="YES",na.rm=TRUE) else 0," items"),qv_master_structure_label(),"Post-hoc developmental — not independent confirmation","QuestionnaireValidator v1.14.1-rc1") else c(qv_get_setting("Study_Name","Validation study"),qv_get_setting("Instrument_Name","Questionnaire"),if(is.finite(main_n))paste0("N = ",main_n) else "Not available",if(is.finite(qv_master_efa_n()))paste0("n = ",qv_master_efa_n()) else "Not available",if(!is.null(QV$cfa_fit_summary)&&nrow(QV$cfa_fit_summary)&&"N"%in%names(QV$cfa_fit_summary))paste0("n = ",QV$cfa_fit_summary$N[1]) else "Not available",paste0(if(!is.null(QV$items)&&nrow(QV$items))sum(toupper(as.character(QV$items$Include))=="YES",na.rm=TRUE) else 0," items"),qv_master_structure_label(),"QuestionnaireValidator v1.14.1-rc1")
  meta <- data.frame(`Study characteristic`=meta_names,Value=meta_values,check.names=FALSE,stringsAsFactors=FALSE)
  doc <- flextable::body_add_flextable(doc,qv_master_ft_ms(meta,9,c(2.0,4.5)))
  report_status <- if (qv_core_blocked()) "ANALYSIS BLOCKED" else if (qv_master_adaptation_provisional() || (!is.null(QV$cfa_decision) && grepl("REVIEW", qv_master_first(QV$cfa_decision,""), ignore.case=TRUE))) "REVIEW REQUIRED" else "REPORT COMPLETE"
  status_df <- data.frame(`Report status`=report_status, `Interpretation`=if(report_status=="REVIEW REQUIRED") "Structural or diagnostic evidence requires investigator review before confirmatory interpretation." else if(report_status=="ANALYSIS BLOCKED") "Input validation prevented completion of the core psychometric analysis." else "Automated reporting completed; scientific interpretation remains the investigator's responsibility.",check.names=FALSE,stringsAsFactors=FALSE)
  doc <- qv_master_body(doc,"",space_after=4)
  doc <- flextable::body_add_flextable(doc,qv_master_ft_ms(status_df,9,c(1.55,4.95)))
  doc <- qv_master_body(doc,"Scope: automated synthesis of completed psychometric analyses. The report does not recalculate statistics, generate literature-based claims, or replace investigator judgement.",italic=TRUE,size=9,align="center",space_after=2)
  doc <- officer::body_add_break(doc)

  # Executive summary
  doc <- qv_master_h1(doc,"Executive summary")
  if (qv_core_blocked() || !length(QV$final_items)) {
    doc <- qv_master_body(doc,"Core psychometric analysis was not completed because input validation identified blocking problems. No structural, reliability, validity, invariance, DIF, responsiveness, or interpretability conclusions should be inferred from this run. Correct the input issues and rerun the pipeline.")
  } else {
    doc <- qv_master_body(doc,if(qv_master_unidimensional()) {
      if(qv_master_adaptation_provisional()) paste0("The prespecified original one-factor structure was evaluated on the full adaptation sample but was not adequately supported. Reliability and validity outputs below are retained as provisional diagnostics; no final scoring structure is confirmed by this run.") else paste0(if(qv_is_adaptation()) "The supported original model retained a " else "The completed validation pipeline yielded a final ",length(QV$final_items),"-item unidimensional scale. Module-specific conclusions below are drawn only from analyses actually completed in this run. The unit-weighted scale score is supported directly by the first-order one-factor model; higher-order CFA is not applicable.")
    } else {
      if(qv_is_revised_posthoc()) {
        has_esem_master <- !is.null(QV$esem_fit_summary) && is.data.frame(QV$esem_fit_summary) && nrow(QV$esem_fit_summary)
        paste0("The researcher-specified revised candidate model contains ",length(QV$final_items)," retained items across ",length(unique(QV$revised_posthoc_map$Revised_Factor))," factors. The full-sample CFA is post-hoc developmental evidence. REVISED_POST_HOC routinely evaluates both a post-hoc ESEM representation and repeated-split internal stability of the revised CFA when technically feasible. ESEM decision: ",qv_master_first(QV$esem_decision,"NOT AVAILABLE"),". Repeated-split status: ",qv_master_first(QV$revised_posthoc_status,"NOT ESTABLISHED"),". Neither analysis constitutes independent confirmation.")
      } else if(qv_master_adaptation_provisional()) paste0("The prespecified original measurement structure was evaluated on the full adaptation sample but was not adequately supported. Its ",length(QV$final_items)," items and ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else 0," correlated subscales are retained only as a provisional diagnostic representation for the downstream analyses reported below; this run does not confirm a final scoring structure. Total-score status: ",tolower(qv_master_first(QV$total_score_status,"not evaluated")),".") else if(qv_is_adaptation()) paste0("The prespecified original measurement structure was supported and its ",length(QV$final_items)," items across ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else 0," correlated subscales were retained. Module-specific conclusions below are drawn only from analyses actually completed in this run. Total-score status: ",tolower(qv_master_first(QV$total_score_status,"not evaluated")),".",if(qv_master_conditional()) paste0(" Conditional domain(s) were scored only for eligible participants: ",paste(QV$conditional_domains,collapse=", "),". Structural not-applicable responses were excluded from missingness/completion denominators.") else "") else paste0("EFA identified a candidate ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else QV$efa_primary_n,"-factor structure containing all ",length(QV$final_items)," included items. No item was removed automatically and factors remain neutrally labelled until the researcher assigns substantive names. Independent CFA status: ",tolower(qv_master_first(QV$cfa_decision,"not evaluated")),". ",if(!identical(QV$final_structure_status,"ESTABLISHED FOR CURRENT WORKFLOW")) "Accordingly, this is a candidate factor structure rather than a confirmed final scoring structure." else "The confirmatory evidence supported the structure for the current workflow.")
    })
  }
  if (qv_core_blocked()) {
    blockers <- if(!is.null(QV$issues)&&nrow(QV$issues)) QV$issues[QV$issues$Severity=="CANNOT ANALYSE",,drop=FALSE] else data.frame(Message="Core input validation was blocked.")
    keepcols <- intersect(c("Section","Check","Finding","Action","Technical_Detail"),names(blockers))
    if(length(keepcols)) blockers <- blockers[,keepcols,drop=FALSE]
    doc <- qv_master_add_table_ms(doc,1,"Blocking input-validation issues",blockers,8.4,NULL,30)
    doc <- qv_master_h1(doc,"Analysis status")
    doc <- qv_master_body(doc,"The analytical pipeline stopped at input validation. No EFA, CFA, scoring, reliability, validity, invariance, DIF, responsiveness, or interpretability result should be reported from this run. Correct the blocking issue and rerun the program. This document intentionally contains no psychometric conclusions from prior datasets or hard-coded training examples.")
    doc <- officer::body_set_default_section(doc,sect)
    print(doc,target=target)
    return(target)
  }

  summary_rows <- list()
  add_summary_row <- function(property,key,interpretation) summary_rows[[length(summary_rows)+1L]] <<- data.frame(Property=property,`Key result`=key,Interpretation=interpretation,check.names=FALSE,stringsAsFactors=FALSE)
  if(!is.null(QV$cognitive_pretest_items)&&nrow(QV$cognitive_pretest_items)) {
    cs<-QV$cognitive_pretest_summary; comp<-cs$Value[cs$Metric=="Overall comprehension percent"]
    minor_n<-if("Decision"%in%names(QV$cognitive_pretest_items))sum(grepl("MINOR",QV$cognitive_pretest_items$Decision,ignore.case=TRUE),na.rm=TRUE)else NA_integer_
    add_summary_row("Cognitive Pretest (Pilot Study)",paste0("Overall comprehension = ",if(length(comp))as.character(comp[1])else"NA","%",if(is.finite(minor_n))paste0("; minor-review items = ",minor_n)else""),qv_master_first(QV$cognitive_pretest_decision,"REVIEW"))
  }
  if(!is.null(QV$efa_candidate_summary)&&is.data.frame(QV$efa_candidate_summary)&&nrow(QV$efa_candidate_summary)) {
    em<-qv_master_efa_ms(); retained<-if(nrow(em)&&is.finite(suppressWarnings(as.numeric(em$Retained_Factors[1]))))as.integer(em$Retained_Factors[1])else suppressWarnings(as.integer(qv_master_first(QV$efa_parallel_n,NA)))
    kmo<-if(nrow(em)&&is.finite(suppressWarnings(as.numeric(em$KMO[1]))))sprintf("%.3f",as.numeric(em$KMO[1]))else"NA"; pp<-QV$efa_candidate_summary[QV$efa_candidate_summary$Factors==retained,,drop=FALSE]
    clean<-nrow(pp)&&sum(c(pp$Weak_Primary_Loadings_lt_40,pp$Cross_Loadings_ge_30,pp$Low_Communality_lt_30,pp$Factors_with_lt_3_Salient_Items),na.rm=TRUE)==0
    add_summary_row("Exploratory Factor Analysis (EFA)",paste0(if(is.finite(retained))paste0(retained,"-factor solution retained; ")else"","KMO = ",kmo,if(nrow(pp))paste0("; cross-loadings = ",pp$Cross_Loadings_ge_30[1])else""),if(clean)"SUPPORTED / CLEAN SIMPLE STRUCTURE"else qv_master_first(QV$efa_decision,"REVIEW"))
  }
  cfa_property<-if(qv_master_adaptation_revised())"Confirmatory Factor Analysis (CFA) — revised model"else if(qv_is_adaptation())"Confirmatory Factor Analysis (CFA) — original model"else"Confirmatory Factor Analysis (CFA)"
  cfa_key<-if(!is.null(QV$cfa_fit_summary)&&nrow(QV$cfa_fit_summary))paste0("CFI = ",sprintf("%.3f",qv_master_cap01(QV$cfa_fit_summary$CFI[1])),"; TLI = ",sprintf("%.3f",qv_master_cap01(QV$cfa_fit_summary$TLI[1])),"; RMSEA = ",sprintf("%.3f",QV$cfa_fit_summary$RMSEA[1]),"; SRMR = ",sprintf("%.3f",QV$cfa_fit_summary$SRMR[1]))else"Not available"
  add_summary_row(cfa_property,cfa_key,qv_master_cfa_interpretation())
  if(!qv_is_adaptation() && !is.null(QV$esem_fit_summary) && is.data.frame(QV$esem_fit_summary) && nrow(QV$esem_fit_summary)) {
    ef <- QV$esem_fit_summary[1,,drop=FALSE]
    esem_key <- paste0("CFI = ",sprintf("%.3f",qv_master_cap01(ef$CFI[1])),"; TLI = ",sprintf("%.3f",qv_master_cap01(ef$TLI[1])),"; RMSEA = ",sprintf("%.3f",ef$RMSEA[1]),"; SRMR = ",sprintf("%.3f",ef$SRMR[1]))
    add_summary_row(if(qv_is_revised_posthoc()) "Post-hoc ESEM structural representation" else "Advanced structural sensitivity (ESEM)",esem_key,qv_master_first(QV$esem_decision,"REVIEW"))
  }
  if(qv_master_posthoc_refinement_supported())add_summary_row("CFA specification","POST-HOC REFINED","INDEPENDENT RECONFIRMATION RECOMMENDED") else if(qv_master_original_residual_covariance())add_summary_row("CFA specification","ORIGINAL MODEL + DOCUMENTED RESIDUAL COVARIANCE","PRESPECIFIED SOURCE-MODEL COMPONENT")
  add_summary_row("Internal consistency",if(!is.null(QV$final_reliability)&&nrow(QV$final_reliability))paste0("ω = ",sprintf("%.3f",min(QV$final_reliability$McDonalds_Omega,na.rm=TRUE)),"–",sprintf("%.3f",max(QV$final_reliability$McDonalds_Omega,na.rm=TRUE)))else"Not available",qv_master_internal_consistency_decision())
  ave<-QV$construct_ave_cr; ext<-QV$construct_external; conv_ext<-if(!is.null(ext)&&is.data.frame(ext)&&nrow(ext))ext[ext$Family=="Convergent",,drop=FALSE]else data.frame(); conv_total<-nrow(conv_ext); conv_eval<-if(conv_total)conv_ext$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED") else logical(); conv_eval_n<-sum(conv_eval,na.rm=TRUE); conv_not_eval<-conv_total-conv_eval_n; conv_supported<-if(conv_total)sum(conv_ext$Hypothesis_Result=="SUPPORTED",na.rm=TRUE)else NA_integer_; ave_ok<-!is.null(ave)&&is.data.frame(ave)&&nrow(ave)&&all(ave$AVE>=0.50,na.rm=TRUE); cr_ok<-!is.null(ave)&&is.data.frame(ave)&&nrow(ave)&&all(ave$CR>=0.70,na.rm=TRUE)
  conv_ext_txt<-if(conv_total)paste0("; external hypotheses = ",conv_supported,"/",conv_eval_n," evaluable supported",if(conv_not_eval>0)paste0("; ",conv_not_eval," not evaluated")else"")else""
  conv_key<-if(!is.null(ave)&&is.data.frame(ave)&&nrow(ave))paste0("AVE = ",sprintf("%.3f",min(ave$AVE,na.rm=TRUE)),"–",sprintf("%.3f",max(ave$AVE,na.rm=TRUE)),"; CR = ",sprintf("%.3f",min(ave$CR,na.rm=TRUE)),"–",sprintf("%.3f",max(ave$CR,na.rm=TRUE)),conv_ext_txt)else if(conv_total)sub("^; ","",conv_ext_txt)else"Not available"
  conv_all_supported<-conv_eval_n>0 && conv_supported==conv_eval_n && conv_not_eval==0
  add_summary_row("Convergent validity",conv_key,if(ave_ok&&cr_ok&&(conv_total==0||conv_all_supported))"SUPPORTED"else if((ave_ok&&cr_ok)||(conv_eval_n>0&&conv_supported>0))"SUPPORTED WITH REVIEW"else"REVIEW")
  if(qv_master_unidimensional())add_summary_row("Discriminant validity","Not applicable — single-factor instrument","NOT APPLICABLE") else { ht<-QV$construct_htmt; fl<-QV$construct_fornell; de<-if(!is.null(ext)&&is.data.frame(ext)&&nrow(ext))ext[ext$Family=="External discriminant",,drop=FALSE]else data.frame(); mh<-if(!is.null(ht)&&is.data.frame(ht)&&nrow(ht))max(ht$HTMT,na.rm=TRUE)else NA_real_; flok<-!is.null(fl)&&is.data.frame(fl)&&nrow(fl)&&all(fl$Result=="SUPPORTED",na.rm=TRUE); deok<-nrow(de)==0||all(de$Hypothesis_Result=="SUPPORTED",na.rm=TRUE); htok<-is.finite(mh)&&mh<0.85; dk<-paste0(if(is.finite(mh))paste0("max HTMT = ",sprintf("%.3f",mh),"; ")else"",if(!is.null(fl)&&is.data.frame(fl)&&nrow(fl))paste0("Fornell–Larcker = ",if(flok)"supported"else"review")else"Fornell–Larcker = not available",if(nrow(de))paste0("; external hypotheses = ",sum(de$Hypothesis_Result=="SUPPORTED",na.rm=TRUE),"/",nrow(de)," supported")else""); add_summary_row("Discriminant validity",dk,if(htok&&flok&&deok)"SUPPORTED"else if((htok||flok)&&deok)"SUPPORTED WITH REVIEW"else"REVIEW") }
  optional_not_assessed <- character()
  crit<-QV$criterion_results
  if(!is.null(crit)&&is.data.frame(crit)&&nrow(crit)) {
    crit_eval <- crit$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED")
    crit_ne <- sum(!crit_eval,na.rm=TRUE)
    crit_key <- paste0(sum(crit$Hypothesis_Result=="SUPPORTED",na.rm=TRUE),"/",sum(crit_eval,na.rm=TRUE)," evaluable prespecified hypotheses supported",if(crit_ne>0)paste0("; ",crit_ne," not evaluated")else"")
    add_summary_row("Criterion validity",crit_key,qv_master_first(QV$criterion_decision,"REVIEW"))
  } else optional_not_assessed <- c(optional_not_assessed,"criterion validity")

  kg<-QV$known_groups_results
  if(!is.null(kg)&&is.data.frame(kg)&&nrow(kg)&&"Hypothesis_Result"%in%names(kg)) {
    kg_eval <- kg$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED")
    kg_ne <- sum(!kg_eval,na.rm=TRUE)
    kg_key <- paste0(sum(kg$Hypothesis_Result=="SUPPORTED",na.rm=TRUE),"/",sum(kg_eval,na.rm=TRUE)," evaluable prespecified hypotheses supported",if(kg_ne>0)paste0("; ",kg_ne," not evaluated")else"")
    add_summary_row("Known-groups validity",kg_key,qv_master_first(QV$known_groups_decision,"REVIEW"))
  } else optional_not_assessed <- c(optional_not_assessed,"known-groups validity")

  rr<-QV$test_retest_reliability
  if(!is.null(rr)&&is.data.frame(rr)&&nrow(rr)&&"ICC"%in%names(rr)) {
    add_summary_row("Test-retest reliability",paste0("ICC = ",sprintf("%.3f",min(rr$ICC,na.rm=TRUE)),"–",sprintf("%.3f",max(rr$ICC,na.rm=TRUE)),if(qv_master_test_retest_agreement_review())"; proportional-bias review signal present"else""),qv_master_test_retest_interpretation())
  } else optional_not_assessed <- c(optional_not_assessed,"test-retest reliability")

  if(!is.null(QV$mi_summary)&&is.data.frame(QV$mi_summary)&&nrow(QV$mi_summary)) {
    mi_key <- paste(paste0(QV$mi_summary$Group_Variable,": ",QV$mi_summary$Highest_Supported_Level),collapse="; ")
    add_summary_row("Measurement invariance",mi_key,qv_master_first(QV$mi_decision,"REVIEW"))
  } else optional_not_assessed <- c(optional_not_assessed,"measurement invariance")

  if(!is.null(QV$dif_summary)&&is.data.frame(QV$dif_summary)&&nrow(QV$dif_summary)) {
    add_summary_row("Differential Item Functioning (DIF)",qv_master_first(QV$dif_decision,"Available"),qv_master_first(QV$dif_decision,"REVIEW"))
  } else optional_not_assessed <- c(optional_not_assessed,"DIF")

  resp<-QV$responsiveness_mic
  if(!is.null(resp)&&is.data.frame(resp)&&nrow(resp)&&"Responsiveness_Assessment"%in%names(resp)) {
    add_summary_row("Longitudinal responsiveness",paste0(sum(resp$Responsiveness_Assessment=="SUPPORTED",na.rm=TRUE),"/",nrow(resp)," scores supported"),qv_master_first(QV$responsiveness_decision,"REVIEW"))
  } else optional_not_assessed <- c(optional_not_assessed,"longitudinal responsiveness")

  if(!is.null(QV$interpretability_distributions)&&is.data.frame(QV$interpretability_distributions)&&nrow(QV$interpretability_distributions)) {
    add_summary_row("Interpretability",qv_master_first(QV$interpretability_decision,"Available"),"DESCRIPTIVE ONLY")
  } else optional_not_assessed <- c(optional_not_assessed,"interpretability")

  if(length(optional_not_assessed)) {
    add_summary_row("Other optional properties",paste0("Not assessed in this run: ",paste(optional_not_assessed,collapse=", ")),"NOT ASSESSED / SKIPPED")
  }
  if(qv_is_revised_posthoc()) {
    has_esem_master <- !is.null(QV$esem_fit_summary) && is.data.frame(QV$esem_fit_summary) && nrow(QV$esem_fit_summary)
    revised_summary_status <- paste0("PROVISIONAL — ESEM: ",qv_master_first(QV$esem_decision,"NOT AVAILABLE"),"; repeated-split: ",qv_master_first(QV$revised_posthoc_status,"INTERNAL STABILITY NOT ESTABLISHED"))
    add_summary_row("Revised post-hoc candidate structure",paste0(length(QV$final_items)," items / ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map)else length(unique(QV$revised_posthoc_map$Revised_Factor))," researcher-specified factors"),revised_summary_status)
  } else if(!qv_is_adaptation()) {
    add_summary_row("Candidate factor structure",paste0(length(QV$final_items)," items / ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map)else QV$efa_primary_n," EFA-derived factors"),qv_master_first(QV$final_structure_status,"CANDIDATE — REQUIRES REVIEW"))
  } else {
    add_summary_row("Final scoring structure",if(qv_master_unidimensional())paste0(length(QV$final_items),"-item unidimensional scale")else paste0(length(QV$final_items)," items / ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map)else NA," subscales"),qv_master_structure_interpretation())
  }
  stat<-do.call(rbind,summary_rows); rownames(stat)<-NULL
  doc <- qv_master_add_table_ms(doc,1,"Summary of the main psychometric conclusions",stat,7.8,c(2.15,3.25,1.55),26)
  doc <- qv_master_note(doc,"SUPPORTED indicates that the prespecified QVal criteria for the corresponding measurement property were met. REVIEW indicates that one or more findings require substantive judgement and is not equivalent to failure. SKIPPED or NOT RUN means that the relevant analysis was not estimated for this run.")
  if (!qv_core_blocked() && !is.null(QV$final_decision_log) && nrow(QV$final_decision_log)) {
    ex <- QV$final_decision_log$Item[grepl("EXCLUDED",QV$final_decision_log$Final_Status,ignore.case=TRUE)]
    doc <- qv_master_body(doc,if(qv_is_revised_posthoc()) "REVISED_POST_HOC item policy: item inclusion and factor assignments were entered manually by the researcher in 01A_REVISED_POST_HOC_MODEL. QVal did not make or infer these revisions automatically." else if(!qv_is_adaptation()) "NEW workflow item policy: QVal did not remove any item automatically. EFA review signals are shown below; any removal or reassignment is an investigator decision requiring a new manually revised analysis." else paste0("Final item decisions. ",if(length(ex))paste0("Excluded items: ",paste(ex,collapse=", "),". Evidence and decision timing are shown in the structural-development results below.") else "No items were excluded in the final scoring candidate."),bold=FALSE,size=10.2)
  if(qv_master_factor_distinctness_review()) doc <- qv_master_body(doc,"Structural interpretation warning. At least one latent factor correlation was >= .85. The subscales therefore require discriminant-validity/factor-distinctness review even when global CFA fit is strong; no factors were merged automatically.",bold=FALSE,size=10.2)
  }
  doc <- officer::body_add_break(doc)

  # Methods
  doc <- qv_master_h1(doc,"Methods")
  doc <- qv_master_h2(doc,"Statistical software")
  doc <- qv_master_body(doc,qv_master_software_sentence(input_file))
  methods <- list(
    c("Study design and analytical samples", if(qv_is_revised_posthoc()) paste0("The main dataset comprised ",if(is.finite(main_n))main_n else "the available"," participants. The revised item/factor specification had already been informed by prior analyses of the same overall dataset. Therefore, REVISED_POST_HOC used the full available dataset for developmental CFA rather than claiming an untouched confirmation sample. When feasible, internal stability was evaluated using repeated random 50:50 splits of this same dataset. These resampling results do not constitute external confirmation.") else if(qv_master_adaptation_revised()) paste0("The main dataset comprised ",if(is.finite(main_n))main_n else "the available"," participants. Because exploratory redevelopment was explicitly authorized, original-model CFA and diagnostic review used the development-labelled sample; the CFA-labelled sample remained untouched until independent revised-model confirmation. ",if(qv_master_test_retest_available() || qv_master_responsiveness_available()) "Available repeated-measure analyses used dedicated paired datasets." else "No optional paired test-retest or longitudinal dataset was analysed in this run.") else if(qv_is_adaptation()) paste0("The main dataset comprised ",if(is.finite(main_n))main_n else "the available"," participants. The ADAPTATION workflow evaluated the established original measurement model with CFA using the full main sample. EFA/CFA split settings and 03_EFA_CFA_SAMPLES were not used in this workflow. ",if(qv_master_test_retest_available() || qv_master_responsiveness_available()) "Available repeated-measure analyses used dedicated paired datasets." else "No optional paired test-retest or longitudinal dataset was analysed in this run.") else {
      sample_plan_now <- toupper(qv_get_setting("EFA_CFA_Sample_Plan", "AUTO_SPLIT"))
      split_sentence <- if (identical(sample_plan_now, "AUTO_SPLIT")) {
        paste0("QVal created a reproducible internal split before structural development (development/EFA n=", if(is.finite(qv_num(QV$auto_split_efa_n))) as.integer(qv_num(QV$auto_split_efa_n)) else "not available", "; independent CFA n=", if(is.finite(qv_num(QV$auto_split_cfa_n))) as.integer(qv_num(QV$auto_split_cfa_n)) else "not available", "; internal seed=", qv_master_first(QV$auto_split_seed,"2026"), ").")
      } else {
        "A prespecified EFA/CFA allocation preserved independence between structural development and confirmation."
      }
      paste0("The main dataset comprised ",if(is.finite(main_n))main_n else "the available"," participants. ", split_sentence, " EFA was conducted only in the development sample and CFA only in the independent confirmation sample. ", if(qv_master_test_retest_available() || qv_master_responsiveness_available()) "Available repeated-measure analyses used dedicated paired datasets. " else "No optional paired test-retest or longitudinal dataset was analysed in this run. ", "All included items were retained for independent CFA; EFA-derived primary factor assignments were fixed using only the development sample.")
    }),
    c("Cognitive Pretest (Pilot Study)",if(!is.null(QV$cognitive_pretest_items)&&nrow(QV$cognitive_pretest_items)) "Cognitive Pretest (Pilot Study) data were summarized at item and study levels. Comprehension, response-option problems, wording problems and revision flags were expressed as participant proportions when the corresponding binary fields were supplied. Major review was flagged for comprehension below 90%, response-option or wording problems in at least 20%, or revision flags in at least 10%; smaller isolated concerns were labelled minor review. These thresholds are review heuristics and do not automatically rewrite or exclude an item." else "No structurally usable Cognitive Pretest (Pilot Study) dataset was supplied; pilot-study summaries were therefore not estimated."),
    c("Data preparation and item analysis",if(qv_master_all_continuous()) "Raw responses were preserved. Continuous/VAS items were screened using valid N, missingness, observed range, boundary accumulation, variance, continuous distributional summaries, corrected item-rest correlations and Pearson inter-item associations. Unique observed numeric values were not treated as categories; neither items nor participants were removed automatically." else if(qv_master_all_binary()) "Raw responses were preserved. Declared missing codes and reverse-scoring metadata were applied only in analysis copies. Binary items were screened using endpoint prevalence, valid N, missingness, corrected item-rest correlations, and inter-item associations. The >15% ordinal floor/ceiling heuristic was not applied to dichotomous items; neither items nor participants were removed automatically." else paste0("Raw responses were preserved. Declared missing codes and reverse-scoring metadata were applied only in analysis copies. ",if(qv_master_mixed_categorical()) "Categorical (ordinal and binary) item-level screening" else "Item-level screening"," included valid N, missingness, response distributions, floor and ceiling effects, sparse categories, corrected item-rest correlations, and inter-item associations. ",if(qv_master_conditional()) "For conditional items, eligibility metadata separated structurally not-applicable cells from ordinary missing responses; item missingness and participant completion used applicable-item denominators. " else "","Review thresholds were treated as heuristics; neither items nor participants were removed automatically.")),
    c(if(qv_is_revised_posthoc()) "Prior structural evidence and revised specification" else "Exploratory Factor Analysis (EFA) and item refinement",if(qv_is_revised_posthoc()) "No new EFA was performed in the REVISED_POST_HOC run. The item inclusion and factor assignments were entered manually in 01A_REVISED_POST_HOC_MODEL after the researcher reviewed prior structural evidence. QVal did not infer, copy, or automatically apply reassignment decisions from the earlier analysis." else if(qv_master_adaptation_revised()) "Performed only after the original model was not adequately supported, diagnostic review indicated structural redevelopment eligibility, and the investigator explicitly authorized redevelopment. Factorability, EFA, neighboring solutions and refined-EFA sensitivity analyses were restricted to the development sample; the independent CFA subset remained untouched." else if(qv_is_adaptation()) if(qv_master_adaptation_provisional()) "Not performed in ADAPTATION. The established structure was evaluated confirmatorily on the full sample. Because substantial exploratory restructuring changes the scientific question, QVal does not launch EFA automatically; if diagnostics indicate that the structure requires redevelopment, the researcher should start a separate NEW analysis with an EFA/CFA split." else "Not performed in the supported ADAPTATION pathway. The established original model was evaluated directly with full-sample CFA and did not require exploratory redevelopment." else if(qv_master_all_continuous()) paste0("Factorability was assessed using KMO/MSA, Bartlett's test and Pearson correlation-matrix diagnostics. Factor retention was evaluated with 1000-iteration parallel analysis and ",qv_master_efa_rotation_phrase(),". Neighboring solutions were compared. No item was removed automatically; the full EFA-derived item-to-factor assignment was fixed before independent CFA.") else if(qv_master_all_binary()) "Factorability was assessed using KMO/MSA, Bartlett's test, and correlation-matrix diagnostics. Latent-response associations were used for binary items. Factor retention was evaluated primarily with 1000-iteration parallel analysis, using MINRES extraction and oblimin rotation. Neighboring solutions were compared. No item was removed automatically; the full EFA-derived item-to-factor assignment was fixed before independent CFA." else paste0("Factorability was assessed using KMO/MSA, Bartlett's test, and correlation-matrix diagnostics. Polychoric associations were used for ",if(qv_master_mixed_categorical()) "categorical (ordinal and binary) items" else "ordinal items",". Factor retention was evaluated primarily with 1000-iteration parallel analysis, using ",qv_master_efa_rotation_phrase(),". Neighboring solutions were compared. No item was removed automatically; the full EFA-derived item-to-factor assignment was fixed before independent CFA.")),
    c("Confirmatory Factor Analysis (CFA), structural validity, and scoring",if(qv_is_revised_posthoc()) paste0("The researcher entered a revised item-to-factor specification in 01A_REVISED_POST_HOC_MODEL after reviewing prior structural evidence. Optional targeted secondary loadings could be entered manually in 12_TARGETED_CROSS_LOADINGS using Item, Primary_Factor and Secondary_Factor; QVal did not add cross-loadings automatically from modification indices. The revised CFA was fitted to the full available dataset and was treated as post-hoc developmental analysis rather than independent confirmation. The student-facing report uses the same three structural diagnostic tables as ADAPTATION: residual covariance/local dependence, cross-loading candidates, and reassignment candidates. Post-hoc ESEM is routinely attempted after the revised CFA, and repeated-split internal stability of the revised CFA is also invoked when technically feasible. Detailed residual-cluster and split-level technical diagnostics remain in Excel outputs rather than the Master Report. Confirmation in a new independent sample remains recommended.") else if(qv_master_adaptation_revised()) paste0("The prespecified original model defined by the Domain assignments in 01_ITEMS was evaluated first and was not adequately supported. After authorized redevelopment in development data, the revised candidate structure was fixed before the independent CFA subset was analyzed. The revised model was then evaluated independently. ",if(qv_master_all_continuous()) "Continuous indicators were fitted with MLR/FIML." else "Ordered indicators were fitted with WLSMV.", " Documented residual covariances from 11_RESIDUAL_COVARIANCES were assigned to the applicable confirmatory phase internally; prespecified source-model covariances were not carried automatically into a redeveloped revised model, and data-suggested covariances were never added automatically. Revised scoring was established only after adequate independent confirmation.") else if(qv_is_adaptation()) paste0("The prespecified original model defined by the Domain assignments in 01_ITEMS was evaluated on the full adaptation sample. ",if(qv_master_all_continuous()) "Continuous indicators were fitted with MLR/FIML." else "Ordered indicators were fitted with WLSMV.", " Model fit was summarized with chi-square, CFI, TLI, RMSEA with confidence interval and SRMR. Prespecified residual covariances documented in 11_RESIDUAL_COVARIANCES were treated as part of the confirmatory specification; data-suggested covariances were never added automatically. ",if(qv_master_adaptation_provisional()) "Because the original structure was not adequately supported, reliability, AVE/CR, latent-factor correlations, HTMT/Fornell-Larcker and other applicable downstream outputs were retained as provisional diagnostic evidence rather than as confirmation of a final scoring structure. Substantial redevelopment, if chosen by the researcher, requires a separate NEW analysis." else "Because the original model was adequately supported, the original scoring structure was retained.") else if(qv_master_all_continuous()) "The preferred development model was evaluated for the first time in the independent CFA sample. Continuous indicators were fitted using robust maximum likelihood (MLR), with FIML for missing continuous responses. Model fit was summarized with chi-square, CFI, TLI, RMSEA with confidence interval and SRMR. Documented residual covariances supplied in 11_RESIDUAL_COVARIANCES were assigned to the applicable CFA phase internally; data-suggested residual covariances remained diagnostic and were never added automatically. Modification indices, standardized expected parameter changes and residual correlations were used to identify local-dependence review signals. For NEW analyses, the first-order EFA-derived structure was evaluated first. A higher-order CFA is not run automatically; total-score evaluation is a separate optional analysis considered only after adequate first-order structural support." else paste0("The preferred development model was evaluated for the first time in the independent CFA sample. Ordered indicators were fitted using WLSMV. Model fit was summarized with chi-square, CFI, TLI, RMSEA with confidence interval, and SRMR. Documented residual covariances supplied in 11_RESIDUAL_COVARIANCES were assigned to the applicable CFA phase internally; data-suggested residual covariances remained diagnostic and were never added automatically. Modification indices, standardized expected parameter changes and residual correlations were used to identify local-dependence review signals. For NEW analyses, the first-order EFA-derived structure was evaluated first. A higher-order CFA is not run automatically; total-score evaluation is a separate optional analysis considered only after adequate first-order structural support. ",if(qv_master_conditional()) "Conditional-domain scores were restricted to eligible participants and a common total score was not authorized automatically when domain applicability differed across participants." else "Total-score generation additionally followed the configured scoring eligibility rules.")),
    if(!qv_is_adaptation() && !is.null(QV$esem_fit_summary) && is.data.frame(QV$esem_fit_summary) && nrow(QV$esem_fit_summary)) {
      if(qv_is_revised_posthoc()) c("Post-hoc ESEM structural representation",paste0("REVISED_POST_HOC routinely fits a target-rotated ESEM representation after the researcher-specified revised CFA using the same retained item pool and factor count. The revised primary factor assignments defined the rotation target: target loadings were left untargeted, whereas all secondary loadings were targeted toward zero but freely estimated. ",if(qv_master_all_continuous()) "The continuous ESEM representation used MLR/FIML." else "The ordered-indicator ESEM representation used WLSMV."," Any documented residual covariances already included in the active revised candidate were retained so that the ESEM comparison primarily addressed the zero-cross-loading restriction. ESEM remained post-hoc developmental evidence and did not automatically redefine scoring. Because ESEM is computationally intensive, internal reproducibility was additionally screened using 10 repeated random 50:50 splits (20 ESEM fits).")) else c("Advanced structural sensitivity (ESEM)",paste0("Because the independent CFA required review and the development EFA showed meaningful cross-loadings, QVal fitted a target-rotated exploratory structural equation modelling (ESEM) sensitivity model in the same untouched confirmation sample. The EFA-derived primary factor assignment defined the rotation target: primary loadings were left untargeted, whereas secondary loadings were targeted toward zero but not fixed to zero. ",if(qv_master_all_continuous()) "The continuous ESEM sensitivity used MLR/FIML." else "The ordered-indicator ESEM sensitivity used WLSMV."," ESEM was interpreted as an advanced diagnostic of the strict CFA zero-cross-loading assumption and did not automatically replace the CFA or establish final scoring."))
    } else NULL,
    c("Reliability and validity",paste0("Internal consistency was summarized using Cronbach's alpha, ",if(qv_master_all_continuous()) "and McDonald's omega; ordinal alpha was not calculated for continuous indicators." else "ordinal alpha, and McDonald's omega.",if(qv_is_revised_posthoc()) " In REVISED_POST_HOC, alpha/ordinal alpha and the one-factor omega calculation used the retained PRIMARY item set for each scored factor. Composite reliability (CR) was obtained from the current refined multifactor CFA but was restricted to those same primary indicators; targeted secondary loadings remained structural parameters and did not duplicate an item across scored subscales. AVE was calculated from the standardized primary loadings. Latent factor correlations and Fornell-Larcker used the full refined CFA, whereas HTMT used empirical item correlations grouped by final primary factor assignment. External construct-validity hypotheses used the final unit-weighted primary subscale scores." else " Composite reliability (CR) was reported with AVE as convergent-validity evidence. Construct validity used prespecified external hypotheses with bootstrap confidence intervals together with AVE and CR; latent factor correlations, HTMT and Fornell-Larcker were used when two or more internal factors were present."," Criterion validity used type-appropriate prespecified branches: ROC/AUC with confidence intervals for binary criteria, Spearman association for ordinal criteria, and Pearson association with supplementary simple linear-regression diagnostics for continuous criteria; sample-dependent ROC thresholds were not interpreted as clinical cut-offs. Known-groups analyses used type-appropriate binary, nominal, or ordinal branches with effect magnitude, confidence intervals where applicable, and prespecified score patterns.")),
    if(qv_master_test_retest_available()) c("Test-retest reliability, measurement error, and agreement","Test-retest analyses used paired T1 and T2 observations from the dedicated test-retest dataset after the final scoring structure had been fixed. ICC(A,1)/ICC(2,1) quantified relative absolute-agreement reliability; SEM and MDC95 quantified absolute measurement error. Mean T2-T1 change and Bland-Altman limits of agreement described systematic and individual-level agreement, and proportional bias was evaluated by regressing T2-T1 differences on participant means.") else NULL,
    c("Group equivalence and DIF",if(qv_master_all_continuous()) "Continuous measurement invariance used multi-group MLR and the configural → metric → scalar → strict sequence; category-support auditing was not applicable. Practical invariance was supported when ΔCFI was >= -.010, ΔRMSEA <= .015, and ΔSRMR <= .030 for metric or <= .010 for other nested stages. Continuous DIF used nested linear regression with domain rest-score matching, Benjamini-Hochberg FDR correction, and incremental R2 screening; local review required FDR-adjusted p < .05 with ΔR2 >= .01 and material DIF used ΔR2 >= .02." else if(qv_master_all_binary()) "Binary measurement invariance used multi-group WLSMV with theta parameterization and Wu-Estabrook identification after category-support auditing. Because threshold, intercept and residual-variance equality are identification-linked for dichotomous indicators, the program tested a joint thresholds + loadings + intercepts strong-invariance model rather than the ordinary ordinal ladder and did not claim a separately established strict level. Practical invariance was supported when ΔCFI was >= -.010, ΔRMSEA <= .015, and ΔSRMR <= .010 for the joint strong comparison. DIF used cumulative-logit ordinal regression with Benjamini-Hochberg FDR correction and McFadden pseudo-R2 screening; local review required FDR-adjusted p < .05 with ΔR2 >= .01 and material DIF used ΔR2 >= .02." else paste0(if(qv_master_mixed_categorical()) "Categorical (ordinal + binary) measurement invariance" else "Ordinal measurement invariance"," used multi-group WLSMV with theta parameterization and Wu-Estabrook identification after category-support auditing. Practical invariance was supported when ΔCFI was >= -.010, ΔRMSEA <= .015, and ΔSRMR <= .030 for metric or <= .010 for threshold/scalar/strict comparisons. DIF used cumulative-logit ordinal regression with Benjamini-Hochberg FDR correction and McFadden pseudo-R2 screening; local review required FDR-adjusted p < .05 with ΔR2 >= .01 and material DIF used ΔR2 >= .02.",if(qv_master_conditional()) " For a conditional measurement design, invariance and DIF were restricted to participants eligible for every final item." else "")),
    if(qv_master_responsiveness_available()) c("Longitudinal responsiveness and meaningful change","Longitudinal responsiveness used paired baseline and follow-up observations from the dedicated longitudinal dataset after final scoring was fixed. Raw mean change, effect size and SRM summarized distribution-based change. Anchor correlation and ROC discrimination of minimally improved versus stable participants evaluated anchor-based responsiveness; candidate MIC was compared with independent test-retest MDC95 to distinguish importance from measurement error.") else NULL
  )
  for(m in methods){ doc <- qv_master_h2(doc,m[1]); doc <- qv_master_body(doc,m[2]) }

  # Results - reviewer-facing evidence tables are numbered dynamically because some modules are optional.
  # Do not force an extra page break here: short Methods sections can otherwise
  # produce a completely blank page before Results. Word will paginate naturally.
  doc <- qv_master_h1(doc,"Results")
  table_no <- 2L
  doc <- qv_master_h2(doc,"Cognitive Pretest (Pilot Study)")
  if(!is.null(QV$cognitive_pretest_items)&&nrow(QV$cognitive_pretest_items)) {
    doc <- qv_master_body(doc,qv_cognitive_pretest_results_text())
    doc <- qv_master_add_table_ms(doc,table_no,"Cognitive Pretest (Pilot Study) summary",qv_master_cognitive_summary_ms(),7.5,c(3.2,3.5),18); table_no <- table_no + 1L
    cflag <- qv_master_cognitive_flagged_ms()
    if(!(nrow(cflag)==1L && "Message"%in%names(cflag))) {doc <- qv_master_add_table_ms(doc,table_no,"Items requiring Cognitive Pretest (Pilot Study) review",cflag,8.0,NULL,18); table_no <- table_no + 1L} else doc <- qv_master_body(doc,as.character(cflag$Message[1]),size=9.5)
    doc <- qv_master_note(doc,"Cognitive Pretest (Pilot Study) results summarize observed participant-item evidence. Review thresholds are heuristics for investigator attention; QVal does not automatically rewrite or delete an item.")
  } else doc <- qv_master_body(doc,"Cognitive Pretest (Pilot Study) data were not analysed in this run.")

  # EFA/development results. Item-level descriptives are deliberately shown
  # inside the EFA section because these are the same protected development data
  # used for item review and exploratory structural decisions. In a supported
  # confirm-first ADAPTATION pathway, no EFA section is shown because EFA was not
  # performed.
  if((!qv_is_adaptation() && !qv_is_revised_posthoc()) || qv_master_adaptation_revised()) {
    efa_heading <- if(qv_master_adaptation_revised()) {
      "Exploratory Factor Analysis (EFA): authorized structural redevelopment and item refinement"
    } else {
      "Exploratory Factor Analysis (EFA): discovering the factor structure"
    }
    doc <- qv_master_h2(doc,efa_heading)

    efa_n <- if(!is.null(QV$item_analysis_sample) && is.data.frame(QV$item_analysis_sample)) nrow(QV$item_analysis_sample) else qv_master_efa_n()
    efa_label <- qv_master_first(QV$item_analysis_sample_label,"development/EFA sample")
    if(!qv_core_blocked()) {
      doc <- qv_master_body(doc,paste0(
        "Exploratory analyses were conducted in the development/EFA analytical sample (n=",if(is.finite(efa_n))efa_n else "not available", "). ",
        "Item-level distributions and data-quality indicators were examined in this sample before factorability and structural analyses. In NEW, provisional domain names are intentionally omitted so that the exploratory structure is not confused with any prior classification. The independent CFA sample remained untouched."
      ))
      item_desc_efa <- qv_master_efa_item_descriptives_ms()
      if(!(nrow(item_desc_efa)==1L && "Message"%in%names(item_desc_efa))) {
        doc <- qv_master_add_table_ms(
          doc,table_no,"Item-level descriptive statistics in the EFA development sample",
          item_desc_efa,6.7,NULL,10000
        ); table_no <- table_no + 1L
        doc <- qv_master_note(doc,paste0(
          "Valid (N) is the number of non-missing scored responses in the development/EFA sample. Missing (%) is the proportion of missing scored responses. ",
          "Floor and ceiling percentages are the proportions of valid responses at the declared minimum and maximum item values. Q1 and Q3 are the 25th and 75th percentiles."
        ))
      }
    }

    if(qv_master_adaptation_revised() && !qv_core_blocked()) {
      doc <- qv_master_body(doc,"The established original structure was evaluated first and was not adequately supported. Structural diagnostic review classified exploratory redevelopment as eligible and explicitly authorized. Factorability, EFA and refined-EFA sensitivity analyses were therefore completed in the development sample, while the independent CFA subset remained untouched until the revised candidate model was fixed.")
    } else if(!qv_core_blocked()) {
      pa0 <- qv_master_first(QV$efa_parallel_n,"not available")
      doc <- qv_master_body(doc,paste0(
        "Parallel analysis suggested ",pa0," ",qv_master_plural(pa0,"factor"),". QVal fitted the suggested and neighboring EFA solutions and identified weak loadings, cross-loadings and low communalities as review signals. ",
        "No item was removed or reassigned automatically. Every included item was forwarded to the independent CFA using its primary EFA factor assignment. Any item removal or reassignment is an investigator decision that requires a new manually revised analysis."
      ))
    } else doc <- qv_master_body(doc,"Exploratory Factor Analysis (EFA) was not performed because core input validation was blocked.")

    doc <- qv_master_h2(doc,"Can these items be factor analysed?")
    doc <- qv_master_body(doc,"Factorability checks whether the items share enough correlation to justify EFA. The Master Report shows the core decision statistics; full matrix-conditioning diagnostics remain available in the factorability Excel workbook.")
    doc <- qv_master_add_table_ms(doc,table_no,"Factorability assessment",qv_master_factorability_table(),7.7,NULL,10000); table_no <- table_no + 1L
    doc <- qv_master_note(doc,paste0("What this means: ",if(!is.null(QV$factorability_decision)&&QV$factorability_decision!="CANNOT ANALYSE") "the available evidence supports proceeding to EFA. If the raw ordinal matrix required conditioning, QVal reports that explicitly and does not treat a smoothed-matrix KMO as an automatic stopping rule." else "factorability did not pass the program-level gate; EFA should not be interpreted until the stated problem is resolved."))

    doc <- qv_master_h2(doc,"How many factors were suggested?")
    doc <- qv_master_add_table_ms(doc,table_no,"Exploratory factor retention and candidate-solution diagnostics",qv_master_efa_candidate_ms(),8.2,NULL,10000); table_no <- table_no + 1L
    doc <- qv_master_body(doc,qv_master_efa_selection_narrative(),size=9.7)
    doc <- qv_master_note(doc,"Candidate solutions are compared using parallel analysis, descriptive fit, simple-structure diagnostics and substantive interpretability; the numerically best solution is not selected mechanically.")
    doc <- qv_master_add_table_ms(doc,table_no,"EFA pattern matrix — Which items belong to which factors?",qv_master_efa_pattern_ms(),7.2,NULL,10000); table_no <- table_no + 1L
    fmap_note <- qv_master_efa_factor_mapping_note()
    doc <- qv_master_note(doc,paste0("The table reports the obliquely rotated pattern coefficients for the retained exploratory solution. In NEW, rows are grouped by Primary Factor and ordered by primary loading to make the candidate structure easier to inspect. h2 is communality. ",if(nzchar(fmap_note))paste0("Factor mapping: ",fmap_note,". ") else "","Primary loading < 0.40, a second salient loading ≥ 0.30, or h2 < 0.30 is flagged for review. These criteria are interpretive heuristics and do not automatically delete items."))
    efc <- qv_master_efa_factor_correlations_ms()
    if(!(nrow(efc)==1L && "Message"%in%names(efc))) {
      doc <- qv_master_add_table_ms(doc,table_no,"EFA factor correlations — How strongly are the factors related?",efc,7.2,c(1.2,1.2,1.25,3.0),10000); table_no <- table_no + 1L
      doc <- qv_master_note(doc,"How to read this table: factor correlations describe how strongly the latent factors are related. Moderate correlations are common with oblique rotation. Very high correlations may indicate that two factors are not sufficiently distinct and should be reviewed during CFA and discriminant-validity assessment. The verbal labels are descriptive guides, not formal statistical cut-offs.")
      if(nzchar(fmap_note)) doc <- qv_master_note(doc,paste0("Factor mapping: ",fmap_note,"."))
    }

    focus_tab <- qv_master_focus_items_ms()
    if(!(nrow(focus_tab)==1L && "Message"%in%names(focus_tab) && grepl("No focused",focus_tab$Message[1],fixed=TRUE))) {
      doc <- qv_master_add_table_ms(doc,table_no,if(qv_is_adaptation()) "Focused item-development decisions" else "EFA item review signals",focus_tab,7.8,NULL,10000); table_no <- table_no + 1L
      doc <- qv_master_note(doc,if(qv_is_adaptation()) "Item-level signals are prompts for scientific review rather than automatic deletion rules. Final retention should integrate statistical evidence with cognitive evidence, theoretical rationale, construct coverage and interpretability." else "Suggested actions are prompts for investigator review only. Any removal, reassignment or revision should be theoretically justified and tested in a new analysis; QVal does not make these changes automatically.")
    }
    doc <- officer::body_add_break(doc)
  }

  # CFA results always receive their own sample-specific item descriptives when
  # a CFA analytical sample exists. This makes the development and confirmation
  # samples visibly distinct in the manuscript-ready report.
  cfa_heading <- if(qv_is_revised_posthoc()) {
    "Confirmatory Factor Analysis (CFA): post-hoc developmental evaluation of the revised candidate model"
  } else if(qv_master_adaptation_revised()) {
    "Confirmatory Factor Analysis (CFA): independent revised-model confirmation and revised scoring structure"
  } else if(qv_master_adaptation_provisional()) {
    "Confirmatory Factor Analysis (CFA): original-model evaluation and provisional diagnostic scoring representation"
  } else if(qv_is_adaptation()) {
    "Confirmatory Factor Analysis (CFA): original-model confirmation and retained scoring structure"
  } else {
    "Confirmatory Factor Analysis (CFA): independent confirmation of the candidate factor structure"
  }
  doc <- qv_master_h2(doc,cfa_heading)

  if(!is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample) && nrow(QV$cfa_sample)) {
    cfa_sample_phrase <- if(qv_is_revised_posthoc()) "the full available post-hoc developmental sample" else if(qv_master_adaptation_revised()) "the untouched independent revised-CFA sample" else if(qv_is_adaptation()) "the full adaptation sample" else "the independent CFA sample"
    doc <- qv_master_body(doc,paste0(
      "Confirmatory analyses were conducted in ",cfa_sample_phrase," (n=",nrow(QV$cfa_sample),"). ",
      "Before model estimation, item-level distributions and data-quality indicators were summarized in this CFA analytical sample."
    ))
    item_desc_cfa <- qv_master_cfa_item_descriptives_ms()
    if(!(nrow(item_desc_cfa)==1L && "Message"%in%names(item_desc_cfa))) {
      cfa_table_title <- if(qv_is_revised_posthoc()) "Item-level descriptive statistics in the post-hoc developmental CFA sample" else if(qv_master_adaptation_revised()) "Item-level descriptive statistics in the independent revised-CFA sample" else if(qv_is_adaptation()) "Item-level descriptive statistics in the full adaptation CFA sample" else "Item-level descriptive statistics in the independent CFA sample"
      doc <- qv_master_add_table_ms(
        doc,table_no,cfa_table_title,item_desc_cfa,6.7,NULL,10000
      ); table_no <- table_no + 1L
      doc <- qv_master_note(doc,
        "Valid (N) is the number of non-missing scored responses in the CFA analytical sample. Missing (%) is the proportion of missing scored responses. Floor and ceiling percentages are the proportions of valid responses at the declared minimum and maximum item values. Q1 and Q3 are the 25th and 75th percentiles."
      )
    }
  }
  # Manuscript-facing complete standardized loading table. Standardized
  # confidence intervals and p-values are taken from standardizedSolution,
  # while fuller technical columns remain in 07_CFA_Report.xlsx.
  qv_master_cfa_loading_table <- function() {
    ld <- QV$cfa_loadings
    if(is.null(ld) || !is.data.frame(ld) || !nrow(ld)) return(data.frame(Message="Standardized factor loadings unavailable."))
    if(qv_is_revised_posthoc() && !is.null(QV$targeted_cross_loadings) && is.data.frame(QV$targeted_cross_loadings) && nrow(QV$targeted_cross_loadings)) {
      pf <- as.character(QV$revised_posthoc_map$Revised_Factor[match(ld$Item,QV$revised_posthoc_map$Item)])
      keep_primary <- ld$Factor == vapply(pf,qv_cfa_safe_name,character(1))
      ld <- ld[keep_primary,,drop=FALSE]
    }
    pval <- if("Std_p" %in% names(ld)) suppressWarnings(as.numeric(ld$Std_p)) else suppressWarnings(as.numeric(ld$p))
    lo <- if("Std_CI95_Low" %in% names(ld)) suppressWarnings(as.numeric(ld$Std_CI95_Low)) else rep(NA_real_,nrow(ld))
    hi <- if("Std_CI95_High" %in% names(ld)) suppressWarnings(as.numeric(ld$Std_CI95_High)) else rep(NA_real_,nrow(ld))
    out <- data.frame(
      Factor=as.character(ld$Factor),
      Item=as.character(ld$Item),
      `Standardised loading`=ifelse(is.finite(ld$Standardized_Loading),sprintf("%.3f",as.numeric(ld$Standardized_Loading)),"NA"),
      `95% CI`=ifelse(is.finite(lo)&is.finite(hi),paste0("[",sprintf("%.3f",lo),", ",sprintf("%.3f",hi),"]"),"NA"),
      `p-value`=ifelse(is.finite(pval),ifelse(pval<.001,"<0.001",sprintf("%.3f",pval)),"NA"),
      Review=ifelse(ld$Loading_Review_lt_40 %in% TRUE,"REVIEW < .40",""),
      check.names=FALSE, stringsAsFactors=FALSE
    )
    # Natural factor order (Factor_1, Factor_2, ...) and descending loading
    # within factor make Table 10 substantially easier to scan.
    fnum <- suppressWarnings(as.integer(gsub("[^0-9]","",out$Factor)))
    lnum <- suppressWarnings(as.numeric(out[["Standardised loading"]]))
    out <- out[order(fnum,-abs(lnum),as.character(out$Item),na.last=TRUE),,drop=FALSE]
    rownames(out) <- NULL
    out
  }

  # CFA model-fit and local-dependence results
  if(!is.null(QV$cfa_fit_summary)&&nrow(QV$cfa_fit_summary)) {
    cf <- QV$cfa_fit_summary[1,]
    nf <- if(!is.null(QV$cfa_model_map)&&nrow(QV$cfa_model_map))nrow(QV$cfa_model_map) else if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else NA
    txt <- if(qv_is_revised_posthoc()) paste0("The researcher-specified revised ",if(is.finite(nf))paste0(nf,"-factor ") else "","candidate model was evaluated on the full available dataset as a post-hoc developmental CFA (CFI=",sprintf("%.3f",qv_master_cap01(cf$CFI)),", TLI=",sprintf("%.3f",qv_master_cap01(cf$TLI)),", RMSEA=",sprintf("%.3f",cf$RMSEA),", SRMR=",sprintf("%.3f",cf$SRMR),"). These statistics must not be described as independent confirmation.") else paste0(if(qv_master_adaptation_revised()) "The redeveloped candidate " else if(qv_is_adaptation()) "The prespecified original " else "The EFA-derived ",if(is.finite(nf))paste0(nf,"-factor ") else "",if(qv_master_adaptation_revised()) "model was evaluated in the untouched independent CFA sample after authorized redevelopment (CFI=" else if(qv_is_adaptation()) "model was evaluated before any exploratory restructuring (CFI=" else "structure was evaluated in the independent CFA sample (CFI=",sprintf("%.3f",qv_master_cap01(cf$CFI)),", TLI=",sprintf("%.3f",qv_master_cap01(cf$TLI)),", RMSEA=",sprintf("%.3f",cf$RMSEA),", SRMR=",sprintf("%.3f",cf$SRMR),").")
    if(!is.null(QV$cfa_targeted_review)&&nrow(QV$cfa_targeted_review)) txt <- paste0(txt," Targeted independent review was conducted for development-stage structurally ambiguous item(s): ",paste(QV$cfa_targeted_review$Item,collapse=", "),".")
    doc <- qv_master_body(doc,txt)
  }
  doc <- qv_master_add_table_ms(doc,table_no,"Confirmatory structural fit",qv_master_cfa_ms(),7.6,NULL,10); table_no <- table_no + 1L
  doc <- qv_master_note(doc,"CFI and TLI values closer to 1 and RMSEA/SRMR values closer to 0 indicate better fit. QVal classifies strong descriptive fit when CFI and TLI are >= .95, RMSEA <= .06 and SRMR <= .08; a model may be supported with review when CFI and TLI are >= .90 and RMSEA and SRMR are <= .08. RMSEA is reported with its 90% confidence interval. Full chi-square statistics remain available in the CFA Excel workbook.")
  if(identical(qv_master_first(QV$cfa_decision,""),"MODEL REQUIRES REVIEW")) {
    doc <- qv_master_body(doc,if(qv_is_revised_posthoc()) if(!is.null(QV$esem_fit_summary) && is.data.frame(QV$esem_fit_summary) && nrow(QV$esem_fit_summary)) "Structural caution: the researcher-specified revised post-hoc CFA model still requires review. The structure remains provisional and must not be described as independently confirmed; the routine ESEM structural representation and the separate revised-CFA repeated-split stability results are evaluated below." else "Structural caution: the researcher-specified revised post-hoc CFA model still requires review. The structure remains provisional and must not be described as independently confirmed; repeated-split internal stability is evaluated separately below." else "Structural caution: the EFA-derived CFA model requires review. Downstream reliability and validity diagnostics may still be shown to provide a complete diagnostic picture, but the structure remains a candidate rather than a final scoring structure until confirmatory evidence is adequate.",bold=TRUE,size=9.5)
  }
  if(qv_is_adaptation() && !qv_master_unidimensional() && !is.null(QV$higher_order_fit_summary) && is.data.frame(QV$higher_order_fit_summary) && nrow(QV$higher_order_fit_summary) && !is.null(QV$final_score_map) && nrow(QV$final_score_map)==3L) {
    doc <- qv_master_note(doc,"With three first-order factors, a higher-order model can reproduce the correlated-factor model fit exactly or nearly exactly because the higher-order structure is just-identified at that level. Identical global fit indices therefore do not by themselves provide additional evidence for a total score.")
  }
  load_tab <- qv_master_cfa_loading_table()
  if(!(nrow(load_tab)==1L && "Message" %in% names(load_tab))) {
    doc <- qv_master_add_table_ms(doc,table_no,"Standardised factor loadings in the CFA",load_tab,7.6,c(1.55,.65,1.35,1.55,1.0,1.5),60); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"The table reports the std.all standardised loading, its 95% confidence interval and inferential p-value from the fitted CFA. Loadings below .40 are flagged for review rather than automatic deletion. Complete technical estimates, including unstandardised estimates, standard errors, z statistics and R², remain in 07_CFA_Report.xlsx.")
    if(!qv_is_adaptation() && identical(qv_master_first(QV$cfa_decision,""),"MODEL REQUIRES REVIEW")) {
      doc <- qv_master_body(doc,"Why can individual loadings look acceptable while overall CFA fit is poor? Strong item loadings do not guarantee that the complete factor structure fits the data. Poor global fit can arise from incorrect item-to-factor assignments, omitted cross-loadings, local dependence between items, or insufficient distinction between factors.",italic=TRUE,size=9.4)
    }
  }
  doc <- qv_master_add_figure_ms(doc,file.path(figdir,if(qv_master_adaptation_revised()) "Figure_23_Revised_CFA_Standardized_Loadings.png" else if(qv_is_adaptation()) "Figure_19_Original_CFA_Standardized_Loadings.png" else "Figure_19_CFA_Standardized_Loadings.png"),1,if(qv_master_adaptation_revised()) "Standardized loadings in the independently confirmed revised-model CFA." else if(qv_is_adaptation()) "Standardized loadings in the prespecified original-model CFA. The dashed line indicates the .40 review threshold; the model was not modified automatically." else if(qv_is_revised_posthoc()) "Standardized loadings in the post-hoc developmental CFA of the researcher-specified revised candidate model. The dashed line indicates the .40 review threshold; item retention was not determined mechanically by this threshold." else "Standardized loadings in the independent CFA. The dashed line indicates the .40 review threshold; item retention was not determined mechanically by this threshold.",6.15,6.2)

  # v1.14.0 ADAPTATION structural diagnostic tables. Students always see
  # the same three diagnostic table types. Empty candidate tables retain three
  # blank rows so absence of a signal is explicit rather than invisible.
  if(qv_is_adaptation() && !qv_master_adaptation_revised() && !is.null(QV$adaptation_diagnostic_summary) && nrow(QV$adaptation_diagnostic_summary)) {
    doc <- qv_master_h2(doc,"Structural Diagnostic Review: where should the researcher look?")
    doc <- qv_master_body(doc,"QVal reports three separate structural diagnostics after the original ADAPTATION CFA: residual covariance/local dependence, cross-loading candidates, and reassignment candidates. These tables identify where to look; they do not authorize an automatic model change.")
    rtab <- qv_master_adaptation_residual_display_ms()
    doc <- qv_master_add_table_ms(doc,table_no,"Residual covariance / local-dependence candidates",rtab,7.1,NULL,7); table_no <- table_no + 1L
    real_rc <- !is.null(QV$adaptation_residual_candidates)&&is.data.frame(QV$adaptation_residual_candidates)&&nrow(QV$adaptation_residual_candidates)&&"Diagnostic_Pattern"%in%names(QV$adaptation_residual_candidates)&&any(QV$adaptation_residual_candidates$Diagnostic_Pattern %in% c("LOCAL DEPENDENCE CANDIDATE","CROSS-FACTOR RESIDUAL TENSION"))
    doc <- qv_master_note(doc,if(real_rc) "The Master Report shows at most the seven strongest residual-covariance/local-dependence candidates. A candidate is a prompt for substantive review, not an instruction to free a covariance." else "No item pair met the residual covariance / local-dependence candidate rule.")
    ctab <- qv_master_adaptation_crossloading_display_ms()
    doc <- qv_master_add_table_ms(doc,table_no,"Cross-loading candidates",ctab,7.3,NULL,20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,if(!is.null(QV$adaptation_crossloading_candidates)&&is.data.frame(QV$adaptation_crossloading_candidates)&&nrow(QV$adaptation_crossloading_candidates)) "A cross-loading candidate means that the target factor remains plausible while the item also shows a meaningful secondary association. The item is not reassigned automatically." else "No item met the cross-loading candidate rule.")
    atab <- qv_master_adaptation_reassignment_display_ms()
    doc <- qv_master_add_table_ms(doc,table_no,"Reassignment candidates",atab,7.2,NULL,20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,if(!is.null(QV$adaptation_reassignment_candidates)&&is.data.frame(QV$adaptation_reassignment_candidates)&&nrow(QV$adaptation_reassignment_candidates)) "A reassignment candidate is flagged only when the diagnostic alternative loading is clearly stronger than the target loading. Reassignment requires substantive review and a separate researcher-specified revised analysis." else "No item met the reassignment candidate rule.")
  }
  # Detailed Top-10 modification-index diagnostics remain in 07_CFA_Report.xlsx.
  rc_spec <- qv_master_residual_spec_ms()
  if(nrow(rc_spec)) {
    doc <- qv_master_add_table_ms(doc,table_no,"Documented residual covariances included in the CFA",rc_spec,7.7,c(1.45,1.0,5.0),20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"A residual covariance represents local association between two item residuals after the latent factor(s) have been accounted for. Prespecified residual covariances are acceptable only when substantively defensible, for example because of highly similar wording/content, a shared item stem, reverse-keying or another method effect, or because the covariance belongs to the established source model. A row marked Prespecified = NO is treated as post-hoc local model refinement; independent reconfirmation is recommended.")
    if(qv_master_original_residual_covariance()) doc <- qv_master_body(doc,qv_master_original_residual_sentence(),bold=TRUE,size=9.6)
  }
  cl_spec <- QV$cfa_applied_targeted_cross_loadings
  if(qv_is_revised_posthoc() && !is.null(cl_spec) && is.data.frame(cl_spec) && nrow(cl_spec)) {
    doc <- qv_master_add_table_ms(doc,table_no,"Researcher-specified targeted cross-loadings",cl_spec,7.8,c(1.2,1.45,1.45),20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"A targeted cross-loading retains the item's primary factor assignment while freely estimating one researcher-entered secondary loading. QVal does not add secondary loadings automatically from modification indices. These parameters are post-hoc developmental refinements and require independent reconfirmation.")
    cle <- QV$cfa_targeted_cross_loading_estimates
    if(!is.null(cle) && is.data.frame(cle) && nrow(cle)) {
      doc <- qv_master_add_table_ms(doc,table_no,"Targeted cross-loading estimates",cle,7.2,c(.55,.9,.9,.85,.85,1.15,2.25),30); table_no <- table_no + 1L
      doc <- qv_master_note(doc,"Secondary |loading| >= .30 is described as meaningful, .20-.29 as modest, and < .20 as weak for teaching-oriented review. These are descriptive guides, not universal cut-offs. If the secondary loading exceeds the primary loading, reassignment should be reviewed substantively rather than performed automatically.")
    }
  }
  rc_review <- qv_master_residual_review_ms(max_pairs=7L)
  if(nrow(rc_review) && !qv_is_adaptation() && !qv_is_revised_posthoc()) {
    rc_total <- if(!is.null(QV$cfa_residual_covariance_review) && is.data.frame(QV$cfa_residual_covariance_review)) nrow(QV$cfa_residual_covariance_review) else nrow(rc_review)
    if(TRUE) {
      doc <- qv_master_add_table_ms(doc,table_no,"Strongest CFA local-dependence signals requiring review",rc_review,7.8,c(1.35,.70,.80,.85,3.1),12); table_no <- table_no + 1L
      doc <- qv_master_note(doc,paste0("The Master Report shows only the seven strongest local-dependence signals. These are prompts for substantive review, not instructions to add residual covariances. ",rc_total," pair(s) met the technical review rule in this run; full MI, standardized EPC and residual-correlation diagnostics remain in 07_CFA_Report.xlsx."))
    }
  } else if(!qv_is_adaptation() && !qv_is_revised_posthoc()) {
    doc <- qv_master_body(doc,"No unmodeled item pair met the QVal combined screening rule for REVIEW — consider residual covariance (MI >= 10 plus |standardized EPC| >= .10 or |standardized residual r| >= .10).",size=9.4)
  }
  if(!qv_is_adaptation() && !qv_is_revised_posthoc() && !is.null(QV$esem_fit_summary) && is.data.frame(QV$esem_fit_summary) && nrow(QV$esem_fit_summary)) {
    doc <- qv_master_h2(doc,"Advanced structural sensitivity: ESEM")
    doc <- qv_master_body(doc,"Why was ESEM run? The independent CFA required review and the development EFA showed meaningful cross-loadings. Conventional CFA fixes secondary loadings to zero; target-rotated ESEM evaluates whether allowing realistic secondary loadings explains part of the global misfit. CFA remains the primary independent confirmatory test, and ESEM is interpreted as sensitivity evidence rather than as an automatic replacement model.")
    doc <- qv_master_add_table_ms(doc,table_no,"ESEM structural fit",qv_master_esem_fit_ms(),7.6,NULL,10); table_no <- table_no + 1L
    doc <- qv_master_add_table_ms(doc,table_no,"ESEM primary and secondary loadings",qv_master_esem_loadings_ms(),7.3,c(1.15,.65,1.15,1.45,1.15,1.15,2.1),10000); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"Primary factor refers to the EFA-derived target assignment. Secondary factor/loading is displayed only when |secondary loading| >= .30. A near-equal or larger secondary loading indicates that the item may reflect more than one construct and deserves substantive review. The complete rotated loading matrix remains in 07A_ESEM_Sensitivity_Report.xlsx.")
    reassign_tab <- qv_master_esem_reassignment_candidates_ms()
    if(nrow(reassign_tab)) {
      doc <- qv_master_add_table_ms(doc,table_no,"ESEM structural reassignment candidates",reassign_tab,7.4,c(.55,1.20,.85,1.05,1.15,3.0),100); table_no <- table_no + 1L
      doc <- qv_master_note(doc,"This table is a researcher-review aid, not an automatic reassignment rule. EFA loading is the primary loading from the development-sample EFA. ESEM target loading is the loading on that same target factor in the independent confirmation sample. Strongest ESEM loading is the largest non-target loading in the ESEM. Signal severity is based on the absolute ESEM loading difference: ≥ 0.20 = strong, 0.10–0.19 = moderate, and < 0.10 = possible reassignment signal. Reassign an item only when its content and construct meaning support the proposed change, then test the revised specification in a new analysis.")
    }
    doc <- qv_master_add_table_ms(doc,table_no,"CFA versus ESEM structural comparison",qv_master_esem_comparison_ms(),7.7,c(2.15,1.0,1.0,3.0),20); table_no <- table_no + 1L
    doc <- qv_master_body(doc,paste0("What did we learn? ",qv_master_first(QV$esem_decision,"ESEM sensitivity requires review"),". Complexity note: ",qv_master_first(QV$esem_complexity_status,"not available"),"."),bold=TRUE,size=9.5)
  }
  if(!qv_is_adaptation() && !qv_is_revised_posthoc() && identical(qv_master_first(QV$cfa_decision,""),"MODEL REQUIRES REVIEW")) {
    sr <- qv_master_integrated_structural_review_ms()
    if(nrow(sr)) {
      doc <- qv_master_h2(doc,"Integrated structural review summary")
      doc <- qv_master_body(doc,"This table combines EFA, CFA local-dependence, and ESEM signals so that the researcher can identify items with converging evidence. It is a review aid only; QVal does not reassign or remove items automatically.")
      doc <- qv_master_add_table_ms(doc,table_no,"Integrated EFA + CFA + ESEM structural review summary",sr,7.0,c(.55,1.55,1.55,1.55,2.55,.75),100); table_no <- table_no + 1L
    }
  }

  if(!qv_is_adaptation() && !qv_is_revised_posthoc() && identical(qv_master_first(QV$cfa_decision,""),"MODEL REQUIRES REVIEW")) {
    doc <- qv_master_h2(doc,"What should I do next?")
    next_txt <- if(!is.null(QV$esem_fit_summary) && is.data.frame(QV$esem_fit_summary) && nrow(QV$esem_fit_summary)) {
      paste0("The strict CFA candidate was not confirmed. Use the ESEM sensitivity result to distinguish an overly restrictive zero-cross-loading CFA from a more fundamental structural problem. Review near-equal/meaningful cross-loadings, poorly separated factor content, and the strongest local-dependence signals. If changes are scientifically justified, revise the item/factor specification and run a new manually specified analysis. Do not improve fit by automatically deleting items or adding residual covariances.")
    } else {
      "The candidate EFA structure was not confirmed. Review items flagged for weak or near-equal cross-loadings, factors with poorly separated content, the strongest local-dependence signals, and the substantive interpretability of each factor. If changes are scientifically justified, revise the item/factor specification and run a new manually specified analysis. Do not improve fit by automatically deleting items or adding residual covariances."
    }
    doc <- qv_master_body(doc,next_txt)
  }
  if(qv_is_revised_posthoc()) {
    doc <- qv_master_h2(doc,"Remaining structural diagnostics after the revised CFA")
    doc <- qv_master_body(doc,"The following three tables use the same interpretation framework as ADAPTATION, but they describe remaining structural tension after the researcher-specified post-hoc changes. QVal does not make a second automatic revision.")
    rtab <- qv_master_revised_residual_display_ms()
    doc <- qv_master_add_table_ms(doc,table_no,"Residual covariance / local-dependence candidates",rtab,7.1,NULL,7); table_no <- table_no + 1L
    real_rr <- !is.null(QV$revised_residual_candidates)&&is.data.frame(QV$revised_residual_candidates)&&nrow(QV$revised_residual_candidates)&&"Diagnostic_Pattern"%in%names(QV$revised_residual_candidates)&&any(QV$revised_residual_candidates$Diagnostic_Pattern %in% c("LOCAL DEPENDENCE CANDIDATE","CROSS-FACTOR RESIDUAL TENSION"))
    doc <- qv_master_note(doc,if(real_rr) "At most seven remaining residual-covariance/local-dependence candidates are shown. Do not add a covariance without substantive justification." else "No item pair met the residual covariance / local-dependence candidate rule.")
    ctab <- qv_master_revised_crossloading_display_ms()
    doc <- qv_master_add_table_ms(doc,table_no,"Cross-loading candidates",ctab,7.3,NULL,20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,if(!is.null(QV$revised_crossloading_candidates)&&is.data.frame(QV$revised_crossloading_candidates)&&nrow(QV$revised_crossloading_candidates)) "Cross-loading candidates are derived from the routine post-hoc ESEM. They are diagnostic and do not redefine the provisional score map." else "No item met the cross-loading candidate rule.")
    atab <- qv_master_revised_reassignment_display_ms()
    doc <- qv_master_add_table_ms(doc,table_no,"Reassignment candidates",atab,7.2,NULL,20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,if(!is.null(QV$revised_reassignment_candidates)&&is.data.frame(QV$revised_reassignment_candidates)&&nrow(QV$revised_reassignment_candidates)) "Reassignment is flagged conservatively when the alternative loading exceeds the target by at least 0.15, or when the target is below 0.40 and the alternative is at least 0.40. The researcher must still review item content." else "No item met the reassignment candidate rule.")

    doc <- qv_master_h2(doc,"Post-hoc ESEM structural representation")
    if(!is.null(QV$esem_fit_summary)&&is.data.frame(QV$esem_fit_summary)&&nrow(QV$esem_fit_summary)) {
      doc <- qv_master_body(doc,"Post-hoc ESEM is run routinely in REVISED_POST_HOC after the revised CFA. It tests whether the researcher-specified target structure is better represented when secondary loadings are estimated rather than fixed to zero. It is post-hoc diagnostic evidence, not independent confirmation.")
      doc <- qv_master_add_table_ms(doc,table_no,"Post-hoc ESEM structural fit",qv_master_esem_fit_ms(),7.6,NULL,10); table_no <- table_no + 1L
      complexity_tab <- qv_master_esem_complexity_ms()
      doc <- qv_master_add_table_ms(doc,table_no,"Structural cross-loading complexity diagnostic (ESEM)",complexity_tab,7.0,c(.65,1.15,.85,1.25,1.1,1.15,2.3),20); table_no <- table_no + 1L
      complexity_real <- is.data.frame(QV$esem_loadings) && nrow(QV$esem_loadings) && any((is.finite(suppressWarnings(as.numeric(QV$esem_loadings$Primary_Loading))) & abs(suppressWarnings(as.numeric(QV$esem_loadings$Primary_Loading))) < .40) | (is.finite(suppressWarnings(as.numeric(QV$esem_loadings$Strongest_Secondary_Loading_All))) & abs(suppressWarnings(as.numeric(QV$esem_loadings$Strongest_Secondary_Loading_All))) >= .20),na.rm=TRUE)
      doc <- qv_master_note(doc,if(complexity_real) "Exploratory Structural Equation Modeling (ESEM) estimates secondary item loadings instead of fixing all non-target loadings to zero. This table provides the item-level evidence needed to interpret the ESEM global-fit results. Secondary |loading| >= 0.30 is treated as meaningful for review, 0.20–0.29 as modest, and a target-secondary absolute difference < 0.10 as near-equal complexity. These are teaching-oriented diagnostic guides, not automatic model-selection rules." else "Exploratory Structural Equation Modeling (ESEM) estimates secondary item loadings instead of fixing all non-target loadings to zero. No item showed a target loading < 0.40 or a strongest secondary |loading| >= 0.20 in this run; the empty rows are retained so that students always check this evidence before interpreting ESEM global fit.")
      doc <- qv_master_add_table_ms(doc,table_no,"Revised CFA versus post-hoc ESEM",qv_master_esem_comparison_ms(),7.7,c(2.15,1.0,1.0,3.0),20); table_no <- table_no + 1L
      doc <- qv_master_body(doc,paste0("Post-hoc ESEM diagnostic status: ",qv_master_first(QV$esem_decision,"ESEM result requires review"),". This status summarizes the diagnostic calculation; the researcher should integrate the CFA, item-level complexity table, ESEM fit and repeated-split stability rather than select a model from this label alone."),size=9.4)
    } else {
      doc <- qv_master_body(doc,paste0("Post-hoc ESEM was attempted but no estimable result was available. Status: ",qv_master_first(QV$esem_decision,"NOT AVAILABLE"),". ",qv_master_first(QV$esem_eligibility_reason,"")),bold=TRUE,size=9.4)
    }

    doc <- qv_master_h2(doc,"Repeated-Split Internal Stability")
    doc <- qv_master_body(doc,"Repeated-split analysis is invoked routinely for REVISED_POST_HOC to assess whether the revised CFA representation is internally reproducible across random half-samples. It is internal resampling evidence and does not substitute for confirmation in a new sample.")
    feas <- QV$revised_posthoc_stability_feasibility
    if(!is.null(feas)&&is.data.frame(feas)&&nrow(feas)) doc <- qv_master_body(doc,paste0("Repeated-split feasibility/status: ",feas$Status[1]," (total N=",feas$Total_N[1],", approximate half-sample n=",feas$Half_Sample_N[1],", retained items=",feas$Retained_Items[1],", factors=",feas$Factors[1],")."))
    ma <- qv_master_revised_stability_model_ms()
    if(nrow(ma)) {doc<-qv_master_add_table_ms(doc,table_no,"Repeated-split model-level internal stability",ma,7.7,c(1.8,1.2,1.8,3.0),20);table_no<-table_no+1L}
    ib <- qv_master_revised_stability_item_ms()
    if(nrow(ib)) {doc<-qv_master_add_table_ms(doc,table_no,"Repeated-split item-loading stability",ib,7.0,c(.65,.75,1.1,1.55,1.75,2.0),10000);table_no<-table_no+1L}
    doc <- qv_master_body(doc,paste0("Provisional structural status: ",qv_master_first(QV$revised_posthoc_status,"PROVISIONAL — INTERNAL STABILITY NOT ESTABLISHED"),". Independent confirmation remains required."),bold=TRUE,size=9.6)
    doc <- qv_master_note(doc,"Detailed admissibility diagnostics, the full residual-structure audit and ESEM split-level technical diagnostics remain available in the technical Excel outputs but are intentionally omitted from the student-facing Master Report.")
  }

  if(qv_is_revised_posthoc()) {
    summary_tab <- qv_master_structural_model_summary_ms()
    doc <- qv_master_add_table_ms(doc,table_no,"Structural model summary and evidence hierarchy",summary_tab,7.0,c(1.75,.78,.78,1.0,.78,1.75,3.2),10); table_no <- table_no + 1L
    doc <- qv_master_body(doc,"How each structural evidence layer is formed and what it means",bold=TRUE,size=10.0)
    doc <- qv_master_body(doc,"1. Revised CFA before additional refinements. This is the researcher-specified item-to-factor model from 01A_REVISED_POST_HOC_MODEL before any additional residual covariances from 11_RESIDUAL_COVARIANCES or targeted secondary loadings from 12_TARGETED_CROSS_LOADINGS are applied. It is a pre-refinement comparator: it shows the structural fit of the revised factor map itself and documents how much the later researcher-specified refinements changed fit. It is not the final model when additional refinements were subsequently added.")
    doc <- qv_master_body(doc,"2. Current post-hoc refined CFA candidate. This is the full-sample Confirmatory Factor Analysis (CFA) after all researcher-specified post-hoc refinements that are active in the current run have been included. It therefore represents the current CFA candidate that corresponds to the model the researcher actually specified. Its global-fit indices are the primary full-sample CFA fit values for that current candidate, but they should be interpreted together with the ESEM complexity evidence and repeated-split stability rather than in isolation.")
    doc <- qv_master_body(doc,"3. Post-hoc ESEM (Exploratory Structural Equation Modeling). ESEM retains the same retained items and the same intended factor count, but it relaxes the strict CFA assumption that every non-target loading is exactly zero. Target rotation keeps the researcher-specified factor map as the reference while allowing secondary loadings to be estimated. The ESEM global-fit values are therefore sensitivity evidence about cross-loading / simple-structure complexity. They should not replace the CFA merely because they are numerically better; first inspect the Structural cross-loading complexity diagnostic (ESEM) table to see whether item-level secondary loadings actually support a complexity interpretation.")
    doc <- qv_master_body(doc,"4. Repeated-split CFA internal stability. QVal repeatedly divides the available sample into random 50:50 half-samples and refits the current post-hoc CFA candidate. The table reports the median fit and the 10th–90th percentile range across admissible split models. These values describe internal reproducibility: they show how sensitive the current CFA fit is to which participants happen to be included. Repeated-split results are not a competing final model and do not replace the full-sample CFA or independent confirmation in a new sample.")
    doc <- qv_master_note(doc,"QVal intentionally does not select a winning evidence layer or an automatic final structural conclusion. The student/researcher should use the hierarchy above: compare the pre-refinement CFA with the current CFA candidate, inspect item-level cross-loading complexity, use ESEM as structural sensitivity evidence, and use repeated-split results as internal-stability evidence.")
    if(isTRUE(QV$cfa_posthoc_model_refinement)) doc <- qv_master_body(doc,paste0("CFA specification status: ",qv_master_first(QV$cfa_residual_specification_status,"POST-HOC LOCAL MODEL REFINEMENT — RECONFIRMATION RECOMMENDED"),"."),bold=TRUE,size=9.8)
  }
  doc <- officer::body_add_break(doc)

  total_prespecified <- !qv_is_adaptation() || toupper(qv_get_setting("Original_Total_Score_Status","UNKNOWN")) == "YES"
  ic_heading <- if(qv_is_revised_posthoc()) "Provisional internal consistency of the revised post-hoc factors" else if(!qv_is_adaptation()) "Internal consistency" else if(qv_master_unidimensional()) "Internal consistency of the unidimensional scale" else if(qv_master_adaptation_provisional()) "Provisional internal-consistency diagnostics for the original subscales" else if(qv_is_adaptation() && !total_prespecified) "Internal consistency of the retained original subscales" else "Internal consistency and higher-order score structure"
  doc <- qv_master_h2(doc,ic_heading)
  ic_text <- if(qv_is_revised_posthoc()) {
    "Internal-consistency estimates are provisional diagnostics for the researcher-specified revised factors. Because the model was developed using prior analyses of the same overall dataset, reliability does not convert the revised structure into independent confirmation."
  } else if(!qv_is_adaptation()) {
    if(identical(qv_master_first(QV$cfa_decision,""),"MODEL REQUIRES REVIEW")) "Internal-consistency estimates are reported as diagnostic properties of the candidate factors. Because independent CFA did not adequately support the factor structure, these estimates should not be interpreted as evidence for confirmed subscales." else "Internal-consistency estimates are reported for the independently supported candidate factors; reliability does not by itself establish structural validity or justify a total score."
  } else if(qv_master_unidimensional()) {
    "Internal consistency was interpreted after confirmation of the one-factor measurement model. The unit-weighted scale score is supported directly by this first-order model; a higher-order CFA is not applicable to a single-factor instrument."
  } else if(qv_master_adaptation_provisional()) {
    paste0("Internal-consistency coefficients are reported as provisional diagnostics for the prespecified original subscales because structural validity requires review. They should not be interpreted as confirmation of the scoring structure. Original_Total_Score_Status was ",toupper(qv_get_setting("Original_Total_Score_Status","UNKNOWN")),", so the adaptation workflow did not fit or infer a new higher-order total-score model.")
  } else if(qv_is_adaptation() && !total_prespecified) {
    paste0("Internal consistency was interpreted after confirmation of the retained original subscales. Original_Total_Score_Status was ",toupper(qv_get_setting("Original_Total_Score_Status","UNKNOWN")),", so the adaptation workflow did not fit or infer a new higher-order total-score model.")
  } else {
    "Internal consistency was interpreted after structural validation for the final subscales. A higher-order CFA was evaluated separately when a total score was structurally meaningful; reliability coefficients alone did not justify a total score."
  }
  doc <- qv_master_body(doc,ic_text)
  if(qv_is_revised_posthoc()) {
    doc <- qv_master_body(doc,"How post-hoc refinements propagate into reliability and validity",bold=TRUE,size=10.0)
    doc <- qv_master_body(doc,"REVISED_POST_HOC uses two linked but distinct evidence layers. The structural-model layer contains the current refined CFA, including researcher-specified residual covariances and targeted secondary loadings. The scoring layer contains the retained items and each item's researcher-specified primary factor assignment; a targeted secondary loading does not place the same item into two unit-weighted subscale scores.")
    doc <- qv_master_body(doc,"Item exclusion and reassignment change the scored item sets and therefore can change alpha, ordinal alpha, omega, HTMT grouping and all score-based external hypotheses. Residual covariances and targeted secondary loadings remain active in the structural CFA and can change fitted primary loadings, latent-factor correlations, AVE, CR and Fornell-Larcker evidence, but they do not by themselves duplicate an item across scored subscales.")
    doc <- qv_master_body(doc,"For reliability, Cronbach's alpha and ordinal alpha are computed from the primary scored item set. McDonald's omega is estimated from a separate one-factor model for that same primary item set. Composite reliability (CR) is computed from the current refined multifactor CFA but uses only the standardized primary loadings of the items that define the scored subscale. This keeps CR aligned with the score composition while still allowing the full CFA estimation to include residual covariances and targeted secondary loadings.")
  }
  doc <- qv_master_add_table_ms(doc,table_no,if(qv_is_revised_posthoc()) "Provisional internal consistency of the revised factors" else if(!qv_is_adaptation()) "Internal consistency of the candidate factors" else if(qv_master_unidimensional()) "Internal consistency of the final scale" else "Internal consistency of the final subscales",qv_master_rel_ms(),8.3,NULL,10); table_no <- table_no + 1L
  doc <- qv_master_note(doc,if(qv_is_revised_posthoc()) "Cronbach's alpha, ordinal alpha and McDonald's omega quantify internal consistency of each primary scored item set. Composite reliability (CR) is derived from the current refined CFA but is restricted to those same primary indicators; targeted secondary loadings remain structural parameters and do not make an item a scored member of two subscales. Values >= .70 are common review references, but reliability alone does not establish unidimensionality or confirm the revised structure." else "Cronbach's alpha, ordinal alpha and McDonald's omega quantify internal consistency. Values >= .70 are commonly regarded as adequate for group-level research, but interpretation should consider construct breadth, item count and intended use; very high coefficients can also reflect item redundancy. Reliability alone does not establish unidimensionality or justify a total score.")
  iid <- qv_master_item_deleted_ms()
  if(nrow(iid)) {
    doc <- qv_master_add_table_ms(doc,table_no,"Internal consistency if item deleted",iid,7.2,NULL,100); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"This table is generated only when at least one displayed internal-consistency coefficient for a scale/subscale is below 0.70. Alpha-if-deleted is diagnostic only: an item should not be removed solely because deletion increases alpha.")
  }
  doc <- qv_master_add_figure_ms(doc,file.path(figdir,"Figure_23_Final_Reliability_Profile.png"),2,if(!qv_is_adaptation()) "Internal-consistency profile of the candidate factors. The .70 reference line is a review heuristic rather than a universal pass/fail criterion." else if(qv_master_unidimensional()) "Internal-consistency profile of the final scale. The .70 reference line is a review heuristic rather than a universal pass/fail criterion." else "Internal-consistency profile of the final subscales. The .70 reference line is a review heuristic rather than a universal pass/fail criterion.",6.0,3.75)
  doc <- officer::body_add_break(doc)

  doc <- qv_master_h2(doc,"Construct validity")
  construct_intro <- if(qv_is_revised_posthoc()) {
    "Construct-validity statistics are reported as provisional diagnostic evidence for the researcher-specified revised factors. The post-hoc CFA does not constitute independent confirmation. "
  } else if(!qv_is_adaptation() && identical(qv_master_first(QV$cfa_decision,""),"MODEL REQUIRES REVIEW")) {
    "Construct-validity statistics are reported as diagnostic evidence for the candidate factors because independent CFA did not adequately confirm the structure. "
  } else {
    "Construct validity was evaluated after the scoring structure had been fixed. "
  }
  doc <- qv_master_body(doc,paste0(construct_intro,"Convergent validity was summarized with standardized loading ranges, AVE and composite reliability (CR). ",if(qv_master_unidimensional()) "Pairwise internal discriminant-validity diagnostics were not applicable because the model contained a single factor. " else "Internal discriminant validity was evaluated using latent factor correlations, HTMT and the Fornell-Larcker criterion. ","External construct-validity hypotheses used prespecified directions/magnitude rules and bootstrap confidence intervals."))
  if(qv_is_revised_posthoc()) {
    doc <- qv_master_body(doc,"Model-based versus score-based evidence",bold=TRUE,size=10.0)
    doc <- qv_master_body(doc,"AVE, CR, latent-factor correlations and Fornell-Larcker are model-based quantities from the current refined CFA. They therefore reflect the full structural specification, including researcher-specified residual covariances and targeted secondary loadings. For AVE and CR, however, only each item's primary loading is used when summarizing a scored factor, so a targeted secondary loading does not redefine the subscale membership.")
    doc <- qv_master_body(doc,"HTMT is an empirical item-correlation diagnostic using the final primary item grouping rather than a parameter extracted from the fitted CFA. External construct-validity hypotheses are likewise score-based: they correlate the final unit-weighted primary subscale scores with prespecified external variables. Therefore, exclusions and reassignments can change these score-based results directly, whereas adding only a residual covariance or targeted secondary loading does not change score composition by itself.")
  }
  doc <- qv_master_add_table_ms(doc,table_no,"Convergent validity: standardized loadings, AVE and CR",qv_master_construct_convergent_ms(),7.8,NULL,20); table_no <- table_no + 1L
  doc <- qv_master_note(doc,if(qv_is_revised_posthoc()) "AVE and CR are derived from the current refined CFA using the standardized primary loadings for the items assigned to each scored factor. Researcher-specified secondary loadings remain part of CFA estimation but are not counted as additional scored indicators. AVE >= .50 and CR >= .70 are review references and should be interpreted with the primary loadings and structural evidence." else "AVE >= .50 indicates that a factor explains at least half of the variance in its indicators on average. CR >= .70 is used as a reference for adequate construct reliability. AVE and CR should be interpreted together with standardized factor loadings rather than as isolated pass/fail statistics.")
  if(!qv_master_unidimensional()) {doc <- qv_master_add_table_ms(doc,table_no,"Internal discriminant validity by factor pair",qv_master_construct_discriminant_ms(),6.9,c(1.35,.62,.67,.58,.52,.65,.70,.60,.60,.85),45); table_no <- table_no + 1L; doc <- qv_master_note(doc,if(qv_is_revised_posthoc()) "Latent-factor correlations and Fornell-Larcker are model-based and therefore come from the current refined CFA, including any active residual covariances and targeted secondary loadings. HTMT is different: it is computed from empirical item correlations using the final primary item grouping. These complementary diagnostics need not move in exactly the same way after a post-hoc refinement and should be interpreted jointly." else "Lower latent-factor correlations indicate greater construct distinctness. The observed factor correlation, its < 0.85 reference, and the resulting check are shown in separate columns. HTMT is likewise reported separately from its < 0.85 reference and decision. For the Fornell-Larcker criterion, the square root of AVE for each factor should exceed the absolute correlation between the paired factors. These diagnostics are complementary and are interpreted jointly.")}
  if(!is.null(QV$construct_external)&&nrow(QV$construct_external)) {doc <- qv_master_add_table_ms(doc,table_no,"External construct-validity hypotheses",qv_master_construct_external_ms(),7.4,NULL,30); table_no <- table_no + 1L; doc <- qv_master_note(doc,if(qv_is_revised_posthoc()) "External construct-validity hypotheses use the final unit-weighted scores defined by retained items and primary factor assignments. Exclusion or reassignment therefore changes the score and can change these associations. A residual covariance or targeted secondary loading, by itself, changes the structural model but does not duplicate an item into another score. Correlation sign, magnitude and bootstrap 95% confidence intervals should be interpreted against the prespecified hypothesis." else "Correlation coefficients range from -1 to +1. Larger absolute values indicate stronger associations, while the sign indicates direction. Convergent hypotheses require the prespecified direction and minimum magnitude; external discriminant hypotheses require the association to remain below the prespecified maximum magnitude. The 95% confidence interval describes uncertainty around the estimated coefficient.")}

  doc <- qv_master_h2(doc,"Criterion validity")
  if(!is.null(QV$criterion_results)&&nrow(QV$criterion_results)) {
    crit_eval <- QV$criterion_results$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED")
    if(any(crit_eval)) {
      types_present <- paste(unique(as.character(QV$criterion_results$Criterion_Type[crit_eval])),collapse=", ")
      crit_intro <- paste0("Criterion validity was evaluated using the prespecified DATA + PLAN specification. Type-appropriate analyses were completed for ",types_present," criteria. Binary criteria used ROC/AUC, ordinal criteria used Spearman association, and continuous criteria used Pearson association with supplementary simple linear-regression diagnostics.")
    } else {
      crit_intro <- "Criterion-validity DATA + PLAN rows were supplied, but no criterion hypothesis was statistically evaluable. QVal retained the rows diagnostically rather than converting invalid or unsupported specifications into negative validity results. Supported Criterion_Type values are Binary, Ordinal, and Continuous."
    }
    doc <- qv_master_body(doc,paste0(crit_intro," The overall decision was ",qv_master_first(QV$criterion_decision,"not available"),"."))
    doc <- qv_master_add_table_ms(doc,table_no,"Criterion-validity hypotheses",qv_master_criterion_ms(),7.4,NULL,30); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"For binary criteria, 0 denotes criterion-negative and 1 criterion-positive. AUC >= .70 is used as a QVal review heuristic. Ordinal criteria must be coded in increasing numeric order and are evaluated with Spearman correlation; continuous criteria are evaluated with Pearson correlation. For ordinal/continuous criteria, |r| >= .30 is a QVal teaching/review heuristic. Expected direction and magnitude are interpreted jointly; p values are supplementary. A hypothesis labelled NOT EVALUATED is retained with its input/analysis diagnostic and is not converted into a negative validity result. Sample-derived Youden thresholds are diagnostic only and are not clinical cut-offs without independent validation.")
  } else doc <- qv_master_body(doc,"Criterion validity was not assessed because no evaluable criterion-validity plan was supplied for this run.")

  doc <- qv_master_h2(doc,"Known-groups validity")
  if(qv_master_known_groups_prespecified()) {
    # Keep the evaluability mask vector-valued. Using && directly with the
    # Hypothesis_Result vector triggers a length>1 coercion error when more than
    # one known-groups hypothesis is present (for example the full workflow).
    kg_eval <- logical()
    if(!is.null(QV$known_groups_results) && is.data.frame(QV$known_groups_results) && nrow(QV$known_groups_results)) {
      kg_eval <- as.character(QV$known_groups_results$Hypothesis_Result) %in% c("SUPPORTED","NOT SUPPORTED")
    }
    if(length(kg_eval) && any(kg_eval, na.rm=TRUE)) {
      types_present <- paste(unique(as.character(QV$known_groups_results$Group_Type[kg_eval])),collapse=", ")
      kg_intro <- paste0("Known-groups validity was evaluated from the prespecified 06_KNOWN_GROUPS_DATA + 06A_KNOWN_GROUPS_PLAN specification. Type-appropriate analyses were completed for ",types_present," grouping variables. Binary hypotheses used a two-group comparison with an effect size and prespecified higher-scoring group; nominal hypotheses used an omnibus multi-group comparison; ordinal hypotheses used an ordered Spearman trend.")
    } else {
      kg_intro <- "Known-groups DATA + PLAN rows were supplied, but no known-groups hypothesis was statistically evaluable. QVal retained the rows diagnostically rather than interpreting an invalid group specification as evidence against validity. Supported Group_Type values are Binary, Nominal, and Ordinal."
    }
    doc <- qv_master_body(doc,paste0(kg_intro," Overall known-groups decision: ",qv_master_first(QV$known_groups_decision,"not available"),"."))
  } else doc <- qv_master_body(doc,"Known-groups validity was not assessed because no known-groups DATA + PLAN specification was supplied.")
  if(!is.null(QV$known_groups_results)&&nrow(QV$known_groups_results)) {doc <- qv_master_add_table_ms(doc,table_no,"Known-groups validity: prespecified hypotheses",qv_master_known_groups_ms(),7.4,NULL,25); table_no <- table_no + 1L; doc <- qv_master_note(doc,"Binary grouping variables must use 0/1 coding and are evaluated with Welch t/Hedges g or Mann-Whitney/rank-biserial r according to score-distribution diagnostics. Nominal grouping variables contain three or more unordered groups and are evaluated with Welch one-way ANOVA or Kruskal-Wallis; eta-squared summarizes omnibus effect magnitude. Ordinal grouping variables must use increasing numeric codes and are evaluated with a Spearman ordered-group trend. QVal interprets the prespecified pattern together with effect magnitude; p values are supplementary rather than a standalone definition of validity.")}

  doc <- qv_master_h2(doc,"Test-retest reliability, measurement error, and agreement")
  if(qv_master_test_retest_available()) {
    doc <- qv_master_body(doc,qv_master_reliability_narrative())
    doc <- qv_master_add_table_ms(doc,table_no,"Test-retest reliability and measurement error",qv_master_test_retest_reliability_ms(),7.2,NULL,20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"ICC quantifies relative test-retest reliability: QVal describes < .50 as poor/review, .50-.74 as moderate, .75-.89 as good and >= .90 as excellent. SEM is absolute measurement error in the score's native units. MDC95 is the minimum change required to exceed expected measurement error with approximately 95% confidence. T1 and T2 descriptive statistics provide the repeated-measure context and are not substitutes for agreement statistics.")
    doc <- qv_master_add_table_ms(doc,table_no,"Test-retest systematic change, Bland-Altman agreement, and proportional bias",qv_master_test_retest_agreement_ms(),6.9,NULL,20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"Mean T2-T1 change with its 95% confidence interval describes systematic change. Bland-Altman limits of agreement describe the range expected to contain most individual test-retest differences. Proportional bias is screened by regression of the difference on the participant mean; a statistically non-zero slope is a review signal and should be interpreted together with its confidence interval and the Bland-Altman pattern.")
  } else {
    doc <- qv_master_body(doc,"Test-retest reliability, measurement error, and agreement were not assessed because an eligible dedicated test-retest dataset was not supplied for this run.")
  }

  doc <- qv_master_h2(doc,"Measurement invariance")
  doc <- qv_master_body(doc,qv_master_invariance_dif_narrative())
  if(!is.null(QV$mi_fit_sequence)&&is.data.frame(QV$mi_fit_sequence)&&nrow(QV$mi_fit_sequence)) {
    doc <- qv_master_add_table_ms(doc,table_no,"Measurement invariance: fit and practical fit changes",qv_master_mi_fit_ms(),7.2,NULL,30); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"Measurement invariance is evaluated sequentially, with the configural model as the baseline. Increasingly constrained models are supported when practical deterioration remains within the prespecified limits: Delta CFI >= -.010, Delta RMSEA <= .015, and Delta SRMR <= .030 for metric comparisons or <= .010 for threshold/scalar/strict comparisons. Small changes indicate that equality constraints do not materially worsen fit; global fit and change indices are interpreted together.")
    doc <- qv_master_add_figure_ms(doc,file.path(figdir,"Figure_38_Measurement_Invariance_Fit_Changes.png"),3,if(qv_master_all_binary()) "Changes in practical fit indices for the binary configural-to-joint-strong invariance comparison." else "Changes in practical fit indices across measurement-invariance levels.",6.15,3.65)
  }

  doc <- qv_master_h2(doc,"Differential item functioning")
  if(!is.null(QV$dif_final)&&nrow(QV$dif_final)) {
    doc <- qv_master_body(doc,paste0("DIF was evaluated after the global invariance models using FDR-adjusted item-level tests and an effect-size screen. Overall DIF decision: ",qv_master_first(QV$dif_decision,"not available"),". Only locally flagged or material DIF items are shown below; complete item-level results remain in the DIF Excel workbook."))
    dif_tab <- qv_master_dif_flagged_ms()
    if(nrow(dif_tab)==1L && "Message" %in% names(dif_tab) && grepl("No items met",dif_tab$Message[1],fixed=TRUE)) {
      doc <- qv_master_body(doc,as.character(dif_tab$Message[1]),size=9.5)
    } else {
      doc <- qv_master_add_table_ms(doc,table_no,"Flagged DIF items",dif_tab,7.3,NULL,25); table_no <- table_no + 1L
    }
    doc <- qv_master_note(doc,"QVal requires both statistical evidence after Benjamini-Hochberg FDR correction and a minimum effect-size change. Local DIF review requires q < .05 together with Delta R2 >= .01; Delta R2 >= .02 is treated as material DIF. Statistical significance alone is therefore insufficient to classify an item as materially different across groups.")
  } else doc <- qv_master_body(doc,"DIF was not assessed because an eligible grouping variable or final scoring structure was unavailable.")
  doc <- officer::body_add_break(doc)

  doc <- qv_master_h2(doc,"Longitudinal responsiveness and change interpretation")
  if(qv_master_responsiveness_available()) {
    doc <- qv_master_body(doc,paste0("Longitudinal responsiveness was evaluated in the dedicated baseline-to-follow-up dataset after final scoring was fixed. Distribution-based change and anchor-based evidence were interpreted separately and then integrated. Overall longitudinal-responsiveness decision: ",qv_master_first(QV$responsiveness_decision,"not available"),". Candidate MIC values were compared with independently estimated test-retest MDC95 so that group-level responsiveness was not conflated with the ability to detect small important change in an individual."))
    doc <- qv_master_add_table_ms(doc,table_no,"Longitudinal change and distribution-based responsiveness",qv_master_longitudinal_change_ms(),7.0,NULL,20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"Mean change is reported in native score units with a 95% confidence interval. Effect size (ES) standardizes mean change by baseline SD, whereas SRM standardizes it by the SD of individual change. Raw follow-up-minus-baseline change is always reported. Because Input Architecture v2.2 contains no separate score-direction field, when the external anchor is available QVal transparently orients standardized change toward the observed minimally improved group and labels that orientation as data-derived rather than prespecified. These indices quantify group-level change and should be interpreted with anchor-based evidence rather than as standalone proof of responsiveness.")
    doc <- qv_master_add_table_ms(doc,table_no,"Anchor-based longitudinal responsiveness",qv_master_longitudinal_anchor_ms(),7.2,NULL,18); table_no <- table_no + 1L
    doc <- qv_master_note(doc,paste0("The external anchor is supplied separately in 10A_RESPONSIVENESS_ANCHOR using the fixed labels Stable and Minimally improved. Anchor correlation describes the observed association between raw questionnaire change and anchor status, while AUC evaluates discrimination between minimally improved and stable participants after transparent data-derived orientation of the score change. Stable n and minimally improved n show the effective ROC comparison sample. For this run, the prespecified references are anchor |r| >= ",qv_get_setting("Responsiveness_Min_Anchor_Correlation","0.30")," and AUC >= ",qv_get_setting("Responsiveness_Min_AUC","0.70"),". Candidate MIC, sensitivity and specificity are reported with stratified-bootstrap 95% confidence intervals."))
    doc <- qv_master_add_table_ms(doc,table_no,"Candidate MIC interpretability and individual-change utility",qv_master_mic_interpretation_ms(),7.2,NULL,18); table_no <- table_no + 1L
    doc <- qv_master_note(doc,"Candidate MIC is sample-derived; MDC95 is estimated independently from test-retest measurement error. MIC threshold utility is reported separately from responsiveness so that a responsive score is not automatically treated as having a useful individual cut-off. A granularity review is flagged when candidate MIC coincides with the nominal minimum attainable increment of an integer-coded final score. If MIC is below MDC95, minimal important individual change is not reliably distinguishable from measurement error even when group-level responsiveness is present.")
    doc <- qv_master_add_figure_ms(doc,file.path(figdir,"Figure_42_Responsiveness_Anchor_Profile.png"),4,"Longitudinal score changes across global-change anchor categories. Mean baseline-to-follow-up change is shown with 95% confidence intervals.",6.2,3.75)
  } else {
    doc <- qv_master_body(doc,"Longitudinal responsiveness, anchor-based MIC and change interpretation were not assessed because an eligible dedicated longitudinal dataset was not supplied for this run.")
  }

  doc <- qv_master_h2(doc,"Interpretability and reference values")
  doc <- qv_master_body(doc,paste0("Final score distributions were summarized using empirical percentiles and score-level floor/ceiling diagnostics. Group-specific descriptive reference values were reported only when sufficient measurement invariance had been established. ",if(qv_master_conditional()) "Reference values for conditional domains use eligible participants only and their eligible N should be reported. " else "","These values remain study-sample descriptions and should not be interpreted as population norms, diagnostic thresholds, or qualitative categories without external normative evidence."))
  doc <- qv_master_add_table_ms(doc,table_no,"Final score distribution summary",qv_master_interp_ms(),8.2,NULL,20); table_no <- table_no + 1L
  doc <- qv_master_note(doc,paste0("Mean and SD describe average score and dispersion; the median provides a distribution-robust central value, while Q1 and Q3 are the 25th and 75th percentiles. Floor and ceiling percentages are the proportions at the minimum and maximum possible scores. ",qv_master_floor_ceiling_reference()," Pronounced boundary effects can limit discrimination or responsiveness. These distributions describe the study sample and are not normative or diagnostic thresholds."))
  score_caption <- if(qv_master_unidimensional()) "Distribution of the final unidimensional scale score in the study sample. This is descriptive, not normative." else if(!is.null(QV$final_scores) && is.data.frame(QV$final_scores) && "Score_Total" %in% names(QV$final_scores)) "Distributions of final subscale and Total scores in the study sample. These are descriptive distributions, not normative categories." else "Distributions of final subscale scores in the study sample. These are descriptive distributions, not normative categories."
  doc <- qv_master_add_figure_ms(doc,file.path(figdir,"Figure_46_Final_Score_Distributions.png"),5,score_caption,6.2,4.1)
  doc <- officer::body_add_break(doc)

  doc <- qv_master_h1(doc,if(qv_master_adaptation_revised()) "Revised scoring structure" else if(qv_master_adaptation_provisional()) "Provisional scoring and reliability diagnostics" else if(qv_is_adaptation()) "Retained original scoring structure" else if(identical(QV$final_structure_status,"ESTABLISHED FOR CURRENT WORKFLOW")) "Supported scoring structure" else "Candidate factor structure and diagnostic scoring")
  doc <- qv_master_body(doc,if(qv_master_unidimensional()) paste0(if(qv_is_adaptation()) "The retained original instrument is a " else "The final instrument is a ",length(QV$final_items),"-item unidimensional scale. ",qv_master_higher_score_sentence()," The scale score uses the prespecified mean/sum and item-completion rule. Because only one first-order factor is present, no higher-order CFA or separate total-score authorization is required.") else if(qv_is_revised_posthoc()) paste0("The revised post-hoc candidate contains ",length(QV$final_items)," retained items distributed across ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else length(unique(QV$revised_posthoc_map$Revised_Factor))," researcher-specified factors. Item inclusion and factor assignments were supplied manually in 01A_REVISED_POST_HOC_MODEL. Scores and reliability estimates remain provisional because the revised model was informed by prior analyses of the same overall dataset.") else if(!qv_is_adaptation()) paste0("The EFA-derived candidate contains all ",length(QV$final_items)," included items distributed across ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else 0," neutrally labelled factors. No item was removed automatically. Reliability and score summaries are diagnostic when the independent CFA requires review and must not be presented as evidence of a confirmed final questionnaire. Any item removal, reassignment or substantive factor naming remains an investigator decision.") else paste0(if(qv_master_adaptation_revised()) "The independently confirmed revised scoring structure contains " else if(qv_master_adaptation_provisional()) "For diagnostic purposes, the prespecified original scoring structure contains " else "The supported original scoring structure contains ",length(QV$final_items)," items distributed across ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else 0," subscales. ",qv_master_higher_score_sentence()," Subscale scores use the prespecified completion rule applied only to items applicable to each participant. ",if(qv_master_conditional()) paste0("Conditional domain(s) ",paste(QV$conditional_domains,collapse=", ")," are available only in their eligible population. A common total score was not generated automatically because domain applicability differs across participants.") else if(toupper(qv_get_setting("Original_Total_Score_Status","UNKNOWN")) != "YES") paste0("Original_Total_Score_Status was ",toupper(qv_get_setting("Original_Total_Score_Status","UNKNOWN")),"; no new total score was inferred from the adaptation data.") else "When a prespecified higher-order total score is structurally supported, its calculation follows the configured total-score weighting rule and eligibility requirements."))
  if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)) {
    sm <- QV$final_score_map; cols <- intersect(c("Domain","Items","N_Items"),names(sm)); sm <- sm[,cols,drop=FALSE]
    if(!qv_is_adaptation() && "Domain" %in% names(sm)) names(sm)[names(sm)=="Domain"] <- "Factor"
    doc <- qv_master_add_table_ms(doc,table_no,if(!qv_is_adaptation() && !identical(QV$final_structure_status,"ESTABLISHED FOR CURRENT WORKFLOW")) "Candidate factor composition" else if(qv_master_unidimensional()) "Final scale composition" else "Final subscale map",sm,8.6,NULL,20); table_no <- table_no + 1L
    doc <- qv_master_note(doc,if(qv_is_revised_posthoc()) "Item identifiers and factor assignments refer to the researcher-specified revised post-hoc candidate structure entered in 01A_REVISED_POST_HOC_MODEL. Excluded items are not part of this composition table. The structure remains provisional and requires independent confirmation in a new sample." else if(!qv_is_adaptation()) "Item identifiers refer to the candidate EFA-derived structure. All included items were retained by QVal; factor names are neutral and item removal/reassignment remains an investigator decision." else "Item identifiers refer to the final scored item set after application of the configured reverse-scoring and completion rules. The table describes the retained scoring structure; it does not imply that statistical evidence alone determined item retention.")
  }
  doc <- qv_master_h1(doc,"Data-driven conclusion")
  if(qv_core_blocked() || !length(QV$final_items)) {
    doc <- qv_master_body(doc,"No scientific psychometric conclusion is available from this run because core input validation prevented the analytical pipeline from completing. Correct the blocking input issues and rerun the program.")
  } else {
    doc <- qv_master_body(doc,if(qv_master_unidimensional()) paste0(if(qv_master_adaptation_revised()) "The revised " else if(qv_master_adaptation_provisional()) "The provisional original-model diagnostic " else if(qv_is_adaptation()) "The retained original " else "The final ",length(QV$final_items),"-item unidimensional scale should be interpreted according to the module-specific decisions reported above. ",if(qv_is_adaptation()) "Original-model one-factor CFA decision: " else "Independent one-factor CFA decision: ",qv_master_first(QV$cfa_decision,"not available"),". Construct validity: ",qv_master_first(QV$construct_decision,"not available"),". Test-retest reliability: ",qv_master_first(QV$test_retest_decision,"not available"),". Measurement invariance: ",qv_master_first(QV$mi_decision,"not available"),". DIF: ",qv_master_first(QV$dif_decision,"not available"),". Longitudinal responsiveness: ",qv_master_first(QV$responsiveness_decision,"not available"),". Scale-score status: ",tolower(qv_master_first(QV$total_score_status,"not evaluated")),".") else if(qv_is_revised_posthoc()) {
      has_esem_master <- !is.null(QV$esem_fit_summary)&&is.data.frame(QV$esem_fit_summary)&&nrow(QV$esem_fit_summary)
      paste0("The REVISED_POST_HOC workflow evaluated a ",length(QV$final_items),"-item, ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else length(unique(QV$revised_posthoc_map$Revised_Factor)),"-factor researcher-specified candidate. Full-sample CFA is developmental/post-hoc evidence, not independent confirmation. Post-hoc ESEM result: ",qv_master_first(QV$esem_decision,"not available"),". Repeated-split internal-stability status: ",qv_master_first(QV$revised_posthoc_status,"not established"),". Confirmation in a new independent sample remains recommended.")
    } else if(!qv_is_adaptation()) paste0("The NEW workflow produced a ",length(QV$final_items),"-item candidate with ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else QV$efa_primary_n," EFA-derived factors. QVal removed no items and assigned no substantive factor names. Independent CFA decision: ",qv_master_first(QV$cfa_decision,"not available"),". Because confirmatory fit governs whether the structure can be treated as established, reliability and validity findings should be interpreted as diagnostic whenever CFA requires review. Researcher-led changes require a new explicitly revised analysis.") else paste0(if(qv_master_adaptation_revised()) "The revised " else if(qv_master_adaptation_provisional()) "The provisional original-model diagnostic " else "The retained original ",length(QV$final_items),"-item, ",if(!is.null(QV$final_score_map))nrow(QV$final_score_map) else 0,"-subscale scoring structure should be interpreted according to the module-specific decisions reported above. ",if(qv_master_adaptation_revised()) "Revised-model independent CFA decision: " else "Original-model CFA decision: ",qv_master_first(QV$cfa_decision,"not available"),". Construct validity: ",qv_master_first(QV$construct_decision,"not available"),". Test-retest reliability: ",qv_master_first(QV$test_retest_decision,"not available"),". Measurement invariance: ",qv_master_first(QV$mi_decision,"not available"),". DIF: ",qv_master_first(QV$dif_decision,"not available"),". Longitudinal responsiveness: ",qv_master_first(QV$responsiveness_decision,"not available"),". Total-score status: ",tolower(qv_master_first(QV$total_score_status,"not evaluated")),"."))
  }
  if (qv_master_posthoc_refinement_supported()) {
    doc <- qv_master_body(doc,qv_master_cfa_provenance_sentence(),bold=TRUE,size=10.2)
  } else if (qv_master_original_residual_covariance()) {
    doc <- qv_master_body(doc,qv_master_original_residual_sentence(),bold=TRUE,size=10.2)
  }
  doc <- qv_master_h1(doc,"Reporting limitations and use of this document")
  limitations <- c("This automated report is a manuscript-ready Methods and Results foundation, not a complete scientific article.","A literature-based Introduction and Discussion require investigator authorship and external sources.","No single statistical threshold determined item retention; decisions were based on convergence of evidence across stages.","Empirical percentiles are descriptive study-sample references and are not population norms or diagnostic categories.","ROC- and MIC-derived thresholds are sample-dependent candidates and require independent external validation before clinical use.","The Master Report prioritizes student-facing decision tables; complete MI output, detailed residual-structure diagnostics, model syntax, split-level technical results, category audits, ROC threshold grids, and other technical details remain in the module Excel workbooks and the Master Decision Summary.")
  for(x in limitations) doc <- qv_master_body(doc,paste0("• ",x),size=10.2,space_after=3)

  doc <- officer::body_set_default_section(doc,sect)
  print(doc,target=target)
  target
}

# ==============================================================================
# QuestionnaireValidator v1.7.12 - upstream-gate-aware TXT/DOCX wrappers
# ============================================================================== 

qv_master_text_complete_v174 <- qv_master_text
qv_write_master_docx_complete_v174 <- qv_write_master_docx

qv_master_planned_n <- function(module) {
  z <- qv_master_module_row(module)
  if (!nrow(z) || !"N_or_Detail" %in% names(z)) return(NA_integer_)
  txt <- qv_master_first(z$N_or_Detail, "")
  m <- regmatches(txt, regexpr("[0-9]+", txt))
  x <- suppressWarnings(as.integer(m))
  if(length(x) && is.finite(x)) x else NA_integer_
}

qv_master_factorability_table <- function() {
  fs <- QV$factorability_summary
  if (is.null(fs) || !nrow(fs)) return(data.frame(Message="Factorability diagnostics unavailable."))
  gv <- function(metric, default=NA_character_) qv_master_metric_value(fs, metric, default)
  kmo <- suppressWarnings(as.numeric(gv("Overall KMO")))
  msa_n <- suppressWarnings(as.integer(gv("Items with MSA < .50")))
  bchi <- suppressWarnings(as.numeric(gv("Bartlett chi-square")))
  bdf <- suppressWarnings(as.numeric(gv("Bartlett df")))
  bp <- suppressWarnings(as.numeric(gv("Bartlett p-value")))
  bart <- if (is.finite(bchi) && is.finite(bdf)) {
    paste0("χ²(",sprintf("%.0f",bdf),") = ",sprintf("%.1f",bchi),", ",
           if(is.finite(bp) && bp < .001) "p < .001" else if(is.finite(bp)) paste0("p = ",formatC(bp,format="f",digits=3)) else "p = NA")
  } else "Not available"
  dec <- gv("Factorability decision","Not available")
  dec_simple <- if(grepl("PROCEED",dec,ignore.case=TRUE)) "Proceed to EFA" else dec
  data.frame(
    Diagnostic=c("Participants","Included items","Overall KMO","Items with MSA < 0.50","Bartlett's test","Decision"),
    Result=c(gv("Participants"),gv("Included items"),if(is.finite(kmo))sprintf("%.3f",kmo) else "Not available",if(is.finite(msa_n))as.character(msa_n) else "Not available",bart,dec_simple),
    Interpretation=c(
      "Number of participants used for EFA.",
      "Number of questionnaire items analysed.",
      if(is.finite(kmo) && kmo >= .80) "Good sampling adequacy." else if(is.finite(kmo) && kmo >= .60) "Acceptable sampling adequacy." else "Sampling adequacy requires review.",
      if(is.finite(msa_n) && msa_n==0) "No item showed inadequate sampling adequacy." else "One or more items require sampling-adequacy review.",
      "The items are sufficiently intercorrelated for factor analysis when the test is statistically significant.",
      if(grepl("PROCEED",dec,ignore.case=TRUE)) "Factor analysis is appropriate to continue." else "Resolve the stated factorability concern before interpreting EFA."
    ),
    check.names=FALSE,stringsAsFactors=FALSE
  )
}

qv_master_item_analysis_gate_summary <- function() {
  if (is.null(QV$item_statistics) || !nrow(QV$item_statistics)) return("Item-analysis results were unavailable.")
  weak <- if("CITC_Pearson" %in% names(QV$item_statistics)) sum(suppressWarnings(as.numeric(QV$item_statistics$CITC_Pearson)) < .30, na.rm=TRUE) else NA_integer_
  n <- nrow(QV$item_statistics)
  base <- if(is.finite(weak)) paste0(weak,"/",n," items had corrected item-rest correlation below .30.") else paste0(n," items were evaluated.")
  z <- QV$item_analysis_zero_variance_items
  if(!is.null(z) && length(z)) paste0(base," Zero-variance item(s): ",paste(z,collapse=", "),"; retained in source/configuration and not deleted automatically.") else base
}

qv_master_text <- function() {
  stop <- qv_master_stop_info()
  if (stop$code == "COMPLETE") return(qv_master_text_complete_v174())

  study <- qv_get_setting("Study_Name","Questionnaire validation study")
  inst <- qv_get_setting("Instrument_Name",qv_get_setting("Instrument_Acronym","Questionnaire"))
  if (stop$code == "INPUT BLOCKED") {
    blockers <- if(!is.null(QV$issues)&&nrow(QV$issues)) QV$issues[QV$issues$Severity=="CANNOT ANALYSE" & QV$issues$Module %in% c("Workbook","Setup","Item metadata","Main data","CFA specification"),,drop=FALSE] else data.frame()
    btxt <- if(nrow(blockers)) paste(paste0("- ",blockers$Module," / ",blockers$Check,": ",blockers$Message),collapse="\n") else "- Core input validation was blocked."
    return(paste0(
      "MASTER PSYCHOMETRIC VALIDATION REPORT — ANALYSIS NOT COMPLETED\n",
      "==============================================================\n\n",
      "Study: ",study,"\nInstrument: ",inst,"\n\n",
      "STOP STAGE\n",stop$code,"\n",stop$reason,"\n\n",
      "BLOCKING INPUT ISSUES\n",btxt,"\n\n",
      "ACTION\nCorrect the blocking input issues and rerun QuestionnaireValidator. No downstream psychometric conclusion is available from this run.\n"
    ))
  }

  if (qv_is_adaptation()) {
    completed <- c("Data preparation/data quality","Item analysis")
    if(stop$rank >= 6L) completed <- c(completed,"Original-model CFA")
    if(!is.null(QV$adaptation_diagnostic_summary) && nrow(QV$adaptation_diagnostic_summary)) completed <- c(completed,"Structural diagnostic review / redevelopment eligibility classification")
  } else {
    completed <- c("Data preparation/data quality","Item analysis","Factorability")
    if(stop$rank >= 4L) completed <- c(completed,"EFA attempt")
    if(stop$rank >= 5L) completed <- c(completed,"Item-reduction/refined-EFA attempt")
    if(stop$rank >= 6L) completed <- c(completed, if(stop$code=="CFA NOT FEASIBLE") "CFA feasibility assessment" else if(stop$code=="MIXED-INDICATOR CFA NOT AUTOMATED") "Mixed-indicator CFA safety assessment" else "Independent-CFA attempt")
  }

  if(!is.null(QV$cognitive_pretest_items)&&nrow(QV$cognitive_pretest_items)) completed <- c("Cognitive Pretest (Pilot Study)",completed)

  details <- if(stop$code=="FACTORABILITY BLOCKED") qv_master_factorability_evidence() else stop$reason
  paste0(
    "MASTER PSYCHOMETRIC VALIDATION REPORT — PARTIAL ANALYSIS\n",
    "========================================================\n\n",
    "Study: ",study,"\nInstrument: ",inst,"\n",
    "Input status: ",qv_master_input_status(),"\n",
    "Stop stage: ",stop$code,"\n\n",
    "COMPLETED BEFORE THE GATE\n- ",paste(completed,collapse="\n- "),"\n\n",
    "STOPPING EVIDENCE\n",details,"\n",
    if(stop$code=="FACTORABILITY BLOCKED") paste0("Item-analysis context: ",qv_master_item_analysis_gate_summary(),"\n") else "",
    "\nDOWNSTREAM STATUS\n", if(qv_is_adaptation()) "Exploratory redevelopment/EFA, final scoring and downstream reliability, validity, invariance, DIF, responsiveness and interpretability analyses were not performed beyond the beta stopping gate.\n\n" else "EFA/CFA/final scoring and any downstream reliability, validity, invariance, DIF, responsiveness and interpretability analyses that depend on a final scoring structure were not performed beyond the stopping gate.\n\n",
    "FINAL SCIENTIFIC DECISION\nNo final questionnaire structure or downstream psychometric conclusion should be reported from this run. The stopping decision reflects the psychometric evidence at the stated gate, not a technical workbook/input failure.\n"
  )
}

qv_write_master_docx <- function(input_file) {
  stop <- qv_master_stop_info()
  if (stop$code == "COMPLETE") return(qv_write_master_docx_complete_v174(input_file))

  outdir <- qv_output_dir(input_file)
  target <- file.path(outdir,"16_Master_Scientific_Report.docx")
  doc <- officer::read_docx()

  hdr <- officer::block_list(officer::fpar(officer::ftext(paste0(qv_get_setting("Instrument_Acronym","Questionnaire")," psychometric validation"),officer::fp_text(font.family="Times New Roman",font.size=8,color="#777777")),fp_p=officer::fp_par(text.align="right")))
  ftr <- officer::block_list(officer::fpar(officer::run_word_field("PAGE",prop=officer::fp_text(font.family="Times New Roman",font.size=8)),fp_p=officer::fp_par(text.align="center")))
  sect <- officer::prop_section(page_size=officer::page_size(orient="portrait",width=8.27,height=11.69),page_margins=officer::page_mar(top=.75,bottom=.70,left=.80,right=.80,header=.35,footer=.35),header_default=hdr,footer_default=ftr,header_first=officer::block_list(officer::fpar("")),footer_first=officer::block_list(officer::fpar("")))

  main_n <- qv_master_main_n()
  efa_n <- qv_master_planned_n("EFA"); if(!is.finite(efa_n) || efa_n <= 0) efa_n <- qv_master_efa_n()
  cfa_n <- qv_master_planned_n("CFA")
  if(!is.finite(efa_n) || efa_n <= 0) efa_n <- NA_real_
  if(!is.finite(cfa_n) || cfa_n <= 0) cfa_n <- NA_real_
  initial_n <- if(!is.null(QV$items)&&nrow(QV$items)) sum(toupper(as.character(QV$items$Include))=="YES",na.rm=TRUE) else NA_integer_

  doc <- qv_master_body(doc,"",space_after=45)
  doc <- qv_master_body(doc,paste0(qv_get_setting("Instrument_Name","Questionnaire"),if(nzchar(qv_get_setting("Instrument_Acronym","")))paste0(" (",qv_get_setting("Instrument_Acronym",""),")") else ""),bold=TRUE,size=20,align="center",space_after=5)
  doc <- qv_master_body(doc,"Psychometric validation report",bold=TRUE,size=15,align="center",space_after=3)
  doc <- qv_master_body(doc,"Partial analysis / upstream stopping-gate report",italic=TRUE,size=11,align="center",space_after=18)
  sample_plan_now <- toupper(qv_get_setting("EFA_CFA_Sample_Plan", "AUTO_SPLIT"))
  if (qv_is_revised_posthoc()) {
    meta_names <- c("Study","Instrument","Main sample","Initial item pool","Final scoring structure","Stop stage","Scientific status","Software")
    meta_values <- c(qv_get_setting("Study_Name","Validation study"),qv_get_setting("Instrument_Name","Questionnaire"),if(is.finite(main_n))paste0("N = ",main_n) else "Not available",if(is.finite(initial_n))paste0(initial_n," items") else "Not available","Not established",stop$code,"Post-hoc developmental — not independent confirmation","QuestionnaireValidator v1.14.1-rc1")
  } else if (qv_is_adaptation()) {
    meta_names <- c("Study","Instrument","Main sample","Initial item pool","Final scoring structure","Stop stage","Software")
    meta_values <- c(qv_get_setting("Study_Name","Validation study"),qv_get_setting("Instrument_Name","Questionnaire"),if(is.finite(main_n))paste0("N = ",main_n) else "Not available",if(is.finite(initial_n))paste0(initial_n," items") else "Not available","Not established",stop$code,"QuestionnaireValidator v1.14.1-rc1")
  } else {
    efa_meta_label <- if (identical(sample_plan_now, "AUTO_SPLIT")) "AUTO_SPLIT EFA sample" else "Prespecified EFA sample"
    cfa_meta_label <- if (identical(sample_plan_now, "AUTO_SPLIT")) "AUTO_SPLIT CFA sample" else "Prespecified CFA sample"
    meta_names <- c("Study","Instrument","Main sample",efa_meta_label,cfa_meta_label,"Initial item pool","Final scoring structure","Stop stage","Software")
    meta_values <- c(qv_get_setting("Study_Name","Validation study"),qv_get_setting("Instrument_Name","Questionnaire"),if(is.finite(main_n))paste0("N = ",main_n) else "Not available",if(is.finite(efa_n))paste0("n = ",efa_n) else "Not available",if(is.finite(cfa_n))paste0("n = ",cfa_n) else "Not available",if(is.finite(initial_n))paste0(initial_n," items") else "Not available","Not established",stop$code,"QuestionnaireValidator v1.14.1-rc1")
  }
  meta <- data.frame(`Study characteristic`=meta_names,Value=meta_values,check.names=FALSE,stringsAsFactors=FALSE)
  doc <- flextable::body_add_flextable(doc,qv_master_ft_ms(meta,9,c(2.05,4.45)))
  doc <- qv_master_body(doc,"Scope: this document reports only analyses actually completed before the upstream stopping gate. It does not infer downstream results from planned analyses or from another dataset.",italic=TRUE,size=9,align="center",space_after=2)
  doc <- officer::body_add_break(doc)

  doc <- qv_master_h1(doc,"Executive summary")
  if(stop$code=="INPUT BLOCKED") {
    doc <- qv_master_body(doc,paste0("Input validation identified a blocking problem. The analytical pipeline did not proceed to psychometric analysis. Stop stage: ",stop$code,". ",stop$reason))
  } else if(stop$code=="FACTORABILITY BLOCKED") {
    doc <- qv_master_body(doc,paste0("The workbook passed core input validation and descriptive/item-level analyses were completed. Structural analysis was stopped before EFA because factorability was inadequate: ",qv_master_factorability_evidence(),". Consequently, no EFA, CFA, final scoring structure, reliability/validity conclusions based on final scores, measurement invariance, DIF, responsiveness or interpretability conclusions were generated."))
  } else if(stop$code=="CFA NOT FEASIBLE") {
    doc <- qv_master_body(doc,paste0("The workbook passed core input validation and exploratory development analyses were completed, but independent confirmation was not performed. ", qv_master_first(QV$cfa_sample_reason, stop$reason), " No final scoring structure or downstream confirmatory psychometric conclusions were established."))
  } else if(stop$code=="MIXED-INDICATOR CFA NOT AUTOMATED") {
    doc <- qv_master_body(doc,paste0("The workbook passed core input validation and exploratory development analyses were completed. Automatic CFA was intentionally withheld because the retained measurement model contains both genuinely continuous and categorical indicators. ", qv_master_first(QV$cfa_sample_reason, stop$reason), " No final scoring structure or downstream confirmatory psychometric conclusions were established."))
  } else {
    doc <- qv_master_body(doc,paste0("The workbook passed core input validation, but the psychometric pipeline stopped at ",stop$code,". ",stop$reason," Downstream analyses dependent on this stage were not performed."))
  }
  dec <- QV$master_decisions
  if(is.null(dec)||!nrow(dec)) dec <- qv_master_decision_table()
  doc <- qv_master_add_table_ms(doc,1,"Analysis-stage decisions and stopping gate",dec,8.0,c(1.65,2.25,3.0),20)
  doc <- officer::body_add_break(doc)

  doc <- qv_master_h1(doc,"Methods")
  doc <- qv_master_h2(doc,"Statistical software")
  doc <- qv_master_body(doc,qv_master_software_sentence(input_file))
  doc <- qv_master_h2(doc,"Study design and analytical samples")
  sample_plan_now <- toupper(qv_get_setting("EFA_CFA_Sample_Plan", "AUTO_SPLIT"))
  if (qv_is_revised_posthoc()) {
    sample_design_txt <- paste0("The main dataset comprised ",if(is.finite(main_n))main_n else "the available"," participants. The REVISED_POST_HOC workflow was configured to evaluate the researcher-entered revised specification on the full available dataset as developmental/post-hoc evidence. No new EFA/CFA split is used in this workflow.")
  } else if (qv_is_adaptation()) {
    sample_design_txt <- paste0("The main dataset comprised ",if(is.finite(main_n))main_n else "the available"," participants. The ADAPTATION workflow was configured to evaluate the prespecified original measurement model on the full main sample before any exploratory redevelopment. EFA/CFA split settings are not used in the standard ADAPTATION pathway.")
  } else if (identical(sample_plan_now, "AUTO_SPLIT")) {
    sample_design_txt <- paste0("The main dataset comprised ",if(is.finite(main_n))main_n else "the available"," participants. QVal created a reproducible internal EFA/CFA split before structural development (EFA n=",if(is.finite(qv_num(QV$auto_split_efa_n)))as.integer(qv_num(QV$auto_split_efa_n)) else "not available","; CFA n=",if(is.finite(qv_num(QV$auto_split_cfa_n)))as.integer(qv_num(QV$auto_split_cfa_n)) else "not available","; seed=",qv_master_first(QV$auto_split_seed,qv_get_setting("Random_Seed","2026")),").")
  } else {
    sample_design_txt <- paste0("The main dataset comprised ",if(is.finite(main_n))main_n else "the available"," participants. Prespecified EFA and CFA labels were identified where configured.")
  }
  if(isTRUE(QV$development_used_full_main)) sample_design_txt <- paste0(sample_design_txt," The development/EFA subset was below the program feasibility floor, so the full main sample was used for exploratory development; consequently, the CFA-labelled rows no longer constituted an untouched independent confirmation sample within this run.")
  doc <- qv_master_body(doc,sample_design_txt)
  if(!is.null(QV$cognitive_pretest_items)&&nrow(QV$cognitive_pretest_items)) {
    doc <- qv_master_h2(doc,"Cognitive Pretest (Pilot Study)")
    doc <- qv_master_body(doc,"Cognitive Pretest (Pilot Study) evidence was summarized before the later structural gate using item comprehension, wording/response-option problems, revision flags and comments. Review flags did not automatically rewrite or exclude items.")
  }
  if(stop$rank >= 1L) {
    doc <- qv_master_h2(doc,"Data preparation and item analysis")
    doc <- qv_master_body(doc,"Raw responses were preserved. Declared missing codes and reverse-scoring metadata were applied only in analysis copies. Item-level screening included valid N, missingness, response distributions, floor/ceiling effects, sparse categories, corrected item-rest correlations and inter-item associations. No item or participant was removed automatically by a review threshold.")
  }
  if(stop$rank >= 3L && !qv_is_adaptation()) {
    doc <- qv_master_h2(doc,"Factorability assessment")
    doc <- qv_master_body(doc,"Before EFA, the development-sample correlation matrix was evaluated using KMO/MSA, Bartlett's test and matrix-conditioning diagnostics. The factorability decision functioned as an upstream gate: EFA was not permitted to proceed when the matrix did not provide adequate common-factor information.")
  }
  if(stop$rank >= 4L && stop$code != "FACTORABILITY BLOCKED" && !qv_is_adaptation()) {
    doc <- qv_master_h2(doc,"Exploratory structural analysis")
    doc <- qv_master_body(doc,"EFA was attempted only after the factorability gate. Parallel analysis, MINRES extraction and oblimin rotation were used when estimable. If this stage failed, no confirmatory model was inferred from metadata alone.")
  }
  if(stop$rank >= 6L && stop$code %in% c("CFA FAILED","CFA NOT FEASIBLE","MIXED-INDICATOR CFA NOT AUTOMATED","SCORING NOT ESTABLISHED")) {
    doc <- qv_master_h2(doc,"Confirmatory structural analysis")
    if(stop$code=="CFA NOT FEASIBLE") {
      doc <- qv_master_body(doc,paste0("Independent CFA was not performed because an adequately independent confirmation sample was not available under the program feasibility safeguard. ", qv_master_first(QV$cfa_sample_reason, stop$reason), " Exploratory/development data were not reused as confirmatory evidence."))
    } else if(stop$code=="MIXED-INDICATOR CFA NOT AUTOMATED") {
      doc <- qv_master_body(doc,paste0("Independent CFA was intentionally not automated because the retained model combines continuous and categorical indicators. ", qv_master_first(QV$cfa_sample_reason, stop$reason), " The program did not coerce the indicators to a common response type; manual mixed-indicator SEM specification is required."))
    } else {
      doc <- qv_master_body(doc,"An independent CFA was attempted only after a defensible development-stage model had been established. A failed or nonconvergent CFA did not permit downstream final scoring or validity interpretation.")
    }
  }
  if(qv_is_adaptation() && stop$rank >= 6L) {
    doc <- qv_master_h2(doc,"Original-model confirmation and diagnostic review")
    doc <- qv_master_body(doc,"The prespecified original factor structure defined by the Domain assignments in 01_ITEMS was evaluated first. After every successfully estimated ADAPTATION CFA, v1.14 generated a Structural Diagnostic Review to localize residual-covariance/local-dependence signals and other structural concerns. When the CFA carried review-level structural tension, a target-rotated diagnostic ESEM was additionally used to identify possible cross-loading and reassignment candidates. These diagnostics were navigation aids only: no item was deleted or reassigned, no residual covariance or cross-loading was freed automatically, and the original CFA remained the primary confirmatory test.")
  }
  doc <- officer::body_add_break(doc)

  doc <- qv_master_h1(doc,"Results")
  ptable_no <- 2L
  if(!is.null(QV$cognitive_pretest_items)&&nrow(QV$cognitive_pretest_items)) {
    doc <- qv_master_h2(doc,"Cognitive Pretest (Pilot Study)")
    doc <- qv_master_body(doc,qv_cognitive_pretest_results_text())
    cflag <- qv_master_cognitive_flagged_ms()
    if(!(nrow(cflag)==1L && "Message"%in%names(cflag))) {doc <- qv_master_add_table_ms(doc,ptable_no,"Items requiring Cognitive Pretest (Pilot Study) review",cflag,7.4,NULL,18); ptable_no <- ptable_no + 1L}
  }
  if(!is.null(QV$data_quality_summary)&&nrow(QV$data_quality_summary)) {
    doc <- qv_master_h2(doc,"Data quality and item performance")
    doc <- qv_master_body(doc,paste0("Data-quality and item-level analyses were completed for ",if(is.finite(main_n))main_n else nrow(QV$main_raw)," participants and ",if(is.finite(initial_n))initial_n else nrow(QV$items)," included items. ",qv_master_item_analysis_gate_summary()))
  }
  if(!qv_is_adaptation() && !is.null(QV$factorability_summary)&&nrow(QV$factorability_summary)) {
    doc <- qv_master_h2(doc,"Factorability and stopping decision")
    doc <- qv_master_body(doc,paste0("Factorability decision: ",qv_master_first(QV$factorability_decision,"not available"),". ",qv_master_factorability_evidence(),"."))
    doc <- qv_master_add_table_ms(doc,ptable_no,"Factorability diagnostics",qv_master_factorability_table(),8.4,c(2.6,3.8),20); ptable_no <- ptable_no + 1L
  }
  if(stop$code=="FACTORABILITY BLOCKED") {
    doc <- qv_master_h2(doc,"Structural analyses not performed")
    doc <- qv_master_body(doc,"EFA and all downstream model-based stages were not performed because the factorability gate was not passed. The prespecified CFA subset remained unused. No factor count, item-reduction scenario, confirmatory structure, final score, reliability coefficient based on a final score, validity result, invariance result, DIF result, responsiveness result or reference-score interpretation should be inferred from this run.")
  } else if(stop$code!="INPUT BLOCKED") {
    if(qv_is_adaptation() && !is.null(QV$adaptation_diagnostic_summary) && nrow(QV$adaptation_diagnostic_summary)) {
      doc <- qv_master_h2(doc,"Structural diagnostic review")
      doc <- qv_master_body(doc,paste0("Original-model CFA decision: ",qv_master_first(QV$cfa_decision,"not available"),". Redevelopment classification: ",qv_master_first(QV$adaptation_redevelopment_decision,"not available"),". ",qv_master_first(QV$adaptation_diagnostic_reason,"")))
      doc <- qv_master_add_table_ms(doc,ptable_no,"Structural diagnostic summary",QV$adaptation_diagnostic_summary,8.2,c(2.65,3.75),20); ptable_no <- ptable_no + 1L
      rtab <- qv_master_adaptation_residual_display_ms()
      doc <- qv_master_add_table_ms(doc,ptable_no,"Residual covariance / local-dependence candidates",rtab,7.1,NULL,7); ptable_no <- ptable_no + 1L
      ctab <- qv_master_adaptation_crossloading_display_ms()
      doc <- qv_master_add_table_ms(doc,ptable_no,"Cross-loading candidates",ctab,7.3,NULL,20); ptable_no <- ptable_no + 1L
      atab <- qv_master_adaptation_reassignment_display_ms()
      doc <- qv_master_add_table_ms(doc,ptable_no,"Reassignment candidates",atab,7.2,NULL,20); ptable_no <- ptable_no + 1L
    }
    doc <- qv_master_h2(doc,"Upstream stopping point")
    if(stop$code=="CFA NOT FEASIBLE") {
      doc <- qv_master_body(doc,paste0("Independent CFA was not performed. ", qv_master_first(QV$cfa_sample_reason, stop$reason), " The development/EFA data were not reused to manufacture a confirmatory result. Any later module shown as NOT RUN — UPSTREAM GATE was intentionally not estimated."))
    } else if(stop$code=="MIXED-INDICATOR CFA NOT AUTOMATED") {
      doc <- qv_master_body(doc,paste0("Automatic CFA was intentionally withheld at the mixed-indicator safety gate. ", qv_master_first(QV$cfa_sample_reason, stop$reason), " Exploratory results remain development evidence only. Any later module shown as NOT RUN — UPSTREAM GATE was intentionally not estimated."))
    } else {
      doc <- qv_master_body(doc,paste0("The pipeline stopped at ",stop$code,". ",stop$reason," Any later module shown as NOT RUN — UPSTREAM GATE was intentionally not estimated."))
    }
  }

  doc <- qv_master_h1(doc,"Data-driven conclusion")
  if(stop$code=="FACTORABILITY BLOCKED") {
    doc <- qv_master_body(doc,paste0("The dataset was technically valid for analysis, but its item-correlation structure was not adequate for defensible exploratory factor analysis (",qv_master_factorability_evidence(),"). Therefore, no final questionnaire structure was established and no downstream psychometric conclusions should be reported. This is a psychometric stopping decision rather than an input-file failure."))
  } else if(stop$code=="INPUT BLOCKED") {
    if (qv_cfa_spec_blocked()) {
      doc <- qv_master_body(doc,paste0("No psychometric conclusion is available because input validation blocked the pipeline before CFA. ", stop$reason, " Rerun the program after correcting 11_RESIDUAL_COVARIANCES."))
    } else {
      doc <- qv_master_body(doc,"No psychometric conclusion is available because core input validation failed. Correct the blocking input specification identified above and rerun the program.")
    }
  } else if(stop$code=="CFA NOT FEASIBLE") {
    doc <- qv_master_body(doc,paste0("No final questionnaire scoring structure was established because adequately independent confirmatory analysis was not feasible in this sample. ", qv_master_first(QV$cfa_sample_reason, stop$reason), " The exploratory results may inform future development but should not be presented as independently confirmed validation evidence."))
  } else if(stop$code=="MIXED-INDICATOR CFA NOT AUTOMATED") {
    doc <- qv_master_body(doc,paste0("No final questionnaire scoring structure was established because the instrument combines continuous and categorical indicators and therefore reached the mixed-indicator CFA safety gate. ", qv_master_first(QV$cfa_sample_reason, stop$reason), " The exploratory results may inform manual model specification but should not be presented as independently confirmed validation evidence."))
  } else {
    doc <- qv_master_body(doc,paste0("No final questionnaire scoring structure was established because the pipeline stopped at ",stop$code,". ",stop$reason," Downstream conclusions were intentionally withheld."))
  }

  doc <- qv_master_h1(doc,"Reporting limitations and use of this document")
  limits <- c(
    "This partial report distinguishes a valid input workbook from a psychometric stopping gate.",
    "A planned analysis is not described as an analysis that was performed.",
    "No downstream result is inferred when an upstream gate is not passed.",
    "No item or participant was deleted automatically because a review threshold was crossed.",
    "Complete technical diagnostics remain available in the module Excel workbooks and Master Decision Summary."
  )
  for(x in limits) doc <- qv_master_body(doc,paste0("• ",x),size=10.2,space_after=3)

  doc <- officer::body_set_default_section(doc,sect)
  print(doc,target=target)
  target
}

# ==============================================================================
# QuestionnaireValidator v1.14.1-rc1 - report/UX refinement helpers
# ==============================================================================

qv_master_cognitive_summary_ms <- function() {
  z <- QV$cognitive_pretest_summary
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame(Message="Cognitive Pretest (Pilot Study) was not analysed."))
  z
}

qv_master_cognitive_flagged_ms <- function() {
  z <- QV$cognitive_pretest_items
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame(Message="Cognitive Pretest (Pilot Study) item summaries are unavailable."))
  flag <- z$Decision != "NO CONCERN"
  if(!any(flag,na.rm=TRUE)) return(data.frame(Message="No item-level Cognitive Pretest (Pilot Study) concern was detected."))
  cols <- intersect(c("Item","N_Participants","Understood_Percent","Response_Option_Problem_Percent","Wording_Problem_Percent","Revision_Flag_Percent","Nonempty_Comments","Decision"),names(z))
  z[flag,cols,drop=FALSE]
}

qv_master_efa_candidate_ms <- function() {
  z <- QV$efa_candidate_summary
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame(Message="Neighboring EFA solutions were not available."))
  cols <- intersect(c("Factors","Converged","RMSR","RMSEA","TLI","Weak_Primary_Loadings_lt_40","Cross_Loadings_ge_30","Low_Communality_lt_30","Factors_with_lt_3_Salient_Items","Max_Absolute_Factor_Correlation"),names(z))
  out <- z[,cols,drop=FALSE]
  out$Parallel_Analysis_Suggested <- ifelse(out$Factors==QV$efa_parallel_n,"YES","")
  names(out)[names(out)=="Weak_Primary_Loadings_lt_40"] <- "Weak Primary Loadings < 0.40"
  names(out)[names(out)=="Cross_Loadings_ge_30"] <- "Cross Loadings ≥ 0.30"
  names(out)[names(out)=="Low_Communality_lt_30"] <- "Low Communality < 0.30"
  names(out)[names(out)=="Factors_with_lt_3_Salient_Items"] <- "Factors with < 3 Salient Items"
  names(out)[names(out)=="Max_Absolute_Factor_Correlation"] <- "Max Absolute Factor Correlation"
  names(out)[names(out)=="Parallel_Analysis_Suggested"] <- "Parallel Analysis Suggested"
  out
}

qv_master_efa_pattern_ms <- function() {
  z <- QV$efa_primary_loadings
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame(Message="Rotated EFA pattern coefficients were not available."))
  fcols <- grep("^F[0-9]+$",names(z),value=TRUE)
  out <- if(qv_is_adaptation()) data.frame(Item=z$Item,Provisional_Domain=if("Domain"%in%names(z))z$Domain else NA_character_,stringsAsFactors=FALSE) else data.frame(Item=z$Item,stringsAsFactors=FALSE)
  # Keep compact F1/F2/F3/... headers in the manuscript table. Long substantive
  # domain names are reported in the table Note so the layout remains usable
  # when a questionnaire contains many factors.
  for(fc in fcols) out[[fc]] <- z[[fc]]
  if("Communality_h2"%in%names(z)) out$h2 <- z$Communality_h2
  if("Primary_Factor"%in%names(z)) out$Primary_Factor <- z$Primary_Factor
  if("Primary_Absolute_Loading"%in%names(z)) out$Primary_Loading <- z$Primary_Absolute_Loading
  cross0 <- if("Cross_Loading_ge_30"%in%names(z)) z$Cross_Loading_ge_30 else rep(FALSE,nrow(z))
  if("Second_Factor"%in%names(z)) out$Secondary_Factor <- ifelse(cross0,z$Second_Factor,"—")
  if("Second_Absolute_Loading"%in%names(z)) out$Secondary_Loading <- ifelse(cross0,z$Second_Absolute_Loading,NA_real_)
  weak <- if("Weak_Loading_lt_40"%in%names(z)) z$Weak_Loading_lt_40 else rep(FALSE,nrow(z))
  cross <- if("Cross_Loading_ge_30"%in%names(z)) z$Cross_Loading_ge_30 else rep(FALSE,nrow(z))
  lowh <- if("Low_Communality_lt_30"%in%names(z)) z$Low_Communality_lt_30 else rep(FALSE,nrow(z))
  near_equal <- cross & is.finite(suppressWarnings(as.numeric(z$Primary_Absolute_Loading))) & is.finite(suppressWarnings(as.numeric(z$Second_Absolute_Loading))) &
    abs(suppressWarnings(as.numeric(z$Primary_Absolute_Loading)) - suppressWarnings(as.numeric(z$Second_Absolute_Loading))) < .10
  out$Review <- ifelse(weak|cross|lowh,paste0(ifelse(weak,"weak loading; ",""),ifelse(near_equal,"near-equal cross-loading; ",ifelse(cross,"cross-loading; ","")),ifelse(lowh,"low communality; ","")),"—")
  out$Review <- sub("; $","",out$Review)
  if(!qv_is_adaptation() && "Primary_Factor" %in% names(out)) {
    pf_num <- suppressWarnings(as.integer(gsub("[^0-9]","",as.character(out$Primary_Factor))))
    pl_num <- suppressWarnings(as.numeric(out$Primary_Loading))
    ord <- order(pf_num, -pl_num, as.character(out$Item), na.last=TRUE)
    out <- out[ord,,drop=FALSE]
    rownames(out) <- NULL
  }
  out
}

qv_master_efa_factor_correlations_ms <- function() {
  z <- QV$efa_primary_factor_correlations
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame(Message="Not applicable or unavailable."))
  r <- abs(suppressWarnings(as.numeric(z$Correlation)))
  z$Interpretation <- ifelse(!is.finite(r),"Not available",
    ifelse(r < .10,"Negligible relationship",
    ifelse(r < .30,"Weak relationship",
    ifelse(r < .50,"Moderate relationship",
    ifelse(r < .70,"Strong relationship",
    ifelse(r < .85,"Very strong relationship","Potential factor-overlap concern"))))))
  z
}

qv_master_efa_factor_mapping_note <- function() {
  if(!qv_is_adaptation()) return("")
  fmap <- QV$efa_factor_domain_map
  if(is.null(fmap)||!is.data.frame(fmap)||!nrow(fmap)||!all(c("Factor","Interpreted_Domain")%in%names(fmap))) return("")
  fmap <- fmap[!is.na(fmap$Factor)&nzchar(trimws(as.character(fmap$Factor)))&!is.na(fmap$Interpreted_Domain)&nzchar(trimws(as.character(fmap$Interpreted_Domain))),,drop=FALSE]
  if(!nrow(fmap)) return("")
  paste(paste0(fmap$Factor," = ",fmap$Interpreted_Domain),collapse="; ")
}

qv_master_efa_selection_narrative <- function() {
  z <- QV$efa_candidate_summary
  k <- suppressWarnings(as.integer(QV$efa_parallel_n))
  if(is.null(z)||!is.data.frame(z)||!nrow(z)||!is.finite(k)) return("Factor retention was based on parallel analysis together with neighboring-solution diagnostics and substantive interpretability.")
  z <- z[z$Converged %in% TRUE,,drop=FALSE]
  if(!nrow(z)) return("Factor retention was based on parallel analysis together with substantive interpretability; neighboring solutions were not all estimable.")
  p <- z[z$Factors==k,,drop=FALSE]
  if(!nrow(p)) return(paste0("Parallel analysis suggested ",k," factors; factor retention remained subject to substantive review because the suggested solution was not available in the candidate comparison."))
  issue_count <- function(r) {
    sum(c(r$Weak_Primary_Loadings_lt_40,r$Cross_Loadings_ge_30,r$Low_Communality_lt_30,r$Factors_with_lt_3_Salient_Items),na.rm=TRUE)
  }
  parts <- c(paste0("Parallel analysis supported the ",k,"-factor solution."))
  lower <- z[z$Factors<k,,drop=FALSE]
  upper <- z[z$Factors>k,,drop=FALSE]
  if(nrow(lower)) {
    r <- lower[which.max(lower$Factors),,drop=FALSE]
    if(issue_count(r)>issue_count(p) || (is.finite(r$RMSEA)&&is.finite(p$RMSEA)&&r$RMSEA>p$RMSEA+.015) || (is.finite(r$TLI)&&is.finite(p$TLI)&&r$TLI<p$TLI-.01))
      parts <- c(parts,paste0("The ",r$Factors,"-factor solution showed poorer fit and/or more simple-structure problems than the retained solution."))
  }
  if(nrow(upper)) {
    r <- upper[which.min(upper$Factors),,drop=FALSE]
    if(issue_count(r)>issue_count(p))
      parts <- c(parts,paste0("Although the ",r$Factors,"-factor solution provided a neighboring fit comparison, it introduced additional structural complexity (for example cross-loadings or an undersized factor) and was not preferred mechanically on fit alone."))
  }
  if(issue_count(p)==0) parts <- c(parts,"The retained solution showed a clean simple structure with no weak primary loading, cross-loading, low-communality or undersized-factor flag under the prespecified review heuristics.")
  paste(parts,collapse=" ")
}

# Extend the master Excel workbook without changing the established core sheets.
qv_write_master_excel_v190 <- qv_write_master_excel
qv_write_master_excel <- function(input_file) {
  out <- qv_write_master_excel_v190(input_file)
  wb <- openxlsx::loadWorkbook(out)
  qv_add_styled_sheet(wb,"14_Cognitive_Pretest_Pilot",if(!is.null(QV$cognitive_pretest_items)&&nrow(QV$cognitive_pretest_items))QV$cognitive_pretest_items else data.frame(Message="Not analysed"),"#2D6A7A")
  qv_add_styled_sheet(wb,"15_EFA_Candidate_Solutions",if(!is.null(QV$efa_candidate_summary)&&nrow(QV$efa_candidate_summary))QV$efa_candidate_summary else data.frame(Message="Not analysed / not applicable"),"#6B5B95")
  qv_add_styled_sheet(wb,"16_EFA_Pattern_Matrix",if(!is.null(QV$efa_primary_loadings)&&nrow(QV$efa_primary_loadings))QV$efa_primary_loadings else data.frame(Message="Not analysed / not applicable"),"#1F6FB2")
  openxlsx::saveWorkbook(wb,out,overwrite=TRUE)
  out
}
