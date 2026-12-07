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
# QuestionnaireValidator - shared utilities
# ==============================================================================

QV <- new.env(parent = emptyenv())



qv_validation_scenario <- function() {
  x <- toupper(trimws(as.character(qv_get_setting("Validation_Scenario", "NEW"))))
  if (!length(x) || is.na(x) || !nzchar(x)) x <- "NEW"
  if (!x %in% c("NEW","ADAPTATION","REVISED_POST_HOC")) x <- "NEW"
  x
}

qv_is_adaptation <- function() identical(qv_validation_scenario(), "ADAPTATION")
qv_is_new_questionnaire <- function() identical(qv_validation_scenario(), "NEW")
qv_is_revised_posthoc <- function() identical(qv_validation_scenario(), "REVISED_POST_HOC")

qv_reset_state <- function() {
  # Release safeguard: remove ALL state from the previous run before initializing
  # the current run. This prevents sequential/regression runs from leaking stale
  # downstream results (e.g., DIF/responsiveness) into a later blocked report.
  old_names <- ls(envir = QV, all.names = TRUE)
  if (length(old_names)) rm(list = old_names, envir = QV)

  QV$issues <- data.frame(
    Severity = character(),
    Module = character(),
    Check = character(),
    Message = character(),
    Recommended_Action = character(),
    Details = character(),
    stringsAsFactors = FALSE
  )

  QV$modules <- data.frame(
    Module = character(),
    Status = character(),
    Reason = character(),
    N_or_Detail = character(),
    stringsAsFactors = FALSE
  )

  QV$item_checks <- data.frame()
  QV$data_checks <- data.frame()
  QV$invalid_values <- data.frame()
  QV$setup <- list()
  QV$setup_table <- data.frame()
  QV$items <- data.frame()
  QV$main_raw <- data.frame()
  QV$main_analysis <- data.frame()
  QV$optional <- list()
  QV$cognitive_pretest_items <- data.frame()
  QV$cognitive_pretest_summary <- data.frame()
  QV$cognitive_pretest_flagged_rows <- data.frame()
  QV$cognitive_pretest_decision <- character()
  QV$main_scored <- data.frame()
  QV$scored_item_names <- character()
  QV$reverse_scoring_log <- data.frame()
  QV$participant_quality <- data.frame()
  QV$item_quality <- data.frame()
  QV$response_distributions <- data.frame()
  QV$data_quality_summary <- data.frame()
  QV$item_analysis_sample <- data.frame()
  QV$item_analysis_sample_label <- character()
  QV$item_statistics <- data.frame()
  QV$item_cor_matrix <- matrix(numeric(), 0, 0)
  QV$item_cor_method <- character()
  QV$item_cor_long <- data.frame()
  QV$redundant_pairs <- data.frame()
  QV$item_recommendations <- data.frame()
  QV$item_analysis_summary <- data.frame()
  QV$factorability_matrix <- matrix(numeric(), 0, 0)
  QV$factorability_raw_matrix <- matrix(numeric(), 0, 0)
  QV$factorability_pearson_matrix <- matrix(numeric(), 0, 0)
  QV$factorability_smoothed_matrix <- matrix(numeric(), 0, 0)
  QV$factorability_kmo_matrix <- character()
  QV$factorability_msa <- data.frame()
  QV$factorability_bartlett <- data.frame()
  QV$factorability_matrix_diagnostics <- data.frame()
  QV$factorability_eigenvalues <- data.frame()
  QV$factorability_high_pairs <- data.frame()
  QV$factorability_summary <- data.frame()
  QV$factorability_decision <- character()
  QV$factorability_blocking_reason <- character()
  QV$efa_analysis_matrix <- matrix(numeric(), 0, 0)
  QV$efa_analysis_matrix_note <- character()
  QV$efa_parallel <- data.frame()
  QV$efa_parallel_n <- NA_integer_
  QV$efa_candidate_summary <- data.frame()
  QV$efa_solutions <- list()
  QV$efa_primary_n <- NA_integer_
  QV$efa_primary_loadings <- data.frame()
  QV$efa_primary_factor_correlations <- data.frame()
  QV$efa_item_diagnostics <- data.frame()
  QV$efa_recommendations <- data.frame()
  QV$efa_summary <- data.frame()
  QV$efa_decision <- character()
  QV$efa_matrix_note <- character()
  QV$item_reduction_scenarios <- data.frame()
  QV$item_reduction_results <- list()
  QV$item_reduction_redundancy_choices <- data.frame()
  QV$item_reduction_item_decisions <- data.frame()
  QV$item_reduction_preferred_scenario <- character()
  QV$item_reduction_preferred_loadings <- data.frame()
  QV$item_reduction_preferred_parallel <- data.frame()
  QV$item_reduction_summary <- data.frame()
  QV$item_reduction_decision <- character()
  QV$auto_split_efa_n <- NA_integer_
  QV$auto_split_cfa_n <- NA_integer_
  QV$auto_split_seed <- NA_integer_
  QV$auto_split_fraction <- NA_real_
  QV$structural_sample_source <- character()
  QV$cfa_sample <- data.frame()
  QV$cfa_sample_label <- character()
  QV$cfa_retained_items <- character()
  QV$cfa_model_syntax <- character()
  QV$cfa_factor_map <- data.frame()
  QV$cfa_category_checks <- data.frame()
  QV$cfa_fit <- NULL
  QV$cfa_fit_summary <- data.frame()
  QV$cfa_refined_fit <- NULL
  QV$cfa_refined_fit_summary <- data.frame()
  QV$cfa_refined_model_syntax <- character()
  QV$cfa_refinement_active_model <- "PRIMARY"
  QV$cfa_posthoc_residual_refinement <- FALSE
  QV$cfa_posthoc_cross_loading_refinement <- FALSE
  QV$cfa_posthoc_model_refinement <- FALSE
  QV$cfa_loadings <- data.frame()
  QV$cfa_factor_correlations <- data.frame()
  QV$cfa_residual_matrix <- matrix(numeric(),0,0)
  QV$cfa_residual_long <- data.frame()
  QV$cfa_modification_indices <- data.frame()
  QV$cfa_modification_indices_reporting <- data.frame()
  QV$cfa_residual_long_reporting <- data.frame()
  QV$cfa_mi_reporting_source <- NA_character_
  QV$cfa_refinement_baseline_fit <- NULL
  QV$cfa_targeted_review <- data.frame()
  QV$cfa_sensitivity_targets <- character()
  QV$cfa_sensitivity_fit <- NULL
  QV$cfa_sensitivity_summary <- data.frame()
  QV$cfa_summary <- data.frame()
  QV$cfa_decision <- character()
  QV$esem_eligible <- FALSE
  QV$esem_eligibility_status <- character()
  QV$esem_eligibility_reason <- character()
  QV$esem_complexity_status <- character()
  QV$esem_fit <- NULL
  QV$esem_fit_summary <- data.frame()
  QV$revised_posthoc_spec <- data.frame()
  QV$revised_posthoc_map <- data.frame()
  QV$targeted_cross_loadings <- data.frame()
  QV$targeted_cross_loadings_valid <- TRUE
  QV$cfa_applied_targeted_cross_loadings <- data.frame()
  QV$cfa_targeted_cross_loading_estimates <- data.frame()
  QV$revised_posthoc_crossloading_stability <- data.frame()
  QV$revised_posthoc_fit_summary <- data.frame()
  QV$revised_posthoc_stability_feasibility <- data.frame()
  QV$revised_posthoc_split_results <- data.frame()
  QV$revised_posthoc_model_stability <- data.frame()
  QV$revised_posthoc_item_stability <- data.frame()
  QV$revised_posthoc_admissibility_summary <- data.frame()
  QV$revised_posthoc_factor_correlation_review <- data.frame()
  QV$revised_posthoc_status <- character()
  QV$structural_review_summary <- data.frame()
  QV$esem_loadings <- data.frame()
  QV$esem_crossloading_signals <- data.frame()
  QV$esem_factor_correlations <- data.frame()
  QV$esem_comparison <- data.frame()
  QV$esem_summary <- data.frame()
  QV$esem_decision <- character()
  QV$esem_model_syntax <- character()
  QV$esem_target_matrix <- matrix(numeric(),0,0)
  QV$esem_target_mask <- matrix(numeric(),0,0)
  QV$esem_estimation_warnings <- character()
  QV$esem_mode <- character()
  QV$esem_target_info <- list()
  QV$esem_primary_retention <- data.frame()
  QV$esem_split_results <- data.frame()
  QV$esem_stability_summary <- data.frame()
  QV$esem_stability_loadings <- data.frame()
  QV$esem_stability_status <- character()
  QV$workflow_scenario <- "NEW"
  QV$adaptation_original_model <- FALSE
  QV$adaptation_original_model_status <- character()
  QV$adaptation_original_scoring_retained <- FALSE
  QV$adaptation_original_domain_map <- data.frame()
  QV$adaptation_original_model_supported <- FALSE
  QV$adaptation_diagnostic_summary <- data.frame()
  QV$adaptation_diagnostic_items <- data.frame()
  QV$adaptation_residual_candidates <- data.frame()
  QV$adaptation_crossloading_candidates <- data.frame()
  QV$adaptation_reassignment_candidates <- data.frame()
  QV$adaptation_structural_issues_summary <- data.frame()
  QV$adaptation_diagnostic_esem_fit <- NULL
  QV$adaptation_diagnostic_esem_fit_summary <- data.frame()
  QV$adaptation_diagnostic_esem_loadings <- data.frame()
  QV$adaptation_diagnostic_esem_status <- character()
  QV$adaptation_diagnostic_esem_reason <- character()
  QV$adaptation_redevelopment_decision <- character()
  QV$adaptation_redevelopment_eligible <- FALSE
  QV$adaptation_redevelopment_authorized <- FALSE
  QV$adaptation_diagnostic_reason <- character()
  QV$final_items <- character()
  QV$final_targeted_excluded <- character()
  QV$final_decision_log <- data.frame()
  QV$final_cfa_fit <- NULL
  QV$final_cfa_model <- list()
  QV$final_cfa_summary <- data.frame()
  QV$higher_order_fit <- NULL
  QV$higher_order_summary <- data.frame()
  QV$higher_order_loadings <- data.frame()
  QV$higher_order_syntax <- character()
  QV$higher_order_reason <- character()
  QV$total_score_status <- character()
  QV$final_score_map <- data.frame()
  QV$final_reliability <- data.frame()
  QV$final_item_if_deleted <- data.frame()
  QV$final_scores <- data.frame()
  QV$final_score_distributions <- data.frame()
  QV$final_scoring_rules <- data.frame()
  QV$final_scoring_summary <- data.frame()
  QV$construct_external <- data.frame()
  QV$construct_ave_cr <- data.frame()
  QV$construct_factor_cor <- matrix(numeric(),0,0)
  QV$construct_htmt_matrix <- matrix(numeric(),0,0)
  QV$construct_htmt <- data.frame()
  QV$construct_fornell_matrix <- matrix(numeric(),0,0)
  QV$construct_fornell <- data.frame()
  QV$construct_summary <- data.frame()
  QV$construct_decision <- character()
  QV$criterion_results <- data.frame()
  QV$criterion_roc_summary <- data.frame()
  QV$criterion_association_summary <- data.frame()
  QV$criterion_thresholds <- data.frame()
  QV$criterion_decision <- character()
  QV$known_groups_descriptives <- data.frame()
  QV$known_groups_results <- data.frame()
  QV$known_groups_decision <- character()
  QV$criterion_known_groups_summary <- data.frame()
  QV$test_retest_scores_long <- data.frame()
  QV$test_retest_scores_wide <- data.frame()
  QV$test_retest_summary <- data.frame()
  QV$test_retest_reliability <- data.frame()
  QV$test_retest_agreement <- data.frame()
  QV$test_retest_item_kappa <- data.frame()
  QV$test_retest_decision <- character()
  QV$mi_category_audit <- data.frame()
  QV$mi_fit_sequence <- data.frame()
  QV$mi_fit_changes <- data.frame()
  QV$mi_separate_group_fit <- data.frame()
  QV$mi_localization <- data.frame()
  QV$mi_summary <- data.frame()
  QV$mi_fits <- list()
  QV$mi_decision <- character()
  QV$mi_binary_mode <- FALSE
  QV$mi_continuous_mode <- FALSE
  QV$dif_continuous_mode <- FALSE
  QV$master_summary <- data.frame()
  QV$master_decisions <- data.frame()
  QV$master_core_metrics <- data.frame()
  QV$master_validity <- data.frame()
  QV$master_output <- NULL
  invisible(TRUE)
}

qv_trim <- function(x) {
  if (is.null(x)) return(NA_character_)
  x <- as.character(x)
  x <- trimws(x)
  x[x == ""] <- NA_character_
  x
}

qv_yes <- function(x) toupper(qv_trim(x)) %in% c("YES", "Y", "TRUE", "1")

qv_value <- function(x) {
  x <- qv_trim(x)
  if (length(x) == 0L || is.na(x[1])) return(NA_character_)
  x[1]
}

qv_num <- function(x) suppressWarnings(as.numeric(qv_value(x)))

qv_log <- function(severity, module, check, message,
                   action = "No action required.", details = "") {
  severity <- toupper(severity)
  allowed <- c("PASS", "REVIEW", "CANNOT ANALYSE", "INFO")
  if (!severity %in% allowed) severity <- "INFO"

  row <- data.frame(
    Severity = severity,
    Module = as.character(module),
    Check = as.character(check),
    Message = as.character(message),
    Recommended_Action = as.character(action),
    Details = as.character(details),
    stringsAsFactors = FALSE
  )
  QV$issues <- rbind(QV$issues, row)
  invisible(row)
}

qv_set_module <- function(module, status, reason, detail = "") {
  row <- data.frame(
    Module = as.character(module),
    Status = as.character(status),
    Reason = as.character(reason),
    N_or_Detail = as.character(detail),
    stringsAsFactors = FALSE
  )
  QV$modules <- QV$modules[QV$modules$Module != module, , drop = FALSE]
  QV$modules <- rbind(QV$modules, row)
  invisible(row)
}

qv_status_icon <- function(x) {
  x <- toupper(x)
  if (x == "PASS") return("[PASS]")
  if (x == "REVIEW") return("[REVIEW]")
  if (x == "CANNOT ANALYSE") return("[CANNOT ANALYSE]")
  "[INFO]"
}

qv_console <- function(severity, text) {
  cat(qv_status_icon(severity), " ", text, "\n", sep = "")
}

qv_has_column <- function(dat, col) {
  !is.na(qv_value(col)) && qv_value(col) %in% names(dat)
}

qv_is_blank_setting <- function(x) {
  y <- qv_value(x)
  is.na(y) || identical(y, "")
}

qv_unique_nonmissing <- function(x) unique(x[!is.na(x) & trimws(as.character(x)) != ""])

qv_safe_numeric <- function(x) suppressWarnings(as.numeric(as.character(x)))

qv_declared_missing_codes <- function() {
  raw <- qv_get_setting("Missing_Codes", "")
  if (is.na(raw) || trimws(raw) == "") return(character())
  codes <- trimws(unlist(strsplit(raw, ";", fixed = TRUE)))
  codes <- codes[codes != "" & tolower(codes) != "blank"]
  unique(tolower(codes))
}

qv_is_declared_missing <- function(x) {
  txt <- trimws(as.character(x))
  base_missing <- is.na(x) | txt == ""
  codes <- qv_declared_missing_codes()
  if (length(codes) == 0L) return(base_missing)
  base_missing | tolower(txt) %in% codes
}


# v1.12.0: per-item missing code from 01_ITEMS ---------------------------
qv_item_missing_values <- function(item) {
  if (is.null(QV$items) || !nrow(QV$items) || !"Missing_Value" %in% names(QV$items)) return(character())
  z <- QV$items[as.character(QV$items$Item) == as.character(item), , drop = FALSE]
  if (!nrow(z)) return(character())
  raw <- qv_value(z$Missing_Value[1])
  if (is.na(raw) || !nzchar(trimws(raw))) return(character())
  vals <- trimws(unlist(strsplit(raw, ";", fixed = TRUE)))
  unique(tolower(vals[nzchar(vals)]))
}

qv_is_item_missing <- function(x, item) {
  txt <- trimws(as.character(x))
  base_missing <- is.na(x) | txt == ""
  codes <- qv_item_missing_values(item)
  if (!length(codes)) return(base_missing)
  base_missing | tolower(txt) %in% codes
}

qv_clean_sheet <- function(dat) {
  dat <- as.data.frame(dat, stringsAsFactors = FALSE)
  names(dat) <- trimws(names(dat))
  dat
}

qv_output_dir <- function(input_file) {
  file.path(dirname(normalizePath(input_file, winslash = "/", mustWork = TRUE)),
            "QUESTIONNAIRE_VALIDATION_OUTPUT")
}

qv_cfa_spec_blocked <- function() {
  any(QV$issues$Severity == "CANNOT ANALYSE" & QV$issues$Module == "CFA specification")
}

qv_core_blocked <- function() {
  any(QV$issues$Severity == "CANNOT ANALYSE" &
        QV$issues$Module %in% c("Workbook", "Setup", "Item metadata", "Main data", "Structural analyses", "CFA specification", "Revised post-hoc model"))
}

qv_blocking_input_status <- function() {
  if (qv_cfa_spec_blocked()) return("CANNOT ANALYSE — INVALID CFA SPECIFICATION")
  if (any(QV$issues$Severity == "CANNOT ANALYSE" & QV$issues$Module == "Revised post-hoc model")) {
    return("CANNOT ANALYSE — INVALID REVISED POST-HOC SPECIFICATION")
  }
  "CANNOT ANALYSE CORE DATA"
}

# v1.7.9: response-type routing helpers --------------------------------------
qv_item_response_types <- function(items = NULL) {
  if (is.null(QV$items) || !nrow(QV$items)) return(character())
  z <- QV$items
  if (!is.null(items)) z <- z[as.character(z$Item) %in% as.character(items), , drop = FALSE]
  toupper(as.character(z$Response_Type))
}

qv_response_mode <- function(items = NULL) {
  tt <- qv_item_response_types(items)
  tt <- tt[!is.na(tt) & nzchar(tt)]
  if (!length(tt)) return("UNKNOWN")
  if (all(tt == "CONTINUOUS")) return("CONTINUOUS")
  if (all(tt == "BINARY")) return("BINARY")
  if (all(tt %in% c("ORDINAL", "BINARY"))) return("ORDINAL")
  "MIXED"
}

qv_all_continuous <- function(items = NULL) identical(qv_response_mode(items), "CONTINUOUS")

# v1.7.12: mixed-indicator safety helpers ------------------------------------
qv_response_type_set <- function(items = NULL) {
  tt <- qv_item_response_types(items)
  sort(unique(tt[!is.na(tt) & nzchar(tt)]))
}

qv_has_continuous_and_categorical <- function(items = NULL) {
  tt <- qv_response_type_set(items)
  ("CONTINUOUS" %in% tt) && any(c("ORDINAL", "BINARY") %in% tt)
}

qv_response_type_description <- function(items = NULL) {
  tt <- qv_response_type_set(items)
  if (!length(tt)) return("unknown response types")
  paste(tolower(tt), collapse = " + ")
}

# ==============================================================================
# v1.7.12 — structural missingness / conditional-item helpers
# ==============================================================================
qv_item_meta_row <- function(item) {
  if (is.null(QV$items) || !nrow(QV$items)) return(data.frame())
  QV$items[as.character(QV$items$Item) == item, , drop = FALSE][1, , drop = FALSE]
}

qv_item_eligibility_spec <- function(item) {
  m <- qv_item_meta_row(item)
  if (!nrow(m)) return(list(conditional=FALSE, variable=NA_character_, value=NA_character_))
  ev <- if ("Eligibility_Variable" %in% names(m)) qv_value(m$Eligibility_Variable[1]) else NA_character_
  vv <- if ("Eligible_Value" %in% names(m)) qv_value(m$Eligible_Value[1]) else NA_character_
  conditional <- !is.na(ev) && nzchar(ev) && !is.na(vv) && nzchar(vv)
  list(conditional=conditional, variable=ev, value=vv)
}

qv_item_applicable_mask <- function(item, dat, missing_variable_action = c("none","all")) {
  missing_variable_action <- match.arg(missing_variable_action)
  sp <- qv_item_eligibility_spec(item)
  if (!isTRUE(sp$conditional)) return(rep(TRUE, nrow(dat)))
  if (!sp$variable %in% names(dat)) {
    return(if (missing_variable_action == "all") rep(TRUE, nrow(dat)) else rep(FALSE, nrow(dat)))
  }
  x <- trimws(as.character(dat[[sp$variable]]))
  target <- trimws(as.character(sp$value))
  !is.na(x) & x == target
}

qv_has_conditional_items <- function(items = NULL) {
  if (is.null(items)) items <- as.character(QV$items$Item[toupper(as.character(QV$items$Include)) == "YES"])
  if (!length(items)) return(FALSE)
  any(vapply(items, function(it) isTRUE(qv_item_eligibility_spec(it)$conditional), logical(1)))
}

qv_conditional_items <- function(items = NULL) {
  if (is.null(items)) items <- as.character(QV$items$Item[toupper(as.character(QV$items$Include)) == "YES"])
  items[vapply(items, function(it) isTRUE(qv_item_eligibility_spec(it)$conditional), logical(1))]
}

qv_joint_eligibility_mask <- function(items, dat) {
  if (!length(items) || !nrow(dat)) return(rep(FALSE, nrow(dat)))
  masks <- lapply(items, function(it) qv_item_applicable_mask(it, dat, "none"))
  Reduce(`&`, masks)
}

qv_any_item_applicable_mask <- function(items, dat) {
  if (!length(items) || !nrow(dat)) return(rep(FALSE, nrow(dat)))
  masks <- lapply(items, function(it) qv_item_applicable_mask(it, dat, "none"))
  Reduce(`|`, masks)
}

qv_score_items_with_eligibility <- function(dat, items, method="MEAN", min_prop=.80, scored_suffix=TRUE) {
  n <- nrow(dat)
  if (!n || !length(items)) return(list(score=numeric(), n_valid=integer(), n_applicable=integer(), required=integer(), eligible=logical()))
  vals <- matrix(NA_real_, nrow=n, ncol=length(items), dimnames=list(NULL, items))
  app <- matrix(FALSE, nrow=n, ncol=length(items), dimnames=list(NULL, items))
  for (j in seq_along(items)) {
    it <- items[j]
    col <- if (scored_suffix) paste0(it,"__SCORED") else it
    if (col %in% names(dat)) vals[,j] <- qv_safe_numeric(dat[[col]])
    app[,j] <- qv_item_applicable_mask(it, dat, "none")
    vals[!app[,j],j] <- NA_real_
  }
  n_app <- rowSums(app)
  n_valid <- rowSums(app & is.finite(vals))
  required <- ifelse(n_app > 0L, pmax(1L, ceiling(n_app * min_prop)), 0L)
  ok <- n_app > 0L & n_valid >= required
  score <- rep(NA_real_, n)
  if (any(ok)) {
    m <- rowMeans(vals[ok,,drop=FALSE], na.rm=TRUE)
    if (toupper(method) == "SUM") m <- m * n_app[ok]
    score[ok] <- m
  }
  list(score=score, n_valid=n_valid, n_applicable=n_app, required=required, eligible=n_app>0L)
}
