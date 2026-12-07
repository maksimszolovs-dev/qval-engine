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
# QuestionnaireValidator - main participant data validation
# QVal v1.12.0: Input Architecture v2.2
# ==============================================================================


qv_allowed_questionnaire_scores_for_input <- function() {
  if (qv_is_revised_posthoc() && !is.null(QV$revised_posthoc_map) && is.data.frame(QV$revised_posthoc_map) && nrow(QV$revised_posthoc_map)) {
    fac <- unique(trimws(as.character(QV$revised_posthoc_map$Revised_Factor)))
    return(c("Total score", fac[nzchar(fac)]))
  }
  item_domains <- unique(trimws(as.character(QV$items$Domain)))
  c("Total score", item_domains[nzchar(item_domains)])
}

qv_validate_main_data <- function() {
  dat <- QV$main_raw
  if (is.null(dat) || !nrow(dat)) {
    qv_log("CANNOT ANALYSE", "Main data", "Participant rows",
           "02_MAIN_DATA contains no participant rows.",
           "Paste one participant per row into 02_MAIN_DATA.")
    return(FALSE)
  }

  id_col <- "ID"
  if (!id_col %in% names(dat)) {
    qv_log("CANNOT ANALYSE", "Main data", "ID variable",
           "The required ID column was not found in 02_MAIN_DATA.",
           "Keep the first column named ID.")
    return(FALSE)
  }

  ids <- qv_trim(dat[[id_col]])
  n_missing_id <- sum(is.na(ids) | !nzchar(ids))
  n_dup_id <- sum(duplicated(ids[!is.na(ids) & nzchar(ids)]))

  if (n_missing_id) {
    qv_log("CANNOT ANALYSE", "Main data", "Missing participant IDs",
           paste0(n_missing_id, " row(s) have a missing participant ID."),
           "Assign a unique ID to every participant.")
  } else qv_log("PASS", "Main data", "Missing participant IDs", "No participant IDs are missing.")

  if (n_dup_id) {
    qv_log("CANNOT ANALYSE", "Main data", "Duplicate participant IDs",
           paste0(n_dup_id, " duplicate participant ID occurrence(s) were detected."),
           "02_MAIN_DATA must contain exactly one row per participant.")
  } else qv_log("PASS", "Main data", "Unique participant IDs", paste0(nrow(dat), " participant rows were identified."))

  included <- QV$items[QV$items$Include == "YES" & !is.na(QV$items$Item), , drop = FALSE]
  item_names <- as.character(included$Item)
  missing_cols <- setdiff(item_names, names(dat))
  extra_cols <- setdiff(names(dat), c("ID", item_names))

  if (length(missing_cols)) {
    qv_log("CANNOT ANALYSE", "Main data", "Questionnaire item columns",
           paste0(length(missing_cols), " included item column(s) are missing from 02_MAIN_DATA."),
           "Add the missing item columns or set Include = NO in 01_ITEMS.",
           paste(missing_cols, collapse = ", "))
    return(FALSE)
  } else qv_log("PASS", "Main data", "Questionnaire item columns", paste0("All ", length(item_names), " included item columns are present."))

  if (length(extra_cols)) {
    qv_log("REVIEW", "Main data", "Role-specific variables in 02_MAIN_DATA",
           paste0("02_MAIN_DATA contains non-item column(s): ", paste(extra_cols, collapse = ", "), "."),
           "Input Architecture v2.2 keeps 02_MAIN_DATA limited to ID + questionnaire items. Move role-specific variables to their dedicated sheets.")
  } else {
    qv_log("PASS", "Main data", "Main-data scope", "02_MAIN_DATA contains only ID and questionnaire items.")
  }

  analysis <- dat
  item_checks <- vector("list", length(item_names))
  invalid_details <- list()

  for (i in seq_along(item_names)) {
    item <- item_names[i]
    meta <- included[included$Item == item, , drop = FALSE][1, ]
    raw <- dat[[item]]
    num <- qv_safe_numeric(raw)

    declared_missing <- qv_is_item_missing(raw, item)
    num[declared_missing] <- NA_real_
    nonblank_raw <- !declared_missing

    nonnumeric <- nonblank_raw & is.na(num)
    minv <- meta$Min_Value_num
    maxv <- meta$Max_Value_num
    out_range <- !is.na(num) & (num < minv | num > maxv)
    invalid <- nonnumeric | out_range

    if (any(invalid)) {
      idx <- which(invalid)
      invalid_details[[length(invalid_details) + 1L]] <- data.frame(
        Row = idx + 5L,
        ID = as.character(dat[[id_col]][idx]),
        Item = item,
        Original_Value = as.character(raw[idx]),
        Reason = ifelse(nonnumeric[idx], "Non-numeric response", "Outside declared range"),
        stringsAsFactors = FALSE
      )
      num[invalid] <- NA_real_
    }

    analysis[[item]] <- num
    valid <- num[!is.na(num)]
    n_valid <- length(valid)
    n_missing <- sum(is.na(num))
    missing_pct <- 100 * n_missing / length(num)
    distinct <- length(unique(valid))
    zero_var <- distinct <= 1L

    sparse <- FALSE
    min_cat_n <- NA_integer_
    if (toupper(meta$Response_Type) %in% c("ORDINAL", "BINARY") && n_valid > 0L) {
      tab <- table(valid)
      min_cat_n <- min(tab)
      sparse <- any(tab < 5L)
    }

    item_checks[[i]] <- data.frame(
      Item = item,
      Domain = as.character(meta$Domain),
      Eligibility_Variable = NA_character_,
      Eligible_Value = NA_character_,
      N_Eligible = nrow(dat),
      N_Structural_Not_Applicable = 0L,
      Structural_Not_Applicable_Percent_All = 0,
      N_Valid = n_valid,
      N_Missing = n_missing,
      Missing_Percent = round(missing_pct, 2),
      Distinct_Observed_Values = distinct,
      Minimum_Category_N = min_cat_n,
      Sparse_Category_lt5 = sparse,
      Zero_Variance = zero_var,
      Invalid_Responses_Corrected_in_Analysis_Copy = sum(invalid),
      stringsAsFactors = FALSE
    )
  }

  QV$item_checks <- do.call(rbind, item_checks)
  QV$main_analysis <- analysis
  QV$invalid_values <- if (length(invalid_details)) do.call(rbind, invalid_details) else data.frame()
  QV$conditional_items <- character()
  QV$conditional_measurement_design <- FALSE
  QV$structural_missingness_summary <- data.frame()
  QV$structural_inconsistencies <- data.frame()

  n_invalid <- nrow(QV$invalid_values)
  if (n_invalid) {
    # dev15 release gate: an undeclared/non-numeric or out-of-range response is
    # invalid source coding, not ordinary missingness. Keep the raw workbook
    # untouched and retain an NA-marked analysis copy only for diagnostics, but
    # block psychometric analysis until the source value is corrected or an
    # appropriate Missing_Value is explicitly declared in 01_ITEMS.
    qv_log("CANNOT ANALYSE", "Main data", "Invalid item responses",
           paste0(n_invalid, " invalid raw item response(s) were detected (non-numeric and/or outside the declared item range)."),
           "Correct the source response, correct Min_Value/Max_Value if the metadata are wrong, or explicitly declare the intended missing code in 01_ITEMS. QVal will not reinterpret invalid coding as ordinary missing data.",
           paste0("Affected rows/items are listed in the invalid-response diagnostics; first detected: row ",
                  QV$invalid_values$Row[1], ", ID=", QV$invalid_values$ID[1],
                  ", item=", QV$invalid_values$Item[1], ", value=",
                  QV$invalid_values$Original_Value[1], ", reason=",
                  QV$invalid_values$Reason[1], "."))
  } else qv_log("PASS", "Main data", "Invalid item responses", "No non-numeric or out-of-range item responses were detected.")

  high_missing <- QV$item_checks$Item[QV$item_checks$Missing_Percent > 10]
  if (length(high_missing)) {
    qv_log("REVIEW", "Data quality", "Item missingness",
           paste0(length(high_missing), " item(s) have >10% missing responses."),
           "Investigate missingness before modelling.", paste(high_missing, collapse = ", "))
  } else qv_log("PASS", "Data quality", "Item missingness", "No included item exceeds 10% missing responses.")

  zero_items <- QV$item_checks$Item[QV$item_checks$Zero_Variance]
  if (length(zero_items)) {
    qv_log("CANNOT ANALYSE", "Structural analyses", "Zero-variance items",
           paste0(length(zero_items), " included item(s) have fewer than two observed values."),
           "Review these items before EFA/CFA.", paste(zero_items, collapse = ", "))
  } else qv_log("PASS", "Data quality", "Item variability", "All included items have at least two observed values.")

  sparse_items <- QV$item_checks$Item[QV$item_checks$Sparse_Category_lt5]
  if (length(sparse_items)) {
    qv_log("REVIEW", "Data quality", "Sparse ordinal/binary categories",
           paste0(length(sparse_items), " item(s) contain an observed category with fewer than 5 responses."),
           "Do not collapse categories automatically. Inspect distributions before structural modelling.", paste(sparse_items, collapse = ", "))
  } else qv_log("PASS", "Data quality", "Sparse ordinal/binary categories", "No included ordinal/binary item has an observed category with fewer than 5 responses.")

  QV$data_checks <- data.frame(
    Metric = c("Participant rows", "Included questionnaire items", "Missing IDs", "Duplicate IDs", "Invalid raw item responses"),
    Value = c(nrow(dat), length(item_names), n_missing_id, n_dup_id, n_invalid),
    stringsAsFactors = FALSE
  )

  qv_validate_analysis_subsets()
  qv_validate_v22_role_sheets()
  TRUE
}

qv_validate_analysis_subsets <- function() {
  n <- nrow(QV$main_raw)

  # v1.12.1-dev01: ADAPTATION is a full-sample confirmatory workflow.
  # Split settings and 03_EFA_CFA_SAMPLES are intentionally ignored.
  if (qv_is_adaptation()) {
    QV$setup$Analysis_Sample_Variable <- NA_character_
    QV$prespecified_efa_n <- NA_integer_
    QV$prespecified_cfa_n <- NA_integer_
    QV$auto_split_efa_n <- NA_integer_
    QV$auto_split_cfa_n <- NA_integer_
    QV$structural_sample_source <- "ADAPTATION_FULL_SAMPLE"
    qv_set_module("EFA", "SKIPPED",
                  "ADAPTATION evaluates the established structure with CFA; EFA is not part of this run.",
                  "Run a separate NEW analysis if exploratory redevelopment is later justified.")
    qv_set_module("CFA", if (n >= 50L) "AVAILABLE" else "REVIEW",
                  "ADAPTATION full-sample original-model CFA.", paste0("n=", n))
    qv_log("PASS", "Structural analyses", "ADAPTATION structural sample",
           paste0("ADAPTATION will use the full main sample for the prespecified original-model CFA (n=", n, "). EFA/CFA split settings and 03_EFA_CFA_SAMPLES were not used."))
    return(invisible(TRUE))
  }

  plan <- toupper(qv_get_setting("EFA_CFA_Sample_Plan", "AUTO_SPLIT"))

  if (plan == "PRESPECIFIED") {
    sp <- QV$input_v22$structural_samples
    if (is.null(sp) || !nrow(sp) || !all(c("ID", "Structural_Sample") %in% names(sp))) {
      qv_log("CANNOT ANALYSE", "Structural analyses", "Prespecified EFA/CFA samples",
             "PRESPECIFIED was selected, but 03_EFA_CFA_SAMPLES is empty or invalid.",
             "Provide ID and Structural_Sample (EFA/CFA) for each participant, or choose AUTO_SPLIT in 00_SETUP.")
      return(invisible(FALSE))
    }

    sp$ID <- qv_trim(sp$ID)
    sp$Structural_Sample <- toupper(qv_trim(sp$Structural_Sample))
    bad <- !sp$Structural_Sample %in% c("EFA", "CFA")
    if (any(bad, na.rm = TRUE)) {
      qv_log("CANNOT ANALYSE", "Structural analyses", "Structural_Sample values",
             "03_EFA_CFA_SAMPLES contains values other than EFA or CFA.",
             "Use the dropdown list only.")
      return(invisible(FALSE))
    }

    main_ids <- as.character(QV$main_raw$ID)
    if (anyDuplicated(sp$ID)) {
      qv_log("CANNOT ANALYSE", "Structural analyses", "Duplicate split IDs",
             "03_EFA_CFA_SAMPLES contains duplicate participant IDs.",
             "Keep one split label per participant.")
      return(invisible(FALSE))
    }
    missing_split <- setdiff(main_ids, sp$ID)
    extra_split <- setdiff(sp$ID, main_ids)
    if (length(missing_split) || length(extra_split)) {
      qv_log("CANNOT ANALYSE", "Structural analyses", "Split ID linkage",
             "03_EFA_CFA_SAMPLES does not match the IDs in 02_MAIN_DATA.",
             "Use the same participant IDs in both sheets.",
             paste0("Missing labels: ", length(missing_split), "; unmatched split IDs: ", length(extra_split)))
      return(invisible(FALSE))
    }

    idx <- match(main_ids, sp$ID)
    QV$main_raw$`__Structural_Sample` <- sp$Structural_Sample[idx]
    QV$main_analysis$`__Structural_Sample` <- sp$Structural_Sample[idx]
    QV$setup$Analysis_Sample_Variable <- "__Structural_Sample"
    QV$setup$EFA_Label <- "EFA"
    QV$setup$CFA_Label <- "CFA"
    QV$structural_sample_source <- "PRESPECIFIED"

    n_efa <- sum(sp$Structural_Sample == "EFA", na.rm = TRUE)
    n_cfa <- sum(sp$Structural_Sample == "CFA", na.rm = TRUE)
    QV$prespecified_efa_n <- n_efa
    QV$prespecified_cfa_n <- n_cfa

    qv_set_module("EFA", if (qv_is_adaptation()) "SKIPPED" else if (n_efa >= 100) "AVAILABLE" else "REVIEW",
                  if (qv_is_adaptation()) "ADAPTATION confirm-first workflow." else "Prespecified EFA subset found.", paste0("n=", n_efa))
    qv_set_module("CFA", if (n_cfa >= 100) "AVAILABLE" else "REVIEW", "Prespecified CFA subset found.", paste0("n=", n_cfa))
    qv_log("PASS", "Structural analyses", "EFA/CFA sample labels",
           paste0("Prespecified samples linked by ID: EFA n=", n_efa, "; CFA n=", n_cfa, "."))
  } else {
    # v1.12.0: AUTO_SPLIT must create the structural labels here rather
    # than merely recording that a split was requested. Downstream exploratory
    # modules and CFA both consume the same hidden internal label so the CFA
    # subset remains untouched during development.
    split <- suppressWarnings(as.numeric(qv_get_setting("EFA_Split_Fraction", "0.50")))
    seed <- suppressWarnings(as.integer(qv_get_setting("Random_Seed", "2026")))
    if (!is.finite(split) || split < 0 || split > 1) split <- 0.50
    if (!is.finite(seed)) seed <- 2026L

    n_efa <- as.integer(round(n * split))
    n_efa <- max(0L, min(n, n_efa))
    n_cfa <- as.integer(n - n_efa)

    set.seed(seed)
    efa_idx <- sort(sample.int(n, size = n_efa, replace = FALSE))
    labels <- rep("CFA", n)
    labels[efa_idx] <- "EFA"

    QV$main_raw$`__Structural_Sample` <- labels
    QV$main_analysis$`__Structural_Sample` <- labels
    QV$setup$Analysis_Sample_Variable <- "__Structural_Sample"
    QV$setup$EFA_Label <- "EFA"
    QV$setup$CFA_Label <- "CFA"
    QV$prespecified_efa_n <- NA_integer_
    QV$prespecified_cfa_n <- NA_integer_
    QV$auto_split_efa_n <- n_efa
    QV$auto_split_cfa_n <- n_cfa
    QV$auto_split_seed <- seed
    QV$auto_split_fraction <- split
    QV$structural_sample_source <- "AUTO_SPLIT"

    efa_status <- if (qv_is_adaptation()) "SKIPPED" else if (n_efa >= 50L) "AVAILABLE" else "REVIEW"
    cfa_status <- if (n_cfa >= 50L) "AVAILABLE" else "REVIEW"
    qv_set_module("EFA", efa_status,
                  if (qv_is_adaptation()) "ADAPTATION confirm-first workflow." else "AUTO_SPLIT created a reproducible development/EFA subset.",
                  paste0("AUTO_SPLIT EFA n=", n_efa, "; seed=", seed))
    qv_set_module("CFA", cfa_status,
                  "AUTO_SPLIT created a reproducible independent CFA subset.",
                  paste0("AUTO_SPLIT CFA n=", n_cfa, "; seed=", seed))
    qv_log("PASS", "Structural analyses", "EFA/CFA sample plan",
           paste0("AUTO_SPLIT created reproducible internal labels: EFA n=", n_efa,
                  "; CFA n=", n_cfa, "; EFA fraction=", sprintf("%.2f", split),
                  "; seed=", seed, "."))
  }
  invisible(TRUE)
}

qv_validate_id_linked_sheet <- function(dat, sheet_name, required_vars = character()) {
  if (is.null(dat) || !is.data.frame(dat) || !nrow(dat)) return(list(ok = FALSE, reason = "empty"))
  if (!"ID" %in% names(dat)) return(list(ok = FALSE, reason = "ID column missing"))
  if (anyDuplicated(qv_trim(dat$ID))) return(list(ok = FALSE, reason = "duplicate IDs"))
  miss <- setdiff(required_vars, names(dat))
  if (length(miss)) return(list(ok = FALSE, reason = paste0("missing columns: ", paste(miss, collapse = ", "))))
  main_ids <- as.character(QV$main_raw$ID)
  extra <- setdiff(as.character(dat$ID), main_ids)
  if (length(extra)) return(list(ok = FALSE, reason = paste0(length(extra), " ID(s) not found in 02_MAIN_DATA")))
  list(ok = TRUE, reason = "")
}

qv_validate_v22_role_sheets <- function() {
  x <- QV$input_v22

  # Construct validity ---------------------------------------------------------
  if (is.null(x$construct_plan) || !nrow(x$construct_plan)) {
    qv_set_module("Convergent validity", "SKIPPED", "04A_CONSTRUCT_HYPOTHESES is empty.", "")
    qv_set_module("Discriminant validity", "SKIPPED", "04A_CONSTRUCT_HYPOTHESES is empty.", "")
  } else {
    chk <- qv_validate_id_linked_sheet(x$construct_data, "04_CONSTRUCT_VALIDITY_DATA")
    req <- c("Questionnaire_Score", "External_Variable", "Validity_Type", "Expected_Direction", "Magnitude_Threshold")
    miss_plan <- setdiff(req, names(x$construct_plan))
    if (!chk$ok || length(miss_plan)) {
      qv_set_module("Convergent validity", "REVIEW", "Construct-validity input is incomplete.", if (!chk$ok) chk$reason else paste(miss_plan, collapse = ", "))
      qv_set_module("Discriminant validity", "REVIEW", "Construct-validity input is incomplete.", if (!chk$ok) chk$reason else paste(miss_plan, collapse = ", "))
    } else {
      plan <- x$construct_plan
      vt <- toupper(trimws(as.character(plan$Validity_Type)))
      ed <- toupper(trimws(as.character(plan$Expected_Direction)))
      th <- suppressWarnings(as.numeric(plan$Magnitude_Threshold))
      external_vars <- setdiff(names(x$construct_data), "ID")
      plan_ext <- trimws(as.character(plan$External_Variable))
      allowed_scores <- qv_allowed_questionnaire_scores_for_input()
      plan_scores <- trimws(as.character(plan$Questionnaire_Score))

      problems <- character()
      if (any(!vt %in% c("CONVERGENT","DISCRIMINANT"))) problems <- c(problems, "Validity_Type must be Convergent or Discriminant")
      if (any(!ed %in% c("POSITIVE","NEGATIVE","ANY"))) problems <- c(problems, "Expected_Direction must be Positive, Negative, or Any")
      if (any(!is.finite(th) | th < 0 | th > 1)) problems <- c(problems, "Magnitude_Threshold must be numeric and between 0 and 1")
      if (any(!plan_ext %in% external_vars)) problems <- c(problems, "One or more External_Variable values are not columns in 04_CONSTRUCT_VALIDITY_DATA")
      if (any(!tolower(plan_scores) %in% tolower(allowed_scores))) problems <- c(problems, "Questionnaire_Score must match Total score or an available domain/factor score for the active scenario")
      dup_key <- paste(tolower(plan_scores), tolower(plan_ext), vt, sep="|")
      if (anyDuplicated(dup_key)) problems <- c(problems, "Duplicate construct-validity hypothesis rows detected")

      if (length(problems)) {
        why <- paste(unique(problems), collapse="; ")
        qv_set_module("Convergent validity", "REVIEW", "Construct-validity plan requires correction.", why)
        qv_set_module("Discriminant validity", "REVIEW", "Construct-validity plan requires correction.", why)
      } else {
        qv_set_module("Convergent validity", if (any(vt == "CONVERGENT")) "AVAILABLE" else "SKIPPED", "v2.2 construct hypotheses parsed and cross-checked against data/domain names.", paste0(sum(vt == "CONVERGENT"), " hypothesis rows"))
        qv_set_module("Discriminant validity", if (any(vt == "DISCRIMINANT")) "AVAILABLE" else "SKIPPED", "v2.2 construct hypotheses parsed and cross-checked against data/domain names.", paste0(sum(vt == "DISCRIMINANT"), " hypothesis rows"))
      }
    }
  }

  # Criterion validity ---------------------------------------------------------
  if (is.null(x$criterion_plan) || !nrow(x$criterion_plan)) {
    qv_set_module("Criterion validity", "SKIPPED", "05A_CRITERION_PLAN is empty.", "")
  } else {
    chk <- qv_validate_id_linked_sheet(x$criterion_data, "05_CRITERION_VALIDITY_DATA")
    req <- c("Questionnaire_Score", "Criterion_Variable", "Criterion_Type", "Expected_Direction")
    miss_plan <- setdiff(req, names(x$criterion_plan))
    allowed <- c("BINARY", "ORDINAL", "CONTINUOUS")
    types <- if ("Criterion_Type" %in% names(x$criterion_plan)) toupper(trimws(as.character(x$criterion_plan$Criterion_Type))) else character()
    dirs <- if ("Expected_Direction" %in% names(x$criterion_plan)) toupper(trimws(as.character(x$criterion_plan$Expected_Direction))) else character()
    crit_vars <- if ("Criterion_Variable" %in% names(x$criterion_plan)) trimws(as.character(x$criterion_plan$Criterion_Variable)) else character()
    allowed_scores <- qv_allowed_questionnaire_scores_for_input()
    plan_scores <- if ("Questionnaire_Score" %in% names(x$criterion_plan)) trimws(as.character(x$criterion_plan$Questionnaire_Score)) else character()
    external_vars <- if (!is.null(x$criterion_data) && is.data.frame(x$criterion_data)) setdiff(names(x$criterion_data), "ID") else character()
    problems <- character()
    if (!chk$ok) problems <- c(problems, chk$reason)
    if (length(miss_plan)) problems <- c(problems, paste0("Missing plan columns: ", paste(miss_plan,collapse=", ")))
    if (length(types) && any(!types %in% allowed)) problems <- c(problems, "Criterion_Type must be Binary, Ordinal, or Continuous")
    if (length(dirs) && any(!dirs %in% c("POSITIVE","NEGATIVE","NOT PRESPECIFIED"))) problems <- c(problems, "Expected_Direction must be Positive, Negative, or Not prespecified")
    if (length(crit_vars) && any(!crit_vars %in% external_vars)) problems <- c(problems, "One or more Criterion_Variable values are not columns in 05_CRITERION_VALIDITY_DATA")
    if (length(plan_scores) && any(!tolower(plan_scores) %in% tolower(allowed_scores))) problems <- c(problems, "Questionnaire_Score must match Total score or an available domain/factor score for the active scenario")
    if (length(plan_scores) && anyDuplicated(paste(tolower(plan_scores),tolower(crit_vars),sep="|"))) problems <- c(problems, "Duplicate criterion-validity plan rows detected")
    if (length(problems)) qv_set_module("Criterion validity", "REVIEW", "Criterion-validity input requires correction.", paste(unique(problems),collapse="; "))
    else qv_set_module("Criterion validity", "AVAILABLE", "v2.2 criterion plan parsed and cross-checked against data/domain names.", paste0(nrow(x$criterion_plan), " hypothesis rows"))
  }

  # Known-groups validity ------------------------------------------------------
  if (is.null(x$known_groups_plan) || !nrow(x$known_groups_plan)) {
    qv_set_module("Known-groups validity", "SKIPPED", "06A_KNOWN_GROUPS_PLAN is empty.", "")
  } else {
    chk <- qv_validate_id_linked_sheet(x$known_groups_data, "06_KNOWN_GROUPS_DATA")
    req <- c("Questionnaire_Score", "Group_Variable", "Group_Type", "Expected_Pattern")
    miss_plan <- setdiff(req, names(x$known_groups_plan))
    allowed <- c("BINARY", "NOMINAL", "ORDINAL")
    types <- if ("Group_Type" %in% names(x$known_groups_plan)) toupper(trimws(as.character(x$known_groups_plan$Group_Type))) else character()
    plan_scores <- if ("Questionnaire_Score" %in% names(x$known_groups_plan)) trimws(as.character(x$known_groups_plan$Questionnaire_Score)) else character()
    group_vars <- if ("Group_Variable" %in% names(x$known_groups_plan)) trimws(as.character(x$known_groups_plan$Group_Variable)) else character()
    available_group_vars <- if (!is.null(x$known_groups_data) && is.data.frame(x$known_groups_data)) setdiff(names(x$known_groups_data), "ID") else character()
    allowed_scores <- qv_allowed_questionnaire_scores_for_input()
    problems <- character()
    if (!chk$ok) problems <- c(problems, chk$reason)
    if (length(miss_plan)) problems <- c(problems, paste0("Missing plan columns: ", paste(miss_plan, collapse=", ")))
    if (length(types) && any(!types %in% allowed)) problems <- c(problems, "Group_Type must be Binary, Nominal, or Ordinal")
    if (length(plan_scores) && any(!tolower(plan_scores) %in% tolower(allowed_scores))) problems <- c(problems, "Questionnaire_Score must match Total score or an available domain/factor score for the active scenario")
    if (length(group_vars) && any(!group_vars %in% available_group_vars)) problems <- c(problems, "One or more Group_Variable values are not columns in 06_KNOWN_GROUPS_DATA")
    if (length(plan_scores) && anyDuplicated(paste(tolower(plan_scores),tolower(group_vars),sep="|"))) problems <- c(problems, "Duplicate known-groups plan rows detected")
    if (length(problems)) {
      qv_set_module("Known-groups validity", "REVIEW", "Known-groups input requires correction.", paste(unique(problems),collapse="; "))
    } else qv_set_module("Known-groups validity", "AVAILABLE", "Known-groups plan parsed and cross-checked against active score/data names.", paste0(nrow(x$known_groups_plan), " hypothesis rows"))
  }

  # Measurement invariance / DIF ----------------------------------------------
  if (is.null(x$group_equivalence_plan) || !nrow(x$group_equivalence_plan)) {
    qv_set_module("Measurement invariance", "SKIPPED", "07A_GROUP_EQUIVALENCE_PLAN is empty.", "")
    qv_set_module("DIF", "SKIPPED", "07A_GROUP_EQUIVALENCE_PLAN is empty.", "")
  } else {
    chk <- qv_validate_id_linked_sheet(x$group_equivalence_data, "07_GROUP_EQUIVALENCE_DATA")
    req <- c("Grouping_Variable", "Measurement_Invariance", "DIF")
    miss_plan <- setdiff(req, names(x$group_equivalence_plan))
    problems <- character()
    if (!chk$ok) problems <- c(problems, chk$reason)
    if (length(miss_plan)) problems <- c(problems, paste0("Missing plan column(s): ", paste(miss_plan, collapse = ", ")))

    if (!length(miss_plan)) {
      plan <- x$group_equivalence_plan
      vars <- trimws(as.character(plan$Grouping_Variable))
      mi_raw <- toupper(trimws(as.character(plan$Measurement_Invariance)))
      dif_raw <- toupper(trimws(as.character(plan$DIF)))
      if (any(!mi_raw %in% c("YES", "NO"))) problems <- c(problems, "Measurement_Invariance must be YES or NO")
      if (any(!dif_raw %in% c("YES", "NO"))) problems <- c(problems, "DIF must be YES or NO")
      if (any(!nzchar(vars))) problems <- c(problems, "Grouping_Variable cannot be blank")
      if (anyDuplicated(tolower(vars))) problems <- c(problems, "Duplicate Grouping_Variable rows detected")

      data_vars <- if (!is.null(x$group_equivalence_data) && is.data.frame(x$group_equivalence_data)) setdiff(names(x$group_equivalence_data), "ID") else character()
      missing_vars <- setdiff(vars, data_vars)
      if (length(missing_vars)) problems <- c(problems, paste0("Grouping variable(s) not found in 07_GROUP_EQUIVALENCE_DATA: ", paste(missing_vars, collapse = ", ")))

      # Group-equivalence variables must be categorical. Numeric coding such as
      # 0/1 or 1/2/3 is allowed; a participant-level continuous variable is not.
      if (!is.null(x$group_equivalence_data) && is.data.frame(x$group_equivalence_data)) {
        for (v in intersect(vars, data_vars)) {
          z <- x$group_equivalence_data[[v]]
          z <- z[!is.na(z) & trimws(as.character(z)) != ""]
          ng <- length(unique(as.character(z)))
          if (ng < 2L) problems <- c(problems, paste0(v, " has fewer than two observed groups"))
          # Conservative input guard for the core teaching workflow. This does
          # not require string labels: ordinal/nominal groups may be coded 1,2,3...
          if (length(z) >= 20L && ng > max(10L, floor(length(z) / 5L))) {
            problems <- c(problems, paste0(v, " appears continuous or excessively granular (", ng, " observed values); create a substantively defined categorical grouping variable before invariance/DIF"))
          }
        }
      }
    }

    if (length(problems)) {
      qv_set_module("Measurement invariance", "REVIEW", "Group-equivalence input requires correction.", paste(unique(problems), collapse = "; "))
      qv_set_module("DIF", "REVIEW", "Group-equivalence input requires correction.", paste(unique(problems), collapse = "; "))
    } else {
      mi <- toupper(trimws(as.character(x$group_equivalence_plan$Measurement_Invariance))) == "YES"
      dif <- toupper(trimws(as.character(x$group_equivalence_plan$DIF))) == "YES"
      qv_set_module("Measurement invariance", if (any(mi)) "AVAILABLE" else "SKIPPED", "v2.2 group-equivalence plan parsed; only rows marked Measurement_Invariance=YES will be analysed.", paste0(sum(mi), " grouping variable(s)"))
      qv_set_module("DIF", if (any(dif)) "AVAILABLE" else "SKIPPED", "v2.2 group-equivalence plan parsed; only rows marked DIF=YES will be analysed.", paste0(sum(dif), " grouping variable(s)"))
    }
  }

  qv_set_module("Data quality", "AVAILABLE", "Core participant and item data available.", paste0("n=", nrow(QV$main_raw)))
  qv_set_module("Item analysis", "AVAILABLE", "Core participant and item data available.", paste0("items=", nrow(QV$item_checks)))
  if (qv_is_adaptation()) qv_set_module("Factorability", "SKIPPED", "ADAPTATION confirm-first workflow.", "")
  else qv_set_module("Factorability", "AVAILABLE", "Core item data available; exact suitability will be tested later.", "")
  qv_set_module("Internal consistency", "AVAILABLE", "Core item data available; interpretation follows structural validity.", "")
  qv_set_module("Interpretability", "AVAILABLE", "Score distributions can be produced after final scoring.", "")
  invisible(TRUE)
}
