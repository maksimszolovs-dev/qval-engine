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
# QuestionnaireValidator - Module 1: Data Preparation & Data Quality
# ==============================================================================

qv_longest_run <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) return(NA_integer_)
  r <- rle(x)
  max(r$lengths)
}

qv_safe_mean <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
qv_safe_sd <- function(x) if (sum(!is.na(x)) < 2L) NA_real_ else stats::sd(x, na.rm = TRUE)

qv_run_data_quality <- function() {
  if (is.null(QV$main_analysis) || nrow(QV$main_analysis) == 0L ||
      is.null(QV$items) || nrow(QV$items) == 0L) {
    qv_log("CANNOT ANALYSE", "Data quality", "Module 1 prerequisites",
           "Data-quality analysis could not start because validated participant/item data are unavailable.",
           "Resolve blocking input-validation issues first.")
    return(FALSE)
  }

  dat <- QV$main_analysis
  id_col <- qv_get_setting("ID_Variable", "ID")
  included <- QV$items[QV$items$Include == "YES" & !is.na(QV$items$Item), , drop = FALSE]
  item_names <- included$Item
  n_items <- length(item_names)
  n_participants <- nrow(dat)

  # ---------------------------------------------------------------------------
  # 1. Scored analysis copy: reverse-code without altering raw columns
  # ---------------------------------------------------------------------------
  scored <- dat
  scored_item_names <- character(n_items)
  reverse_log <- list()

  for (i in seq_along(item_names)) {
    item <- item_names[i]
    meta <- included[included$Item == item, , drop = FALSE][1, ]
    new_name <- paste0(item, "__SCORED")
    x <- qv_safe_numeric(dat[[item]])

    if (identical(meta$Reverse, "YES")) {
      x <- (meta$Min_Value_num + meta$Max_Value_num) - x
      reverse_log[[length(reverse_log) + 1L]] <- data.frame(
        Item = item,
        Scored_Column = new_name,
        Rule = paste0("(", meta$Min_Value_num, " + ", meta$Max_Value_num, ") - raw"),
        stringsAsFactors = FALSE
      )
    }
    scored[[new_name]] <- x
    scored_item_names[i] <- new_name
  }

  QV$main_scored <- scored
  QV$scored_item_names <- stats::setNames(scored_item_names, item_names)
  QV$reverse_scoring_log <- if (length(reverse_log)) do.call(rbind, reverse_log) else data.frame(
    Item = character(), Scored_Column = character(), Rule = character(), stringsAsFactors = FALSE
  )

  # ---------------------------------------------------------------------------
  # 2. Participant-level completeness and response-pattern diagnostics
  # ---------------------------------------------------------------------------
  item_matrix <- as.matrix(scored[, scored_item_names, drop = FALSE])
  storage.mode(item_matrix) <- "numeric"
  applicability_matrix <- sapply(item_names, function(it) qv_item_applicable_mask(it, dat, "none"))
  if (is.null(dim(applicability_matrix))) applicability_matrix <- matrix(applicability_matrix, ncol=1L)
  colnames(applicability_matrix) <- item_names
  n_expected <- rowSums(applicability_matrix)
  n_answered <- rowSums(applicability_matrix & !is.na(item_matrix))
  n_missing <- rowSums(applicability_matrix & is.na(item_matrix))
  n_structural <- n_items - n_expected
  completion_pct <- ifelse(n_expected > 0L, 100 * n_answered / n_expected, NA_real_)
  pattern_matrix <- item_matrix
  pattern_matrix[!applicability_matrix] <- NA_real_
  row_sd <- apply(pattern_matrix, 1L, qv_safe_sd)
  longest_run <- apply(pattern_matrix, 1L, qv_longest_run)
  all_same <- n_answered >= 2L & row_sd == 0

  # A deliberately transparent heuristic. It is a review flag, never exclusion.
  longstring_threshold <- max(8L, ceiling(0.50 * n_items))
  longstring_flag <- !is.na(longest_run) & longest_run >= longstring_threshold

  min_completion <- qv_num(qv_get_setting("Minimum_Item_Completion", "0.80"))
  if (is.na(min_completion) || min_completion <= 0 || min_completion > 1) min_completion <- 0.80
  insufficient_completion <- completion_pct < 100 * min_completion

  participant_quality <- data.frame(
    ID = as.character(dat[[id_col]]),
    Items_Expected_Applicable = n_expected,
    Items_Structurally_Not_Applicable = n_structural,
    Items_Answered = n_answered,
    Items_Missing_Among_Applicable = n_missing,
    Completion_Percent = round(completion_pct, 2),
    Within_Person_SD = round(row_sd, 3),
    Longest_Identical_Response_Run = longest_run,
    All_Answered_Items_Identical = all_same,
    Long_String_Review_Flag = longstring_flag,
    Below_Minimum_Completion = insufficient_completion,
    stringsAsFactors = FALSE
  )
  QV$participant_quality <- participant_quality
  QV$applicability_matrix <- applicability_matrix

  # ---------------------------------------------------------------------------
  # 3. Item-level data quality + floor / ceiling + category distributions
  # ---------------------------------------------------------------------------
  item_quality_rows <- list()
  response_rows <- list()

  for (i in seq_along(item_names)) {
    item <- item_names[i]
    meta <- included[included$Item == item, , drop = FALSE][1, ]
    x <- qv_safe_numeric(dat[[item]])
    x_scored <- qv_safe_numeric(scored[[paste0(item, "__SCORED")]])
    applicable <- qv_item_applicable_mask(item, dat, "none")
    n_eligible <- sum(applicable)
    n_structural_item <- sum(!applicable)
    n_valid <- sum(applicable & !is.na(x))
    n_miss <- sum(applicable & is.na(x))
    miss_pct <- if (n_eligible > 0L) 100 * n_miss / n_eligible else NA_real_
    obs_min <- if (n_valid) min(x[applicable], na.rm = TRUE) else NA_real_
    obs_max <- if (n_valid) max(x[applicable], na.rm = TRUE) else NA_real_

    # Floor/ceiling are calculated on the scored direction so reverse-coded
    # items have the same interpretation as all other items.
    floor_n <- if (n_valid) sum(x_scored == meta$Min_Value_num, na.rm = TRUE) else 0L
    ceiling_n <- if (n_valid) sum(x_scored == meta$Max_Value_num, na.rm = TRUE) else 0L
    floor_pct <- if (n_valid) 100 * floor_n / n_valid else NA_real_
    ceiling_pct <- if (n_valid) 100 * ceiling_n / n_valid else NA_real_

    is_continuous <- identical(toupper(as.character(meta$Response_Type)), "CONTINUOUS")

    # Binary items need prevalence/endorsement diagnostics rather than the
    # usual >15% floor/ceiling heuristic (which would flag virtually every
    # dichotomous item by construction). Percent at the scored maximum is
    # reported as high-end endorsement; the rarer endpoint drives review.
    is_binary <- identical(toupper(as.character(meta$Response_Type)), "BINARY")
    binary_min_endpoint_pct <- if (is_binary && n_valid) min(floor_pct, ceiling_pct, na.rm = TRUE) else NA_real_
    binary_status <- if (!is_binary || !is.finite(binary_min_endpoint_pct)) {
      "NOT BINARY"
    } else if (binary_min_endpoint_pct < 5) {
      "STRONG REVIEW — EXTREME ENDORSEMENT"
    } else if (binary_min_endpoint_pct < 10) {
      "REVIEW — IMBALANCED ENDORSEMENT"
    } else {
      "NO BINARY ENDORSEMENT FLAG"
    }

    # For ordinal/binary items, count every declared category, including unused.
    if (meta$Response_Type %in% c("ORDINAL", "BINARY") &&
        is.finite(meta$Min_Value_num) && is.finite(meta$Max_Value_num)) {
      cats <- seq(meta$Min_Value_num, meta$Max_Value_num)
    } else if (is_continuous) {
      # Continuous/VAS responses are not categories. Unique observed values are
      # not audited as sparse categories. Range/boundary and distributional
      # diagnostics are handled at item/score level instead.
      cats <- numeric()
    } else {
      cats <- sort(unique(x[!is.na(x)]))
    }

    if (length(cats) > 0L) {
      for (cat in cats) {
        nn <- sum(applicable & x == cat, na.rm = TRUE)
        response_rows[[length(response_rows) + 1L]] <- data.frame(
          Item = item,
          Domain = as.character(meta$Domain),
          Response = cat,
          N = nn,
          Percent_Valid = if (n_valid) round(100 * nn / n_valid, 2) else NA_real_,
          Unused_Category = nn == 0L,
          Sparse_Category_lt5 = nn > 0L && nn < 5L,
          Sparse_Category_lt3pct = nn > 0L && n_valid > 0L && (100 * nn / n_valid) < 3,
          stringsAsFactors = FALSE
        )
      }
    }

    item_quality_rows[[i]] <- data.frame(
      Item = item,
      Domain = as.character(meta$Domain),
      Reverse = as.character(meta$Reverse),
      Response_Type = as.character(meta$Response_Type),
      Eligibility_Variable = ifelse(isTRUE(qv_item_eligibility_spec(item)$conditional), qv_item_eligibility_spec(item)$variable, NA_character_),
      Eligible_Value = ifelse(isTRUE(qv_item_eligibility_spec(item)$conditional), qv_item_eligibility_spec(item)$value, NA_character_),
      N_Eligible = n_eligible,
      N_Structural_Not_Applicable = n_structural_item,
      Structural_Not_Applicable_Percent_All = round(100*n_structural_item/n_participants,2),
      N_Valid = n_valid,
      N_Missing = n_miss,
      Missing_Percent = round(miss_pct, 2),
      Observed_Min = obs_min,
      Observed_Max = obs_max,
      Floor_N = floor_n,
      Floor_Percent = round(floor_pct, 2),
      Ceiling_N = ceiling_n,
      Ceiling_Percent = round(ceiling_pct, 2),
      Floor_Review_gt15 = !is_binary && !is.na(floor_pct) && floor_pct > 15,
      Ceiling_Review_gt15 = !is_binary && !is.na(ceiling_pct) && ceiling_pct > 15,
      Binary_High_Endorsement_Percent = if (is_binary) round(ceiling_pct, 2) else NA_real_,
      Binary_Min_Endpoint_Percent = if (is_binary) round(binary_min_endpoint_pct, 2) else NA_real_,
      Binary_Endorsement_Status = binary_status,
      Binary_Strong_Review = is_binary && is.finite(binary_min_endpoint_pct) && binary_min_endpoint_pct < 5,
      Binary_Review = is_binary && is.finite(binary_min_endpoint_pct) && binary_min_endpoint_pct >= 5 && binary_min_endpoint_pct < 10,
      stringsAsFactors = FALSE
    )
  }

  QV$item_quality <- do.call(rbind, item_quality_rows)
  QV$response_distributions <- if (length(response_rows)) do.call(rbind, response_rows) else data.frame()

  # ---------------------------------------------------------------------------
  # 4. Study-level summary
  # ---------------------------------------------------------------------------
  total_cells <- n_participants * n_items
  applicable_cells <- sum(applicability_matrix)
  structural_cells <- total_cells - applicable_cells
  missing_cells <- sum(applicability_matrix & is.na(item_matrix))
  complete_cases <- sum(n_missing == 0L & n_expected > 0L)
  below_min_n <- sum(insufficient_completion, na.rm = TRUE)
  eligible_n <- sum(!insufficient_completion, na.rm = TRUE)
  straight_n <- sum(all_same, na.rm = TRUE)
  longstring_n <- sum(longstring_flag, na.rm = TRUE)
  floor_flag_n <- sum(QV$item_quality$Floor_Review_gt15, na.rm = TRUE)
  ceiling_flag_n <- sum(QV$item_quality$Ceiling_Review_gt15, na.rm = TRUE)
  binary_review_n <- sum(QV$item_quality$Binary_Strong_Review | QV$item_quality$Binary_Review, na.rm = TRUE)
  binary_strong_n <- sum(QV$item_quality$Binary_Strong_Review, na.rm = TRUE)
  missing_gt10_n <- sum(QV$item_quality$Missing_Percent > 10, na.rm = TRUE)
  unused_cat_n <- if (nrow(QV$response_distributions)) sum(QV$response_distributions$Unused_Category, na.rm = TRUE) else 0L
  sparse_cat_n <- if (nrow(QV$response_distributions)) sum(QV$response_distributions$Sparse_Category_lt3pct, na.rm = TRUE) else 0L

  QV$data_quality_summary <- data.frame(
    Metric = c(
      "Participants",
      "Included items",
      "Questionnaire response cells",
      "Applicable response cells",
      "Structurally not-applicable cells",
      "Structurally not-applicable cells (%)",
      "Ordinary missing response cells among applicable items",
      "Overall ordinary item-level missingness among applicable cells (%)",
      "Complete questionnaire cases",
      "Complete questionnaire cases (%)",
      paste0("Participants eligible for provisional scoring (>=", round(100 * min_completion), "% completed)"),
      paste0("Participants eligible for provisional scoring (>=", round(100 * min_completion), "% completed) (%)"),
      paste0("Participants below ", round(100 * min_completion), "% completion"),
      "Participants with all answered items identical",
      paste0("Participants with longest identical-response run >= ", longstring_threshold),
      "Items with >10% missing responses",
      "Items with >15% floor responses (non-binary only)",
      "Items with >15% ceiling responses (non-binary only)",
      "Binary items with endpoint prevalence <10%",
      "Binary items with endpoint prevalence <5%",
      "Declared response categories unused",
      "Observed response categories with <3% of valid responses",
      "Invalid raw responses converted to NA in analysis copy"
    ),
    Value = c(
      n_participants,
      n_items,
      total_cells,
      applicable_cells,
      structural_cells,
      round(100 * structural_cells / total_cells, 2),
      missing_cells,
      round(100 * missing_cells / applicable_cells, 2),
      complete_cases,
      round(100 * complete_cases / n_participants, 2),
      eligible_n,
      round(100 * eligible_n / n_participants, 2),
      below_min_n,
      straight_n,
      longstring_n,
      missing_gt10_n,
      floor_flag_n,
      ceiling_flag_n,
      binary_review_n,
      binary_strong_n,
      unused_cat_n,
      sparse_cat_n,
      if (is.null(QV$invalid_values)) 0L else nrow(QV$invalid_values)
    ),
    Interpretation = c(
      "Total participant rows in the main dataset.",
      "Items marked Include = YES in 01_ITEMS.",
      "Participants × included items, including structurally inapplicable slots.",
      "Cells for which the item was applicable according to item eligibility metadata.",
      "Not administered/not applicable by design; these are not ordinary missing responses.",
      "Percentage of all item slots that were structurally not applicable.",
      "Missing after declared missing codes and invalid-value handling, among applicable item cells only.",
      "Ordinary missingness denominator excludes structural not-applicable cells.",
      "Participants with no missing included item responses.",
      "Percentage of participants with complete questionnaire responses.",
      "Participants meeting the prespecified minimum item-completion rule for provisional scoring.",
      "Percentage meeting the prespecified minimum item-completion rule.",
      "Review only; participants are not excluded automatically.",
      "Potential straight-lining; review only, never automatic exclusion.",
      "Potential long-string response pattern; review only.",
      "Items with >10% ordinary missingness among eligible participants; structural not-applicable cells are excluded.",
      "Common teaching heuristic for ordinal/non-binary items; not an automatic deletion rule.",
      "Common teaching heuristic for ordinal/non-binary items; not an automatic deletion rule.",
      "Binary items are reviewed by endpoint prevalence instead of the >15% floor/ceiling rule.",
      "Very extreme binary endorsement may yield unstable tetrachoric/threshold estimates; review only, never automatic deletion.",
      "May affect ordinal modelling and interpretation.",
      "A low-frequency category may destabilize polychoric correlations or categorical CFA estimation; review rather than collapse automatically.",
      "Raw workbook remains unchanged; corrections exist only in the analysis copy."
    ),
    stringsAsFactors = FALSE
  )

  # ---------------------------------------------------------------------------
  # 5. Review messages - descriptive flags only
  # ---------------------------------------------------------------------------
  if (below_min_n > 0L) {
    qv_log("REVIEW", "Data quality", "Participant completeness",
           paste0(below_min_n, " participant(s) fall below the prespecified minimum completion of ",
                  round(100 * min_completion), "%."),
           "Inspect these participants and the missingness pattern. Do not exclude them automatically.")
  } else {
    qv_log("PASS", "Data quality", "Participant completeness",
           "All participants meet the prespecified minimum questionnaire completion threshold.")
  }

  if (straight_n > 0L || longstring_n > 0L) {
    qv_log("REVIEW", "Data quality", "Response-pattern diagnostics",
           paste0(straight_n, " participant(s) had zero within-person response variability; ",
                  longstring_n, " met the long-string review threshold."),
           "Review flagged cases in context. These indicators are not proof of careless responding and no case is removed automatically.")
  } else {
    qv_log("PASS", "Data quality", "Response-pattern diagnostics",
           "No participant was flagged by the current straight-lining/long-string review rules.")
  }

  if (floor_flag_n > 0L || ceiling_flag_n > 0L) {
    qv_log("REVIEW", "Data quality", "Floor/ceiling tendencies",
           paste0(floor_flag_n, " non-binary item(s) exceeded 15% at the minimum response and ",
                  ceiling_flag_n, " non-binary item(s) exceeded 15% at the maximum response."),
           "Treat these as review signals. Consider target population, item content, and intended score range before any item decision.")
  } else {
    qv_log("PASS", "Data quality", "Floor/ceiling tendencies",
           "No non-binary item exceeded the 15% teaching heuristic for floor or ceiling responses.")
  }

  if (binary_review_n > 0L) {
    binary_items <- QV$item_quality$Item[QV$item_quality$Binary_Strong_Review | QV$item_quality$Binary_Review]
    qv_log(if (binary_strong_n > 0L) "REVIEW" else "REVIEW", "Data quality", "Binary endorsement prevalence",
           paste0(binary_review_n, " binary item(s) had fewer than 10% of valid responses at one endpoint: ", paste(binary_items, collapse = ", "), "."),
           "Inspect item targeting and sample composition. Binary items are not evaluated with the >15% floor/ceiling rule and are never deleted automatically.")
  } else if (any(QV$item_quality$Response_Type == "BINARY")) {
    qv_log("PASS", "Data quality", "Binary endorsement prevalence",
           "No binary item had fewer than 10% of valid responses at either endpoint.")
  }

  if (sparse_cat_n > 0L) {
    sparse_items <- unique(QV$response_distributions$Item[QV$response_distributions$Sparse_Category_lt3pct])
    qv_log("REVIEW", "Data quality", "Sparse response categories",
           paste0(length(sparse_items), " item(s) contained at least one observed response category representing <3% of valid responses: ",
                  paste(sparse_items, collapse = ", "), "."),
           "Review category use before polychoric correlations/EFA. Do not merge categories automatically.")
  } else {
    qv_log("PASS", "Data quality", "Sparse response categories",
           "No observed response category represented <3% of valid responses.")
  }

  qv_set_module("Data preparation & data quality", "COMPLETED",
                "Analysis copy, completeness, response distributions and response-pattern diagnostics were created.",
                paste0("n=", n_participants, "; items=", n_items))

  TRUE
}
