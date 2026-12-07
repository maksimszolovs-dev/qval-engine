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
# QuestionnaireValidator - item metadata + residual covariance validation
# QVal v1.12.0: Input Architecture v2.2
# ==============================================================================

qv_validate_residual_covariances <- function() {
  z <- QV$residual_covariances
  QV$residual_covariances_valid <- TRUE
  if (is.null(z) || !is.data.frame(z) || !nrow(z)) {
    QV$residual_covariances <- data.frame()
    qv_log("PASS", "CFA specification", "Residual covariances",
           "No residual covariance was supplied in 11_RESIDUAL_COVARIANCES.",
           "QVal will not add any covariance automatically from modification indices.")
    return(TRUE)
  }

  req <- c("Item_1", "Item_2", "Prespecified", "Rationale")
  miss <- setdiff(req, names(z))
  if (length(miss)) {
    QV$residual_covariances_valid <- FALSE
    qv_log("CANNOT ANALYSE", "CFA specification", "Residual covariance columns",
           paste0("11_RESIDUAL_COVARIANCES is missing required column(s): ", paste(miss, collapse = ", "), "."),
           "Restore the v2.2 headers.")
    return(FALSE)
  }

  z$Item_1 <- qv_trim(z$Item_1)
  z$Item_2 <- qv_trim(z$Item_2)
  z$Prespecified <- toupper(qv_trim(z$Prespecified))
  z$Rationale <- qv_trim(z$Rationale)

  valid_items <- as.character(QV$items$Item[QV$items$Include == "YES"])
  bad_item <- is.na(z$Item_1) | is.na(z$Item_2) |
    !z$Item_1 %in% valid_items | !z$Item_2 %in% valid_items | z$Item_1 == z$Item_2
  bad_pre <- is.na(z$Prespecified) | !z$Prespecified %in% c("YES", "NO")
  bad_reason <- is.na(z$Rationale) | !nzchar(z$Rationale)
  pair_key <- vapply(seq_len(nrow(z)), function(i) paste(sort(c(z$Item_1[i], z$Item_2[i])), collapse = "||"), character(1))
  dup <- duplicated(pair_key)

  bad <- which(bad_item | bad_pre | bad_reason | dup)
  if (length(bad)) {
    QV$residual_covariances_valid <- FALSE

    # Report the actual validation failure(s), not only a generic row-level error.
    # This is especially important in the partial stopping-gate Scientific Report.
    for (i in bad) {
      problems <- character()
      i1 <- z$Item_1[i]; i2 <- z$Item_2[i]
      if (is.na(i1) || !nzchar(i1)) problems <- c(problems, "Item_1 is blank")
      if (is.na(i2) || !nzchar(i2)) problems <- c(problems, "Item_2 is blank")
      if (!is.na(i1) && nzchar(i1) && !i1 %in% valid_items) problems <- c(problems, paste0("Item_1 '", i1, "' is not an included item in 01_ITEMS"))
      if (!is.na(i2) && nzchar(i2) && !i2 %in% valid_items) problems <- c(problems, paste0("Item_2 '", i2, "' is not an included item in 01_ITEMS"))
      if (!is.na(i1) && !is.na(i2) && nzchar(i1) && nzchar(i2) && i1 == i2) problems <- c(problems, paste0("Item_1 and Item_2 are both '", i1, "'; a residual covariance must link two different items"))
      if (is.na(z$Prespecified[i]) || !z$Prespecified[i] %in% c("YES", "NO")) problems <- c(problems, "Prespecified must be YES or NO")
      if (is.na(z$Rationale[i]) || !nzchar(z$Rationale[i])) problems <- c(problems, "Rationale is blank")
      if (isTRUE(dup[i])) problems <- c(problems, "the same unordered item pair is duplicated in another row")
      if (!length(problems)) problems <- "invalid residual-covariance specification"

      qv_log("CANNOT ANALYSE", "CFA specification", paste0("Residual covariance row ", i),
             paste0("11_RESIDUAL_COVARIANCES row ", i, ": ", paste(problems, collapse = "; "), "."),
             "Choose two different included items, YES/NO for Prespecified, and a documented rationale.")
    }
  }

  # Input Architecture v2.2 deliberately has no student-facing Model column.
  # QVal assigns the applicable confirmatory phase internally when CFA runs.
  # In ADAPTATION, prespecified covariances belong to the original/source model;
  # a post-hoc row (Prespecified = NO) is evaluated only in the CFA phase that is
  # currently being reviewed. Prespecified source-model covariances are never
  # carried automatically into a redeveloped revised model.

  original_reason <- z$Rationale == "Established in the original validated model"
  if (any(original_reason & !qv_is_adaptation())) {
    QV$residual_covariances_valid <- FALSE
    qv_log("CANNOT ANALYSE", "CFA specification", "Original-model rationale context",
           "The rationale 'Established in the original validated model' can only be used in ADAPTATION.",
           "Select a rationale consistent with the selected validation scenario.")
  }
  if (any(original_reason & z$Prespecified != "YES")) {
    QV$residual_covariances_valid <- FALSE
    qv_log("CANNOT ANALYSE", "CFA specification", "Original-model rationale prespecification",
           "An established original-model residual covariance must be marked Prespecified = YES.",
           "Correct Prespecified before CFA.")
  }

  if (any(z$Prespecified == "NO", na.rm = TRUE)) {
    qv_log("REVIEW", "CFA specification", "Post-hoc residual covariance",
           "At least one residual covariance is marked Prespecified = NO.",
           "Any supported post-hoc refinement remains data-informed and requires independent reconfirmation.")
  }

  QV$residual_covariances <- z
  if (isTRUE(QV$residual_covariances_valid)) {
    qv_log("PASS", "CFA specification", "Residual covariances",
           paste0(nrow(z), " residual-covariance specification row(s) were validated; model phase was assigned internally."))
  }
  isTRUE(QV$residual_covariances_valid)
}

qv_validate_items <- function() {
  dat <- QV$items
  if (is.null(dat) || !nrow(dat)) {
    qv_log("CANNOT ANALYSE", "Item metadata", "Item rows",
           "The item dictionary contains no item rows.",
           "Add one row per questionnaire item in 01_ITEMS.")
    return(FALSE)
  }

  required <- c("Item", "Item_Text", "Domain", "Reverse", "Include",
                "Response_Type", "Min_Value", "Max_Value", "Missing_Value")
  missing <- setdiff(required, names(dat))
  if (length(missing)) {
    qv_log("CANNOT ANALYSE", "Item metadata", "Required columns",
           paste0("01_ITEMS is missing required column(s): ", paste(missing, collapse = ", "), "."),
           "Restore the v2.2 01_ITEMS headers.")
    return(FALSE)
  }

  dat$Item <- qv_trim(dat$Item)
  dat$Item_Text <- qv_trim(dat$Item_Text)
  dat$Domain <- qv_trim(dat$Domain)
  dat$Reverse <- toupper(qv_trim(dat$Reverse))
  dat$Include <- toupper(qv_trim(dat$Include))
  dat$Response_Type <- toupper(qv_trim(dat$Response_Type))
  dat$Missing_Value <- qv_trim(dat$Missing_Value)
  dat$Min_Value_num <- qv_safe_numeric(dat$Min_Value)
  dat$Max_Value_num <- qv_safe_numeric(dat$Max_Value)

  # Compatibility-only fields. These are no longer student-facing.
  dat$Eligibility_Variable <- NA_character_
  dat$Eligible_Value <- NA_character_
  dat$Original_Item_ID <- dat$Item
  dat$Original_Domain <- dat$Domain
  dat$Original_Item_Status <- if (qv_is_adaptation()) "SOURCE MODEL ITEM" else NA_character_

  blank_item <- which(is.na(dat$Item) | !nzchar(dat$Item))
  if (length(blank_item)) {
    qv_log("CANNOT ANALYSE", "Item metadata", "Blank item names",
           paste0(length(blank_item), " item row(s) have a blank Item value."),
           "Every item row must have a unique variable name matching 02_MAIN_DATA.")
  }

  dup <- unique(dat$Item[duplicated(dat$Item) & !is.na(dat$Item)])
  if (length(dup)) {
    qv_log("CANNOT ANALYSE", "Item metadata", "Duplicate item names",
           paste0("Duplicate item name(s): ", paste(dup, collapse = ", "), "."),
           "Keep exactly one metadata row per item.")
  } else {
    qv_log("PASS", "Item metadata", "Unique item names",
           paste0(nrow(dat), " unique item metadata rows were read."))
  }

  bad_include <- unique(dat$Include[!is.na(dat$Include) & !dat$Include %in% c("YES", "NO")])
  bad_reverse <- unique(dat$Reverse[!is.na(dat$Reverse) & !dat$Reverse %in% c("YES", "NO")])
  bad_type <- unique(dat$Response_Type[!is.na(dat$Response_Type) &
    !dat$Response_Type %in% c("ORDINAL", "BINARY", "CONTINUOUS")])

  if (length(bad_include)) qv_log("CANNOT ANALYSE", "Item metadata", "Include flags",
    paste0("Unrecognized Include value(s): ", paste(bad_include, collapse = ", "), "."), "Use the YES/NO dropdown.")
  if (length(bad_reverse)) qv_log("CANNOT ANALYSE", "Item metadata", "Reverse flags",
    paste0("Unrecognized Reverse value(s): ", paste(bad_reverse, collapse = ", "), "."), "Use the YES/NO dropdown.")
  if (length(bad_type)) qv_log("CANNOT ANALYSE", "Item metadata", "Response types",
    paste0("Unrecognized Response_Type value(s): ", paste(bad_type, collapse = ", "), "."), "Use Ordinal, Binary, or Continuous.")

  bad_range <- which(is.na(dat$Min_Value_num) | is.na(dat$Max_Value_num) |
                       dat$Min_Value_num >= dat$Max_Value_num)
  if (length(bad_range)) {
    qv_log("CANNOT ANALYSE", "Item metadata", "Item response ranges",
           paste0(length(bad_range), " item(s) have invalid Min_Value/Max_Value metadata."),
           "Provide numeric Min_Value < Max_Value for every item.",
           paste(dat$Item[bad_range], collapse = ", "))
  }

  included <- dat$Include == "YES" & !is.na(dat$Item)
  if (sum(included, na.rm = TRUE) < 3L) {
    qv_log("CANNOT ANALYSE", "Item metadata", "Included item count",
           paste0("Only ", sum(included, na.rm = TRUE), " included items were identified."),
           "At least three included items are required for the core structural workflow.")
  } else {
    qv_log("PASS", "Item metadata", "Included item count",
           paste0(sum(included, na.rm = TRUE), " items are marked Include = YES."))
  }

  missing_domain <- dat$Item[included & (is.na(dat$Domain) | !nzchar(dat$Domain))]
  if (qv_is_adaptation()) {
    if (length(missing_domain)) {
      qv_log("CANNOT ANALYSE", "Item metadata", "Domain labels",
             paste0(length(missing_domain), " included item(s) have no Domain."),
             "For ADAPTATION, Domain defines the established source-model factor for every included item.",
             paste(missing_domain, collapse = ", "))
    } else {
      qv_log("PASS", "Item metadata", "Domain labels",
             paste0(length(unique(dat$Domain[included])), " established domain(s) are represented."))
    }
  } else {
    # NEW deliberately permits blank Domain because exploratory development must not
    # be forced into substantive prespecified domains. REVISED_POST_HOC obtains its
    # active factor map from 01A_REVISED_POST_HOC_MODEL instead.
    supplied_domain <- dat$Domain[included & !is.na(dat$Domain) & nzchar(dat$Domain)]
    if (length(supplied_domain)) {
      qv_log("INFO", "Item metadata", "Domain labels",
             paste0(length(unique(supplied_domain)), " optional domain label(s) were supplied; they are not used to force the NEW exploratory structure or override the REVISED_POST_HOC factor map."))
    } else {
      qv_log("PASS", "Item metadata", "Domain labels",
             if (qv_is_revised_posthoc()) "Domain labels are optional in REVISED_POST_HOC because the active factor map is entered in 01A_REVISED_POST_HOC_MODEL." else "Domain labels are optional in NEW; neutral factors will be derived from the exploratory structural analysis.")
    }
  }

  if (qv_is_adaptation()) {
    QV$adaptation_original_domain_map <- dat[included,
      c("Item", "Original_Item_ID", "Original_Domain", "Original_Item_Status"), drop = FALSE]
    qv_log("PASS", "Item metadata", "ADAPTATION source model",
           "The Domain column in 01_ITEMS is being used as the established original factor structure.")
  }

  QV$items <- dat
  qv_validate_residual_covariances()
  !any(QV$issues$Severity == "CANNOT ANALYSE" & QV$issues$Module %in% c("Item metadata", "CFA specification"))
}
