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
# QuestionnaireValidator - optional module availability
# QVal v1.12.0: clean role-specific repeated-measure input sheets
# ==============================================================================

qv_validate_optional_modules <- function(path) {
  x <- QV$input_v22
  item_names <- as.character(QV$items$Item[QV$items$Include == "YES"])

  # Cognitive Pretest (Pilot Study) -------------------------------------------
  cog <- x$cognitive
  QV$optional$cognitive <- cog
  if (is.null(cog) || !nrow(cog)) {
    qv_set_module("Cognitive Pretest (Pilot Study)", "SKIPPED", "08_COGNITIVE_PRETEST is empty.", "")
  } else {
    req <- c("Participant_ID", "Item", "Understood", "Response_Option_Problem", "Wording_Problem")
    miss <- setdiff(req, names(cog))
    if (length(miss)) {
      qv_set_module("Cognitive Pretest (Pilot Study)", "SKIPPED", "08_COGNITIVE_PRETEST lacks required columns.", paste(miss, collapse = ", "))
    } else {
      bad_items <- setdiff(unique(as.character(cog$Item)), as.character(QV$items$Item))
      if (length(bad_items)) {
        qv_set_module("Cognitive Pretest (Pilot Study)", "REVIEW", "Cognitive-pretest item IDs do not fully match 01_ITEMS.", paste(bad_items, collapse = ", "))
      } else {
        qv_set_module("Cognitive Pretest (Pilot Study)", "AVAILABLE", "Cognitive pretest data found.", paste0(length(qv_unique_nonmissing(cog$Participant_ID)), " participants"))
      }
    }
  }

  # Test-retest ---------------------------------------------------------------
  tr <- x$test_retest
  QV$optional$test_retest <- tr
  if (is.null(tr) || !nrow(tr)) {
    qv_set_module("Test-retest reliability", "SKIPPED", "09_TEST_RETEST is empty.", "")
  } else {
    req <- c("ID", "Time", item_names)
    miss <- setdiff(req, names(tr))
    if (length(miss)) {
      qv_set_module("Test-retest reliability", "SKIPPED", "09_TEST_RETEST lacks required columns.", paste(head(miss, 10), collapse = ", "))
    } else {
      t <- toupper(trimws(as.character(tr$Time)))
      bad_time <- setdiff(unique(t[!is.na(t) & nzchar(t)]), c("T1", "T2"))
      dup <- anyDuplicated(paste(as.character(tr$ID), t, sep = "__")) > 0L
      ids1 <- unique(as.character(tr$ID[t == "T1"]))
      ids2 <- unique(as.character(tr$ID[t == "T2"]))
      paired <- intersect(ids1, ids2)
      if (length(bad_time)) {
        qv_set_module("Test-retest reliability", "REVIEW", "09_TEST_RETEST contains Time values other than T1/T2.", paste(bad_time, collapse = ", "))
      } else if (dup) {
        qv_set_module("Test-retest reliability", "REVIEW", "09_TEST_RETEST contains duplicate participant-time rows.", "Each ID should occur at most once at T1 and once at T2.")
      } else {
        qv_set_module("Test-retest reliability", if (length(paired) >= 20L) "AVAILABLE" else "REVIEW",
                      "T1/T2 participant linkage completed.", paste0("paired n=", length(paired)))
      }
    }
  }

  # Longitudinal / responsiveness --------------------------------------------
  lon <- x$longitudinal
  anc <- x$responsiveness_anchor
  QV$optional$longitudinal <- lon
  QV$optional$responsiveness_anchor <- anc
  if (is.null(lon) || !nrow(lon)) {
    qv_set_module("Responsiveness", "SKIPPED", "10_LONGITUDINAL is empty.", "")
  } else {
    req <- c("ID", "Time", item_names)
    miss <- setdiff(req, names(lon))
    if (length(miss)) {
      qv_set_module("Responsiveness", "SKIPPED", "10_LONGITUDINAL lacks required columns.", paste(head(miss, 10), collapse = ", "))
    } else {
      t <- toupper(trimws(as.character(lon$Time)))
      bad_time <- setdiff(unique(t[!is.na(t) & nzchar(t)]), c("BASELINE", "FOLLOW_UP"))
      dup <- anyDuplicated(paste(as.character(lon$ID), t, sep = "__")) > 0L
      idb <- unique(as.character(lon$ID[t == "BASELINE"]))
      idf <- unique(as.character(lon$ID[t == "FOLLOW_UP"]))
      paired <- intersect(idb, idf)

      anchor_note <- "; anchor not supplied — distribution-based responsiveness only"
      anchor_review <- FALSE
      if (!is.null(anc) && nrow(anc)) {
        req_a <- c("ID", "Global_Change_Anchor")
        miss_a <- setdiff(req_a, names(anc))
        if (length(miss_a)) {
          anchor_note <- paste0("; anchor sheet missing: ", paste(miss_a, collapse = ", "))
          anchor_review <- TRUE
        } else if (anyDuplicated(as.character(anc$ID))) {
          anchor_note <- "; anchor sheet has duplicate IDs"
          anchor_review <- TRUE
        } else {
          valid_anchor <- c("STABLE", "MINIMALLY IMPROVED")
          aval <- toupper(trimws(as.character(anc$Global_Change_Anchor)))
          bad_anchor <- setdiff(unique(aval[!is.na(aval) & nzchar(aval)]), valid_anchor)
          unmatched <- setdiff(as.character(anc$ID), unique(as.character(lon$ID)))
          if (length(bad_anchor)) {
            anchor_note <- paste0("; unrecognized anchor level(s): ", paste(bad_anchor, collapse = ", "))
            anchor_review <- TRUE
          } else if (length(unmatched)) {
            anchor_note <- paste0("; anchor has ", length(unmatched), " ID(s) not present in 10_LONGITUDINAL")
            anchor_review <- TRUE
          } else {
            anchor_note <- "; anchor available"
          }
        }
      }

      if (length(bad_time)) {
        qv_set_module("Responsiveness", "REVIEW", "10_LONGITUDINAL contains Time values other than Baseline/Follow_up.", paste(bad_time, collapse = ", "))
      } else if (dup) {
        qv_set_module("Responsiveness", "REVIEW", "10_LONGITUDINAL contains duplicate participant-time rows.", "Each ID should occur at most once at Baseline and once at Follow_up.")
      } else {
        status <- if (length(paired) >= 20L && !anchor_review) "AVAILABLE" else "REVIEW"
        qv_set_module("Responsiveness", status, "Baseline/follow-up linkage completed.", paste0("paired n=", length(paired), anchor_note))
      }
    }
  }

  invisible(TRUE)
}
