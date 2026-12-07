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

# dev.287 — typed, conservative multi-group MI + DIF interpretation.
# This module contains no fitting routines and is directly independently testable.
qv_mi_verified_strong <- function(highest, completed = TRUE) {
  if (!isTRUE(completed) || length(highest) != 1L || is.na(highest)) return(FALSE)
  # Exact stage names from the two existing MI engines. Do not inspect prose status.
  highest %in% c("C2 Scalar", "C3 Strict", "M3 Scalar/Strong", "M4 Strict",
                 "B1 Binary Strong (Joint)", "X1 Mixed Strong (Joint)", "MX1 Mixed Strong (Joint)", "MO3 Scalar", "MO4 Strict")
}
qv_mi_has_configural <- function(highest, completed = TRUE) {
  if (!isTRUE(completed) || length(highest) != 1L || is.na(highest)) return(FALSE)
  highest %in% c("C0 Configural","C1 Metric","C2 Scalar","C3 Strict",
                 "M0 Configural","M1 Threshold","M2 Metric","M3 Scalar/Strong","M4 Strict",
                 "B0 Configural","B1 Binary Strong (Joint)",
                 "X0 Configural","X1 Mixed Strong (Joint)","MX0 Configural","MX1 Mixed Strong (Joint)","MO0 Configural","MO1 Threshold","MO2 Metric","MO3 Scalar","MO4 Strict")
}
qv_dif_evidence_status <- function(row, completed = TRUE, expected_items = NA_integer_) {
  if (!isTRUE(completed) || !is.data.frame(row) || nrow(row) != 1L) return("NOT_EVALUATED")
  decision <- as.character(row$Overall_Decision[[1]])
  if (identical(decision,"NOT ESTABLISHED") || is.na(decision)) return("NOT_EVALUATED")
  tested <- suppressWarnings(as.integer(row$Final_Items_Tested[[1]]))
  missing_item <- if (!"Cannot_Test_Items" %in% names(row)) TRUE else {
    value <- as.character(row$Cannot_Test_Items[[1]])
    is.na(value) || !value %in% c("None", "", "—")
  }
  limited <- if (!"Category_Support_Limited_Items" %in% names(row)) TRUE else {
    value <- as.character(row$Category_Support_Limited_Items[[1]])
    is.na(value) || !value %in% c("None", "", "—")
  }
  if (is.na(tested) || (is.finite(expected_items) && tested < expected_items) || missing_item || limited) return("INCOMPLETE")
  if (identical(decision,"MATERIAL DIF PRESENT — REVIEW SCORE IMPACT")) return("MATERIAL")
  if (identical(decision,"NO MATERIAL DIF DETECTED")) return("NO_MATERIAL")
  if (identical(decision,"LOCAL DIF REVIEW — GLOBAL INVARIANCE MAY STILL HOLD")) return("LOCAL_REVIEW")
  "INCOMPLETE"
}
qv_mi_overall_status <- function(highest, mi_complete, dif_status, blocked = FALSE) {
  if (isTRUE(blocked) || !qv_mi_has_configural(highest,mi_complete)) return("NOT ESTABLISHED")
  if (!qv_mi_verified_strong(highest,mi_complete)) return("LIMITED COMPARABILITY")
  if (identical(dif_status,"NO_MATERIAL")) return("COMPARABLE")
  if (identical(dif_status,"MATERIAL") || identical(dif_status,"LOCAL_REVIEW")) return("COMPARABLE WITH ITEM-LEVEL CAUTION")
  "NOT ESTABLISHED" # independent local evidence absent; do not assert comparability
}
