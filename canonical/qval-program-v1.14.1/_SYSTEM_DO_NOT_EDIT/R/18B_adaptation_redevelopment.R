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
# QuestionnaireValidator v1.12.0 - Authorized adaptation redevelopment
# ==============================================================================

qv_adaptation_revised_phase <- function() {
  qv_is_adaptation() && identical(toupper(qv_value(QV$adaptation_cfa_phase)), "REVISED")
}

qv_adaptation_original_phase <- function() {
  qv_is_adaptation() && !qv_adaptation_revised_phase()
}

qv_adaptation_snapshot_original_cfa <- function() {
  fields <- c(
    "cfa_fit","cfa_fit_summary","cfa_summary","cfa_loadings","cfa_factor_correlations",
    "cfa_residual_matrix","cfa_residual_long","cfa_modification_indices","cfa_modification_indices_reporting","cfa_residual_long_reporting","cfa_mi_reporting_source","cfa_category_checks",
    "cfa_applied_residual_covariances","cfa_residual_covariance_diagnostics","cfa_residual_covariance_review",
    "cfa_posthoc_residual_refinement","cfa_residual_specification_status",
    "cfa_factor_map","cfa_model_syntax","cfa_retained_items","cfa_sample","cfa_sample_label",
    "cfa_sample_reason","cfa_decision","cfa_response_mode"
  )
  snap <- list()
  for (nm in fields) snap[[nm]] <- QV[[nm]]
  QV$adaptation_original_cfa_snapshot <- snap
  QV$adaptation_original_cfa_fit_summary <- QV$cfa_fit_summary
  QV$adaptation_original_cfa_decision <- QV$cfa_decision
  TRUE
}

qv_adaptation_build_revised_item_map <- function() {
  ld <- QV$item_reduction_preferred_loadings
  if (is.null(ld) || !is.data.frame(ld) || !nrow(ld) || !all(c("Item","Primary_Factor") %in% names(ld))) {
    QV$adaptation_revised_item_map <- data.frame()
    return(FALSE)
  }
  meta <- QV$items[match(as.character(ld$Item), as.character(QV$items$Item)), , drop=FALSE]
  current_domain <- as.character(meta$Domain)
  factors <- unique(as.character(ld$Primary_Factor))
  factors <- factors[!is.na(factors) & nzchar(factors)]
  map_factor <- setNames(rep(NA_character_, length(factors)), factors)
  for (f in factors) {
    idx <- which(as.character(ld$Primary_Factor) == f)
    dom <- current_domain[idx]
    dom <- dom[!is.na(dom) & nzchar(trimws(dom))]
    if (length(dom)) {
      tab <- sort(table(dom), decreasing=TRUE)
      map_factor[f] <- names(tab)[1]
    } else map_factor[f] <- paste0("Redeveloped_", f)
  }
  # Ensure unique factor/domain labels when two exploratory factors map to the same
  # provisional domain. This preserves a valid CFA syntax without pretending the
  # labels are substantively settled.
  dup <- duplicated(map_factor) | duplicated(map_factor, fromLast=TRUE)
  if (any(dup)) map_factor[dup] <- paste0(map_factor[dup], "_", names(map_factor)[dup])
  revised_domain <- unname(map_factor[as.character(ld$Primary_Factor)])
  QV$adaptation_revised_item_map <- data.frame(
    Item=as.character(ld$Item),
    Revised_Factor=as.character(ld$Primary_Factor),
    Revised_Domain=revised_domain,
    Current_Domain=current_domain,
    Reassigned=(!is.na(current_domain) & !is.na(revised_domain) & current_domain != revised_domain),
    stringsAsFactors=FALSE
  )
  QV$adaptation_revised_factor_map <- data.frame(
    Exploratory_Factor=names(map_factor), Revised_Domain=unname(map_factor), stringsAsFactors=FALSE
  )
  TRUE
}

qv_adaptation_redevelopment_authorized <- function() {
  qv_is_adaptation() && isTRUE(QV$adaptation_redevelopment_eligible) &&
    identical(toupper(trimws(qv_get_setting("Allow_Exploratory_Redevelopment","NO"))), "YES")
}
