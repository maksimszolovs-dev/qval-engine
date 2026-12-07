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
# QuestionnaireValidator - setup validation
# QVal v1.12.0: Input Architecture v2.2
# ==============================================================================

qv_validate_setup <- function() {
  # v1.12.1-dev01: structural split settings are NEW-only.  ADAPTATION uses
  # the full main sample for the prespecified original-model CFA and ignores
  # EFA_CFA_Sample_Plan / EFA_Split_Fraction / 03_EFA_CFA_SAMPLES.
  scenario <- toupper(trimws(qv_get_setting("Validation_Scenario", "NEW")))

  required_settings <- c("Validation_Scenario")
  if (identical(scenario, "NEW")) required_settings <- c(required_settings, "EFA_CFA_Sample_Plan")

  missing <- required_settings[vapply(required_settings, function(x) {
    is.na(qv_get_setting(x, NA_character_))
  }, logical(1))]

  if (length(missing)) {
    qv_log("CANNOT ANALYSE", "Setup", "Required settings",
           paste0("Required setting(s) are blank: ", paste(missing, collapse = ", "), "."),
           "Complete the highlighted Value cells in 00_SETUP.")
  } else {
    qv_log("PASS", "Setup", "Required settings",
           "All scenario-relevant student-facing setup settings are populated.")
  }

  if (!scenario %in% c("NEW", "ADAPTATION", "REVISED_POST_HOC")) {
    qv_log("CANNOT ANALYSE", "Setup", "Validation scenario",
           paste0("Validation_Scenario = '", scenario, "' is not recognized."),
           "Select NEW, ADAPTATION, or REVISED_POST_HOC from the dropdown list.")
  } else {
    QV$workflow_scenario <- scenario
    qv_log("PASS", "Setup", "Validation scenario", paste0("Scientific workflow: ", scenario, "."))
  }

  score_method <- toupper(trimws(qv_get_setting("Score_Method", "MEAN")))
  if (!score_method %in% c("MEAN", "SUM")) {
    qv_log("CANNOT ANALYSE", "Setup", "Score method",
           paste0("Score_Method = '", score_method, "' is not recognized."),
           "Select Mean or Sum from the dropdown list.")
  } else {
    QV$setup$Provisional_Score_Method <- score_method
    if (scenario == "ADAPTATION") QV$setup$Original_Scoring_Method <- score_method
    qv_log("PASS", "Setup", "Score method", paste0("Score method: ", score_method, "."))
  }

  if (identical(scenario, "ADAPTATION")) {
    QV$efa_cfa_sample_plan <- "NOT_APPLICABLE_ADAPTATION"
    QV$setup$Analysis_Sample_Variable <- NA_character_
    qv_log("PASS", "Setup", "Structural sample plan",
           "Not applicable in ADAPTATION: the prespecified original-model CFA will use the full main sample. EFA/CFA split settings and 03_EFA_CFA_SAMPLES are ignored.")
  } else if (identical(scenario, "REVISED_POST_HOC")) {
    QV$efa_cfa_sample_plan <- "NOT_APPLICABLE_REVISED_POST_HOC"
    QV$setup$Analysis_Sample_Variable <- NA_character_
    qv_log("PASS", "Setup", "Structural sample plan",
           "REVISED_POST_HOC uses the full available main dataset for developmental CFA; EFA/CFA split settings are ignored. Internal stability is evaluated separately by repeated 50:50 splits when feasible.")
  } else {
    sample_plan <- toupper(trimws(qv_get_setting("EFA_CFA_Sample_Plan", "AUTO_SPLIT")))
    if (!sample_plan %in% c("AUTO_SPLIT", "PRESPECIFIED")) {
      qv_log("CANNOT ANALYSE", "Setup", "EFA/CFA sample plan",
             paste0("EFA_CFA_Sample_Plan = '", sample_plan, "' is not recognized."),
             "Select AUTO_SPLIT or PRESPECIFIED from the dropdown list.")
    } else {
      QV$efa_cfa_sample_plan <- sample_plan
      qv_log("PASS", "Setup", "EFA/CFA sample plan", paste0("NEW workflow sample plan: ", sample_plan, "."))
    }

    split <- suppressWarnings(as.numeric(qv_get_setting("EFA_Split_Fraction", "0.50")))
    if (identical(sample_plan, "AUTO_SPLIT")) {
      if (is.na(split) || !is.finite(split) || split < 0 || split > 1) {
        qv_log("CANNOT ANALYSE", "Setup", "EFA split fraction",
               "EFA_Split_Fraction must be between 0 and 1.",
               "Enter a value from 0 to 1. Values from 0.40 to 0.60 are a recommended starting range, not a restriction.")
      } else if (identical(split, 0)) {
        qv_log("CANNOT ANALYSE", "Setup", "EFA split fraction",
               "EFA_Split_Fraction = 0 leaves no exploratory-development sample for a NEW validation.",
               "Use a value greater than 0, or switch to ADAPTATION when a prespecified factor structure already exists.")
      } else {
        QV$setup$Split_Fraction_EFA <- as.character(split)
        endpoint_note <- if (identical(split, 1)) " This is an EFA-only exploratory design; no independent CFA sample will remain." else ""
        qv_log("PASS", "Setup", "EFA split fraction",
               paste0("Automatic allocation will assign ", round(100 * split, 1), "% to EFA/development data. Values from 0.40 to 0.60 are a recommended starting range.", endpoint_note))
      }
    }
  }

  invisible(!any(QV$issues$Severity == "CANNOT ANALYSE" & QV$issues$Module == "Setup"))
}
