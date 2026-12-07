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
# QuestionnaireValidator - import functions
# QVal v1.12.0: Input Architecture v2.2 parser
# ==============================================================================

qv_read_sheet <- function(path, sheet, skip = 4L) {
  out <- readxl::read_excel(
    path = path,
    sheet = sheet,
    skip = skip,
    na = c(""),
    trim_ws = TRUE,
    .name_repair = "unique_quiet"
  )
  qv_clean_sheet(out)
}

qv_apply_internal_setup_defaults <- function() {
  # These are implementation defaults, not student-facing input fields.
  # They preserve downstream compatibility while Input Architecture v2.2
  # intentionally keeps 00_SETUP minimal.
  defaults <- list(
    Main_Data_Sheet = "02_MAIN_DATA",
    ID_Variable = "ID",
    Item_Metadata_Sheet = "01_ITEMS",
    EFA_Mode = "AUTO",
    CFA_Mode = "AUTO",
    Random_Seed = "2026",
    Create_Excel_Results = "YES",
    Create_Word_Report = "YES",
    Create_Figures = "YES",
    Create_Processed_Data = "YES",
    Analysis_Language = "English",
    EFA_Label = "EFA",
    CFA_Label = "CFA",
    Analysis_Sample_Variable = NA_character_,
    Split_Fraction_EFA = qv_get_setting("EFA_Split_Fraction", "0.50"),
    Minimum_Item_Completion = "0.80",
    Minimum_Domain_Completion = "0.80",
    Missing_Codes = "",
    Higher_Score_Meaning = "",
    Provisional_Score_Method = qv_get_setting("Score_Method", "Mean"),
    Test_Retest_Time_Variable = "Time",
    Test_Retest_T1_Label = "T1",
    Test_Retest_T2_Label = "T2",
    Longitudinal_Time_Variable = "Time",
    Baseline_Label = "Baseline",
    Followup_Label = "Follow_up",
    Change_Anchor_Variable = "Global_Change_Anchor"
  )

  for (nm in names(defaults)) {
    if (is.null(QV$setup[[nm]]) || is.na(qv_value(QV$setup[[nm]]))) {
      QV$setup[[nm]] <- defaults[[nm]]
    }
  }

  scenario <- toupper(qv_get_setting("Validation_Scenario", "NEW"))
  if (scenario == "ADAPTATION") {
    # v2.2 deliberately does not expose legacy adaptation setup fields.
    # Domain in 01_ITEMS is treated as the established source-domain map.
    QV$setup$Original_Model_Available <- "YES"
    QV$setup$Original_Total_Score_Status <- "UNKNOWN"
    QV$setup$Original_Scoring_Method <- qv_get_setting("Score_Method", "Mean")
    QV$setup$Allow_Exploratory_Redevelopment <- "NO"
  }

  invisible(TRUE)
}

qv_import_setup <- function(path) {
  sheets <- readxl::excel_sheets(path)
  if (!"00_SETUP" %in% sheets) {
    qv_log(
      "CANNOT ANALYSE", "Workbook", "00_SETUP sheet",
      "The required sheet '00_SETUP' was not found.",
      "Use the QVal Input Architecture v2.2 template and keep the sheet name unchanged."
    )
    return(FALSE)
  }

  setup <- tryCatch(
    qv_read_sheet(path, "00_SETUP", skip = 4L),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Setup", "Read 00_SETUP",
             "The 00_SETUP sheet could not be read.",
             "Check that row 5 contains the setup headers and that the workbook is a valid .xlsx file.",
             conditionMessage(e))
      NULL
    }
  )
  if (is.null(setup)) return(FALSE)

  needed <- c("Setting", "Value")
  missing <- setdiff(needed, names(setup))
  if (length(missing)) {
    qv_log("CANNOT ANALYSE", "Setup", "Setup columns",
           paste0("00_SETUP is missing required column(s): ", paste(missing, collapse = ", "), "."),
           "Restore the v2.2 template headers in row 5.")
    return(FALSE)
  }

  setup <- setup[!is.na(setup$Setting) & trimws(as.character(setup$Setting)) != "", , drop = FALSE]
  QV$setup_table <- setup
  QV$setup <- as.list(setNames(as.character(setup$Value), as.character(setup$Setting)))
  qv_apply_internal_setup_defaults()

  qv_log("PASS", "Setup", "Read 00_SETUP",
         paste0("Read ", nrow(setup), " student-facing setup settings successfully; internal defaults were applied separately."))
  TRUE
}

qv_get_setting <- function(name, default = NA_character_) {
  if (is.null(QV$setup[[name]])) return(default)
  out <- qv_value(QV$setup[[name]])
  if (is.na(out)) default else out
}

qv_read_fixed_optional <- function(path, sheet) {
  sheets <- readxl::excel_sheets(path)
  if (!sheet %in% sheets) return(NULL)
  tryCatch(qv_read_sheet(path, sheet, skip = 4L), error = function(e) NULL)
}

qv_drop_blank_rows <- function(dat, core_cols = NULL) {
  if (is.null(dat) || !nrow(dat)) return(dat)
  if (is.null(core_cols)) core_cols <- names(dat)
  core_cols <- intersect(core_cols, names(dat))
  if (!length(core_cols)) return(dat)
  blank <- apply(dat[, core_cols, drop = FALSE], 1L, function(r) {
    all(is.na(r) | trimws(as.character(r)) == "")
  })
  dat[!blank, , drop = FALSE]
}

qv_import_required_data <- function(path) {
  sheets <- readxl::excel_sheets(path)
  required <- c("01_ITEMS", "02_MAIN_DATA")
  missing <- setdiff(required, sheets)
  if (length(missing)) {
    for (s in missing) {
      qv_log("CANNOT ANALYSE", "Workbook", paste0("Required sheet: ", s),
             paste0("Required sheet '", s, "' was not found."),
             "Restore the required v2.2 sheet without changing its name.")
    }
    return(FALSE)
  }

  QV$items <- tryCatch(qv_read_sheet(path, "01_ITEMS", 4L), error = function(e) NULL)
  QV$main_raw <- tryCatch(qv_read_sheet(path, "02_MAIN_DATA", 4L), error = function(e) NULL)
  QV$items <- qv_drop_blank_rows(QV$items, c("Item", "Item_Text", "Domain"))
  QV$main_raw <- qv_drop_blank_rows(QV$main_raw, "ID")

  if (is.null(QV$items)) {
    qv_log("CANNOT ANALYSE", "Item metadata", "Read 01_ITEMS",
           "The 01_ITEMS sheet could not be read.",
           "Check that row 5 contains the item headers.")
    return(FALSE)
  }
  if (is.null(QV$main_raw)) {
    qv_log("CANNOT ANALYSE", "Main data", "Read 02_MAIN_DATA",
           "The 02_MAIN_DATA sheet could not be read.",
           "Check that row 5 contains ID and item headers.")
    return(FALSE)
  }

  # Import v2.2 role-specific sheets. They remain separate from 02_MAIN_DATA.
  QV$input_v22 <- list(
    structural_samples = qv_drop_blank_rows(qv_read_fixed_optional(path, "03_EFA_CFA_SAMPLES"), "ID"),
    construct_data = qv_drop_blank_rows(qv_read_fixed_optional(path, "04_CONSTRUCT_VALIDITY_DATA"), "ID"),
    construct_plan = qv_drop_blank_rows(qv_read_fixed_optional(path, "04A_CONSTRUCT_HYPOTHESES"), c("Questionnaire_Score", "External_Variable")),
    criterion_data = qv_drop_blank_rows(qv_read_fixed_optional(path, "05_CRITERION_VALIDITY_DATA"), "ID"),
    criterion_plan = qv_drop_blank_rows(qv_read_fixed_optional(path, "05A_CRITERION_PLAN"), c("Questionnaire_Score", "Criterion_Variable")),
    known_groups_data = qv_drop_blank_rows(qv_read_fixed_optional(path, "06_KNOWN_GROUPS_DATA"), "ID"),
    known_groups_plan = qv_drop_blank_rows(qv_read_fixed_optional(path, "06A_KNOWN_GROUPS_PLAN"), c("Questionnaire_Score", "Group_Variable")),
    group_equivalence_data = qv_drop_blank_rows(qv_read_fixed_optional(path, "07_GROUP_EQUIVALENCE_DATA"), "ID"),
    group_equivalence_plan = qv_drop_blank_rows(qv_read_fixed_optional(path, "07A_GROUP_EQUIVALENCE_PLAN"), "Grouping_Variable"),
    cognitive = qv_drop_blank_rows(qv_read_fixed_optional(path, "08_COGNITIVE_PRETEST"), c("Participant_ID", "Item")),
    test_retest = qv_drop_blank_rows(qv_read_fixed_optional(path, "09_TEST_RETEST"), "ID"),
    longitudinal = qv_drop_blank_rows(qv_read_fixed_optional(path, "10_LONGITUDINAL"), "ID"),
    responsiveness_anchor = qv_drop_blank_rows(qv_read_fixed_optional(path, "10A_RESPONSIVENESS_ANCHOR"), "ID"),
    revised_posthoc_model = qv_drop_blank_rows(qv_read_fixed_optional(path, "01A_REVISED_POST_HOC_MODEL"), "Item"),
    targeted_cross_loadings = qv_drop_blank_rows(qv_read_fixed_optional(path, "12_TARGETED_CROSS_LOADINGS"), c("Item", "Primary_Factor", "Secondary_Factor"))
  )

  # Simplified residual-covariance input (no student-facing Model column).
  QV$residual_covariances <- qv_drop_blank_rows(
    qv_read_fixed_optional(path, "11_RESIDUAL_COVARIANCES"),
    c("Item_1", "Item_2", "Prespecified", "Rationale")
  )

  # Normalize the simplified cognitive-pretest YES/NO fields to the internal
  # 1/0 names used by the established calculation module. The student never
  # sees these compatibility columns.
  if (!is.null(QV$input_v22$cognitive) && nrow(QV$input_v22$cognitive)) {
    cog <- QV$input_v22$cognitive
    yn01 <- function(x, yes_value = 1L) {
      z <- toupper(trimws(as.character(x)))
      out <- rep(NA_integer_, length(z))
      out[z == "YES"] <- yes_value
      out[z == "NO"] <- 1L - yes_value
      out
    }
    if ("Understood" %in% names(cog)) cog$Understood_1_0 <- yn01(cog$Understood, 1L)
    if ("Response_Option_Problem" %in% names(cog)) cog$Response_Option_Problem_1_0 <- yn01(cog$Response_Option_Problem, 1L)
    if ("Wording_Problem" %in% names(cog)) cog$Wording_Problem_1_0 <- yn01(cog$Wording_Problem, 1L)
    if (!"Revision_Flag_1_0" %in% names(cog)) cog$Revision_Flag_1_0 <- NA_integer_
    QV$input_v22$cognitive <- cog
  }

  qv_log("PASS", "Workbook", "Required sheets",
         "Required v2.2 sheets found: 00_SETUP, 01_ITEMS, and 02_MAIN_DATA.")
  TRUE
}

# Backward-compatible helper retained for modules not yet migrated in dev01.
qv_import_optional_sheet <- function(path, setting_name) {
  mapping <- c(
    Cognitive_Pretest_Sheet = "08_COGNITIVE_PRETEST",
    Test_Retest_Sheet = "09_TEST_RETEST",
    Longitudinal_Sheet = "10_LONGITUDINAL"
  )
  if (!setting_name %in% names(mapping)) return(NULL)
  qv_read_fixed_optional(path, unname(mapping[[setting_name]]))
}
