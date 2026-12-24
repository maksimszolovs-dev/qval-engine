#!/usr/bin/env Rscript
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


suppressPackageStartupMessages({
  library(jsonlite)
  library(readxl)
  library(openxlsx)
})

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) {
  i <- match(name, args)
  if (is.na(i) || i == length(args)) return(default)
  args[[i + 1L]]
}

operation <- arg_value("--operation")
input_file <- arg_value("--input")
result_file <- arg_value("--result")
config_file <- arg_value("--config")
output_file <- arg_value("--output")
template_file <- arg_value("--template")

stop_if_missing <- function(path, label) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) stop(label, " does not exist.")
}

read_rectangular <- function(path) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "csv") {
    out <- utils::read.csv(path, check.names = FALSE, stringsAsFactors = FALSE, na.strings = c("", "NA"))
    attr(out, "source_sheet") <- NULL
    return(out)
  }
  if (ext %in% c("xlsx", "xls")) {
    sheets <- readxl::excel_sheets(path)
    if (!length(sheets)) stop("The Excel file contains no worksheets.")
    # Prefer the most data-like rectangular worksheet. This preserves ordinary
    # one-sheet behavior while allowing QVal fixtures/research workbooks to keep
    # README, dictionary or scenario-guide sheets before the actual data table.
    sheet_scores <- vapply(seq_along(sheets), function(i) {
      probe <- tryCatch(readxl::read_excel(path, sheet = sheets[[i]], n_max = 50, .name_repair = "minimal"), error = function(e) NULL)
      if (is.null(probe)) return(-Inf)
      ncol(probe) * 1000 + nrow(probe)
    }, numeric(1))
    pick <- which.max(sheet_scores)
    out <- as.data.frame(readxl::read_excel(path, sheet = sheets[[pick]], .name_repair = "minimal"), stringsAsFactors = FALSE)
    attr(out, "source_sheet") <- sheets[[pick]]
    return(out)
  }
  stop("V1 intake accepts .xlsx, .xls or .csv files.")
}

clean_names <- function(x) {
  x <- trimws(as.character(x))
  blank <- !nzchar(x) | is.na(x)
  if (any(blank)) x[blank] <- paste0("Variable_", which(blank))
  make.unique(x, sep = "__")
}

normalise_df <- function(df) {
  original <- names(df)
  names(df) <- clean_names(names(df))
  attr(df, "renamed_headers") <- data.frame(original = original, cleaned = names(df), stringsAsFactors = FALSE)
  df
}

numeric_values <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(as.character(x)))
}

infer_column <- function(name, x, n_rows, index) {
  missing_n <- sum(is.na(x) | trimws(as.character(x)) == "")
  observed <- x[!(is.na(x) | trimws(as.character(x)) == "")]
  unique_values <- unique(observed)
  unique_n <- length(unique_values)
  num <- numeric_values(observed)
  numeric_share <- if (!length(observed)) 0 else mean(!is.na(num))
  is_numeric <- numeric_share >= 0.98
  nums <- if (is_numeric) num[!is.na(num)] else numeric(0)
  integer_like <- length(nums) > 0 && all(abs(nums - round(nums)) < 1e-8)
  min_value <- if (length(nums)) min(nums) else NA_real_
  max_value <- if (length(nums)) max(nums) else NA_real_
  unique_ratio <- if (n_rows > 0) unique_n / n_rows else 0
  name_lower <- tolower(name)
  id_name <- grepl("(^id$|_id$|^id_|participant|subject|respondent|case_id|record_id)", name_lower)
  id_candidate <- (id_name && unique_ratio > 0.7) || (index == 1 && unique_ratio > 0.95)

  response_type <- if (!is_numeric) {
    "Not applicable"
  } else if (unique_n == 2 && integer_like) {
    "Binary"
  } else if (integer_like && unique_n >= 3 && unique_n <= 10) {
    "Ordinal"
  } else {
    "Continuous"
  }

  item_candidate <- is_numeric && !id_candidate && unique_n >= 2 && unique_n <= 11
  role <- if (id_candidate) "ID" else if (item_candidate) "Questionnaire item" else "Other variable"
  confidence <- if (id_candidate && id_name) "High" else if (item_candidate && integer_like) "High" else if (role == "Other variable") "Medium" else "Medium"

  list(
    name = name,
    position = index,
    inferred_storage = if (is_numeric) "Numeric" else "Text",
    unique_n = unique_n,
    missing_n = missing_n,
    missing_pct = if (n_rows) round(100 * missing_n / n_rows, 1) else 0,
    min_value = if (is.na(min_value)) NULL else min_value,
    max_value = if (is.na(max_value)) NULL else max_value,
    suggested_role = role,
    suggested_response_type = response_type,
    confidence = confidence
  )
}

preview_operation <- function() {
  stop_if_missing(input_file, "Input file")
  df <- normalise_df(read_rectangular(input_file))
  n_rows <- nrow(df)
  n_cols <- ncol(df)
  if (!n_cols) stop("No variables were found in the imported file.")

  meta <- lapply(seq_along(df), function(i) infer_column(names(df)[i], df[[i]], n_rows, i))
  id_candidates <- vapply(meta, function(x) identical(x$suggested_role, "ID"), logical(1))
  suggested_id <- if (any(id_candidates)) names(df)[which(id_candidates)[1]] else names(df)[1]
  item_candidates <- vapply(meta, function(x) identical(x$suggested_role, "Questionnaire item"), logical(1))
  warnings <- character()
  renamed <- attr(df, "renamed_headers")
  if (any(renamed$original != renamed$cleaned)) {
    warnings <- c(warnings, "One or more blank or duplicated variable names were made unique for the QVal project. Review them before analysis.")
  }
  if (sum(item_candidates) < 3) {
    warnings <- c(warnings, "Fewer than three likely questionnaire items were detected. QVal requires researcher confirmation rather than guessing.")
  }

  preview_n <- min(n_rows, 40L)
  preview <- if (preview_n) df[seq_len(preview_n), , drop = FALSE] else df
  preview[] <- lapply(preview, function(x) {
    x <- as.vector(x)
    x[is.na(x)] <- NA
    x
  })

  list(
    schema_version = "0.1.0",
    status = "READY_FOR_REVIEW",
    source = list(
      file_name = basename(input_file),
      source_sheet = attr(df, "source_sheet"),
      row_count = n_rows,
      column_count = n_cols
    ),
    suggested_id_column = suggested_id,
    columns = meta,
    preview_rows = preview,
    warnings = warnings,
    education = list(
      title = "QVal inferred the data structure — you remain in control",
      message = "Datatype and questionnaire role are different concepts. QVal can suggest both from the observed data, but questionnaire membership and scientific meaning must be confirmed by the researcher."
    )
  )
}


column_values_operation <- function() {
  stop_if_missing(input_file, "Input file")
  column_name <- arg_value("--column")
  if (is.null(column_name) || !nzchar(column_name)) stop("--column is required")
  df <- normalise_df(read_rectangular(input_file))
  if (!column_name %in% names(df)) stop("Selected column is not present in the imported data.")
  values <- as.character(df[[column_name]])
  list(
    schema_version = "0.1.0",
    status = "READY",
    column = column_name,
    values = unname(values)
  )
}

full_data_operation <- function() {
  # dev.334 Data view: every row and column of the imported table, exactly as
  # read for analysis (same reader and header cleaning as the preview), sent
  # column by column as text; empty cells and NA become null.
  stop_if_missing(input_file, "Input file")
  df <- normalise_df(read_rectangular(input_file))
  cols <- lapply(seq_along(df), function(j) {
    x <- df[[j]]
    numeric <- is.numeric(x)
    v <- if (inherits(x, c("POSIXct", "POSIXt", "Date"))) format(x) else if (numeric) format(x, digits = 15, trim = TRUE, scientific = FALSE, drop0trailing = TRUE) else as.character(x)
    v[is.na(x) | (!numeric & trimws(v) == "")] <- NA_character_
    list(name = names(df)[j], numeric = numeric, values = I(unname(v)))
  })
  list(
    schema_version = "0.1.0",
    status = "READY",
    source = list(file_name = basename(input_file), source_sheet = attr(df, "source_sheet"), row_count = nrow(df), column_count = ncol(df)),
    columns = cols
  )
}

write_data_operation <- function() {
  # dev.335 Data view editing: write the corrected table as a new .xlsx copy
  # (one sheet "Data"). The researcher's original file is never modified.
  # A column that was numeric in the source stays numeric while every value is
  # a number; text columns stay text (so IDs such as 007 keep their zeros).
  stop_if_missing(config_file, "Configuration file")
  if (is.null(output_file) || !nzchar(output_file)) stop("--output is required")
  req <- jsonlite::fromJSON(config_file, simplifyVector = FALSE)
  cols <- req$columns
  if (!length(cols)) stop("The corrected table has no columns.")
  n <- length(cols[[1]]$values)
  df <- as.data.frame(lapply(cols, function(c) {
    v <- vapply(c$values, function(x) if (is.null(x)) NA_character_ else as.character(x), character(1))
    if (length(v) != n) stop("Columns of the corrected table have different lengths.")
    v[!is.na(v) & !nzchar(trimws(v))] <- NA_character_
    num <- suppressWarnings(as.numeric(v))
    if (isTRUE(c$numeric) && all(is.na(v) | !is.na(num))) num else v
  }), stringsAsFactors = FALSE, check.names = FALSE)
  if (!n) df <- df[0, , drop = FALSE]
  names(df) <- vapply(cols, function(c) as.character(c$name), character(1))
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Data")
  openxlsx::writeData(wb, "Data", df, keepNA = FALSE)
  openxlsx::saveWorkbook(wb, output_file, overwrite = TRUE)
  list(schema_version = "0.1.0", status = "WRITTEN", path = normalizePath(output_file, winslash = "/", mustWork = TRUE), row_count = nrow(df), column_count = ncol(df))
}

materialize_operation <- function() {
  stop_if_missing(input_file, "Input file")
  stop_if_missing(config_file, "Configuration file")
  stop_if_missing(template_file, "Input Architecture v2.2 template")
  if (is.null(output_file) || !nzchar(output_file)) stop("Output path is required.")

  cfg <- jsonlite::fromJSON(config_file, simplifyVector = FALSE)
  df <- normalise_df(read_rectangular(input_file))
  id_col <- as.character(cfg$id_column %||% "")
  if (!id_col %in% names(df)) stop("Selected ID column is not present in the imported data.")

  items <- cfg$items
  if (is.null(items) || !length(items)) stop("No questionnaire items were selected.")
  item_names <- vapply(items, function(x) as.character(x$name), character(1))
  if (any(!item_names %in% names(df))) stop("One or more selected questionnaire items are not present in the imported data.")
  if (anyDuplicated(df[[id_col]]) || any(is.na(df[[id_col]]) | trimws(as.character(df[[id_col]])) == "")) {
    stop("The selected ID variable contains missing or duplicated values. Resolve this before creating an analysis-ready QVal project.")
  }

  # Guided Intake creates an internal, machine-facing Input Architecture v2.2
  # workbook from scratch. The formatted EMPTY template is intentionally not
  # loaded or mutated here: its styles, validation objects and workbook
  # relationships are useful for human/manual entry but are unnecessary for
  # canonical engine import and proved fragile under openxlsx mutation on
  # Windows. QVal v1.12.0 requires only the three canonical sheets below.
  wb <- openxlsx::createWorkbook()

  setup <- list(
    Study_Name = as.character(cfg$study_name %||% "Untitled validation study"),
    Instrument_Name = {
      z <- trimws(as.character(cfg$instrument_name %||% ""))
      if (nzchar(z)) z else "Questionnaire"
    },
    Instrument_Acronym = as.character(cfg$instrument_acronym %||% ""),
    Validation_Scenario = as.character(cfg$validation_scenario %||% "NEW"),
    Score_Method = as.character(cfg$score_method %||% "Mean"),
    EFA_CFA_Sample_Plan = toupper(as.character(cfg$sample_plan %||% "AUTO_SPLIT")),
    EFA_Split_Fraction = as.numeric(cfg$efa_split_fraction %||% 0.5),
    Random_Seed = as.integer(cfg$random_seed %||% 2026),
    Construct_Validity_Correlation = as.character(cfg$construct_validity$correlation_method %||% "SPEARMAN"),
    Construct_Validity_Bootstrap_Iterations = as.character(cfg$construct_validity$bootstrap_iterations %||% 1000),
    Validity_Bootstrap_Iterations = as.character(cfg$criterion_known_groups$bootstrap_iterations %||% 1000),
    Test_Retest_Bootstrap_Iterations = as.character(cfg$test_retest$bootstrap_iterations %||% 1000),
    Test_Retest_Time_Variable = "Time",
    Test_Retest_T1_Label = "T1",
    Test_Retest_T2_Label = "T2",
    Test_Retest_Date_Variable = if (!is.null(cfg$test_retest$date_column) && nzchar(as.character(cfg$test_retest$date_column))) "Assessment_Date" else "",
    Responsiveness_Bootstrap_Iterations = as.character(cfg$responsiveness$bootstrap_iterations %||% 1000)
  )

  setup_df <- data.frame(
    SECTION = c("STUDY", "STUDY", "STUDY", "STUDY", "SCORING", "STRUCTURAL VALIDITY", "STRUCTURAL VALIDITY", "STRUCTURAL VALIDITY", "CONSTRUCT VALIDITY", "CONSTRUCT VALIDITY", "CRITERION / KNOWN-GROUPS", "TEST-RETEST", "TEST-RETEST", "TEST-RETEST", "TEST-RETEST", "TEST-RETEST", "RESPONSIVENESS"),
    Setting = c("Study_Name", "Instrument_Name", "Instrument_Acronym", "Validation_Scenario", "Score_Method", "EFA_CFA_Sample_Plan", "EFA_Split_Fraction", "Random_Seed", "Construct_Validity_Correlation", "Construct_Validity_Bootstrap_Iterations", "Validity_Bootstrap_Iterations", "Test_Retest_Bootstrap_Iterations", "Test_Retest_Time_Variable", "Test_Retest_T1_Label", "Test_Retest_T2_Label", "Test_Retest_Date_Variable", "Responsiveness_Bootstrap_Iterations"),
    Value = unname(unlist(setup, use.names = FALSE)),
    `Required?` = c("YES", "YES", "NO", "YES", "YES", "YES", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO", "NO"),
    `Allowed / Example` = c("Free text", "Free text", "Free text", "NEW / ADAPTATION", "Mean / Sum", "AUTO_SPLIT / PRESPECIFIED", "0.40 / 0.50 / 0.60", "2026 (integer seed)", "SPEARMAN / PEARSON", "1000", "1000", "1000", "Time", "T1", "T2", "Assessment_Date", "1000"),
    `Why QVal needs it` = c("Used in report titles.", "Name of the questionnaire.", "Optional short label.", "Defines the validation workflow.", "How scores are calculated after the final structure is fixed.", "Automatic reproducible split or prespecified samples.", "Used only for AUTO_SPLIT.", "Reproduces random EFA/CFA allocation with the same input data.", "Correlation method for prespecified external construct-validity hypotheses.", "Bootstrap iterations for 95% confidence intervals.", "Bootstrap iterations for criterion and known-groups confidence intervals.", "Bootstrap iterations for ICC confidence intervals.", "Canonical repeated-measures time column.", "Canonical first occasion label.", "Canonical second occasion label.", "Optional assessment-date column for interval diagnostics.", "Bootstrap iterations for anchor-based responsiveness confidence intervals."),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )

  item_df <- do.call(rbind, lapply(items, function(x) {
    nm <- as.character(x$name)
    vals <- numeric_values(df[[nm]])
    vals <- vals[!is.na(vals)]
    inferred_min <- if (length(vals)) min(vals) else NA_real_
    inferred_max <- if (length(vals)) max(vals) else NA_real_
    data.frame(
      Item = nm,
      Item_Text = as.character(x$item_text %||% ""),
      Domain = if (toupper(as.character(cfg$validation_scenario %||% "NEW")) == "NEW") {
        as.character(x$domain %||% "")
      } else {
        as.character(x$domain %||% "")
      },
      Reverse = if (isTRUE(x$reverse)) "YES" else "NO",
      Include = "YES",
      Response_Type = as.character(x$response_type %||% "Ordinal"),
      Min_Value = if (!is.null(x$min_value)) as.numeric(x$min_value) else inferred_min,
      Max_Value = if (!is.null(x$max_value)) as.numeric(x$max_value) else inferred_max,
      Missing_Value = if (!is.null(x$missing_value) && nzchar(as.character(x$missing_value))) as.character(x$missing_value) else NA,
      stringsAsFactors = FALSE
    )
  }))

  main_df <- data.frame(ID = df[[id_col]], stringsAsFactors = FALSE, check.names = FALSE)
  for (nm in item_names) main_df[[nm]] <- df[[nm]]

  # Desktop NEW Post-hoc N2: when the original CFA used an independent confirmation
  # sample, materialize REVISED_POST_HOC from exactly those participant IDs. This
  # preserves provenance without changing canonical REVISED_POST_HOC estimation rules.
  ph_ids <- unique(as.character(unlist(cfg$posthoc_analysis_ids %||% list(), use.names = FALSE)))
  ph_ids <- ph_ids[nzchar(trimws(ph_ids))]
  if (length(ph_ids)) {
    keep <- as.character(main_df$ID) %in% ph_ids
    if (sum(keep) != length(ph_ids)) stop("Post-hoc analysis IDs do not match the imported participant IDs.")
    main_df <- main_df[keep, , drop = FALSE]
  }

  add_internal_sheet <- function(sheet, marker, instruction, data) {
    openxlsx::addWorksheet(wb, sheet)
    openxlsx::writeData(wb, sheet, sheet, startCol = 1, startRow = 1, colNames = FALSE)
    openxlsx::writeData(wb, sheet, marker, startCol = 1, startRow = 2, colNames = FALSE)
    openxlsx::writeData(wb, sheet, instruction, startCol = 1, startRow = 3, colNames = FALSE)
    openxlsx::writeData(wb, sheet, data, startCol = 1, startRow = 5, colNames = TRUE, rowNames = FALSE, keepNA = FALSE)
  }

  add_internal_sheet(
    "00_SETUP", "REQUIRED",
    "Generated internally by QVal Guided Intake. Row 5 contains canonical v2.2 setup headers.",
    setup_df
  )
  add_internal_sheet(
    "01_ITEMS", "REQUIRED",
    "One row = one questionnaire item. Generated internally by QVal Guided Intake.",
    item_df
  )
  add_internal_sheet(
    "02_MAIN_DATA", "REQUIRED",
    "One row = one participant. Generated internally by QVal Guided Intake.",
    main_df
  )

  # Desktop Post-hoc P2: materialize the one researcher-approved revised specification
  # into the canonical v2.2 sheets consumed by QVal 1.14.1. No model decisions are
  # inferred here; this is a pure serialization boundary.
  ph <- cfg$posthoc_revision
  if (!is.null(ph)) {
    revised <- ph$revised_model %||% list()
    if (!length(revised)) stop("REVISED_POST_HOC requires a non-empty revised model specification.")
    revised_df <- do.call(rbind, lapply(revised, function(x) data.frame(
      Item=as.character(x$item %||% ""),
      Include=toupper(as.character(x$include %||% "")),
      Revised_Factor=as.character(x$revised_factor %||% ""),
      stringsAsFactors=FALSE, check.names=FALSE
    )))
    add_internal_sheet("01A_REVISED_POST_HOC_MODEL", "REQUIRED FOR REVISED_POST_HOC",
      "Researcher-specified one-time revised item/factor map. QVal does not infer or modify these decisions.", revised_df)

    rc <- ph$residual_covariances %||% list()
    if (length(rc)) {
      rc_df <- do.call(rbind, lapply(rc, function(x) data.frame(
        Item_1=as.character(x$item1 %||% ""), Item_2=as.character(x$item2 %||% ""),
        Prespecified=toupper(as.character(x$prespecified %||% "NO")),
        Rationale=as.character(x$rationale %||% "Researcher-selected post-hoc residual covariance"),
        stringsAsFactors=FALSE, check.names=FALSE
      )))
      if ("11_RESIDUAL_COVARIANCES" %in% names(wb)) openxlsx::removeWorksheet(wb,"11_RESIDUAL_COVARIANCES")
      add_internal_sheet("11_RESIDUAL_COVARIANCES", "ADVANCED OPTIONAL",
        "Researcher-selected residual covariances for the revised post-hoc CFA.", rc_df)
    }

    cl <- ph$targeted_cross_loadings %||% list()
    if (length(cl)) {
      cl_df <- do.call(rbind, lapply(cl, function(x) data.frame(
        Item=as.character(x$item %||% ""),
        Primary_Factor=as.character(x$primary_factor %||% ""),
        Secondary_Factor=as.character(x$secondary_factor %||% ""),
        stringsAsFactors=FALSE, check.names=FALSE
      )))
      add_internal_sheet("12_TARGETED_CROSS_LOADINGS", "ADVANCED OPTIONAL",
        "Researcher-selected targeted secondary loadings for the revised post-hoc CFA.", cl_df)
    }
    desktop_context <- data.frame(
      Source_Workflow=toupper(as.character(cfg$posthoc_source_workflow %||% "ADAPTATION")),
      Run_Repeated_Split=if(isFALSE(cfg$posthoc_run_repeated_split)) "NO" else "YES",
      Analysis_Sample_Contract=if(length(ph_ids)) "PRESERVED_CONFIRMATION_SAMPLE" else "FULL_AVAILABLE_SAMPLE",
      stringsAsFactors=FALSE, check.names=FALSE
    )
    add_internal_sheet("01B_POSTHOC_DESKTOP_CONTEXT", "DESKTOP INTERNAL",
      "Desktop-only provenance metadata. Canonical statistical rules are unchanged.", desktop_context)
  }

  sample_plan_now <- toupper(as.character(cfg$sample_plan %||% "AUTO_SPLIT"))
  if (identical(sample_plan_now, "PRESPECIFIED")) {
    assignments <- cfg$prespecified_assignments
    if (is.null(assignments) || !length(assignments)) {
      stop("PRESPECIFIED sample plan requires an EFA/CFA assignment for every participant.")
    }
    assignment_df <- do.call(rbind, lapply(assignments, function(x) {
      data.frame(
        ID = as.character(x$id %||% ""),
        Structural_Sample = toupper(as.character(x$structural_sample %||% "")),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    }))
    assignment_df <- assignment_df[nzchar(trimws(assignment_df$ID)), , drop = FALSE]
    if (nrow(assignment_df) != nrow(main_df)) {
      stop("PRESPECIFIED sample plan must contain exactly one assignment for every participant.")
    }
    if (anyDuplicated(assignment_df$ID)) stop("PRESPECIFIED sample assignments contain duplicate participant IDs.")
    if (any(!assignment_df$Structural_Sample %in% c("EFA", "CFA"))) {
      stop("Structural_Sample must contain only EFA or CFA.")
    }
    if (!setequal(as.character(main_df$ID), assignment_df$ID)) {
      stop("PRESPECIFIED sample assignments do not match the participant IDs in the imported data.")
    }
    add_internal_sheet(
      "03_EFA_CFA_SAMPLES", "OPTIONAL",
      "Guided D14 prespecified structural sample plan.",
      assignment_df
    )
  }

  cv_cfg <- cfg$construct_validity
  if (!is.null(cv_cfg) && length(cv_cfg$external_variables %||% list()) && length(cv_cfg$hypotheses %||% list())) {
    ext_names <- unique(vapply(cv_cfg$external_variables, as.character, character(1)))
    ext_names <- ext_names[ext_names %in% names(df) & ext_names != id_col & !ext_names %in% item_names]
    if (!length(ext_names)) stop("Construct-validity plan selected external variables that are not available in the source dataset.")
    construct_data <- data.frame(ID = df[[id_col]], stringsAsFactors = FALSE, check.names = FALSE)
    for (nm in ext_names) construct_data[[nm]] <- df[[nm]]
    hypothesis_df <- do.call(rbind, lapply(cv_cfg$hypotheses, function(h) {
      ext <- as.character(h$external_variable %||% "")
      if (!ext %in% ext_names) stop("A construct-validity hypothesis refers to an external variable that was not selected: ", ext)
      data.frame(
        Questionnaire_Score = as.character(h$questionnaire_score %||% ""),
        External_Variable = ext,
        Validity_Type = as.character(h$validity_type %||% ""),
        Expected_Direction = as.character(h$expected_direction %||% "Any"),
        Magnitude_Threshold = as.numeric(h$magnitude_threshold %||% NA_real_),
        stringsAsFactors = FALSE, check.names = FALSE
      )
    }))
    add_internal_sheet("04_CONSTRUCT_VALIDITY_DATA", "OPTIONAL", "External variables used only after final scoring has been established.", construct_data)
    add_internal_sheet("04A_CONSTRUCT_HYPOTHESES", "OPTIONAL", "Prespecified construct-validity hypotheses. These are not inferred from observed correlations.", hypothesis_df)
  }

  cg_cfg <- cfg$criterion_known_groups
  if (!is.null(cg_cfg)) {
    criterion_hyp <- cg_cfg$criterion_hypotheses %||% list()
    if (length(criterion_hyp)) {
      criterion_names <- unique(vapply(criterion_hyp, function(h) as.character(h$criterion_variable %||% ""), character(1)))
      criterion_names <- criterion_names[criterion_names %in% names(df) & criterion_names != id_col & !criterion_names %in% item_names]
      if (!length(criterion_names)) stop("Criterion-validity hypotheses refer to variables that are not available in the source dataset.")
      criterion_data <- data.frame(ID = df[[id_col]], stringsAsFactors = FALSE, check.names = FALSE)
      for (nm in criterion_names) criterion_data[[nm]] <- df[[nm]]
      criterion_plan <- do.call(rbind, lapply(criterion_hyp, function(h) {
        nm <- as.character(h$criterion_variable %||% "")
        if (!nm %in% criterion_names) stop("A criterion-validity hypothesis refers to an unavailable variable: ", nm)
        data.frame(
          Questionnaire_Score = as.character(h$questionnaire_score %||% ""),
          Criterion_Variable = nm,
          Criterion_Type = as.character(h$criterion_type %||% ""),
          Expected_Direction = as.character(h$expected_direction %||% "Not prespecified"),
          stringsAsFactors = FALSE, check.names = FALSE
        )
      }))
      add_internal_sheet("05_CRITERION_VALIDITY_DATA", "OPTIONAL", "External criterion variables used only after final scoring has been established.", criterion_data)
      add_internal_sheet("05A_CRITERION_PLAN", "OPTIONAL", "Prespecified criterion-validity hypotheses. QVal selects the validated statistical route automatically.", criterion_plan)
    }

    known_hyp <- cg_cfg$known_groups_hypotheses %||% list()
    if (length(known_hyp)) {
      group_names <- unique(vapply(known_hyp, function(h) as.character(h$group_variable %||% ""), character(1)))
      group_names <- group_names[group_names %in% names(df) & group_names != id_col & !group_names %in% item_names]
      if (!length(group_names)) stop("Known-groups hypotheses refer to variables that are not available in the source dataset.")
      group_data <- data.frame(ID = df[[id_col]], stringsAsFactors = FALSE, check.names = FALSE)
      for (nm in group_names) group_data[[nm]] <- df[[nm]]
      group_plan <- do.call(rbind, lapply(known_hyp, function(h) {
        nm <- as.character(h$group_variable %||% "")
        if (!nm %in% group_names) stop("A known-groups hypothesis refers to an unavailable variable: ", nm)
        data.frame(
          Questionnaire_Score = as.character(h$questionnaire_score %||% ""),
          Group_Variable = nm,
          Group_Type = as.character(h$group_type %||% ""),
          Expected_Pattern = as.character(h$expected_pattern %||% ""),
          stringsAsFactors = FALSE, check.names = FALSE
        )
      }))
      add_internal_sheet("06_KNOWN_GROUPS_DATA", "OPTIONAL", "Grouping variables used for prespecified known-groups validity hypotheses.", group_data)
      add_internal_sheet("06A_KNOWN_GROUPS_PLAN", "OPTIONAL", "Prespecified known-groups hypotheses. QVal chooses the statistical comparison automatically.", group_plan)
    }
  }

  ge_cfg <- cfg$group_equivalence
  dif_cfg <- cfg$dif
  ge_plans <- if (!is.null(ge_cfg)) ge_cfg$plans %||% list() else list()
  dif_plans <- if (!is.null(dif_cfg)) dif_cfg$plans %||% list() else list()

  mi_names <- unique(vapply(ge_plans, function(h) as.character(h$grouping_variable %||% ""), character(1)))
  dif_names <- unique(vapply(dif_plans, function(h) as.character(h$grouping_variable %||% ""), character(1)))
  group_names <- unique(c(mi_names, dif_names))
  group_names <- group_names[group_names %in% names(df) & group_names != id_col & !group_names %in% item_names]

  if (length(c(ge_plans, dif_plans)) && !length(group_names)) {
    stop("Group-equivalence/DIF plan refers to grouping variables that are not available in the source dataset.")
  }

  if (length(group_names)) {
    group_data <- data.frame(ID = df[[id_col]], stringsAsFactors = FALSE, check.names = FALSE)
    for (nm in group_names) group_data[[nm]] <- df[[nm]]

    group_plan <- do.call(rbind, lapply(group_names, function(nm) {
      data.frame(
        Grouping_Variable = nm,
        Measurement_Invariance = ifelse(nm %in% mi_names, "YES", "NO"),
        DIF = ifelse(nm %in% dif_names, "YES", "NO"),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
    }))

    add_internal_sheet(
      "07_GROUP_EQUIVALENCE_DATA", "OPTIONAL",
      "Theory-defined categorical grouping variables for measurement-invariance and DIF analyses.",
      group_data
    )
    add_internal_sheet(
      "07A_GROUP_EQUIVALENCE_PLAN", "OPTIONAL",
      "V10/V11 preserve separate Measurement_Invariance and DIF flags for each prespecified grouping variable.",
      group_plan
    )
  }



  tr_cfg <- cfg$test_retest
  if (!is.null(tr_cfg) && nzchar(as.character(tr_cfg$source_file %||% ""))) {
    tr_path <- as.character(tr_cfg$source_file)
    stop_if_missing(tr_path, "Test-retest evidence file")
    tr_raw <- normalise_df(read_rectangular(tr_path))

    tr_id <- as.character(tr_cfg$id_column %||% "")
    tr_time <- as.character(tr_cfg$time_column %||% "")
    t1_value <- as.character(tr_cfg$t1_label %||% "")
    t2_value <- as.character(tr_cfg$t2_label %||% "")
    tr_date <- as.character(tr_cfg$date_column %||% "")

    if (!tr_id %in% names(tr_raw)) stop("Selected test-retest ID column is not present in the evidence file.")
    if (!tr_time %in% names(tr_raw)) stop("Selected test-retest Time column is not present in the evidence file.")
    if (!nzchar(t1_value) || !nzchar(t2_value) || identical(t1_value, t2_value)) stop("Choose two distinct test-retest occasion labels.")
    if (any(!item_names %in% names(tr_raw))) stop("The test-retest evidence file must contain all questionnaire item columns used by the finalized scoring model.")
    if (nzchar(tr_date) && !tr_date %in% names(tr_raw)) stop("Selected test-retest date column is not present in the evidence file.")

    time_char <- trimws(as.character(tr_raw[[tr_time]]))
    keep <- time_char %in% c(t1_value, t2_value)
    if (!any(keep)) stop("The selected test-retest occasion labels were not found in the evidence file.")
    tr_sub <- tr_raw[keep, , drop = FALSE]
    canonical_time <- ifelse(trimws(as.character(tr_sub[[tr_time]])) == t1_value, "T1", "T2")

    if (any(is.na(tr_sub[[tr_id]]) | trimws(as.character(tr_sub[[tr_id]])) == "")) stop("The test-retest ID variable contains missing values.")
    if (anyDuplicated(paste(as.character(tr_sub[[tr_id]]), canonical_time, sep="__"))) stop("The selected test-retest occasions contain duplicate participant-time rows.")

    ids1 <- unique(as.character(tr_sub[[tr_id]][canonical_time == "T1"]))
    ids2 <- unique(as.character(tr_sub[[tr_id]][canonical_time == "T2"]))
    paired_ids <- intersect(ids1, ids2)
    if (length(paired_ids) < 20L) stop("Fewer than 20 participants have both selected test-retest occasions. QVal requires at least 20 paired participants for the Guided V12 analysis.")

    tr_out <- data.frame(ID = tr_sub[[tr_id]], Time = canonical_time, stringsAsFactors = FALSE, check.names = FALSE)
    if (nzchar(tr_date)) tr_out$Assessment_Date <- tr_sub[[tr_date]]
    for (nm in item_names) tr_out[[nm]] <- tr_sub[[nm]]

    add_internal_sheet(
      "09_TEST_RETEST", "OPTIONAL",
      paste0(
        "Guided V12 repeated-measures evidence. Selected source occasions '", t1_value, "' and '", t2_value,
        "' were mapped explicitly to canonical T1/T2. Other source occasions, if present, are not included in this analysis."
      ),
      tr_out
    )
  }


  resp_cfg <- cfg$responsiveness
  if (!is.null(resp_cfg) && nzchar(as.character(resp_cfg$source_file %||% ""))) {
    resp_path <- as.character(resp_cfg$source_file)
    stop_if_missing(resp_path, "Responsiveness evidence file")
    resp_raw <- normalise_df(read_rectangular(resp_path))

    resp_id <- as.character(resp_cfg$id_column %||% "")
    resp_time <- as.character(resp_cfg$time_column %||% "")
    baseline_value <- as.character(resp_cfg$baseline_label %||% "")
    followup_value <- as.character(resp_cfg$followup_label %||% "")
    anchor_col <- as.character(resp_cfg$anchor_column %||% "")
    stable_value <- as.character(resp_cfg$stable_anchor_label %||% "")
    improved_value <- as.character(resp_cfg$minimally_improved_anchor_label %||% "")

    if (!resp_id %in% names(resp_raw)) stop("Selected responsiveness ID column is not present in the evidence file.")
    if (!resp_time %in% names(resp_raw)) stop("Selected responsiveness Time column is not present in the evidence file.")
    if (!nzchar(baseline_value) || !nzchar(followup_value) || identical(baseline_value, followup_value)) stop("Choose two distinct responsiveness occasion labels.")
    if (any(!item_names %in% names(resp_raw))) stop("The responsiveness evidence file must contain all questionnaire item columns used by the finalized scoring model.")
    if (nzchar(anchor_col) && !anchor_col %in% names(resp_raw)) stop("Selected global-change anchor column is not present in the responsiveness evidence file.")

    time_char <- trimws(as.character(resp_raw[[resp_time]]))
    keep <- time_char %in% c(baseline_value, followup_value)
    if (!any(keep)) stop("The selected responsiveness occasion labels were not found in the evidence file.")
    resp_sub <- resp_raw[keep, , drop = FALSE]
    canonical_time <- ifelse(trimws(as.character(resp_sub[[resp_time]])) == baseline_value, "Baseline", "Follow_up")

    if (any(is.na(resp_sub[[resp_id]]) | trimws(as.character(resp_sub[[resp_id]])) == "")) stop("The responsiveness ID variable contains missing values.")
    if (anyDuplicated(paste(as.character(resp_sub[[resp_id]]), canonical_time, sep="__"))) stop("The selected responsiveness occasions contain duplicate participant-time rows.")

    ids_b <- unique(as.character(resp_sub[[resp_id]][canonical_time == "Baseline"]))
    ids_f <- unique(as.character(resp_sub[[resp_id]][canonical_time == "Follow_up"]))
    paired_ids <- intersect(ids_b, ids_f)
    if (length(paired_ids) < 20L) stop("Fewer than 20 participants have both selected responsiveness occasions. QVal requires at least 20 paired participants for Guided V13.")

    resp_out <- data.frame(ID = resp_sub[[resp_id]], Time = canonical_time, stringsAsFactors = FALSE, check.names = FALSE)
    for (nm in item_names) resp_out[[nm]] <- resp_sub[[nm]]

    add_internal_sheet(
      "10_LONGITUDINAL", "OPTIONAL",
      paste0(
        "Guided V13 responsiveness evidence. Selected source occasions '", baseline_value, "' and '", followup_value,
        "' were mapped explicitly to canonical Baseline/Follow_up. Other source occasions, if present, are not included in this analysis."
      ),
      resp_out
    )

    if (nzchar(anchor_col)) {
      if (!nzchar(stable_value) || !nzchar(improved_value) || identical(stable_value, improved_value)) stop("When a global-change anchor is selected, choose distinct source labels for Stable and Minimally improved.")
      follow_idx <- canonical_time == "Follow_up"
      aa <- data.frame(
        ID = as.character(resp_sub[[resp_id]][follow_idx]),
        Source_Anchor = trimws(as.character(resp_sub[[anchor_col]][follow_idx])),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      aa <- aa[aa$ID %in% paired_ids, , drop = FALSE]
      aa <- aa[!is.na(aa$Source_Anchor) & nzchar(aa$Source_Anchor), , drop = FALSE]
      bad_anchor <- setdiff(unique(aa$Source_Anchor), c(stable_value, improved_value))
      if (length(bad_anchor)) stop(paste0(
        "The selected anchor column contains follow-up label(s) outside the two prespecified categories: ",
        paste(bad_anchor, collapse=", "),
        ". Guided V13 does not discard or recode extra anchor categories silently."
      ))
      if (anyDuplicated(aa$ID)) stop("The responsiveness anchor contains duplicate participant IDs after follow-up selection.")
      anchor_out <- data.frame(
        ID = aa$ID,
        Global_Change_Anchor = ifelse(aa$Source_Anchor == stable_value, "Stable", "Minimally improved"),
        stringsAsFactors = FALSE,
        check.names = FALSE
      )
      if (sum(anchor_out$Global_Change_Anchor == "Stable") < 10L || sum(anchor_out$Global_Change_Anchor == "Minimally improved") < 10L) {
        stop("Guided V13 requires at least 10 Stable and 10 Minimally improved participants for anchor-based MIC estimation.")
      }

      add_internal_sheet(
        "10A_RESPONSIVENESS_ANCHOR", "OPTIONAL",
        paste0(
          "Guided V13 global-change anchor. Source labels '", stable_value, "' and '", improved_value,
          "' were explicitly mapped by the user to canonical Stable and Minimally improved."
        ),
        anchor_out
      )
    }
  }

  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  openxlsx::saveWorkbook(wb, output_file, overwrite = TRUE)

  list(
    schema_version = "0.1.0",
    status = "PREPARED",
    workbook_path = normalizePath(output_file, winslash = "/", mustWork = TRUE),
    selected_item_count = length(item_names),
    participant_count = nrow(main_df),
    analysis_plan = list(
      scenario = setup$Validation_Scenario,
      first_module = "data_quality",
      automatic_sample_plan = sample_plan_now,
      message = "QVal will first validate coding and the structural sample plan. No items or factors will be changed automatically."
    )
  )
}

augment_cfa_candidate_operation <- function() {
  stop_if_missing(input_file, "Prepared QVal workbook")
  stop_if_missing(config_file, "CFA candidate config")
  if (is.null(output_file) || !nzchar(output_file)) stop("--output is required")
  cfg <- jsonlite::fromJSON(config_file, simplifyVector = FALSE)
  cand_items <- cfg$items %||% list()
  if (!length(cand_items)) stop("The researcher-defined CFA candidate contains no items.")

  candidate_df <- do.call(rbind, lapply(cand_items, function(x) data.frame(
    Item=as.character(x$item %||% ""),
    Include=toupper(as.character(x$include %||% "YES")),
    CFA_Factor=as.character(x$factor %||% ""),
    Rationale=as.character(x$rationale %||% ""),
    stringsAsFactors=FALSE, check.names=FALSE
  )))
  if (any(!candidate_df$Include %in% c("YES","NO"))) stop("CFA candidate Include must be YES or NO.")
  if (anyDuplicated(candidate_df$Item)) stop("CFA candidate contains duplicate item identifiers.")
  retained <- candidate_df$Include == "YES"
  if (!any(retained)) stop("The CFA candidate retains no items.")
  if (any(!nzchar(trimws(candidate_df$CFA_Factor[retained])))) stop("Every retained CFA candidate item requires a factor assignment.")

  wb <- openxlsx::loadWorkbook(input_file)
  if (!all(c("00_SETUP","01_ITEMS","02_MAIN_DATA") %in% names(wb))) stop("The selected file is not a prepared QVal workbook.")
  if ("01C_NEW_CFA_CANDIDATE" %in% names(wb)) openxlsx::removeWorksheet(wb,"01C_NEW_CFA_CANDIDATE")
  openxlsx::addWorksheet(wb,"01C_NEW_CFA_CANDIDATE")
  openxlsx::writeData(wb,"01C_NEW_CFA_CANDIDATE","01C_NEW_CFA_CANDIDATE",startCol=1,startRow=1,colNames=FALSE)
  openxlsx::writeData(wb,"01C_NEW_CFA_CANDIDATE","DESKTOP INTERNAL — NEW CFA CANDIDATE",startCol=1,startRow=2,colNames=FALSE)
  source_txt <- toupper(as.character(cfg$factor_count_source %||% "PA_RECOMMENDED"))
  nfac <- suppressWarnings(as.integer(cfg$selected_factor_count %||% NA_integer_))
  openxlsx::writeData(wb,"01C_NEW_CFA_CANDIDATE",paste0("Researcher-defined EFA-stage structure passed to Independent CFA. Selected factors=",nfac,"; source=",source_txt,". EFA-stage changes are not post-hoc because the confirmation sample remains untouched."),startCol=1,startRow=3,colNames=FALSE)
  openxlsx::writeData(wb,"01C_NEW_CFA_CANDIDATE",candidate_df,startCol=1,startRow=5,colNames=TRUE,rowNames=FALSE,keepNA=FALSE)
  dir.create(dirname(output_file),recursive=TRUE,showWarnings=FALSE)
  openxlsx::saveWorkbook(wb,output_file,overwrite=TRUE)
  list(schema_version="0.1.0",status="PREPARED",workbook_path=normalizePath(output_file,winslash="/",mustWork=TRUE))
}

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

result <- tryCatch({
  if (identical(operation, "preview")) preview_operation()
  else if (identical(operation, "column_values")) column_values_operation()
  else if (identical(operation, "full_data")) full_data_operation()
  else if (identical(operation, "write_data")) write_data_operation()
  else if (identical(operation, "materialize")) materialize_operation()
  else if (identical(operation, "augment_cfa_candidate")) augment_cfa_candidate_operation()
  else stop("Unsupported intake operation.")
}, error = function(e) {
  list(schema_version = "0.1.0", status = "TECHNICAL_ERROR", message = conditionMessage(e))
})

if (is.null(result_file) || !nzchar(result_file)) stop("--result is required")
writeLines(jsonlite::toJSON(result, auto_unbox = TRUE, pretty = !identical(operation, "full_data"), na = "null", dataframe = "rows"), result_file, useBytes = TRUE)
if (identical(result$status, "TECHNICAL_ERROR")) quit(status = 1L)
