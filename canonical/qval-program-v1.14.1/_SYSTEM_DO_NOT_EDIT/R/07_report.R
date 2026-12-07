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
# QuestionnaireValidator - beginner-friendly validation report
# ==============================================================================

qv_make_summary <- function() {
  sev <- c("CANNOT ANALYSE", "REVIEW", "PASS", "INFO")
  counts <- vapply(sev, function(s) sum(QV$issues$Severity == s), integer(1))

  overall <- if (qv_core_blocked()) {
    qv_blocking_input_status()
  } else if (counts["REVIEW"] > 0L || counts["CANNOT ANALYSE"] > 0L) {
    "READY WITH REVIEW ITEMS"
  } else {
    "READY"
  }

  data.frame(
    Metric = c("Overall input status", "Cannot-analyse checks", "Review checks", "Pass checks", "Available modules", "Skipped/review modules"),
    Result = c(
      overall,
      counts["CANNOT ANALYSE"],
      counts["REVIEW"],
      counts["PASS"],
      sum(QV$modules$Status == "AVAILABLE"),
      sum(QV$modules$Status != "AVAILABLE")
    ),
    stringsAsFactors = FALSE
  )
}

qv_add_styled_sheet <- function(wb, name, dat, tab_colour = "#1F6FB2") {
  if (is.null(dat) || !is.data.frame(dat) || ncol(dat) == 0L) {
    dat <- data.frame(Message = "No data available for this section.", stringsAsFactors = FALSE)
  }
  openxlsx::addWorksheet(wb, name, gridLines = FALSE, tabColour = tab_colour)
  openxlsx::writeData(wb, name, dat, startRow = 1, startCol = 1, withFilter = TRUE)

  header <- openxlsx::createStyle(
    fontColour = "#FFFFFF", fgFill = "#123A63",
    textDecoration = "bold", halign = "center", valign = "center",
    wrapText = TRUE, border = "Bottom", borderColour = "#D8E0E7"
  )
  openxlsx::addStyle(wb, name, header, rows = 1, cols = seq_len(max(1, ncol(dat))), gridExpand = TRUE, stack = TRUE)
  openxlsx::freezePane(wb, name, firstRow = TRUE)
  openxlsx::setColWidths(wb, name, cols = seq_len(max(1, ncol(dat))), widths = "auto")

  # Prevent unusably wide text columns.
  if (ncol(dat) > 0L) {
    widths <- pmin(pmax(nchar(names(dat)) + 2, 12), 35)
    openxlsx::setColWidths(wb, name, cols = seq_len(ncol(dat)), widths = widths)
  }
}

qv_write_validation_report <- function(input_file) {
  out_dir <- qv_output_dir(input_file)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  summary <- qv_make_summary()
  report_file <- file.path(out_dir, "00_Input_Validation_Report.xlsx")
  text_file <- file.path(out_dir, "00_Input_Validation_Summary.txt")

  wb <- openxlsx::createWorkbook(
    creator = "QuestionnaireValidator",
    title = "Questionnaire input validation report"
  )

  qv_add_styled_sheet(wb, "00_Summary", summary, "#178F8F")
  qv_add_styled_sheet(wb, "01_Issues", QV$issues, "#B26A00")
  qv_add_styled_sheet(wb, "02_Module_Availability", QV$modules, "#178F8F")
  qv_add_styled_sheet(wb, "03_Item_Checks", QV$item_checks, "#1F6FB2")
  qv_add_styled_sheet(wb, "04_Main_Data_Checks", QV$data_checks, "#1F6FB2")

  if (nrow(QV$invalid_values) > 0L) {
    qv_add_styled_sheet(wb, "05_Invalid_Values", QV$invalid_values, "#B26A00")
  } else {
    qv_add_styled_sheet(wb, "05_Invalid_Values", data.frame(Message = "No invalid raw item responses detected."), "#2E7D32")
  }

  qv_add_styled_sheet(wb, "06_Setup_Readback", QV$setup_table, "#6B5B95")

  manifest <- data.frame(
    Field = c("Input file", "Study name", "Instrument", "Run time", "R version", "readxl version", "openxlsx version"),
    Value = c(
      normalizePath(input_file, winslash = "/", mustWork = TRUE),
      qv_get_setting("Study_Name", ""),
      qv_get_setting("Instrument_Name", ""),
      format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      R.version.string,
      as.character(utils::packageVersion("readxl")),
      as.character(utils::packageVersion("openxlsx"))
    ),
    stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "07_Analysis_Manifest", manifest, "#6B5B95")

  # Conditional formatting-like status coloring using explicit styles.
  pass_style <- openxlsx::createStyle(fontColour = "#1B5E20", fgFill = "#E8F5E9")
  review_style <- openxlsx::createStyle(fontColour = "#7A4B00", fgFill = "#FFF4D6")
  stop_style <- openxlsx::createStyle(fontColour = "#8B1E1E", fgFill = "#FDECEC")

  if (nrow(QV$issues) > 0L) {
    rows <- seq_len(nrow(QV$issues)) + 1L
    pass_rows <- rows[QV$issues$Severity == "PASS"]
    review_rows <- rows[QV$issues$Severity == "REVIEW"]
    stop_rows <- rows[QV$issues$Severity == "CANNOT ANALYSE"]
    if (length(pass_rows) > 0L) openxlsx::addStyle(wb, "01_Issues", pass_style, rows = pass_rows, cols = 1, gridExpand = TRUE, stack = TRUE)
    if (length(review_rows) > 0L) openxlsx::addStyle(wb, "01_Issues", review_style, rows = review_rows, cols = 1, gridExpand = TRUE, stack = TRUE)
    if (length(stop_rows) > 0L) openxlsx::addStyle(wb, "01_Issues", stop_style, rows = stop_rows, cols = 1, gridExpand = TRUE, stack = TRUE)
  }

  openxlsx::saveWorkbook(wb, report_file, overwrite = TRUE)

  con <- file(text_file, open = "wt", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  writeLines("QUESTIONNAIRE VALIDATION INPUT CHECK", con)
  writeLines("====================================", con)
  writeLines(paste("Input:", normalizePath(input_file, winslash = "/", mustWork = TRUE)), con)
  writeLines(paste("Overall:", summary$Result[summary$Metric == "Overall input status"]), con)
  writeLines("", con)
  writeLines("MODULE AVAILABILITY", con)
  if (nrow(QV$modules) > 0L) {
    apply(QV$modules, 1, function(r) writeLines(paste0("- ", r[[1]], ": ", r[[2]], " — ", r[[3]], " ", r[[4]]), con))
  }
  writeLines("", con)
  writeLines("REVIEW / CANNOT ANALYSE ITEMS", con)
  important <- QV$issues[QV$issues$Severity %in% c("REVIEW", "CANNOT ANALYSE"), , drop = FALSE]
  if (nrow(important) == 0L) {
    writeLines("- None", con)
  } else {
    apply(important, 1, function(r) writeLines(paste0("- [", r[[1]], "] ", r[[2]], " / ", r[[3]], ": ", r[[4]], " Action: ", r[[5]]), con))
  }

  list(output_dir = out_dir, report_file = report_file, text_file = text_file, summary = summary)
}
