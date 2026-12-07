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
# QuestionnaireValidator - Module 1 reporting and figures
# ==============================================================================

qv_clean_figure_theme <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 2),
      plot.subtitle = ggplot2::element_text(size = base_size - 1, colour = "#445566"),
      axis.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      legend.position = "bottom",
      plot.margin = ggplot2::margin(10, 14, 10, 10)
    )
}

qv_save_data_quality_figures <- function(input_file) {
  if (!qv_yes(qv_get_setting("Create_Figures", "YES"))) return(character())
  all_binary <- !is.null(QV$item_quality) && nrow(QV$item_quality) > 0L && all(toupper(as.character(QV$item_quality$Response_Type)) == "BINARY")
  all_continuous <- !is.null(QV$item_quality) && nrow(QV$item_quality) > 0L && all(toupper(as.character(QV$item_quality$Response_Type)) == "CONTINUOUS")
  mixed_types <- !is.null(QV$item_quality) && nrow(QV$item_quality) > 0L && length(unique(toupper(as.character(QV$item_quality$Response_Type)))) > 1L
  if (is.null(QV$item_quality) || nrow(QV$item_quality) == 0L) return(character())

  out_dir <- file.path(qv_output_dir(input_file), "Figures")
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  files <- character()

  # Figure 1: item missingness
  d1 <- QV$item_quality
  d1$Item <- factor(d1$Item, levels = rev(d1$Item[order(d1$Missing_Percent)]))
  p1 <- ggplot2::ggplot(d1, ggplot2::aes(x = Missing_Percent, y = Item)) +
    ggplot2::geom_col(width = 0.72, fill = "#1F6FB2") +
    ggplot2::geom_vline(xintercept = 10, linetype = 2, linewidth = 0.5, colour = "#B26A00") +
    ggplot2::labs(
      title = "Item-level missingness",
      subtitle = "Dashed line shows the >10% review threshold used for teaching",
      x = "Missing responses (%)", y = NULL
    ) + qv_clean_figure_theme()
  f1 <- file.path(out_dir, "Figure_01_Item_Missingness.png")
  ggplot2::ggsave(f1, p1, width = 8.5, height = 7.0, dpi = 320, bg = "white")
  files <- c(files, f1)

  # Figure 2: response distributions
  if (!is.null(QV$response_distributions) && nrow(QV$response_distributions) > 0L) {
    d2 <- QV$response_distributions
    d2$Response <- factor(d2$Response)
    p2 <- ggplot2::ggplot(d2, ggplot2::aes(x = Item, y = Percent_Valid, fill = Response)) +
      ggplot2::geom_col(position = "fill", width = 0.85) +
      ggplot2::scale_y_continuous(labels = function(x) paste0(round(100*x), "%"), expand = c(0,0)) +
      ggplot2::scale_fill_brewer(palette = "Blues", direction = 1) +
      ggplot2::labs(
        title = "Questionnaire response distributions",
        subtitle = "Distribution of valid responses within each item",
        x = NULL, y = "Proportion of valid responses", fill = "Response"
      ) + qv_clean_figure_theme() +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 55, hjust = 1, vjust = 1))
    f2 <- file.path(out_dir, "Figure_02_Response_Distributions.png")
    ggplot2::ggsave(f2, p2, width = 12, height = 6.5, dpi = 320, bg = "white")
    files <- c(files, f2)
  }

  # Figure 3: participant completeness
  d3 <- QV$participant_quality
  p3 <- ggplot2::ggplot(d3, ggplot2::aes(x = Completion_Percent)) +
    ggplot2::geom_histogram(binwidth = 2, boundary = 0, fill = "#178F8F", colour = "white") +
    ggplot2::geom_vline(xintercept = 100 * qv_num(qv_get_setting("Minimum_Item_Completion", "0.80")),
                        linetype = 2, linewidth = 0.5, colour = "#B26A00") +
    ggplot2::scale_x_continuous(limits = c(0,100), breaks = seq(0,100,10)) +
    ggplot2::labs(
      title = "Participant-level questionnaire completeness",
      subtitle = "Dashed line = prespecified minimum proportion of completed items",
      x = "Questionnaire completion (%)", y = "Participants"
    ) + qv_clean_figure_theme()
  f3 <- file.path(out_dir, "Figure_03_Participant_Completeness.png")
  ggplot2::ggsave(f3, p3, width = 8.5, height = 5.5, dpi = 320, bg = "white")
  files <- c(files, f3)

  # Figure 4: floor / ceiling
  d4 <- rbind(
    data.frame(Item = QV$item_quality$Item, Type = "Floor", Percent = QV$item_quality$Floor_Percent),
    data.frame(Item = QV$item_quality$Item, Type = "Ceiling", Percent = QV$item_quality$Ceiling_Percent)
  )
  p4 <- ggplot2::ggplot(d4, ggplot2::aes(x = Item, y = Percent, fill = Type)) +
    ggplot2::geom_col(position = "dodge", width = 0.78) +
    ggplot2::scale_fill_manual(values = c("Floor" = "#5B8DB8", "Ceiling" = "#42A5A5"))
  if (all_binary) {
    p4 <- p4 +
      ggplot2::geom_hline(yintercept = 5, linetype = 2, linewidth = 0.4, colour = "#B26A00") +
      ggplot2::geom_hline(yintercept = 10, linetype = 3, linewidth = 0.4, colour = "#B26A00") +
      ggplot2::geom_hline(yintercept = 90, linetype = 3, linewidth = 0.4, colour = "#B26A00") +
      ggplot2::geom_hline(yintercept = 95, linetype = 2, linewidth = 0.4, colour = "#B26A00") +
      ggplot2::labs(
        title = "Binary item endpoint prevalence",
        subtitle = "Binary items use endpoint-prevalence review bands (<5% strong review; 5-<10% review), not the 15% floor/ceiling heuristic",
        x = NULL, y = "Participants at endpoint (%)", fill = NULL
      )
  } else {
    p4 <- p4 +
      ggplot2::geom_hline(yintercept = 15, linetype = 2, linewidth = 0.5, colour = "#B26A00") +
      ggplot2::labs(
        title = "Item floor and ceiling responses",
        subtitle = "Dashed line shows the 15% teaching heuristic; it is not an automatic deletion rule",
        x = NULL, y = "Participants at endpoint (%)", fill = NULL
      )
  }
  p4 <- p4 + qv_clean_figure_theme() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 55, hjust = 1, vjust = 1))
  f4 <- file.path(out_dir, "Figure_04_Floor_Ceiling.png")
  ggplot2::ggsave(f4, p4, width = 12, height = 6.5, dpi = 320, bg = "white")
  files <- c(files, f4)

  files
}

qv_data_quality_results_text <- function() {
  s <- QV$data_quality_summary
  val <- function(metric) {
    x <- s$Value[s$Metric == metric]
    if (length(x)) x[1] else NA
  }
  n <- val("Participants")
  items <- val("Included items")
  miss <- val("Overall ordinary item-level missingness among applicable cells (%)")
  complete_n <- val("Complete questionnaire cases")
  complete_pct <- val("Complete questionnaire cases (%)")
  min_completion <- qv_num(qv_get_setting("Minimum_Item_Completion", "0.80"))
  if (is.na(min_completion) || min_completion <= 0 || min_completion > 1) min_completion <- 0.80
  eligible_metric <- paste0("Participants eligible for provisional scoring (>=", round(100 * min_completion), "% completed)")
  eligible_pct_metric <- paste0(eligible_metric, " (%)")
  eligible_n <- val(eligible_metric)
  eligible_pct <- val(eligible_pct_metric)

  worst <- QV$item_quality[order(-QV$item_quality$Missing_Percent), , drop = FALSE]
  worst <- worst[1, , drop = FALSE]
  structural_n <- if (!is.null(QV$conditional_items)) length(QV$conditional_items) else 0L
  structural_cells_pct <- val("Structurally not-applicable cells (%)")
  all_binary <- !is.null(QV$item_quality) && nrow(QV$item_quality) > 0L && all(toupper(as.character(QV$item_quality$Response_Type)) == "BINARY")
  all_continuous <- !is.null(QV$item_quality) && nrow(QV$item_quality) > 0L && all(toupper(as.character(QV$item_quality$Response_Type)) == "CONTINUOUS")
  mixed_types <- !is.null(QV$item_quality) && nrow(QV$item_quality) > 0L && length(unique(toupper(as.character(QV$item_quality$Response_Type)))) > 1L
  floor_items <- QV$item_quality$Item[QV$item_quality$Floor_Review_gt15]
  ceil_items <- QV$item_quality$Item[QV$item_quality$Ceiling_Review_gt15]
  binary_review_items <- if ("Binary_Review" %in% names(QV$item_quality)) QV$item_quality$Item[QV$item_quality$Binary_Review | QV$item_quality$Binary_Strong_Review] else character()
  binary_strong_items <- if ("Binary_Strong_Review" %in% names(QV$item_quality)) QV$item_quality$Item[QV$item_quality$Binary_Strong_Review] else character()
  sparse_items <- if (!is.null(QV$response_distributions) && nrow(QV$response_distributions) > 0L &&
                       "Sparse_Category_lt3pct" %in% names(QV$response_distributions)) {
    unique(QV$response_distributions$Item[QV$response_distributions$Sparse_Category_lt3pct])
  } else character()

  p1 <- paste0(
    "Data quality was evaluated for ", n, " participants and ", items,
    " included questionnaire items. Ordinary item-level missingness among applicable item cells was ", miss,
    "%. Complete responses to all items applicable to each participant were available for ", complete_n,
    " participants (", complete_pct, "%). ",
    eligible_n, " participants (", eligible_pct, "%) completed at least ", round(100 * min_completion),
    "% of the items applicable to them and therefore met the provisional scoring-completeness rule. The highest ordinary item-level missingness among eligible participants was observed for ",
    worst$Item, " (", worst$Missing_Percent, "%).",
    if (structural_n > 0L) paste0(" Structural eligibility metadata identified ", structural_n, " conditional item(s); ", structural_cells_pct, "% of all item slots were structurally not applicable and were not counted as missing.") else ""
  )

  endpoint <- if (all_continuous) {
    if (length(floor_items) == 0L && length(ceil_items) == 0L) "No continuous item showed >15% accumulation exactly at its declared minimum or maximum boundary." else paste0(if(length(floor_items)) paste0("Declared-minimum boundary accumulation exceeded 15% for ",paste(floor_items,collapse=", "),". ") else "",if(length(ceil_items)) paste0("Declared-maximum boundary accumulation exceeded 15% for ",paste(ceil_items,collapse=", "),".") else "")
  } else if (all_binary) {
    if (!length(binary_review_items)) {
      "Binary endpoint prevalence was at least 10% at both response endpoints for every item; no binary endorsement-prevalence review flag was triggered."
    } else {
      paste0(
        "Binary endpoint-prevalence review was triggered for ", paste(binary_review_items, collapse = ", "), ". ",
        if (length(binary_strong_items)) paste0("Strong review (<5% at one endpoint): ", paste(binary_strong_items, collapse = ", "), ". ") else "",
        "The >15% ordinal floor/ceiling heuristic was not applied to binary items."
      )
    }
  } else if (mixed_types) {
    ord <- QV$item_quality[toupper(as.character(QV$item_quality$Response_Type)) == "ORDINAL",,drop=FALSE]
    con <- QV$item_quality[toupper(as.character(QV$item_quality$Response_Type)) == "CONTINUOUS",,drop=FALSE]
    bin <- QV$item_quality[toupper(as.character(QV$item_quality$Response_Type)) == "BINARY",,drop=FALSE]
    ord_flag <- if(nrow(ord)) unique(ord$Item[ord$Floor_Review_gt15 | ord$Ceiling_Review_gt15]) else character()
    con_flag <- if(nrow(con)) unique(con$Item[con$Floor_Review_gt15 | con$Ceiling_Review_gt15]) else character()
    bin_flag <- if(nrow(bin)) unique(bin$Item[bin$Binary_Review | bin$Binary_Strong_Review]) else character()
    paste0(
      "Mixed response types were handled with item-specific endpoint diagnostics. ",
      if(length(ord_flag)) paste0("Ordinal floor/ceiling review: ",paste(ord_flag,collapse=", "),". ") else "No ordinal item exceeded the 15% floor/ceiling teaching heuristic. ",
      if(length(bin_flag)) paste0("Binary endorsement-prevalence review: ",paste(bin_flag,collapse=", "),". ") else if(nrow(bin)) "No binary item had fewer than 10% of responses at either endpoint. " else "",
      if(length(con_flag)) paste0("Continuous boundary-accumulation review: ",paste(con_flag,collapse=", "),".") else if(nrow(con)) "No continuous/VAS item showed >15% accumulation exactly at its declared numeric boundary." else ""
    )
  } else if (length(floor_items) == 0L && length(ceil_items) == 0L) {
    "No ordinal/non-binary item exceeded the 15% teaching heuristic for floor or ceiling responses."
  } else {
    paste0(
      if (length(floor_items)) paste0("Floor-response proportions exceeded 15% for ", paste(floor_items, collapse = ", "), ". ") else "",
      if (length(ceil_items)) paste0("Ceiling-response proportions exceeded 15% for ", paste(ceil_items, collapse = ", "), ".") else ""
    )
  }

  # Item-level zero variance is a structural-analysis blocker and should be visible
  # already in the Data Quality narrative, not only later at factorability.
  zero_var_items <- character()
  if (!is.null(QV$main_scored) && !is.null(QV$scored_item_names) && length(QV$scored_item_names)) {
    for (it in names(QV$scored_item_names)) {
      sc <- QV$scored_item_names[[it]]
      if (!sc %in% names(QV$main_scored)) next
      app <- tryCatch(qv_item_applicable_mask(it, QV$main_analysis, "none"), error=function(e) rep(TRUE, nrow(QV$main_scored)))
      x <- qv_safe_numeric(QV$main_scored[[sc]])
      vv <- x[app & !is.na(x)]
      if (length(vv) >= 1L && length(unique(vv)) <= 1L) zero_var_items <- c(zero_var_items, it)
    }
  }
  zero_var_items <- unique(zero_var_items)
  pattern_n <- sum(QV$participant_quality$All_Answered_Items_Identical, na.rm = TRUE)
  long_n <- sum(QV$participant_quality$Long_String_Review_Flag, na.rm = TRUE)
  sparse_text <- if (all_continuous) {
    " Continuous/VAS responses were not treated as discrete response categories; sparse-category screening was not applied."
  } else if (mixed_types) {
    " Sparse-category screening was applied only to categorical items; continuous/VAS unique values were not treated as response categories."
  } else if (length(sparse_items)) {
    paste0(" Sparse observed response categories (<3% of valid responses) were identified for ",
           paste(sparse_items, collapse = ", "), ".")
  } else {
    " No observed response category represented <3% of valid responses."
  }

  p2 <- paste0(
    endpoint, sparse_text,
    if (length(zero_var_items)) paste0(" Zero-variance included item(s) detected: ", paste(zero_var_items, collapse=", "), ". These items make correlation-based structural analysis undefined until the data/coding issue is resolved; they were not deleted automatically.") else "",
    " Response-pattern screening identified ", pattern_n,
    " participant(s) with zero variability across answered items and ", long_n,
    " participant(s) meeting the prespecified long-string review rule. These diagnostics are review indicators only; no participant was automatically excluded."
  )

  paste(p1, p2, sep = "\n\n")
}

qv_write_data_quality_report <- function(input_file) {
  out_dir <- qv_output_dir(input_file)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  report_file <- file.path(out_dir, "01_Data_Quality_Report.xlsx")
  text_file <- file.path(out_dir, "01_Data_Quality_Results_Draft.txt")
  processed_file <- file.path(out_dir, "02_Processed_Data.xlsx")

  wb <- openxlsx::createWorkbook(creator = "QuestionnaireValidator", title = "Data quality report")
  qv_add_styled_sheet(wb, "00_Summary", QV$data_quality_summary, "#178F8F")
  qv_add_styled_sheet(wb, "01_Item_Data_Quality", QV$item_quality, "#1F6FB2")
  qv_add_styled_sheet(wb, "02_Response_Distributions", QV$response_distributions, "#1F6FB2")
  qv_add_styled_sheet(wb, "03_Participant_Completeness", QV$participant_quality, "#178F8F")
  if (!is.null(QV$structural_missingness_summary) && nrow(QV$structural_missingness_summary)) qv_add_styled_sheet(wb, "03b_Structural_Not_Applicable", QV$structural_missingness_summary, "#A65F00")

  response_flags <- QV$participant_quality[
    QV$participant_quality$All_Answered_Items_Identical |
      QV$participant_quality$Long_String_Review_Flag |
      QV$participant_quality$Below_Minimum_Completion,
    , drop = FALSE
  ]
  qv_add_styled_sheet(wb, "04_Response_Pattern_Flags", response_flags, "#B26A00")

  all_binary <- !is.null(QV$item_quality) && nrow(QV$item_quality) > 0L && all(toupper(as.character(QV$item_quality$Response_Type)) == "BINARY")
  all_continuous <- !is.null(QV$item_quality) && nrow(QV$item_quality) > 0L && all(toupper(as.character(QV$item_quality$Response_Type)) == "CONTINUOUS")
  mixed_types <- !is.null(QV$item_quality) && nrow(QV$item_quality) > 0L && length(unique(toupper(as.character(QV$item_quality$Response_Type)))) > 1L
  if (all_binary) {
    endpoint_cols <- intersect(c("Item", "Domain", "N_Valid", "Floor_N", "Floor_Percent", "Ceiling_N", "Ceiling_Percent",
                                "Binary_High_Endorsement_Percent", "Binary_Min_Endpoint_Percent", "Binary_Endorsement_Status", "Binary_Strong_Review", "Binary_Review"), names(QV$item_quality))
    qv_add_styled_sheet(wb, "05_Binary_Prevalence", QV$item_quality[, endpoint_cols, drop = FALSE], "#B26A00")
  } else {
    floor_ceil <- QV$item_quality[, c(
      "Item", "Domain", "N_Valid", "Floor_N", "Floor_Percent", "Ceiling_N", "Ceiling_Percent",
      "Floor_Review_gt15", "Ceiling_Review_gt15"
    ), drop = FALSE]
    qv_add_styled_sheet(wb, "05_Floor_Ceiling", floor_ceil, "#B26A00")
  }

  if (!is.null(QV$invalid_values) && nrow(QV$invalid_values) > 0L) {
    corrections <- QV$invalid_values
  } else {
    corrections <- data.frame(Message = "No invalid raw item responses required correction in the analysis copy.", stringsAsFactors = FALSE)
  }
  qv_add_styled_sheet(wb, "06_Corrections_Log", corrections, "#B26A00")
  qv_add_styled_sheet(wb, "07_Reverse_Scoring_Log", QV$reverse_scoring_log, "#6B5B95")

  decision_notes <- data.frame(
    Topic = c("Missingness", if (all_continuous) "Continuous boundary accumulation" else if (all_binary) "Binary endpoint prevalence" else "Floor/ceiling", "Straight-lining", "Long-string", "Invalid values", "Reverse scoring"),
    Program_Behaviour = c(
      "Describe and flag; do not impute automatically.",
      if (all_continuous) "Review excessive accumulation exactly at the declared numeric minimum/maximum; do not interpret unique numeric values as categories." else if (all_binary) "Review binary items when one endpoint has <10% prevalence (<5% strong review); do not apply the >15% ordinal floor/ceiling heuristic." else "Flag >15% as a teaching heuristic; do not delete items automatically.",
      "Flag zero within-person SD when at least two items are answered; do not exclude automatically.",
      "Flag a long run of identical answers using a transparent review threshold; do not exclude automatically.",
      "Convert invalid values to NA only in the analysis copy and preserve an audit log.",
      "Create separate __SCORED columns; raw item columns remain unchanged."
    ),
    Scientific_Principle = c(
      "Missing-data handling depends on amount, pattern, mechanism and analysis model.",
      if (all_continuous) "Boundary accumulation in continuous/VAS measures can indicate censoring, scale targeting, or true population concentration; it is not a response-category problem." else if (all_binary) "Binary endorsement prevalence reflects item difficulty/targeting and sample composition; imbalance is a review signal, not an automatic defect." else "Endpoint concentration may reflect population characteristics or item targeting, not merely a bad item.",
      "A constant response pattern is not by itself proof of careless responding.",
      "Long-string indices are screening indicators, not definitive evidence of invalid responding.",
      "Technical cleaning must be reproducible and reversible.",
      "Scoring transformations should be auditable."
    ),
    stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "08_Teaching_Notes", decision_notes, "#6B5B95")
  openxlsx::saveWorkbook(wb, report_file, overwrite = TRUE)

  # Processed data workbook: analysis-ready numeric items + scored copies.
  if (qv_yes(qv_get_setting("Create_Processed_Data", "YES"))) {
    pwb <- openxlsx::createWorkbook(creator = "QuestionnaireValidator", title = "Processed analysis copy")
    openxlsx::addWorksheet(pwb, "Analysis_Copy", gridLines = FALSE)
    openxlsx::writeData(pwb, "Analysis_Copy", QV$main_scored, withFilter = TRUE)
    openxlsx::freezePane(pwb, "Analysis_Copy", firstRow = TRUE)
    openxlsx::addWorksheet(pwb, "Item_Metadata", gridLines = FALSE)
    openxlsx::writeData(pwb, "Item_Metadata", QV$items, withFilter = TRUE)
    openxlsx::freezePane(pwb, "Item_Metadata", firstRow = TRUE)
    openxlsx::addWorksheet(pwb, "Corrections_Log", gridLines = FALSE)
    if (!is.null(QV$invalid_values) && nrow(QV$invalid_values)) {
      openxlsx::writeData(pwb, "Corrections_Log", QV$invalid_values)
    } else {
      openxlsx::writeData(pwb, "Corrections_Log", data.frame(Message = "No invalid responses corrected."))
    }
    openxlsx::saveWorkbook(pwb, processed_file, overwrite = TRUE)
  } else {
    processed_file <- NA_character_
  }

  txt <- qv_data_quality_results_text()
  writeLines(c(
    "DATA QUALITY — AUTOMATIC RESULTS DRAFT",
    "======================================",
    "",
    txt,
    "",
    "Teaching note: thresholds in this report are review heuristics, not automatic pass/fail or deletion rules."
  ), con = text_file, useBytes = TRUE)

  figure_files <- qv_save_data_quality_figures(input_file)

  list(
    report_file = report_file,
    text_file = text_file,
    processed_file = processed_file,
    figure_files = figure_files
  )
}
