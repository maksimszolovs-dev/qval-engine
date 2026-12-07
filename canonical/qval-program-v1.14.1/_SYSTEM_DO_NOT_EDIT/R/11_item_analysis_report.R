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
# QuestionnaireValidator - Module 2 reporting and figures
# ==============================================================================

qv_item_analysis_results_text <- function() {
  s <- QV$item_analysis_summary
  val <- function(metric) {
    x <- s$Value[s$Metric == metric]
    if (length(x)) as.character(x[1]) else NA_character_
  }

  n <- val("Participants in item-analysis sample")
  method <- val("Inter-item correlation method")
  stats <- QV$item_statistics
  recs <- QV$item_recommendations

  weak <- stats$Item[stats$CITC_Review_lt_30]
  redundant <- QV$redundant_pairs[QV$redundant_pairs$Redundancy_Review_ge_80, , drop = FALSE]
  cross <- recs$Item[recs$Cross_Domain_Review]

  p1 <- paste0(
    "Item analysis used ", QV$item_analysis_sample_label, " (n = ", n,
    "). When an independent CFA subset was available, it was preserved for later confirmation. Item distributions were summarized using scored item responses, and corrected item-rest correlations (CITC) were calculated within each prespecified provisional domain when possible; a total-item-rest fallback is used only when domain metadata are unavailable or unusable. Inter-item associations were estimated using ", method, "."
  )

  weak_text <- if (length(weak)) {
    paste0("Item(s) with provisional-domain CITC below .30: ", paste(weak, collapse = ", "), ".")
  } else {
    "No item had a provisional-domain CITC below .30."
  }

  red_text <- if (nrow(redundant)) {
    pair_txt <- paste0(redundant$Item_1, "–", redundant$Item_2, " (r = ", sprintf("%.2f", redundant$Correlation), ")")
    paste0("Very high inter-item associations (|r| >= .80) were observed for ", paste(pair_txt, collapse = "; "), ", suggesting possible content redundancy.")
  } else {
    "No item pair exceeded the |r| >= .80 redundancy-review heuristic."
  }

  cross_text <- if (length(cross)) {
    paste0("The correlation-pattern screen flagged ", paste(cross, collapse = ", "),
           " because the strongest cross-domain association was at least as strong as the strongest within-domain association; this is only a cue for EFA review and is not itself evidence of cross-loading.")
  } else {
    "No item was flagged by the correlation-pattern screen for cross-domain review."
  }

  carry <- recs[grepl("full-sample data quality", recs$Reasons, fixed = TRUE), , drop = FALSE]
  carry_text <- if (nrow(carry)) {
    paste0("Previously identified data-quality signals were retained in the recommendation engine for ",
           paste(carry$Item, collapse = ", "), ".")
  } else {
    "No prior data-quality signal required carry-forward into the item recommendation engine."
  }

  p2 <- paste(weak_text, red_text, cross_text, carry_text)
  p3 <- "Item-retention decisions should integrate these statistics with Cognitive Pretest (Pilot Study) evidence, theoretical importance, construct coverage and domain coverage. No item was removed automatically."
  paste(p1, p2, p3, sep = "\n\n")
}

qv_save_item_analysis_figures <- function(input_file) {
  if (!qv_yes(qv_get_setting("Create_Figures", "YES"))) return(character())
  if (is.null(QV$item_statistics) || nrow(QV$item_statistics) == 0L) return(character())

  out_dir <- file.path(qv_output_dir(input_file), "Figures")
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  files <- character()

  # Figure 05: item means ± SD on the scored scale.
  d5 <- QV$item_statistics
  d5$Item <- factor(d5$Item, levels = rev(d5$Item))
  p5 <- ggplot2::ggplot(d5, ggplot2::aes(x = Mean_Scored, y = Item)) +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = Mean_Scored - SD_Scored, xmax = Mean_Scored + SD_Scored),
                           orientation = "y", width = .18, linewidth = .45, colour = "#7893A8") +
    ggplot2::geom_point(size = 2.2, colour = "#1F6FB2") +
    ggplot2::labs(
      title = "Item descriptive profile",
      subtitle = "Scored item mean ± SD in the development/EFA sample",
      x = "Scored response", y = NULL
    ) + qv_clean_figure_theme()
  f5 <- file.path(out_dir, "Figure_05_Item_Descriptive_Profile.png")
  ggplot2::ggsave(f5, p5, width = 8.8, height = 7.2, dpi = 320, bg = "white")
  files <- c(files, f5)

  # Figure 06: provisional-domain CITC.
  d6 <- QV$item_statistics[is.finite(QV$item_statistics$Provisional_Domain_CITC), , drop = FALSE]
  d6$Item <- factor(d6$Item, levels = rev(d6$Item[order(d6$Provisional_Domain_CITC)]))
  p6 <- ggplot2::ggplot(d6, ggplot2::aes(x = Provisional_Domain_CITC, y = Item)) +
    ggplot2::geom_segment(ggplot2::aes(x = 0, xend = Provisional_Domain_CITC, yend = Item), linewidth = .7, colour = "#A8BAC8") +
    ggplot2::geom_point(size = 2.5, colour = "#178F8F") +
    ggplot2::geom_vline(xintercept = .30, linetype = 2, linewidth = .5, colour = "#B26A00") +
    ggplot2::labs(
      title = "Provisional-domain corrected item-rest correlations",
      subtitle = "Dashed line = .30 review heuristic; values are not automatic deletion rules",
      x = "Corrected item-rest correlation (CITC)", y = NULL
    ) + qv_clean_figure_theme()
  if (nrow(d6) > 0L) {
    f6 <- file.path(out_dir, "Figure_06_Provisional_Domain_CITC.png")
    ggplot2::ggsave(f6, p6, width = 8.8, height = 7.2, dpi = 320, bg = "white")
    files <- c(files, f6)
  }

  # Figure 07: inter-item correlation heatmap.
  d7 <- QV$item_cor_long
  d7$Item_1 <- factor(d7$Item_1, levels = rownames(QV$item_cor_matrix))
  d7$Item_2 <- factor(d7$Item_2, levels = rev(colnames(QV$item_cor_matrix)))
  p7 <- ggplot2::ggplot(d7, ggplot2::aes(x = Item_1, y = Item_2, fill = Correlation)) +
    ggplot2::geom_tile(colour = "white", linewidth = .15) +
    ggplot2::scale_fill_gradient2(low = "#3C78A8", mid = "white", high = "#B65345", midpoint = 0,
                                  limits = c(-1, 1), name = "r") +
    ggplot2::coord_fixed() +
    ggplot2::labs(
      title = "Inter-item correlation heatmap",
      subtitle = QV$item_cor_method,
      x = NULL, y = NULL
    ) + qv_clean_figure_theme(base_size = 9) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 55, hjust = 1, vjust = 1),
      panel.grid = ggplot2::element_blank()
    )
  f7 <- file.path(out_dir, "Figure_07_Inter_Item_Correlation_Heatmap.png")
  ggplot2::ggsave(f7, p7, width = 10.5, height = 9.0, dpi = 320, bg = "white")
  files <- c(files, f7)

  # Figure 08: review map - CITC vs strongest inter-item association.
  d8 <- QV$item_recommendations
  d8$Flagged <- d8$Recommendation != "NO MAJOR ITEM-ANALYSIS FLAG"
  d8_plot <- d8[is.finite(d8$Provisional_Domain_CITC) & is.finite(d8$Max_Absolute_InterItem_r), , drop = FALSE]
  p8 <- ggplot2::ggplot(d8_plot, ggplot2::aes(x = Provisional_Domain_CITC, y = Max_Absolute_InterItem_r)) +
    ggplot2::geom_vline(xintercept = .30, linetype = 2, linewidth = .45, colour = "#B26A00") +
    ggplot2::geom_hline(yintercept = .80, linetype = 2, linewidth = .45, colour = "#B26A00") +
    ggplot2::geom_point(ggplot2::aes(shape = Flagged), size = 2.6, colour = "#1F6FB2") +
    ggplot2::geom_text(data = d8_plot[d8_plot$Flagged, , drop = FALSE], ggplot2::aes(label = Item),
                       nudge_y = .025, size = 3, check_overlap = TRUE) +
    ggplot2::scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 17), guide = "none") +
    ggplot2::labs(
      title = "Item review map",
      subtitle = "Lower CITC suggests weakness; very high pairwise association may suggest redundancy",
      x = "Provisional-domain CITC", y = "Maximum absolute inter-item correlation"
    ) + qv_clean_figure_theme()
  if (nrow(d8_plot) > 0L) {
    f8 <- file.path(out_dir, "Figure_08_Item_Review_Map.png")
    ggplot2::ggsave(f8, p8, width = 8.5, height = 6.0, dpi = 320, bg = "white")
    files <- c(files, f8)
  }

  files
}

qv_write_item_analysis_report <- function(input_file) {
  out_dir <- qv_output_dir(input_file)
  all_binary <- !is.null(QV$item_statistics) && nrow(QV$item_statistics) > 0L && "Response_Type" %in% names(QV$item_statistics) && all(toupper(as.character(QV$item_statistics$Response_Type)) == "BINARY")
  all_continuous <- !is.null(QV$item_statistics) && nrow(QV$item_statistics) > 0L && "Response_Type" %in% names(QV$item_statistics) && all(toupper(as.character(QV$item_statistics$Response_Type)) == "CONTINUOUS")
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  report_file <- file.path(out_dir, "03_Item_Analysis_Report.xlsx")
  text_file <- file.path(out_dir, "03_Item_Analysis_Results_Draft.txt")

  wb <- openxlsx::createWorkbook(creator = "QuestionnaireValidator", title = "Item analysis report")
  qv_add_styled_sheet(wb, "00_Summary", QV$item_analysis_summary, "#178F8F")
  qv_add_styled_sheet(wb, "01_Item_Statistics", QV$item_statistics, "#1F6FB2")

  citc <- QV$item_statistics[, c(
    "Item", "Domain", "N_Valid", "Missing_Percent", "Floor_Percent", "Ceiling_Percent",
    "CITC_Scope", "Provisional_Domain_CITC",
    "Provisional_Domain_ItemRest_Spearman", "CITC_Review_lt_30",
    "Max_Absolute_InterItem_r", "Strongest_Associated_Item", "Recommendation", "Recommendation_Reasons"
  ), drop = FALSE]
  qv_add_styled_sheet(wb, "02_CITC", citc, "#178F8F")

  cm <- as.data.frame(round(QV$item_cor_matrix, 3), check.names = FALSE)
  cm <- cbind(Item = rownames(QV$item_cor_matrix), cm)
  qv_add_styled_sheet(wb, "03_Inter_Item_Matrix", cm, "#1F6FB2")
  qv_add_styled_sheet(wb, "04_Inter_Item_Long", QV$item_cor_long, "#1F6FB2")

  redundant <- QV$redundant_pairs
  if (nrow(redundant) == 0L) redundant <- data.frame(Message = "No pair met the redundancy/negative-association review criteria.")
  qv_add_styled_sheet(wb, "05_Redundant_Pairs", redundant, "#B26A00")
  qv_add_styled_sheet(wb, "06_Item_Recommendations", QV$item_recommendations, "#B26A00")

  method_notes <- data.frame(
    Component = c("Analysis sample", "Descriptive statistics", "CITC", "Inter-item associations", "Redundancy", "Cross-domain review"),
    Method = c(
      QV$item_analysis_sample_label,
      if (all_continuous) "Scored continuous/VAS item responses: valid N, missingness, mean/SD, median/IQR, observed range, skewness, excess kurtosis and boundary accumulation." else if (all_binary) "Scored binary item responses: valid N, missingness, endorsement prevalence at both endpoints, and descriptive summaries. The >15% ordinal floor/ceiling heuristic is not used for binary items." else "Scored item responses: valid N, missingness, mean/SD, median/IQR, observed range, skewness, excess kurtosis, floor/ceiling.",
      "Pearson corrected item-rest correlation against the remaining items in the item's prespecified provisional domain; Spearman item-rest is also reported.",
      QV$item_cor_method,
      "|r| >= .80 is flagged for possible redundancy; this is a review heuristic.",
      "A high cross-domain item association is only flagged for later EFA inspection; it is not labelled a cross-loading at this stage."
    ),
    Why = c(
      "Potential item-reduction decisions are made without using the independent CFA confirmation sample.",
      if (all_continuous) "For continuous/VAS items, endpoint accumulation is a boundary/targeting diagnostic; unique numeric values are not treated as response categories." else if (all_binary) "Binary endpoint prevalence reflects item difficulty/targeting and sample composition; <10% at one endpoint is a review cue rather than an automatic deletion rule." else "These are descriptive diagnostics for ordinal items; they do not make Likert responses continuous by assumption.",
      "Domain-specific CITC avoids penalising items simply because the questionnaire is intentionally multidimensional.",
      if (all_continuous) "Continuous item relationships are represented by Pearson correlations." else if (all_binary) "Dichotomous item relationships are represented by tetrachoric-equivalent latent-response correlations when estimation permits." else "Ordinal item relationships are better represented by polychoric correlations when assumptions/estimation permit.",
      "Very high association can reflect duplicated content/local dependence rather than better measurement.",
      "Cross-loading is a factor-analytic concept and will be evaluated in Module 4 EFA."
    ),
    stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "07_Method_Notes", method_notes, "#6B5B95")

  teaching <- data.frame(
    Principle = c(
      "Do not delete items mechanically",
      "CITC is provisional here",
      "Preserve CFA independence",
      "Polychoric correlation is not a pass/fail test",
      "Redundancy is not the same as reliability",
      "Correlation pattern does not prove cross-loading"
    ),
    Explanation = c(
      "Combine statistics with Cognitive Pretest (Pilot Study), theory and domain coverage.",
      "The domains are prespecified hypotheses; their structure has not yet been confirmed by EFA/CFA.",
      "The confirmatory sample should not be used to tune item selection before CFA.",
      "The matrix is evidence for factorability/structure and may be affected by sparse ordinal categories.",
      "Two near-duplicate items can inflate internal consistency while adding little new information.",
      "Only EFA/CFA can directly evaluate factor loadings and cross-loadings."
    ),
    stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "08_Teaching_Notes", teaching, "#6B5B95")

  openxlsx::saveWorkbook(wb, report_file, overwrite = TRUE)

  txt <- qv_item_analysis_results_text()
  writeLines(c(
    "ITEM ANALYSIS — AUTOMATIC RESULTS DRAFT",
    "=======================================",
    "",
    txt,
    "",
    "Teaching note: all thresholds are review heuristics. Module 2 never deletes an item automatically."
  ), con = text_file, useBytes = TRUE)

  figure_files <- qv_save_item_analysis_figures(input_file)
  list(report_file = report_file, text_file = text_file, figure_files = figure_files)
}
