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
# QuestionnaireValidator - Module 4 EFA reporting and figures
# ==============================================================================

qv_efa_results_text <- function() {
  s <- QV$efa_summary
  val <- function(metric) {
    x <- s$Value[s$Metric == metric]
    if (length(x)) as.character(x[1]) else NA_character_
  }

  n <- val("Participants")
  pa_n <- suppressWarnings(as.integer(val("Parallel-analysis suggested factors")))
  candidates <- val("Candidate solutions fitted")
  decision <- val("Overall EFA teaching decision")
  d <- QV$efa_item_diagnostics

  weak <- d$Item[d$Weak_Loading_lt_40]
  cross <- d$Item[d$Cross_Loading_ge_30]
  lowh <- d$Item[d$Low_Communality_lt_30]
  mismatch <- d$Item[d$Provisional_Domain_Mismatch]

  fmt_items <- function(x, none) if (length(x)) paste(x, collapse = ", ") else none

  independence_note <- if (isTRUE(QV$development_used_full_main)) {
    " The full main sample was used for exploratory development because the prespecified EFA subset did not meet the program feasibility floor. Therefore, no participant subset remained statistically independent for later confirmatory use within this dataset."
  } else {
    " The independent CFA subset remained untouched for later confirmation."
  }

  p1 <- paste0(
    "Exploratory factor analysis was conducted in ", QV$item_analysis_sample_label,
    " (n = ", n, ").", independence_note, " Factor retention was evaluated primarily with parallel analysis (1000 iterations; 95th-percentile comparison), which suggested ",
    pa_n, if(pa_n == 1L) " factor. MINRES" else " factors. MINRES", " solutions with ", if (pa_n > 1L) "oblimin rotation" else "no rotation",
    " were fitted for the suggested solution and neighboring candidate solutions (", candidates, ")."
  )

  p2 <- paste0(
    "In the ", pa_n, "-factor diagnostic solution, items with primary loading < .40 were: ",
    fmt_items(weak, "none"), ". Items meeting the cross-loading review rule (two absolute loadings >= .30) were: ",
    fmt_items(cross, "none"), ". Items with communality h2 < .30 were: ",
    fmt_items(lowh, "none"), ".",
    if(qv_is_adaptation()) paste0(" Items whose primary factor differed from the provisional content-domain mapping were: ",fmt_items(mismatch,"none"),".") else " In NEW, prior domain labels were not used to name or define the exploratory factors."
  )

  strong <- QV$efa_recommendations$Item[QV$efa_recommendations$EFA_Recommendation == "STRONG REVIEW"]
  review <- QV$efa_recommendations$Item[QV$efa_recommendations$EFA_Recommendation == "REVIEW"]
  p3 <- paste0(
    "The cumulative recommendation engine classified ",
    if (length(strong)) paste0("strong review item(s): ", paste(strong, collapse = ", "), ". ") else "no item for strong review. ",
    if (length(review)) {
      efa_major <- if (!is.null(QV$efa_item_diagnostics) && nrow(QV$efa_item_diagnostics)) as.character(QV$efa_item_diagnostics$Item[QV$efa_item_diagnostics$Review]) else character()
      carried <- setdiff(review, efa_major)
      newefa <- intersect(review, efa_major)
      paste0(
        if (length(newefa)) paste0("Additional EFA review item(s): ", paste(newefa, collapse = ", "), ". ") else "",
        if (length(carried)) paste0("Earlier-module review signals carried forward despite no major EFA item-level trigger: ", paste(carried, collapse = ", "), ". ") else ""
      )
    } else "No additional review items were identified. ",
    "No item was removed automatically."
  )

  p4 <- paste0(
    "Overall EFA teaching decision: ", decision,
    ". In NEW, all included items are forwarded to independent CFA using their primary EFA factor assignment; review signals do not trigger automatic deletion. Factor names remain neutral until the investigator assigns substantive labels."
  )

  paste(p1, p2, p3, p4, sep = "\n\n")
}

qv_save_efa_figures <- function(input_file) {
  if (!qv_yes(qv_get_setting("Create_Figures", "YES"))) return(character())
  out_dir <- file.path(qv_output_dir(input_file), "Figures")
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  files <- character()

  # Figure 11: Parallel analysis.
  if (!is.null(QV$efa_parallel) && nrow(QV$efa_parallel) > 0L) {
    d <- QV$efa_parallel
    long <- rbind(
      data.frame(Factor = d$Factor, Series = "Observed factor eigenvalue", Eigenvalue = d$Observed_Factor_Eigenvalue),
      data.frame(Factor = d$Factor, Series = "Simulated 95th percentile", Eigenvalue = d$Simulated_95th_Percentile)
    )
    p <- ggplot2::ggplot(long, ggplot2::aes(x = Factor, y = Eigenvalue, linetype = Series, shape = Series)) +
      ggplot2::geom_line(linewidth = .7, colour = "#1F6FB2", na.rm = TRUE) +
      ggplot2::geom_point(size = 2.1, colour = "#1F6FB2", na.rm = TRUE) +
      ggplot2::geom_vline(xintercept = QV$efa_parallel_n, linetype = 3, linewidth = .45, colour = "#B26A00") +
      ggplot2::scale_x_continuous(breaks = seq_len(max(d$Factor))) +
      ggplot2::labs(
        title = "Parallel analysis for factor retention",
        subtitle = paste0("Suggested factors = ", QV$efa_parallel_n, "; observed values compared with simulated 95th percentile"),
        x = "Factor", y = "Factor eigenvalue", linetype = NULL, shape = NULL
      ) + qv_clean_figure_theme()
    f <- file.path(out_dir, "Figure_11_Parallel_Analysis.png")
    ggplot2::ggsave(f, p, width = 8.8, height = 5.8, dpi = 320, bg = "white")
    files <- c(files, f)
  }

  # Figure 12: primary loading heatmap.
  if (!is.null(QV$efa_primary_loadings) && nrow(QV$efa_primary_loadings) > 0L) {
    ld <- QV$efa_primary_loadings
    fcols <- grep("^F[0-9]+$", names(ld), value = TRUE)
    long <- do.call(rbind, lapply(fcols, function(fc) data.frame(
      Item = ld$Item, Factor = fc, Loading = as.numeric(ld[[fc]]), stringsAsFactors = FALSE
    )))
    long$Item <- factor(long$Item, levels = rev(ld$Item))
    long$Factor <- factor(long$Factor, levels = fcols)
    p <- ggplot2::ggplot(long, ggplot2::aes(x = Factor, y = Item, fill = Loading)) +
      ggplot2::geom_tile(colour = "white", linewidth = .25) +
      ggplot2::geom_text(ggplot2::aes(label = ifelse(abs(Loading) >= .30, sprintf("%.2f", Loading), "")), size = 2.7, na.rm = TRUE) +
      ggplot2::scale_fill_gradient2(low = "#3C78A8", mid = "white", high = "#B65345", midpoint = 0, limits = c(-1, 1), name = "Loading") +
      ggplot2::labs(
        title = paste0(QV$efa_primary_n, "-factor EFA loading pattern"),
        subtitle = "MINRES; oblique rotation; labels shown for |loading| >= .30",
        x = NULL, y = NULL
      ) + qv_clean_figure_theme(base_size = 9) +
      ggplot2::theme(panel.grid = ggplot2::element_blank())
    f <- file.path(out_dir, "Figure_12_EFA_Loading_Heatmap.png")
    ggplot2::ggsave(f, p, width = 8.5, height = 8.2, dpi = 320, bg = "white")
    files <- c(files, f)
  }

  # Figure 13: primary vs secondary loadings review map.
  if (!is.null(QV$efa_item_diagnostics) && nrow(QV$efa_item_diagnostics) > 0L) {
    d <- QV$efa_item_diagnostics
    d$Flagged <- d$Review
    p <- ggplot2::ggplot(d, ggplot2::aes(x = Primary_Absolute_Loading, y = Second_Absolute_Loading)) +
      ggplot2::geom_vline(xintercept = .40, linetype = 2, linewidth = .45, colour = "#B26A00") +
      ggplot2::geom_hline(yintercept = .30, linetype = 2, linewidth = .45, colour = "#B26A00") +
      ggplot2::geom_point(ggplot2::aes(shape = Flagged), size = 2.7, colour = "#1F6FB2", na.rm = TRUE) +
      ggplot2::geom_text(data = d[d$Flagged, , drop = FALSE], ggplot2::aes(label = Item),
                         nudge_y = .025, size = 3, check_overlap = TRUE, na.rm = TRUE) +
      ggplot2::scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 17), guide = "none") +
      ggplot2::labs(
        title = "EFA item loading review map",
        subtitle = "Primary <.40 or secondary >=.30 are review signals, not automatic deletion rules",
        x = "Largest absolute loading", y = "Second-largest absolute loading"
      ) + qv_clean_figure_theme()
    f <- file.path(out_dir, "Figure_13_EFA_Item_Review_Map.png")
    ggplot2::ggsave(f, p, width = 8.3, height = 5.8, dpi = 320, bg = "white")
    files <- c(files, f)
  }

  # Figure 14: compare candidate solutions.
  if (!is.null(QV$efa_candidate_summary) && nrow(QV$efa_candidate_summary) > 0L) {
    d <- QV$efa_candidate_summary[QV$efa_candidate_summary$Converged, , drop = FALSE]
    if (nrow(d)) {
      m <- rbind(
        data.frame(Factors = d$Factors, Diagnostic = "Weak loading", Count = d$Weak_Primary_Loadings_lt_40),
        data.frame(Factors = d$Factors, Diagnostic = "Cross-loading", Count = d$Cross_Loadings_ge_30),
        data.frame(Factors = d$Factors, Diagnostic = "Low communality", Count = d$Low_Communality_lt_30),
        data.frame(Factors = d$Factors, Diagnostic = "Small factor", Count = d$Factors_with_lt_3_Salient_Items)
      )
      p <- ggplot2::ggplot(m, ggplot2::aes(x = factor(Factors), y = Count, group = Diagnostic, linetype = Diagnostic, shape = Diagnostic)) +
        ggplot2::geom_line(linewidth = .65, colour = "#1F6FB2", na.rm = TRUE) +
        ggplot2::geom_point(size = 2.2, colour = "#1F6FB2", na.rm = TRUE) +
        ggplot2::labs(
          title = "Neighboring EFA solutions: diagnostic comparison",
          subtitle = "Comparison supports substantive review; the lowest count is not automatically the best factor solution",
          x = "Number of factors", y = "Number of review signals", linetype = NULL, shape = NULL
        ) + qv_clean_figure_theme()
      f <- file.path(out_dir, "Figure_14_EFA_Candidate_Solutions.png")
      ggplot2::ggsave(f, p, width = 8.8, height = 5.8, dpi = 320, bg = "white")
      files <- c(files, f)
    }
  }
  files
}

qv_write_efa_report <- function(input_file) {
  out_dir <- qv_output_dir(input_file)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  report_file <- file.path(out_dir, "05_EFA_Report.xlsx")
  text_file <- file.path(out_dir, "05_EFA_Results_Draft.txt")

  wb <- openxlsx::createWorkbook(creator = "QuestionnaireValidator", title = "Exploratory factor analysis report")
  qv_add_styled_sheet(wb, "00_Summary", QV$efa_summary, "#178F8F")
  qv_add_styled_sheet(wb, "01_Parallel_Analysis", QV$efa_parallel, "#1F6FB2")
  qv_add_styled_sheet(wb, "02_Candidate_Solutions", QV$efa_candidate_summary, "#6B5B95")
  qv_add_styled_sheet(wb, "03_Primary_Loadings", QV$efa_primary_loadings, "#1F6FB2")
  qv_add_styled_sheet(wb, "04_Item_Diagnostics", QV$efa_item_diagnostics, "#B26A00")
  qv_add_styled_sheet(wb, "05_Factor_Correlations", QV$efa_primary_factor_correlations, "#178F8F")
  if (qv_is_adaptation()) {
    qv_add_styled_sheet(wb, "06_Cumulative_Recommendations", QV$efa_recommendations, "#B26A00")
  } else {
    d <- QV$efa_item_diagnostics
    cols <- intersect(c("Item","Primary_Factor","Primary_Absolute_Loading","Second_Absolute_Loading","Communality_h2","Weak_Loading_lt_40","Cross_Loading_ge_30","Low_Communality_lt_30","EFA_Reason"),names(d))
    qv_add_styled_sheet(wb, "06_Item_Review_Signals", d[,cols,drop=FALSE], "#B26A00")
  }

  continuous_mode <- identical(qv_response_mode(QV$efa_items), "CONTINUOUS")
  methods <- data.frame(
    Topic = c("Sample", if(continuous_mode) "Continuous correlations" else "Ordinal correlations", "Factor retention", "Extraction", "Rotation", "Candidate solutions",
              "Weak loading", "Cross-loading", "Communality", "Factor size", "Independence of CFA sample"),
    Program_Behaviour = c(
      "Uses the development/EFA subset only.",
      "Uses the development-sample correlation matrix carried forward from Modules 2-3.",
      "Runs parallel analysis with 1000 iterations and compares observed factor eigenvalues with the simulated 95th percentile.",
      "Uses minimum residual (MINRES) common-factor extraction.",
      "Uses oblimin rotation when more than one factor is fitted, allowing factors to correlate.",
      "Fits the parallel-analysis suggestion and neighboring factor counts when feasible.",
      "Flags largest absolute loading <.40 for review.",
      "Flags an item when at least two absolute loadings are >=.30.",
      "Flags h2 <.30 for review.",
      "Flags factors with fewer than three items having primary loading >=.40.",
      "Does not use CFA cases for EFA decisions or item reduction."
    ),
    Scientific_Principle = c(
      "Discovery and confirmation should be separated when data permit.",
      if(continuous_mode) "Continuous/VAS indicators retain their numeric metric and use Pearson associations." else "Ordinal Likert items are not automatically treated as continuous Pearson variables.",
      "Parallel analysis is a retention aid, not a uniquely true factor-number oracle.",
      "EFA models common variance rather than performing PCA.",
      "Questionnaire domains are commonly correlated, so orthogonal rotation should not be the default assumption.",
      "Neighboring solutions expose uncertainty and help evaluate interpretability.",
      "Loading thresholds are heuristics; content and domain coverage remain decisive.",
      "Cross-loading indicates ambiguous common-factor representation and requires substantive review.",
      "Communality describes how much of an item's variance is represented by the retained common factors.",
      "Very small factors can be unstable or hard to interpret, but item content remains important.",
      "The later CFA remains a genuinely independent confirmation step."
    ), stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "07_Method_Notes", methods, "#6B5B95")

  teaching <- data.frame(
    Question = c("Does parallel analysis choose the final model automatically?",
                 "Why fit neighboring solutions?", "Why oblimin?", "Is PCA the same as EFA?",
                 "Should every loading below .40 be deleted?", "What happens to the CFA sample?"),
    Answer = c(
      "No. It supplies important statistical evidence for factor retention, which must be considered with interpretability and theory.",
      "A one-factor difference can materially change item assignments; comparing nearby solutions makes that uncertainty visible.",
      "Oblimin allows factors to correlate, which is often realistic for psychological, behavioural and health constructs.",
      "No. PCA summarizes total variance; EFA models common latent-factor variance.",
      "No. Weak loading is a review signal to combine with content evidence, cognitive evidence and the effect on domain coverage.",
      "It remains untouched and is reserved for confirmatory factor analysis."
    ), stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "08_Teaching_Notes", teaching, "#6B5B95")

  openxlsx::saveWorkbook(wb, report_file, overwrite = TRUE)
  writeLines(c(
    "EXPLORATORY FACTOR ANALYSIS — AUTOMATIC RESULTS DRAFT",
    "=====================================================",
    "", qv_efa_results_text(), "",
    "Teaching note: EFA recommendations combine statistical and substantive evidence; no factor count or item-retention decision is treated as mechanically final."
  ), con = text_file, useBytes = TRUE)

  figure_files <- qv_save_efa_figures(input_file)
  list(report_file = report_file, text_file = text_file, figure_files = figure_files)
}
