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
# QuestionnaireValidator - Module 5 reporting and figures
# ==============================================================================

qv_item_reduction_results_text <- function() {
  if (!qv_is_adaptation()) {
    return(paste0(
      "NEW workflow EFA-to-CFA hand-off. No automatic item-reduction scenarios were run. All ",
      if(!is.null(QV$efa_primary_loadings)) nrow(QV$efa_primary_loadings) else 0,
      " EFA items were retained and assigned to the CFA factor on which they had the largest absolute exploratory loading. ",
      "Weak loadings, cross-loadings and low communalities remain visible as review signals only. Any item removal or reassignment must be made explicitly by the researcher in a new manually revised analysis."
    ))
  }
  s <- QV$item_reduction_summary
  val <- function(metric) {
    x <- s$Value[s$Metric == metric]
    if (length(x)) as.character(x[1]) else NA_character_
  }
  comp <- QV$item_reduction_scenarios
  pref <- val("Preferred sensitivity scenario for substantive review")
  original <- comp[comp$Scenario == "S0" & comp$Status == "ESTIMATED", , drop = FALSE]
  refined <- comp[comp$Scenario == pref & comp$Status == "ESTIMATED", , drop = FALSE]

  p1 <- paste0(
    "Post-EFA item-reduction sensitivity analysis was conducted in ", val("Analysis sample"),
    ". No source item or response was deleted. Four transparent analytical scenarios were defined: the original item set, strong-review cleanup, strong-review plus redundancy cleanup, and a structural sensitivity scenario. Each unique scenario was subjected to a new parallel analysis and MINRES EFA with oblimin rotation."
  )

  p2 <- if (nrow(original) && nrow(refined)) {
    paste0(
      "The original item set yielded a parallel-analysis suggestion of ", original$PA_Suggested_Factors[1],
      " factor(s), with ", original$Factors_with_lt_3_Salient_Items[1], " factor(s) defined by fewer than three salient items and ",
      original$Very_High_Pairs_ge_90[1], " very-high inter-item pair(s) (|r| >= .90). The most parsimonious sensitivity scenario selected for substantive review was ",
      pref, " (", refined$Label[1], "), temporarily excluding ", refined$Removed_Items[1], ". In that scenario, parallel analysis suggested ",
      refined$PA_Suggested_Factors[1], " factor(s), with ", refined$Factors_with_lt_3_Salient_Items[1],
      " small factor(s) and ", refined$Very_High_Pairs_ge_90[1], " remaining very-high pair(s)."
    )
  } else {
    "Scenario comparison was completed, but a full original-versus-refined narrative comparison was not available."
  }

  red <- QV$item_reduction_redundancy_choices
  p3 <- if (!is.null(red) && nrow(red)) {
    txt <- paste0(red$Pair, " -> temporary review candidate ", red$Candidate_for_Removal)
    paste0("For very-high redundancy, the sensitivity engine retained both items in the source data but temporarily selected the weaker member for scenario testing: ", paste(txt, collapse = "; "), ".")
  } else {
    "No very-high redundancy pair required a one-item sensitivity exclusion."
  }

  p4 <- paste0(
    "The scenario labelled as preferred is not an automatic final questionnaire. It is a parsimonious model for human substantive review. Final item retention should integrate Cognitive Pretest (Pilot Study) evidence, domain coverage, theoretical rationale and interpretability and the effect of each proposed exclusion before an independent CFA model is specified."
  )
  paste(p1, p2, p3, p4, sep = "\n\n")
}

qv_save_item_reduction_figures <- function(input_file) {
  if (!qv_is_adaptation()) return(character())
  if (!qv_yes(qv_get_setting("Create_Figures", "YES"))) return(character())
  out_dir <- file.path(qv_output_dir(input_file), "Figures")
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  files <- character()

  d <- QV$item_reduction_scenarios
  d <- d[d$Status == "ESTIMATED", , drop = FALSE]
  if (nrow(d)) {
    # Figure 15: factor retention across scenarios.
    p <- ggplot2::ggplot(d, ggplot2::aes(x = Scenario, y = PA_Suggested_Factors, group = 1))
    if (nrow(d) > 1L) p <- p + ggplot2::geom_line(linewidth = .7, colour = "#1F6FB2", na.rm = TRUE)
    p <- p + ggplot2::geom_point(size = 2.8, colour = "#1F6FB2", na.rm = TRUE) +
      ggplot2::geom_hline(yintercept = unique(d$Provisional_Domains)[1], linetype = 2, linewidth = .5, colour = "#B26A00") +
      ggplot2::labs(title = "Parallel-analysis factor retention across sensitivity scenarios",
                    subtitle = "Dashed line = number of provisional content domains (reference only, not a forced solution)",
                    x = "Sensitivity scenario", y = "Suggested number of factors") + qv_clean_figure_theme()
    f <- file.path(out_dir, "Figure_15_Refined_EFA_Factor_Retention.png")
    ggplot2::ggsave(f, p, width = 8.8, height = 5.8, dpi = 320, bg = "white")
    files <- c(files, f)

    # Figure 16: scenario diagnostic burden.
    m <- rbind(
      data.frame(Scenario = d$Scenario, Diagnostic = "Weak loading", Count = d$Weak_Loadings_lt_40),
      data.frame(Scenario = d$Scenario, Diagnostic = "Cross-loading", Count = d$Cross_Loadings_ge_30),
      data.frame(Scenario = d$Scenario, Diagnostic = "Low communality", Count = d$Low_Communality_lt_30),
      data.frame(Scenario = d$Scenario, Diagnostic = "Small factor", Count = d$Factors_with_lt_3_Salient_Items),
      data.frame(Scenario = d$Scenario, Diagnostic = "Very-high pair", Count = d$Very_High_Pairs_ge_90)
    )
    p <- ggplot2::ggplot(m, ggplot2::aes(x = Scenario, y = Count, group = Diagnostic, linetype = Diagnostic, shape = Diagnostic))
    if (length(unique(m$Scenario)) > 1L) p <- p + ggplot2::geom_line(linewidth = .65, colour = "#1F6FB2", na.rm = TRUE)
    p <- p + ggplot2::geom_point(size = 2.2, colour = "#1F6FB2", na.rm = TRUE) +
      ggplot2::labs(title = "Diagnostic burden across item-reduction sensitivity scenarios",
                    subtitle = "Lower counts are informative but do not automatically define the final questionnaire",
                    x = "Sensitivity scenario", y = "Number of review signals", linetype = NULL, shape = NULL) + qv_clean_figure_theme()
    f <- file.path(out_dir, "Figure_16_Refined_EFA_Scenario_Diagnostics.png")
    ggplot2::ggsave(f, p, width = 9.0, height = 5.8, dpi = 320, bg = "white")
    files <- c(files, f)
  }

  # Figure 17: preferred refined loading heatmap.
  ld <- QV$item_reduction_preferred_loadings
  if (!is.null(ld) && nrow(ld) > 0L) {
    fcols <- grep("^F[0-9]+$", names(ld), value = TRUE)
    long <- do.call(rbind, lapply(fcols, function(fc) data.frame(Item = ld$Item, Factor = fc, Loading = as.numeric(ld[[fc]]), stringsAsFactors = FALSE)))
    long$Item <- factor(long$Item, levels = rev(ld$Item))
    long$Factor <- factor(long$Factor, levels = fcols)
    p <- ggplot2::ggplot(long, ggplot2::aes(x = Factor, y = Item, fill = Loading)) +
      ggplot2::geom_tile(colour = "white", linewidth = .25) +
      ggplot2::geom_text(ggplot2::aes(label = ifelse(abs(Loading) >= .30, sprintf("%.2f", Loading), "")), size = 2.7, na.rm = TRUE) +
      ggplot2::scale_fill_gradient2(low = "#3C78A8", mid = "white", high = "#B65345", midpoint = 0, limits = c(-1, 1), name = "Loading") +
      ggplot2::labs(title = paste0("Refined EFA loading pattern — ", QV$item_reduction_preferred_scenario),
                    subtitle = "Sensitivity model only; no source item was deleted", x = NULL, y = NULL) +
      qv_clean_figure_theme(base_size = 9) + ggplot2::theme(panel.grid = ggplot2::element_blank())
    f <- file.path(out_dir, "Figure_17_Refined_EFA_Loading_Heatmap.png")
    ggplot2::ggsave(f, p, width = 8.5, height = 8.0, dpi = 320, bg = "white")
    files <- c(files, f)
  }

  # Figure 18: item-decision status map.
  dec <- QV$item_reduction_item_decisions
  if (!is.null(dec) && nrow(dec) > 0L) {
    dec$Temporary_Exclusion <- dec$Preferred_Scenario_Temporarily_Excludes
    dec$Item <- factor(dec$Item, levels = rev(dec$Item))
    p <- ggplot2::ggplot(dec, ggplot2::aes(x = Temporary_Exclusion, y = Item)) +
      ggplot2::geom_point(size = 2.5, colour = "#1F6FB2", na.rm = TRUE) +
      ggplot2::scale_x_discrete(labels = c(`FALSE` = "Retained", `TRUE` = "Temporarily excluded")) +
      ggplot2::labs(title = "Preferred sensitivity scenario: temporary item status",
                    subtitle = "Analytical scenario only — final item decisions remain human/substantive",
                    x = NULL, y = NULL) + qv_clean_figure_theme()
    f <- file.path(out_dir, "Figure_18_Item_Reduction_Sensitivity_Status.png")
    ggplot2::ggsave(f, p, width = 8.2, height = 7.4, dpi = 320, bg = "white")
    files <- c(files, f)
  }
  files
}

qv_write_item_reduction_report <- function(input_file) {
  out_dir <- qv_output_dir(input_file)
  if (!qv_is_adaptation()) {
    if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
    report_file <- file.path(out_dir, "06_EFA_to_CFA_Handoff_Report.xlsx")
    text_file <- file.path(out_dir, "06_EFA_to_CFA_Handoff_Results_Draft.txt")
    wb <- openxlsx::createWorkbook(creator="QuestionnaireValidator", title="EFA to CFA hand-off report")
    qv_add_styled_sheet(wb,"00_Summary",QV$item_reduction_summary,"#178F8F")
    qv_add_styled_sheet(wb,"01_Item_Review_Signals",QV$item_reduction_item_decisions,"#B26A00")
    handoff <- QV$efa_primary_loadings
    if(!is.null(handoff)&&nrow(handoff)) {
      keep <- intersect(c("Item","Primary_Factor","Primary_Absolute_Loading","Second_Absolute_Loading","Communality_h2","Weak_Loading_lt_40","Cross_Loading_ge_30","Low_Communality_lt_30"),names(handoff))
      qv_add_styled_sheet(wb,"02_EFA_CFA_Assignment",handoff[,keep,drop=FALSE],"#1F6FB2")
    }
    principles <- data.frame(
      Topic=c("Automatic item removal","Factor assignment","Factor names","Researcher decision","Independent confirmation"),
      Program_Behaviour=c("None in NEW","Largest absolute primary EFA loading","Factor 1, Factor 2, ...","Removal/reassignment requires a new manually revised analysis","The fixed EFA-derived assignment is tested in the independent CFA sample"),
      stringsAsFactors=FALSE)
    qv_add_styled_sheet(wb,"03_Method_Notes",principles,"#6B5B95")
    openxlsx::saveWorkbook(wb,report_file,overwrite=TRUE)
    writeLines(c("EFA-TO-CFA HAND-OFF — AUTOMATIC RESULTS DRAFT","================================================","",qv_item_reduction_results_text()),text_file,useBytes=TRUE)
    return(list(report_file=report_file,text_file=text_file,figure_files=character()))
  }
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  report_file <- file.path(out_dir, "06_Item_Reduction_Refined_EFA_Report.xlsx")
  text_file <- file.path(out_dir, "06_Item_Reduction_Refined_EFA_Results_Draft.txt")

  wb <- openxlsx::createWorkbook(creator = "QuestionnaireValidator", title = "Item reduction and refined EFA report")
  qv_add_styled_sheet(wb, "00_Summary", QV$item_reduction_summary, "#178F8F")
  qv_add_styled_sheet(wb, "01_Scenario_Comparison", QV$item_reduction_scenarios, "#1F6FB2")
  qv_add_styled_sheet(wb, "02_Item_Decisions", QV$item_reduction_item_decisions, "#B26A00")
  red <- QV$item_reduction_redundancy_choices
  if (is.null(red) || nrow(red) == 0L) red <- data.frame(Message = "No |r| >= .90 redundancy pair required sensitivity selection.")
  qv_add_styled_sheet(wb, "03_Redundancy_Choices", red, "#B26A00")
  ld <- QV$item_reduction_preferred_loadings
  if (is.null(ld) || nrow(ld) == 0L) ld <- data.frame(Message = "Preferred sensitivity loading table unavailable.")
  qv_add_styled_sheet(wb, "04_Preferred_Loadings", ld, "#1F6FB2")
  pa <- QV$item_reduction_preferred_parallel
  if (is.null(pa) || nrow(pa) == 0L) pa <- data.frame(Message = "Preferred sensitivity parallel-analysis table unavailable.")
  qv_add_styled_sheet(wb, "05_Preferred_Parallel", pa, "#1F6FB2")

  methods <- data.frame(
    Topic = c("Source data", "Scenario S0", "Scenario S1", "Scenario S2", "Scenario S3", "Redundancy rule",
              "Parallel analysis", "Refined EFA", "Preferred sensitivity scenario", "CFA sample"),
    Program_Behaviour = c(
      "Never deletes or overwrites source items/responses.",
      "Original included item set.",
      "Temporarily excludes cumulative STRONG REVIEW items.",
      "Adds one weaker member from each |r| >= .90 redundant pair while protecting minimum domain coverage.",
      "Additionally tests items supported by both a pre-EFA cross-domain cue and EFA structural ambiguity.",
      "Chooses the weaker pair member using domain protection, then CITC, communality/loading, then deterministic tie-break.",
      "Re-run separately for each unique scenario with 1000 iterations and 95th-percentile comparison.",
      "MINRES with oblimin rotation at the scenario-specific parallel-analysis factor count.",
      "Ranks sensitivity scenarios for parsimonious substantive review; this is not an automatic final questionnaire.",
      "Independent CFA cases remain untouched throughout Module 5."
    ),
    Scientific_Principle = c(
      "Sensitivity analysis must be reversible and auditable.",
      "Provides the reference against which changes are interpreted.",
      "Convergent evidence can justify testing removal without making removal automatic.",
      "Very high local redundancy may create artifactual factors or local dependence.",
      "Structural ambiguity should be tested only when supported by more than one signal.",
      "Content/domain coverage is protected before optimizing statistics.",
      "Factor-retention evidence can change after justified item reduction.",
      "Refined EFA evaluates whether the structure becomes simpler and more interpretable.",
      "Cognitive evidence, construct coverage and theoretical judgment remain decisive.",
      "Discovery/reduction decisions must not contaminate independent confirmation."
    ), stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "06_Method_Notes", methods, "#6B5B95")

  teaching <- data.frame(
    Question = c("Did the program delete any item?", "Why can the factor count change after removing one redundant item?",
                 "Does the preferred scenario become the final questionnaire?", "Why not remove every item with h2 < .30?",
                 "What should happen before CFA?"),
    Answer = c(
      "No. All exclusions are temporary inside sensitivity models only.",
      "A pair of nearly duplicated items can create a local factor or alter the eigenvalue structure; removing one member can reveal the broader substantive dimensionality.",
      "No. It is the most parsimonious sensitivity scenario for human review, not an automatic final model.",
      "Low communality is one signal. Retention also depends on loading strength, content importance, domain coverage, missingness and other evidence.",
      "The researcher should document the final retained item set and rationale, then prespecify the CFA model before using the independent CFA sample."
    ), stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "07_Teaching_Notes", teaching, "#6B5B95")

  openxlsx::saveWorkbook(wb, report_file, overwrite = TRUE)
  writeLines(c(
    "ITEM REDUCTION & REFINED EFA — AUTOMATIC RESULTS DRAFT",
    "=====================================================",
    "", qv_item_reduction_results_text(), "",
    "Teaching note: sensitivity exclusions are temporary analytical tests. Final item retention is a documented scientific decision, not an automatic software action."
  ), con = text_file, useBytes = TRUE)

  figure_files <- qv_save_item_reduction_figures(input_file)
  list(report_file = report_file, text_file = text_file, figure_files = figure_files)
}
