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
# QVal v1.12.0: generic 07_GROUP_EQUIVALENCE_DATA / PLAN integration
# QuestionnaireValidator - Module 12 DIF reporting (v1.4)
# ==============================================================================

qv_dif_results_text <- function() {
  sm <- QV$dif_summary
  continuous_mode <- isTRUE(QV$dif_continuous_mode)
  conditional_note <- if (!is.null(QV$dif_conditional_population_note) && nzchar(QV$dif_conditional_population_note)) paste0(QV$dif_conditional_population_note," ") else ""
  intro <- paste0(
    "Differential item functioning was evaluated only after the final measurement model and scoring structure had been fixed. ", conditional_note,
    if (continuous_mode) "Final continuous items were tested separately for each grouping variable using nested linear-regression models. " else "Final ordinal/binary items were tested separately for each grouping variable using cumulative-logit ordinal regression. ",
    "The matching variable was the mean rest-score of the item's own final subscale, excluding the target item, rather than the multidimensional total score. ",
    "Uniform DIF was evaluated by adding the group main effect; non-uniform DIF was evaluated by adding the matching-score × group interaction."
  )
  method <- paste0(
    "Benjamini-Hochberg FDR correction was applied separately within each grouping-variable family for uniform and non-uniform tests. ",
    if (continuous_mode) "Incremental ordinary R2 change quantified effect magnitude (teaching review threshold .01; material threshold .02). " else "McFadden pseudo-R2 change quantified effect magnitude (teaching review threshold .01; material threshold .02). ",
    "One transparent anchor-purification pass was then performed: items with preliminary FDR-supported DIF of at least .01 Delta R2 were omitted from the rest-scores used to evaluate other items. ",
    if (continuous_mode) "Continuous values were never discretized and no item was deleted automatically." else "No response category was merged and no item was deleted automatically."
  )
  desc <- vapply(seq_len(nrow(sm)), function(i) {
    paste0(sm$Group_Variable[i], ": ", sm$Overall_Decision[i],
           "; material DIF items: ", sm$Material_DIF_Items[i],
           "; local review items: ", sm$Local_Review_Items[i],
           "; category-support-limited items: ", if ("Category_Support_Limited_Items" %in% names(sm)) sm$Category_Support_Limited_Items[i] else "None",
           "; purified anchors excluded from other rest-scores: ", sm$Anchor_Purification[i], ".")
  }, character(1))
  ctx <- ""
  if (!is.null(QV$dif_invariance_context) && nrow(QV$dif_invariance_context)) {
    ctx <- paste0(
      "DIF is an item-level localization analysis and does not replace scale-level measurement-invariance testing. ",
      "A scale can retain strong or strict global invariance while one or more individual items show small local DIF; effect magnitude and likely score impact must be considered before any substantive action.",
      if (continuous_mode) " Continuous DIF does not require category-support matching because the item remains on its numeric metric." else " When category support differs across groups, affected-item DIF estimates are reported only as limited diagnostics and are not interpreted as evidence that DIF is absent."
    )
  }
  paste(c(intro, method, paste(desc, collapse = " "), ctx), collapse = "\n\n")
}

qv_save_dif_figures <- function(input_file) {
  if (!qv_yes(qv_get_setting("Create_Figures", "YES"))) return(character())
  out <- file.path(qv_output_dir(input_file), "Figures")
  if (!dir.exists(out)) dir.create(out, recursive = TRUE, showWarnings = FALSE)
  files <- character(); z <- QV$dif_final
  if (!is.null(z) && nrow(z)) {
    z$Max_Delta_R2 <- pmax(z$Delta_R2_Uniform, z$Delta_R2_Nonuniform, na.rm = TRUE)
    z$Max_Delta_R2[!is.finite(z$Max_Delta_R2)] <- NA_real_
    z$Plot_Status <- factor(z$DIF_Decision, levels = c("NO MATERIAL DIF", "LOCAL DIF REVIEW", "MATERIAL DIF"))
    p <- ggplot2::ggplot(z, ggplot2::aes(x = Max_Delta_R2, y = reorder(Item, Max_Delta_R2), shape = Plot_Status)) +
      ggplot2::geom_vline(xintercept = c(.01, .02), linetype = c("dashed", "dotted"), linewidth = .45) +
      ggplot2::geom_point(size = 2.4) +
      ggplot2::facet_wrap(~Group_Variable, scales = "free_y") +
      ggplot2::labs(title = if (isTRUE(QV$dif_continuous_mode)) "Continuous DIF effect-size screen" else "Ordinal DIF effect-size screen",
                    subtitle = if (isTRUE(QV$dif_continuous_mode)) "Maximum incremental R2 change across uniform and non-uniform tests; .01/.02 are teaching review thresholds" else "Maximum McFadden pseudo-R2 change across uniform and non-uniform tests; .01/.02 are teaching review thresholds",
                    x = "Maximum Delta pseudo-R2", y = NULL, shape = "DIF decision") + qv_clean_figure_theme(base_size = 9)
    f <- file.path(out, "Figure_40_DIF_Effect_Sizes.png")
    ggplot2::ggsave(f, p, width = 10, height = 9, dpi = 320, bg = "white"); files <- c(files, f)

    long <- rbind(
      data.frame(Group_Variable = z$Group_Variable, Item = z$Item, Type = "Uniform", FDR = z$Uniform_FDR),
      data.frame(Group_Variable = z$Group_Variable, Item = z$Item, Type = "Non-uniform", FDR = z$Nonuniform_FDR)
    )
    long$NegLog10FDR <- -log10(pmax(long$FDR, 1e-10))
    p2 <- ggplot2::ggplot(long, ggplot2::aes(x = NegLog10FDR, y = reorder(Item, NegLog10FDR), shape = Type)) +
      ggplot2::geom_vline(xintercept = -log10(.05), linetype = "dashed", linewidth = .45) +
      ggplot2::geom_point(size = 2.1, na.rm = TRUE) +
      ggplot2::facet_wrap(~Group_Variable, scales = "free_y") +
      ggplot2::labs(title = if (isTRUE(QV$dif_continuous_mode)) "FDR-adjusted continuous DIF evidence" else "FDR-adjusted ordinal DIF evidence",
                    subtitle = "Statistical evidence is interpreted jointly with effect magnitude; dashed line corresponds to FDR=.05",
                    x = "-log10(FDR-adjusted p)", y = NULL, shape = "DIF type") + qv_clean_figure_theme(base_size = 9)
    f2 <- file.path(out, "Figure_41_DIF_FDR_Evidence.png")
    ggplot2::ggsave(f2, p2, width = 10, height = 9, dpi = 320, bg = "white"); files <- c(files, f2)
  }
  files
}

qv_write_dif_report <- function(input_file) {
  out <- qv_output_dir(input_file); if (!dir.exists(out)) dir.create(out, recursive = TRUE, showWarnings = FALSE)
  report <- file.path(out, "13_DIF_Report.xlsx")
  text <- file.path(out, "13_DIF_Results_Draft.txt")
  wb <- openxlsx::createWorkbook(creator = "QuestionnaireValidator", title = "Differential item functioning")

  qv_add_styled_sheet(wb, "00_Summary", QV$dif_summary, "#178F8F")
  qv_add_styled_sheet(wb, "01_Final_DIF", QV$dif_final, "#B65345")
  qv_add_styled_sheet(wb, "02_Pass1_Unpurified", QV$dif_pass1, "#B26A00")
  qv_add_styled_sheet(wb, "03_Anchor_Purification", QV$dif_anchor_exclusions, "#6B5B95")
  ca <- QV$dif_category_audit; if (is.null(ca) || !nrow(ca)) ca <- data.frame(Message = "No DIF category audit available.")
  qv_add_styled_sheet(wb, "04_Category_Audit", ca, "#B26A00")
  ctx <- QV$dif_invariance_context; if (is.null(ctx) || !nrow(ctx)) ctx <- data.frame(Message = "Measurement-invariance context unavailable.")
  qv_add_styled_sheet(wb, "05_Invariance_Context", ctx, "#1F6FB2")

  continuous_mode <- isTRUE(QV$dif_continuous_mode)
  methods <- if (continuous_mode) data.frame(
    Topic=c("Analysis stage","Continuous model","Matching variable","Uniform DIF","Non-uniform DIF","Multiple testing","Effect size","Anchor purification","Automatic item deletion","Interpretation with invariance"),
    Program_Behaviour=c("DIF is performed only after the final item set and scoring model are frozen.","Nested linear regressions are estimated for each continuous item.","Uses the target item's own final-subscale rest score, excluding that item.","Compares item~rest against item~rest+group with a nested F test.","Compares item~rest+group against item~rest*group; the interaction represents non-uniform DIF.","Benjamini-Hochberg FDR is applied separately within each grouping variable.","Incremental ordinary R2 change is reported; .01/.02 are teaching review/material thresholds.","One pass removes preliminary DIF items from other items' matching rest-scores only.","Never. Continuous DIF findings trigger review, not automatic questionnaire edits.","Scale-level continuous invariance and item-level DIF are complementary evidence."),
    Scientific_Principle=c("DIF evaluates the frozen instrument.","Continuous/VAS responses should retain their numeric metric rather than be discretized.","Within-domain conditioning reduces multidimensional confounding.","A group main effect at the same matching-score level represents uniform DIF.","A group-by-trait interaction represents non-uniform DIF.","Multiplicity requires control of false discoveries.","Effect magnitude prevents trivial p-values from dominating interpretation.","Purification reduces contamination of the matching variable.","Item retention requires substantive evidence and likely score impact.","Global equivalence and local item bias answer different questions."),stringsAsFactors=FALSE
  ) else data.frame(
    Topic = c("Analysis stage", "Ordinal model", "Matching variable", "Uniform DIF", "Non-uniform DIF", "Multiple testing", "Effect size", "Anchor purification", "Category mismatch", "Sparse category", "Automatic item deletion", "Interpretation with invariance"),
    Program_Behaviour = c("DIF is performed only after the final item set and scoring model are frozen.","Cumulative-logit proportional-odds models are estimated with ordinal::clm().","Uses the target item's own final-subscale rest score, excluding that item; at least the configured proportion of rest items must be answered.","Compares item~rest against item~rest+group with a likelihood-ratio test.","Compares item~rest+group against item~rest*group; the interaction represents non-uniform DIF.","Benjamini-Hochberg FDR is applied separately within each grouping variable for uniform and non-uniform item tests.","McFadden pseudo-R2 change is reported. .01 is a review heuristic and .02 is a material-DIF teaching threshold, not a universal standard.","One pass removes preliminary DIF items from the matching rest-scores of other items; the source questionnaire and scores are unchanged.","No-variation prevents estimation. Cross-group support mismatch is retained as an explicit caution rather than repaired by automatic category merging.","Sparse but observed categories are retained; sparse cells are review information, not an automatic recoding trigger.","Never. DIF findings trigger substantive review and, if necessary, a separately documented sensitivity analysis.","Global invariance and item-level DIF answer different questions. Small local DIF can coexist with adequate global invariance."),
    Scientific_Principle = c("DIF should evaluate the final instrument, not participate in uncontrolled item optimization.","Polytomous Likert responses require an ordinal response model.","Conditioning within the relevant domain reduces confounding from multidimensional trait differences.","A group main effect at the same matching-trait level represents uniform DIF.","A group-by-trait interaction means the group difference changes over the trait continuum.","Testing many items inflates false-positive risk; FDR controls the expected proportion of false discoveries among flagged results.","Statistical significance alone can identify trivially small DIF in large samples; magnitude is essential.","Potential DIF items should not contaminate the matching variable used to test other items.","Missing response categories can create instability/separation and should be investigated rather than silently collapsed.","Rare categories may reduce precision without making the model conceptually invalid.","An item can be theoretically essential despite a statistical signal; removal requires evidence of meaningful bias/impact.","Scale-level equivalence summarizes the measurement system, while DIF localizes item-specific departures."), stringsAsFactors = FALSE)
  qv_add_styled_sheet(wb, "06_Method_Notes", methods, "#6B5B95")

  teaching <- data.frame(
    Question = c("Why not match on the total score?", "What is uniform DIF?", "What is non-uniform DIF?", "Why FDR?", "Why use Delta R2 too?", "What does anchor purification do?", "Can strict invariance coexist with DIF?", "Should a DIF item be deleted?", "What if one group never uses category 5?"),
    Answer = c(
      "This final questionnaire is multidimensional. A domain-specific rest score better conditions on the construct measured by the target item and excludes the item itself.",
      "At the same estimated trait/rest-score level, one group consistently tends to endorse higher or lower response categories.",
      "The size/direction of the group difference changes across the trait continuum; statistically this is the rest-score by group interaction.",
      "Twenty-seven items are tested repeatedly. FDR reduces false-positive flags caused by multiplicity.",
      "With a large sample, very small effects can be statistically significant. Pseudo-R2 change asks whether adding group information meaningfully improves item-response prediction.",
      "A preliminary DIF item is removed only from other items' matching rest-scores for one second analytical pass. It is not removed from the questionnaire.",
      "Yes. Global invariance can remain practically adequate while one item has a small localized DIF signal. Magnitude and score impact determine whether it matters.",
      "No. Review wording/content, category support, effect magnitude and score impact first. Any exclusion requires a separate documented decision.",
      "The program reports category-support caution and never collapses categories automatically. Severe no-variation blocks that item-level regression."
    ), stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "07_Teaching_Notes", teaching, "#6B5B95")

  openxlsx::saveWorkbook(wb, report, overwrite = TRUE)
  writeLines(c(
    "DIFFERENTIAL ITEM FUNCTIONING — AUTOMATIC RESULTS DRAFT",
    "=======================================================", "", qv_dif_results_text(), "",
    "Teaching note: DIF is item-level evidence of conditional group-related response differences; it is not an automatic item-deletion rule."
  ), text, useBytes = TRUE)
  figs <- tryCatch(qv_save_dif_figures(input_file), error=function(e) {
    qv_log("REVIEW","DIF","Figure generation","DIF tables and text were created, but one or more figures could not be generated.","Keep the valid report files and review the technical figure message.",conditionMessage(e)); character()
  })
  list(report_file = report, text_file = text, figure_files = figs)
}
