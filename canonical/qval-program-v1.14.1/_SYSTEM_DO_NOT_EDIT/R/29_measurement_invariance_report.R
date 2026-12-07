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
# QuestionnaireValidator - Module 11 measurement-invariance reporting (v1.3)
# ==============================================================================
qv_mi_results_text <- function() {
  sm <- QV$mi_summary
  binary_mode <- isTRUE(QV$mi_binary_mode)
  continuous_mode <- isTRUE(QV$mi_continuous_mode)
  conditional_note <- if (!is.null(QV$mi_conditional_population_note) && nzchar(QV$mi_conditional_population_note)) paste0(QV$mi_conditional_population_note," ") else ""
  p1 <- paste0(
    "Measurement invariance was evaluated only after the final measurement/scoring structure had been fixed. ", conditional_note,
    if (continuous_mode) {
      "Continuous indicators were analysed with multi-group robust maximum likelihood (MLR). The ordinary continuous invariance sequence compared configural, metric (equal loadings), scalar (equal loadings + intercepts), and strict (plus residual variances) models. Response-category support auditing is not applicable to continuous/VAS variables."
    } else if (binary_mode) {
      "Binary indicators were treated as ordered categorical outcomes with multi-group WLSMV, theta parameterization, and Wu & Estabrook categorical identification generated with semTools::measEq.syntax(). Before model comparison, both binary response categories were audited within every group. Categories were never merged, collapsed or imputed automatically."
    } else {
      "Ordinal items were handled with multi-group WLSMV using theta parameterization and Wu & Estabrook categorical identification generated with semTools::measEq.syntax(). Before model comparison, the program audited observed response categories separately within every group. Categories were never merged, collapsed or imputed automatically."
    }
  )
  desc <- vapply(seq_len(nrow(sm)), function(i) {
    paste0(sm$Group_Variable[i], ": ", sm$Overall_Decision[i], "; group sizes ", sm$Group_Sizes[i], "; category audit: ", sm$Category_Audit[i], ".")
  }, character(1))
  p2 <- paste(desc, collapse = " ")
  p3 <- if (continuous_mode) {
    paste0(
      "For continuous indicators, models were tested sequentially: configural → metric (equal loadings) → scalar (equal loadings + intercepts) → strict (+ residual variances). ",
      "Each next model had to add estimable constraints (Delta df > 0); changes in CFI, RMSEA and SRMR were primary teaching diagnostics and robust likelihood-ratio tests were supplementary."
    )
  } else if (binary_mode) {
    paste0(
      "For binary indicators, the ordinary ordinal threshold → metric → scalar → strict ladder was not used because threshold, intercept, and residual-variance equality are not independently testable under categorical identification. ",
      "Following the binary guidance implemented in semTools/Wu-Estabrook identification, the program compared a configural model with one joint strong-invariance model that simultaneously constrained thresholds, factor loadings, and intercepts. ",
      "A separate strict-invariance claim was not made. The joint model had to add estimable constraints (model Delta df > 0); otherwise it was labelled NOT INDEPENDENTLY TESTED. Changes in CFI, RMSEA and SRMR were primary teaching diagnostics; robust WLSMV chi-square difference testing was supplementary."
    )
  } else {
    paste0(
      "When common ordinal category support was available, models were tested sequentially: configural → threshold → metric (thresholds + loadings) → scalar/strong → strict (+ residual variances). ",
      "Each next level had to add estimable constraints (model Delta df > 0); otherwise it was labelled NOT TESTED rather than SUPPORTED. ",
      "Changes in CFI, RMSEA and SRMR were primary teaching diagnostics; robust WLSMV chi-square difference tests were supplementary."
    )
  }
  if (continuous_mode) {
    p4 <- "Category-support auditing was not performed because the final indicators are continuous. Instead, the program checked that each item retained non-zero within-group variance before multi-group estimation."
  } else {
    mism <- QV$mi_category_audit[QV$mi_category_audit$Support_Status %in% c("EXTREME CATEGORY ABSENT", "CATEGORY SUPPORT MISMATCH", "NO VARIATION"), , drop = FALSE]
    p4 <- if (nrow(mism)) {
      paste0("Category-support problems were detected for: ", paste(unique(paste0(mism$Group_Variable, "/", mism$Item)), collapse = ", "), ". Formal categorical invariance was not claimed for affected comparisons because the response support was not comparable as coded. No automatic category collapsing was performed.")
    } else {
      "No cross-group category-support mismatch prevented categorical invariance estimation."
    }
  }

  p5 <- paste0(
    "The core QVal course/program evaluates full invariance levels only. Partial invariance is not estimated, localized, or reported. ",
    "If a constrained stage is not supported, the automated sequence stops and the result remains REVIEW rather than freeing selected parameters."
  )
  paste(p1, p2, p3, p4, p5, sep = "\n\n")
}

qv_save_mi_figures <- function(input_file) {
  if (!qv_yes(qv_get_setting("Create_Figures", "YES"))) return(character())
  out <- file.path(qv_output_dir(input_file), "Figures")
  if (!dir.exists(out)) dir.create(out, recursive = TRUE, showWarnings = FALSE)
  files <- character(); d <- QV$mi_fit_changes
  if (nrow(d)) {
    d2 <- d[d$Actually_Tested %in% TRUE, , drop = FALSE]
    if (nrow(d2)) {
      z <- rbind(
        data.frame(Group_Variable = d2$Group_Variable, Stage = d2$Stage, Index = "Delta CFI", Value = d2$Delta_CFI),
        data.frame(Group_Variable = d2$Group_Variable, Stage = d2$Stage, Index = "Delta RMSEA", Value = d2$Delta_RMSEA),
        data.frame(Group_Variable = d2$Group_Variable, Stage = d2$Stage, Index = "Delta SRMR", Value = d2$Delta_SRMR)
      )
      # Some grouping variables can stop after the first tested delta stage.
      # Suppress ggplot's one-observation line warning by drawing a line only
      # for Group_Variable x Index series that contain at least two finite points.
      z$.line_group <- interaction(z$Group_Variable, z$Index, drop = TRUE)
      z$.line_n <- ave(as.integer(is.finite(z$Value)), z$.line_group, FUN = sum)
      z_line <- z[is.finite(z$Value) & z$.line_n >= 2L, , drop = FALSE]
      z_point <- z[is.finite(z$Value), , drop = FALSE]
      p <- ggplot2::ggplot(z, ggplot2::aes(x = Stage, y = Value, group = Index, shape = Index, linetype = Index)) +
        ggplot2::geom_hline(yintercept = 0, linewidth = .4) +
        ggplot2::geom_line(data = z_line, colour = "#1F6FB2") + ggplot2::geom_point(data = z_point, colour = "#1F6FB2", size = 2.3, na.rm = TRUE) +
        ggplot2::facet_wrap(~Group_Variable, scales = "free_x") +
        ggplot2::labs(title = "Measurement-invariance changes in practical fit",
                      subtitle = "Only independently tested stages (Delta df > 0) are plotted",
                      x = NULL, y = "Change from preceding model", shape = NULL, linetype = NULL) +
        qv_clean_figure_theme(base_size = 9) +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 25, hjust = 1))
      f <- file.path(out, "Figure_38_Measurement_Invariance_Fit_Changes.png")
      ggplot2::ggsave(f, p, width = 10, height = 6, dpi = 320, bg = "white"); files <- c(files, f)
    }
  }
  a <- QV$mi_category_audit
  if (!isTRUE(QV$mi_continuous_mode) && nrow(a)) {
    a$Status_Code <- ifelse(a$Support_Status == "COMMON SUPPORT", 0,
                            ifelse(a$Support_Status == "UNUSED CATEGORY IN ALL GROUPS", 1, 2))
    p <- ggplot2::ggplot(a, ggplot2::aes(x = Group, y = Item, fill = Status_Code)) +
      ggplot2::geom_tile(colour = "white") + ggplot2::facet_wrap(~Group_Variable, scales = "free_x") +
      ggplot2::scale_fill_gradient(low = "white", high = "#B65345", breaks = c(0, 1, 2), labels = c("Common", "Unused", "Mismatch")) +
      ggplot2::labs(title = if (isTRUE(QV$mi_binary_mode)) "Group-wise binary category-support audit" else "Group-wise ordinal category-support audit",
                    subtitle = "Cross-group support mismatch blocks formal categorical invariance; categories are never collapsed automatically",
                    x = NULL, y = NULL, fill = "Support") + qv_clean_figure_theme(base_size = 8) +
      ggplot2::theme(panel.grid = ggplot2::element_blank(), axis.text.x = ggplot2::element_text(angle = 25, hjust = 1))
    f <- file.path(out, "Figure_39_Measurement_Invariance_Category_Support.png")
    ggplot2::ggsave(f, p, width = 10, height = 10, dpi = 320, bg = "white"); files <- c(files, f)
  }
  files
}

qv_write_measurement_invariance_report <- function(input_file) {
  out <- qv_output_dir(input_file); if (!dir.exists(out)) dir.create(out, recursive = TRUE, showWarnings = FALSE)
  report <- file.path(out, "12_Measurement_Invariance_Report.xlsx")
  text <- file.path(out, "12_Measurement_Invariance_Results_Draft.txt")
  wb <- openxlsx::createWorkbook(creator = "QuestionnaireValidator", title = if (isTRUE(QV$mi_continuous_mode)) "Continuous measurement invariance" else if (isTRUE(QV$mi_binary_mode)) "Binary measurement invariance" else "Ordinal measurement invariance")

  qv_add_styled_sheet(wb, "00_Summary", QV$mi_summary, "#178F8F")
  qv_add_styled_sheet(wb, "01_Category_Audit", QV$mi_category_audit, "#B26A00")
  if (isTRUE(QV$mi_continuous_mode)) {
    bad <- data.frame(Message = "Not applicable: continuous indicators do not have response-category support constraints.")
  } else {
    bad <- QV$mi_category_audit[QV$mi_category_audit$Support_Status %in% c("EXTREME CATEGORY ABSENT", "CATEGORY SUPPORT MISMATCH", "NO VARIATION"), , drop = FALSE]
    if (!nrow(bad)) bad <- data.frame(Message = "No cross-group category-support mismatch detected.")
  }
  qv_add_styled_sheet(wb, "02_Category_Mismatches", bad, "#B65345")

  ft <- QV$mi_fit_sequence; if (!nrow(ft)) ft <- data.frame(Message = "No multi-group categorical invariance sequence was estimable.")
  qv_add_styled_sheet(wb, "03_Model_Fit_Sequence", ft, "#1F6FB2")
  ch <- QV$mi_fit_changes; if (!nrow(ch)) ch <- data.frame(Message = "No nested fit-change sequence available.")
  qv_add_styled_sheet(wb, "04_Delta_Fit", ch, "#1F6FB2")
  ca <- QV$mi_constraint_audit; if (!nrow(ca)) ca <- data.frame(Message = "No constraint audit available.")
  qv_add_styled_sheet(wb, "05_Constraint_Audit", ca, "#B65345")

  sp <- QV$mi_separate_group_fit; if (!nrow(sp)) sp <- data.frame(Message = "Separate-group CFA diagnostics unavailable.")
  qv_add_styled_sheet(wb, "06_Separate_Group_CFA", sp, "#6B5B95")

  binary_mode <- isTRUE(QV$mi_binary_mode)
  continuous_mode <- isTRUE(QV$mi_continuous_mode)
  if (continuous_mode) {
    methods <- data.frame(
      Topic=c("Final model","Continuous estimator","Category audit","Configural model","Metric invariance","Scalar invariance","Strict invariance","Model comparison","Automatic decisions"),
      Program_Behaviour=c("Uses the frozen final measurement model.","Multi-group robust maximum likelihood (MLR) with continuous indicators.","Not applicable; instead each item must retain non-zero variance within every group.","Same factor pattern with continuous measurement parameters free across groups.","Constrains factor loadings equal across groups.","Constrains loadings and observed-variable intercepts equal.","Adds equality of residual variances.","Delta CFI/RMSEA/SRMR are primary practical diagnostics; robust likelihood-ratio testing is supplementary.","The core QVal workflow stops at the first unsupported full-invariance stage; parameters are not selectively freed."),
      Scientific_Principle=c("Invariance evaluates a fixed measurement model.","Continuous/VAS indicators should remain on their continuous metric rather than be discretized into artificial categories.","Category support is a categorical-data concept; continuous group comparability instead requires estimable variances/covariances.","Configural invariance asks whether the same factor pattern is plausible.","Metric invariance supports comparison of factor relations.","Scalar invariance is required for direct latent-mean comparison.","Strict invariance adds equality of residual measurement error.","Practical fit changes complement statistical tests and substantive judgement.","Automated freeing of constraints would turn validation into post-hoc optimization."),stringsAsFactors=FALSE)
    teaching <- data.frame(
      Question=c("Why is there no threshold-invariance step?","Why MLR?","What does scalar invariance mean for VAS items?","Do groups need identical observed VAS values?","Can parameters be freed automatically?"),
      Answer=c("Continuous indicators have intercepts rather than ordinal thresholds, so the standard sequence is configural → metric → scalar → strict.","MLR preserves the continuous metric while providing robust standard errors and fit statistics.","It constrains loadings and observed intercepts so latent means can be compared on a common measurement scale.","No. Groups need estimable continuous distributions, not identical sets of observed decimal values.","No. The core QVal course/program does not implement partial invariance or selective parameter freeing."),stringsAsFactors=FALSE)
  } else if (binary_mode) {
    methods <- data.frame(
      Topic = c("Final model", "Binary estimator", "Identification", "Category audit", "Configural model", "Joint strong invariance", "Strict invariance", "Constraint audit", "Model comparison", "Automatic decisions"),
      Program_Behaviour = c(
        "Uses the frozen final measurement model; this module does not redevelop the questionnaire.",
        "Multi-group WLSMV with dichotomous ordered indicators and theta parameterization.",
        "Generates categorical invariance syntax with semTools::measEq.syntax(), ID.cat='Wu.Estabrook.2016' and ID.fac='std.lv'.",
        "Checks both binary response categories item-by-item within each group before estimation; absent support blocks the affected comparison.",
        "Same factor pattern with binary item-response parameters free across groups.",
        "Simultaneously constrains thresholds, factor loadings and intercepts across groups. The program does not report separate threshold, metric and scalar levels for binary indicators.",
        "Not claimed as an independently established level in the automated binary branch because threshold/intercept/residual-variance restrictions are identification-linked for dichotomous indicators.",
        "The joint model must have model Delta df > 0; otherwise it is labelled NOT INDEPENDENTLY TESTED.",
        "Primary teaching decision uses Delta CFI/RMSEA/SRMR; robust WLSMV chi-square difference testing is supplementary.",
        "Categories are never collapsed and parameters are never freed automatically."
      ),
      Scientific_Principle = c(
        "Invariance should evaluate a fixed measurement model rather than optimize it.",
        "Binary indicators are categorical endogenous outcomes and require categorical estimation.",
        "Wu-Estabrook identification explicitly accounts for identification constraints of categorical indicators.",
        "Both response categories must be represented comparably before cross-group binary threshold information can be interpreted.",
        "Configural invariance asks whether the same factor pattern is plausible.",
        "For binary indicators there is no independent test of threshold, intercept, or residual-variance equality; the meaningful strong test is joint.",
        "Avoid claiming a familiar strict-invariance label when the relevant restrictions cannot be separated cleanly in the automated binary sequence.",
        "Identical df means no additional estimable restriction was tested.",
        "Practical fit changes complement, rather than replace, model identification and substantive judgement.",
        "The software should fail safely rather than force a binary questionnaire into an ordinal Likert decision ladder."
      ), stringsAsFactors = FALSE
    )
    teaching <- data.frame(
      Question = c("Why is there no separate threshold test?", "Why is there no ordinary scalar/strict ladder?", "What does joint strong invariance mean?", "What if one group has only one response category?", "Should I merge binary categories?"),
      Answer = c(
        "A dichotomous item has one threshold. Under categorical identification, threshold, intercept and residual-variance equality are not independently testable.",
        "The usual ordinal ladder assumes restrictions that can be separated more cleanly when indicators have more than two categories. The binary branch therefore avoids misleading labels.",
        "Thresholds, loadings and intercepts are constrained simultaneously across groups and compared with the configural model.",
        "The affected comparison is not estimable as coded because that item has no within-group variation.",
        "No. A binary item already has only two categories; collapsing would destroy the item."
      ), stringsAsFactors = FALSE
    )
  } else {
    methods <- data.frame(
      Topic = c("Final model", "Ordinal estimator", "Identification", "Category audit", "Missing extreme category", "Missing internal category", "Configural model", "Threshold invariance", "Metric invariance", "Scalar/strong invariance", "Strict invariance", "Constraint audit", "Sequential stopping", "Model comparison", "Full-invariance stopping rule", "Displayed CFI/TLI"),
      Program_Behaviour = c(
        "Uses the frozen final measurement model; this module does not redevelop the questionnaire.",
        "Multi-group WLSMV with ordered indicators and theta parameterization.",
        "Generates categorical invariance syntax with semTools::measEq.syntax(), ID.cat='Wu.Estabrook.2016' and ID.fac='std.lv'.",
        "Checks observed categories item-by-item within each group before estimation.",
        "If an extreme category is absent in one group but present in another, formal ordinal invariance is blocked as coded; categories are not collapsed automatically.",
        "A missing middle category is treated as a category-support mismatch; no automatic merging occurs.",
        "Same factor pattern with parameters free across groups when ordinal support is estimable.",
        "Constrains ordinal thresholds equal across groups.",
        "Constrains thresholds and factor loadings equal.",
        "Adds equality of observed-variable intercepts using categorical identification that releases identification constraints as appropriate.",
        "Adds equality of residual variances under theta parameterization.",
        "Every stricter model must have model Delta df > 0; otherwise that level is labelled NOT TESTED.",
        "A stronger invariance level is not fitted after the first REVIEW, CANNOT ANALYSE, or NOT TESTED result.",
        "Primary teaching decision uses Delta CFI/RMSEA/SRMR; robust WLSMV chi-square difference testing is supplementary.",
        "Does not implement partial invariance. The sequence stops at the first unsupported full-invariance level.",
        "CFI/TLI are capped at 1.000 in the student-facing columns; uncapped raw values remain in adjacent technical columns."
      ),
      Scientific_Principle = c(
        "Invariance should evaluate a fixed measurement model rather than optimize it.",
        "Ordinal Likert indicators require categorical estimators and threshold modelling.",
        "Wu-Estabrook identification provides principled tests for ordered-categorical invariance and theta makes residual variances explicit model parameters.",
        "Threshold equality cannot be interpreted when observed category support differs across groups.",
        "Absence of an extreme response may reflect sampling/response distribution rather than bias; additional data or prespecified harmonization may be needed.",
        "An internal gap can indicate coding/data-quality or substantively unused categories and needs investigation.",
        "Configural invariance asks whether the same factor pattern is plausible.",
        "Threshold invariance evaluates comparability of ordinal category boundaries.",
        "Metric invariance supports comparison of factor relations/associations across groups.",
        "Strong/scalar invariance is needed before direct latent-mean comparisons are treated as comparable.",
        "Strict invariance evaluates equality of residual measurement error; it is stronger than needed for many substantive comparisons.",
        "Identical df means no additional estimable restriction was tested, so support cannot be claimed.",
        "Do not claim a stronger invariance level after a weaker full-invariance stage is unsupported.",
        "Statistical significance alone can over-reject invariance in large samples.",
        "The core teaching workflow reports the unsupported full-invariance stage as REVIEW and does not free selected constraints.",
        "Fit indices can algebraically exceed 1; capping only improves teaching display and does not alter model estimation."
      ), stringsAsFactors = FALSE
    )
    teaching <- data.frame(
      Question = c("What if group A never uses category 5?", "Should I merge 4 and 5 automatically?", "What does Delta df = 0 mean?", "Why theta parameterization?", "Can I test strict after scalar fails?", "Does significant chi-square difference prove non-invariance?", "Does QVal test partial invariance?"),
      Answer = c(
        "The highest threshold is not represented comparably across groups. Formal ordinal invariance is blocked as coded; collect more data or make a prespecified substantive recoding decision and rerun the entire pipeline.",
        "No. Category collapsing changes the measurement scale and must be justified in advance and applied consistently, not used as an automatic error fix.",
        "The stricter model added no estimable restrictions. That invariance level was not independently tested and cannot be labelled supported.",
        "Under theta, ordinal residual variances are explicit model parameters, which is necessary for a genuine strict-invariance test.",
        "No. In this core workflow, strict invariance is not tested after scalar/strong invariance is unsupported; the sequence stops and remains under review.",
        "No. Large samples can make trivial restrictions statistically significant. Practical fit changes and substantive plausibility are interpreted jointly.",
        "No. Partial invariance is outside the scope of the core QVal course/program. QVal reports the failed full-invariance stage and does not localize or free individual constraints."
      ), stringsAsFactors = FALSE
    )
  }
  qv_add_styled_sheet(wb, "07_Method_Notes", methods, "#6B5B95")
  qv_add_styled_sheet(wb, "08_Teaching_Notes", teaching, "#6B5B95")

  openxlsx::saveWorkbook(wb, report, overwrite = TRUE)
  writeLines(c(
    if (isTRUE(QV$mi_continuous_mode)) "CONTINUOUS MEASUREMENT INVARIANCE — AUTOMATIC RESULTS DRAFT" else if (isTRUE(QV$mi_binary_mode)) "BINARY MEASUREMENT INVARIANCE — AUTOMATIC RESULTS DRAFT" else "ORDINAL MEASUREMENT INVARIANCE — AUTOMATIC RESULTS DRAFT",
    "=========================================================", "", qv_mi_results_text(), "",
    if (isTRUE(QV$mi_continuous_mode)) "Teaching note: continuous invariance uses intercept-based configural/metric/scalar/strict models; identical observed response values across groups are not required." else if (isTRUE(QV$mi_binary_mode)) "Teaching note: binary indicators require an identification-aware joint invariance test; familiar ordinal threshold/scalar/strict labels should not be forced when they are not independently testable." else "Teaching note: an absent category is a measurement-information problem, not an invitation to merge categories automatically."
  ), text, useBytes = TRUE)
  figs <- tryCatch(qv_save_mi_figures(input_file), error=function(e) {
    qv_log("REVIEW","Measurement invariance","Figure generation","Measurement-invariance tables and text were created, but one or more figures could not be generated.","Keep the valid report files and review the technical figure message.",conditionMessage(e)); character()
  })
  list(report_file = report, text_file = text, figure_files = figs)
}
