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
# QuestionnaireValidator - Module 3 reporting and figures
# ==============================================================================

qv_factorability_results_text <- function() {
  s <- QV$factorability_summary
  val <- function(metric) {
    x <- s$Value[s$Metric == metric]
    if (length(x)) as.character(x[1]) else NA_character_
  }

  decision <- val("Factorability decision")
  blocking_reason <- val("Blocking reason")
  n <- val("Participants")
  kmo <- val("Overall KMO")
  kmo_source <- val("Decision KMO source")
  low_msa_n <- val("Items with MSA < .50")
  raw_pd <- val("Raw polychoric positive definite")
  raw_neg <- val("Raw polychoric negative eigenvalues")
  pearson_kmo <- val("Pearson KMO")
  smooth_kmo <- val("Smoothed polychoric KMO")
  bart_chi <- suppressWarnings(as.numeric(val("Bartlett chi-square")))
  bart_df <- suppressWarnings(as.numeric(val("Bartlett df")))
  bart_p <- suppressWarnings(as.numeric(val("Bartlett p-value")))
  high_n <- suppressWarnings(as.numeric(val("Pairs with |r| >= .90")))

  if (!is.na(blocking_reason) && nzchar(blocking_reason)) {
    p1 <- paste0(
      "Factorability was evaluated in ", QV$item_analysis_sample_label, " (n = ", n,
      "). The pre-EFA decision was CANNOT ANALYSE because ", blocking_reason
    )
    p2 <- "No item was deleted automatically. QVal distinguishes item/data failures from ordinal correlation-matrix conditioning problems; it does not silently smooth a raw polychoric matrix and then treat the resulting KMO as if it came from the raw matrix."
    p3 <- "The appropriate next step is investigator review of the reported data and matrix diagnostics. EFA should be rerun only after the blocking problem is resolved or a documented analysis decision is made."
    return(paste(p1, p2, p3, sep = "\n\n"))
  }

  p_bart <- if (is.finite(bart_p) && bart_p < .001) {
    "p < .001"
  } else if (is.finite(bart_p)) {
    paste0("p = ", formatC(bart_p, format = "f", digits = 3))
  } else {
    "p unavailable"
  }

  sample_note <- if (isTRUE(QV$development_used_full_main)) {
    " Because the full main sample was used for exploratory development, the prespecified CFA-labelled rows were not preserved as an independent confirmation sample within this run."
  } else {
    " The independent CFA subset remained unused."
  }

  conditioning_text <- if (identical(raw_pd, "FALSE")) {
    paste0(
      " The raw polychoric matrix was non-positive-definite (negative eigenvalues = ", raw_neg,
      "). Pearson KMO from the same participants/items was ", pearson_kmo,
      ". An explicitly smoothed polychoric matrix was retained only as a computational/sensitivity matrix; its KMO was ", smooth_kmo,
      " and was not used as the sole stopping gate."
    )
  } else {
    " The primary correlation matrix was numerically admissible for direct KMO/MSA interpretation."
  }

  p1 <- paste0(
    "Factorability was evaluated in ", QV$item_analysis_sample_label, " (n = ", n,
    "), using ", QV$item_cor_method, ".", sample_note,
    " The decision KMO was ", kmo, " using ", kmo_source,
    ", and ", low_msa_n, " item(s) had decision MSA below .50.", conditioning_text,
    " Bartlett's test of sphericity was ",
    if (is.finite(bart_chi)) paste0("chi-square(", bart_df, ") = ", sprintf("%.2f", bart_chi), ", ", p_bart) else "not available",
    "."
  )

  high_text <- if (is.finite(high_n) && high_n > 0L && nrow(QV$factorability_high_pairs) > 0L) {
    hp <- QV$factorability_high_pairs
    pair_txt <- paste0(hp$Item_1, "–", hp$Item_2, " (r = ", sprintf("%.2f", hp$Correlation), ")")
    paste0("Very high raw inter-item association(s) requiring redundancy review were retained for: ", paste(pair_txt, collapse = "; "), ".")
  } else {
    "No raw item pair exceeded |r| >= .90."
  }

  p2 <- paste0(
    "The pre-EFA decision was ", decision, ". ", high_text,
    " Raw/primary, Pearson robustness and matrix-conditioning diagnostics were interpreted jointly; Bartlett's test and smoothed-matrix KMO were not treated as stand-alone permission tests for EFA."
  )

  p3 <- "Factorability diagnostics indicate whether EFA is technically defensible; they do not determine the number of factors. Factor retention is addressed separately in the EFA module using parallel analysis, neighboring solutions and substantive interpretability."
  paste(p1, p2, p3, sep = "\n\n")
}

qv_save_factorability_figures <- function(input_file) {
  if (!qv_yes(qv_get_setting("Create_Figures", "YES"))) return(character())
  out_dir <- file.path(qv_output_dir(input_file), "Figures")
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  files <- character()

  if (!is.null(QV$factorability_msa) && nrow(QV$factorability_msa) > 0L && any(is.finite(QV$factorability_msa$MSA))) {
    d <- QV$factorability_msa[is.finite(QV$factorability_msa$MSA), , drop = FALSE]
    d$Item <- factor(d$Item, levels = rev(d$Item[order(d$MSA)]))
    p <- ggplot2::ggplot(d, ggplot2::aes(x = MSA, y = Item)) +
      ggplot2::geom_segment(ggplot2::aes(x = 0, xend = MSA, yend = Item), linewidth = .55, colour = "#B8C6D1") +
      ggplot2::geom_point(size = 2.4, colour = "#1F6FB2") +
      ggplot2::geom_vline(xintercept = .50, linetype = 2, linewidth = .5, colour = "#B26A00") +
      ggplot2::geom_vline(xintercept = .70, linetype = 3, linewidth = .45, colour = "#178F8F") +
      ggplot2::scale_x_continuous(limits = c(0,1), breaks = seq(0,1,.1)) +
      ggplot2::labs(
        title = "Item-level sampling adequacy (MSA)",
        subtitle = "Dashed line = .50 review threshold; dotted line = .70 preferred teaching reference",
        x = "MSA", y = NULL
      ) + qv_clean_figure_theme()
    f <- file.path(out_dir, "Figure_09_Item_MSA.png")
    ggplot2::ggsave(f, p, width = 8.8, height = 7.2, dpi = 320, bg = "white")
    files <- c(files, f)
  }

  if (!is.null(QV$factorability_eigenvalues) && nrow(QV$factorability_eigenvalues) > 0L) {
    e <- QV$factorability_eigenvalues
    d <- rbind(
      data.frame(Component=e$Component, Eigenvalue=e$Raw_Polychoric, Matrix="Raw/primary"),
      data.frame(Component=e$Component, Eigenvalue=e$Pearson, Matrix="Pearson robustness"),
      data.frame(Component=e$Component, Eigenvalue=e$Smoothed_Polychoric, Matrix="Smoothed polychoric")
    )
    d <- d[is.finite(d$Eigenvalue), , drop=FALSE]
    p <- ggplot2::ggplot(d, ggplot2::aes(x = Component, y = Eigenvalue, linetype = Matrix)) +
      ggplot2::geom_line(linewidth = .65) +
      ggplot2::geom_hline(yintercept = 0, linetype = 2, linewidth = .45, colour = "#B26A00") +
      ggplot2::labs(
        title = "Correlation-matrix eigenvalue diagnostic",
        subtitle = "Raw, Pearson and conditioned spectra; diagnostic only — NOT a factor-retention rule",
        x = "Eigenvalue index", y = "Eigenvalue", linetype = "Matrix"
      ) + qv_clean_figure_theme()
    f <- file.path(out_dir, "Figure_10_Matrix_Eigenvalues.png")
    ggplot2::ggsave(f, p, width = 8.8, height = 5.8, dpi = 320, bg = "white")
    files <- c(files, f)
  }

  files
}

qv_write_factorability_report <- function(input_file) {
  out_dir <- qv_output_dir(input_file)
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  report_file <- file.path(out_dir, "04_Factorability_Report.xlsx")
  text_file <- file.path(out_dir, "04_Factorability_Results_Draft.txt")

  wb <- openxlsx::createWorkbook(creator = "QuestionnaireValidator", title = "Factorability report")
  qv_add_styled_sheet(wb, "00_Summary", QV$factorability_summary, "#178F8F")
  qv_add_styled_sheet(wb, "01_Item_MSA", QV$factorability_msa, "#1F6FB2")
  qv_add_styled_sheet(wb, "02_Bartlett", QV$factorability_bartlett, "#178F8F")
  qv_add_styled_sheet(wb, "03_Matrix_Diagnostics", QV$factorability_matrix_diagnostics, "#B26A00")
  qv_add_styled_sheet(wb, "04_Eigenvalues", QV$factorability_eigenvalues, "#1F6FB2")
  qv_add_styled_sheet(wb, "05_High_Correlations", QV$factorability_high_pairs, "#B26A00")

  method_notes <- data.frame(
    Topic = c(
      "Development sample",
      "Correlation matrix",
      "KMO",
      "MSA",
      "Bartlett's test",
      "Determinant/eigenvalues",
      "Very high correlations",
      "Factor retention"
    ),
    Program_Behaviour = c(
      "Uses the EFA/development subset when available and preserves the CFA subset.",
      "Uses an unsmoothed raw polychoric matrix for ordinal items. If it is non-positive-definite, QVal preserves it for diagnosis, computes Pearson robustness diagnostics, and creates an explicitly conditioned polychoric matrix only for computation.",
      "Calculates KMO only on numerically admissible matrices. A smoothed-polychoric KMO is reported as sensitivity evidence but never becomes the sole stopping gate.",
      "Reports item-level measures of sampling adequacy and flags <.50 for review.",
      "Reports chi-square, df and p-value but does not use significance alone to approve EFA.",
      "Checks matrix conditioning; these diagnostics are not factor-retention rules.",
      "Flags |r| >= .90 for redundancy/local-dependence review.",
      "Not decided in Module 3. Parallel analysis and EFA begin in the next module."
    ),
    Scientific_Principle = c(
      "Avoid tuning the model using the independent confirmation sample.",
      "Ordinal response categories often favor polychoric correlations, but pairwise polychoric estimation can yield a non-positive-definite matrix; this must be distinguished from absence of common-factor structure.",
      "KMO summarizes whether partial correlations are small relative to observed correlations, but it depends on matrix inversion and can be distorted by near-singular conditioned matrices.",
      "Low MSA can identify items poorly integrated into the common-factor correlation structure.",
      "With large samples, Bartlett's test can be significant even when factorability is not substantively strong.",
      "Near-singularity may reflect redundant items, local dependence or numerical problems.",
      "Extremely strong association is not automatically desirable measurement quality.",
      "Eigenvalue>1 is not used here as the primary factor-number rule."
    ),
    stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "06_Method_Notes", method_notes, "#6B5B95")

  teaching <- data.frame(
    Question = c(
      "What does KMO answer?",
      "What does Bartlett answer?",
      "Why inspect item-level MSA?",
      "Why can a significant Bartlett test be insufficient?",
      "Does a very small determinant mean delete an item?",
      "Does this module choose the number of factors?"
    ),
    Answer = c(
      "Whether the correlation structure contains enough shared variance, relative to partial correlations, for factor analysis to be plausible.",
      "Whether the correlation matrix differs statistically from an identity matrix.",
      "A good overall KMO can hide an individual item that is poorly suited to the common-factor structure.",
      "Statistical significance depends strongly on sample size; KMO/MSA and the matrix itself provide more informative evidence.",
      "No. It is a review signal to inspect redundancy, eigenvalues and the correlation pattern.",
      "No. Factor number is addressed next with parallel analysis, scree inspection and interpretable EFA solutions."
    ),
    stringsAsFactors = FALSE
  )
  qv_add_styled_sheet(wb, "07_Teaching_Notes", teaching, "#6B5B95")

  openxlsx::saveWorkbook(wb, report_file, overwrite = TRUE)

  writeLines(c(
    "FACTORABILITY — AUTOMATIC RESULTS DRAFT",
    "=======================================",
    "",
    qv_factorability_results_text(),
    "",
    "Teaching note: KMO/MSA, Bartlett and matrix diagnostics answer complementary questions; no single statistic is a universal pass/fail rule."
  ), con = text_file, useBytes = TRUE)

  figure_files <- qv_save_factorability_figures(input_file)
  list(report_file = report_file, text_file = text_file, figure_files = figure_files)
}
