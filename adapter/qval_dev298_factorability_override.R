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
# QuestionnaireValidator - Module 3: Factorability
# ==============================================================================
# Question answered:
#   Are the item correlations suitable for exploratory common-factor analysis?
#
# v1.12.1-dev03 design change:
#   * ordinal Module 2 matrices are raw polychoric matrices (smooth = FALSE)
#   * a non-positive-definite raw polychoric matrix is treated as a matrix-
#     conditioning problem, not automatically as evidence of poor factorability
#   * Pearson KMO/MSA are calculated as an independent robustness diagnostic
#   * a smoothed polychoric matrix may be created explicitly for computation,
#     but its KMO is never used as the sole stopping gate
#   * no item is removed automatically
# ============================================================================== 

# dev.315: honest stop for a non-positive-definite EFA matrix ------------------
# QVal does not smooth a non-positive-definite (NPD) matrix for EFA: with SMC-
# reduced parallel analysis, the suggested number of factors then depends on the
# arbitrary smoothing tolerance. Instead, EFA stops and names the likely causes
# so that the analyst can revise the item set. Defined identically in the
# factorability and EFA overlays (whichever is loaded first wins; same body).
qv315_npd_diagnosis <- function(R, item_data = NULL) {
  R <- as.matrix(R); p <- ncol(R)
  items <- colnames(R); if (is.null(items)) items <- rownames(R)
  if (is.null(items)) items <- paste0("Item", seq_len(p))
  ev <- tryCatch(eigen((R + t(R)) / 2, symmetric = TRUE), error = function(e) NULL)
  min_eig <- if (!is.null(ev)) min(ev$values) else NA_real_
  nonpos <- if (!is.null(ev)) which(ev$values <= 1e-8) else integer()
  involved <- character()
  if (length(nonpos)) {
    share <- rowSums(ev$vectors[, nonpos, drop = FALSE]^2) / length(nonpos)
    ord <- order(share, decreasing = TRUE)
    involved <- items[ord][share[ord] >= 0.10]
  }
  pair_txt <- character()
  if (p >= 2L) for (i in 1:(p - 1L)) for (j in (i + 1L):p) {
    r <- R[i, j]
    if (is.finite(r) && abs(r) >= .90) pair_txt <- c(pair_txt, sprintf("%s-%s (r = %.2f)", items[i], items[j], r))
  }
  sparse <- character(); min_pair_n <- NA_integer_
  if (!is.null(item_data) && all(items %in% names(item_data))) {
    d <- item_data[, items, drop = FALSE]
    for (it in items) {
      x <- suppressWarnings(as.numeric(d[[it]])); x <- x[is.finite(x)]
      if (length(x) && length(unique(x)) <= 10L) {
        tab <- table(x)
        if (min(tab) < 5L || min(tab) / length(x) < .03) sparse <- c(sparse, it)
      }
    }
    ok <- !is.na(as.matrix(d)); pn <- crossprod(ok)
    min_pair_n <- as.integer(min(pn[upper.tri(pn)]))
  }
  msg <- paste0(
    "EFA stopped: the inter-item correlation matrix is not positive definite (minimum eigenvalue = ",
    formatC(min_eig, format = "f", digits = 4), "; ", length(nonpos), " non-positive eigenvalue(s)). ",
    "QVal does not smooth the matrix for EFA, because the number of factors suggested by parallel analysis ",
    "would then depend on an arbitrary smoothing threshold.",
    if (length(involved)) paste0(" Items most involved: ", paste(involved, collapse = ", "), ".") else "",
    if (length(pair_txt)) paste0(" Near-duplicate pairs (|r| >= .90): ", paste(pair_txt, collapse = "; "), ".") else "",
    if (length(sparse)) paste0(" Items with sparse response categories (< 5 responses or < 3%): ", paste(sparse, collapse = ", "), ".") else "",
    if (is.finite(min_pair_n)) paste0(" Smallest pairwise N = ", min_pair_n, ".") else "")
  action <- paste0(
    "Review the listed items: keep one item from each redundant pair (or justify keeping both), ",
    "consider merging sparse adjacent categories if this is substantively defensible, ",
    "check for pairwise missingness patterns, then rerun. A larger development sample also helps.")
  list(message = msg, action = action, min_eig = min_eig, n_nonpos = length(nonpos),
       involved = involved, near_duplicates = pair_txt, sparse = sparse, min_pair_n = min_pair_n)
}

qv_run_factorability <- function() {
  if (is.null(QV$item_analysis_sample) || nrow(QV$item_analysis_sample) == 0L ||
      is.null(QV$item_cor_matrix) || length(QV$item_cor_matrix) == 0L) {
    qv_log("CANNOT ANALYSE", "Factorability", "Module 3 prerequisites",
           "Factorability could not start because the development sample or inter-item correlation matrix is unavailable.",
           "Complete Modules 1 and 2 first.")
    qv_set_module("Factorability", "CANNOT ANALYSE", "Required Module 2 results are unavailable.", "")
    return(FALSE)
  }

  R_raw <- as.matrix(QV$item_cor_matrix)
  if (nrow(R_raw) < 3L || nrow(R_raw) != ncol(R_raw)) {
    qv_log("CANNOT ANALYSE", "Factorability", "Correlation matrix dimensions",
           "The item correlation matrix is not a usable square matrix with at least three items.",
           "Check the item metadata and Module 2 output.")
    qv_set_module("Factorability", "CANNOT ANALYSE", "Invalid correlation matrix dimensions.", "")
    return(FALSE)
  }

  item_names <- rownames(R_raw)
  if (is.null(item_names)) item_names <- colnames(R_raw)
  if (is.null(item_names)) item_names <- paste0("Item", seq_len(nrow(R_raw)))

  # ---------------------------------------------------------------------------
  # 0. Zero-variance gate
  # ---------------------------------------------------------------------------
  zero_items <- QV$item_analysis_zero_variance_items
  if (is.null(zero_items)) zero_items <- character()
  zero_items <- unique(as.character(zero_items[!is.na(zero_items) & nzchar(zero_items)]))
  if (length(zero_items)) {
    QV$factorability_decision <- "CANNOT ANALYSE"
    QV$factorability_blocking_reason <- paste0(
      "Zero-variance item(s) prevent a complete correlation matrix: ",
      paste(zero_items, collapse = ", "), "."
    )
    QV$factorability_msa <- data.frame(
      Item = item_names,
      MSA = NA_real_,
      MSA_Source = NA_character_,
      Raw_Polychoric_MSA = NA_real_,
      Pearson_MSA = NA_real_,
      Smoothed_Polychoric_MSA = NA_real_,
      Review_lt_50 = item_names %in% zero_items,
      Caution_50_to_59 = FALSE,
      stringsAsFactors = FALSE
    )
    if (!is.finite(bart_p) || bart_p >= .05) {
    qv_log("REVIEW", "Factorability", "Bartlett test",
           if (is.finite(bart_p)) paste0("Bartlett p = ", sprintf("%.3f", bart_p), "; the test does not reject an identity correlation matrix.") else "Bartlett's test could not be estimated.",
           "Interpret factorability cautiously. A non-significant Bartlett test does not technically prevent parallel analysis.")
  }
  QV$factorability_bartlett <- data.frame(
      Chi_Square = NA_real_, df = NA_real_, p_value = NA_real_,
      N_used = nrow(QV$item_analysis_sample),
      Matrix = "Not calculated",
      Interpretation = "Not calculated because at least one included item had zero variance.",
      stringsAsFactors = FALSE
    )
    QV$factorability_eigenvalues <- data.frame(
      Component = integer(), Raw_Polychoric = numeric(), Pearson = numeric(), Smoothed_Polychoric = numeric()
    )
    QV$factorability_high_pairs <- data.frame(
      Item_1=character(), Item_2=character(), Correlation=numeric(),
      Absolute_Correlation=numeric(), Review_ge_90=logical(), Severe_ge_95=logical(),
      stringsAsFactors = FALSE
    )
    QV$factorability_matrix_diagnostics <- data.frame(
      Matrix = c("Raw/primary", "Raw/primary", "Raw/primary", "Raw/primary"),
      Metric = c("Blocking reason", "Zero-variance items", "Correlation method", "Number of included items"),
      Value = c(QV$factorability_blocking_reason, paste(zero_items, collapse = ", "), QV$item_cor_method, nrow(R_raw)),
      Interpretation = c(
        "EFA cannot proceed while an included item has no observed variance.",
        "The items remain in source data and descriptive reports; no automatic deletion occurred.",
        "Correlations among variable items may be available, but a complete all-item factor matrix is not.",
        "Count reflects the configured included-item set before any investigator decision."
      ), stringsAsFactors = FALSE
    )
    QV$factorability_summary <- data.frame(
      Metric = c(
        "Factorability decision", "Blocking reason", "Analysis sample", "Participants",
        "Included items", "Correlation matrix", "Decision KMO source", "Overall KMO",
        "Lowest item-level MSA", "Items with MSA < .50", "Raw polychoric positive definite",
        "Raw polychoric negative eigenvalues", "Pearson KMO", "Smoothed polychoric KMO",
        "Bartlett chi-square", "Bartlett df", "Bartlett p-value", "Minimum eigenvalue",
        "Determinant", "Condition number", "Pairs with |r| >= .90", "EFA matrix"
      ),
      Value = c(
        "CANNOT ANALYSE", QV$factorability_blocking_reason, QV$item_analysis_sample_label,
        nrow(QV$item_analysis_sample), nrow(R_raw), QV$item_cor_method, NA, NA, NA, NA,
        NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, NA
      ),
      Interpretation = c(
        "Program-level pre-EFA stopping decision.",
        "A zero-variance included item makes factor correlations undefined for that item.",
        "Development/EFA subset; the independent CFA subset remains unused.",
        "Participants available for the planned factorability assessment.",
        "Configured included items; none was automatically removed.",
        "Module 2 matrix; unavailable cells are retained explicitly for constant items.",
        "No KMO source selected because the full matrix is incomplete.",
        "Not calculated.", "Not calculated.", "Not applicable.", "Not calculated.",
        "Not calculated.", "Not calculated.", "Not calculated.", "Not calculated.",
        "Not calculated.", "Not calculated.", "Not calculated.", "Not calculated.",
        "Not calculated.", "Not calculated.", "Not available."
      ), stringsAsFactors = FALSE
    )
    qv_log("CANNOT ANALYSE", "Factorability", "Zero-variance included item(s)",
           QV$factorability_blocking_reason,
           "Review the item/coding. QVal will not delete or exclude the item automatically; EFA/CFA remain blocked until an investigator decision is made.")
    qv_set_module("Factorability", "CANNOT ANALYSE",
                  "Factorability blocked by zero-variance included item(s).",
                  paste0("items=", paste(zero_items, collapse = ",")))
    return(FALSE)
  }

  if (any(!is.finite(R_raw))) {
    qv_log("CANNOT ANALYSE", "Factorability", "Correlation matrix completeness",
           "The inter-item correlation matrix contains non-finite values.",
           "Review missingness, response categories and correlation estimation before EFA.")
    qv_set_module("Factorability", "CANNOT ANALYSE", "Correlation matrix contains non-finite values.", "")
    return(FALSE)
  }

  R_raw <- (R_raw + t(R_raw)) / 2
  diag(R_raw) <- 1
  QV$factorability_matrix <- R_raw
  QV$factorability_raw_matrix <- R_raw

  safe_eigen <- function(R) {
    tryCatch(eigen(R, symmetric = TRUE, only.values = TRUE)$values,
             error = function(e) rep(NA_real_, nrow(R)))
  }
  safe_kmo <- function(R, require_pd = TRUE) {
    if (is.null(R) || any(!is.finite(R))) return(NULL)
    ev <- safe_eigen(R)
    if (require_pd && (!all(is.finite(ev)) || min(ev) <= 1e-8)) return(NULL)
    z <- tryCatch(suppressWarnings(psych::KMO(R)), error = function(e) NULL)
    if (is.null(z) || is.null(z$MSA) || !is.finite(z$MSA)) return(NULL)
    z
  }
  matrix_stats <- function(R) {
    ev <- safe_eigen(R)
    data.frame(
      min_eig = if (any(is.finite(ev))) min(ev, na.rm = TRUE) else NA_real_,
      max_eig = if (any(is.finite(ev))) max(ev, na.rm = TRUE) else NA_real_,
      neg_n = sum(ev < -1e-8, na.rm = TRUE),
      nonpos_n = sum(ev <= 1e-8, na.rm = TRUE),
      determinant = tryCatch(det(R), error = function(e) NA_real_),
      condition = tryCatch(kappa(R, exact = TRUE), error = function(e) NA_real_)
    )
  }
  get_msa <- function(kmo, p) {
    if (is.null(kmo) || is.null(kmo$MSAi)) return(rep(NA_real_, p))
    z <- as.numeric(kmo$MSAi)
    if (length(z) != p) return(rep(NA_real_, p))
    z
  }

  # ---------------------------------------------------------------------------
  # 1. Raw/primary matrix diagnostics
  # ---------------------------------------------------------------------------
  raw_stats <- matrix_stats(R_raw)
  raw_pd <- is.finite(raw_stats$min_eig) && raw_stats$min_eig > 1e-8
  raw_kmo <- safe_kmo(R_raw, require_pd = TRUE)
  raw_kmo_value <- if (!is.null(raw_kmo)) as.numeric(raw_kmo$MSA) else NA_real_
  raw_msa <- get_msa(raw_kmo, nrow(R_raw))

  # ---------------------------------------------------------------------------
  # 2. Pearson robustness matrix from the same development participants/items
  # ---------------------------------------------------------------------------
  scored_names <- paste0(item_names, "__SCORED")
  pearson_available <- all(scored_names %in% names(QV$item_analysis_sample))
  R_pearson <- NULL
  if (pearson_available) {
    pearson_df <- QV$item_analysis_sample[, scored_names, drop = FALSE]
    names(pearson_df) <- item_names
    R_pearson <- suppressWarnings(stats::cor(pearson_df, use = "pairwise.complete.obs", method = "pearson"))
    if (is.matrix(R_pearson) && all(dim(R_pearson) == dim(R_raw)) && all(is.finite(R_pearson))) {
      R_pearson <- (R_pearson + t(R_pearson)) / 2
      diag(R_pearson) <- 1
    } else {
      R_pearson <- NULL
    }
  }
  QV$factorability_pearson_matrix <- R_pearson
  pearson_stats <- if (!is.null(R_pearson)) matrix_stats(R_pearson) else data.frame(
    min_eig=NA_real_, max_eig=NA_real_, neg_n=NA_real_, nonpos_n=NA_real_, determinant=NA_real_, condition=NA_real_
  )
  pearson_kmo <- if (!is.null(R_pearson)) safe_kmo(R_pearson, require_pd = TRUE) else NULL
  pearson_kmo_value <- if (!is.null(pearson_kmo)) as.numeric(pearson_kmo$MSA) else NA_real_
  pearson_msa <- get_msa(pearson_kmo, nrow(R_raw))

  # ---------------------------------------------------------------------------
  # 3. Explicit smoothed polychoric matrix (computational sensitivity only)
  # ---------------------------------------------------------------------------
  R_smooth <- NULL
  smooth_stats <- data.frame(
    min_eig=NA_real_, max_eig=NA_real_, neg_n=NA_real_, nonpos_n=NA_real_, determinant=NA_real_, condition=NA_real_
  )
  smooth_kmo <- NULL
  smooth_kmo_value <- NA_real_
  smooth_msa <- rep(NA_real_, nrow(R_raw))

  if (grepl('psych::mixedCor', QV$item_cor_method, fixed=TRUE) && !raw_pd) {
    qv_log('CANNOT ANALYSE','Factorability','Mixed matrix positive-definiteness',
           'The mixed latent-response correlation matrix is not positive definite.',
           'Review category sparsity and item distributions. No automatic smoothing or Pearson substitution was applied.')
    qv_set_module('Factorability','CANNOT ANALYSE',
                  'Mixed EFA matrix is not positive definite; no silent smoothing.', '')
    return(FALSE)
  }
  is_polychoric <- grepl("polychoric|tetrachoric", QV$item_cor_method, ignore.case = TRUE)
  conditioning_problem <- is_polychoric && (!raw_pd ||
    (is.finite(raw_stats$condition) && raw_stats$condition > 1000))

  if (conditioning_problem) {
    R_smooth <- tryCatch(psych::cor.smooth(R_raw), error = function(e) NULL)
    if (!is.null(R_smooth) && all(is.finite(R_smooth))) {
      R_smooth <- (R_smooth + t(R_smooth)) / 2
      diag(R_smooth) <- 1
      smooth_stats <- matrix_stats(R_smooth)
      smooth_kmo <- safe_kmo(R_smooth, require_pd = TRUE)
      smooth_kmo_value <- if (!is.null(smooth_kmo)) as.numeric(smooth_kmo$MSA) else NA_real_
      smooth_msa <- get_msa(smooth_kmo, nrow(R_raw))
    }
  }
  QV$factorability_smoothed_matrix <- R_smooth

  # ---------------------------------------------------------------------------
  # 4. Select a defensible KMO source for the gate
  # ---------------------------------------------------------------------------
  # Raw polychoric KMO is used only when the raw matrix is positive definite.
  # When the raw ordinal matrix is non-PD/ill-conditioned, smoothed-polychoric
  # KMO is reported as a sensitivity diagnostic but is NOT allowed to become the
  # sole stopping rule because smoothing can make matrix inversion pathological.
  if (is_polychoric && conditioning_problem) {
    decision_kmo <- pearson_kmo_value
    decision_msa <- pearson_msa
    decision_kmo_source <- "Pearson robustness matrix (raw polychoric matrix required conditioning)"
  } else if (is.finite(raw_kmo_value)) {
    decision_kmo <- raw_kmo_value
    decision_msa <- raw_msa
    decision_kmo_source <- "Primary inter-item correlation matrix"
  } else if (is.finite(pearson_kmo_value)) {
    decision_kmo <- pearson_kmo_value
    decision_msa <- pearson_msa
    decision_kmo_source <- "Pearson robustness matrix (primary KMO unavailable)"
  } else {
    decision_kmo <- NA_real_
    decision_msa <- rep(NA_real_, nrow(R_raw))
    decision_kmo_source <- "Unavailable"
  }

  QV$factorability_kmo_matrix <- decision_kmo_source
  QV$factorability_msa <- data.frame(
    Item = item_names,
    MSA = round(decision_msa, 3),
    MSA_Source = decision_kmo_source,
    Raw_Polychoric_MSA = round(raw_msa, 3),
    Pearson_MSA = round(pearson_msa, 3),
    Smoothed_Polychoric_MSA = round(smooth_msa, 3),
    Review_lt_50 = !is.na(decision_msa) & decision_msa < .50,
    Caution_50_to_59 = !is.na(decision_msa) & decision_msa >= .50 & decision_msa < .60,
    stringsAsFactors = FALSE
  )
  low_msa_items <- QV$factorability_msa$Item[QV$factorability_msa$Review_lt_50]

  if (!is.finite(decision_kmo)) {
    qv_log("REVIEW", "Factorability", "KMO/MSA",
           "A defensible KMO/MSA diagnostic could not be estimated from either the primary or Pearson robustness matrix.",
           "Review response categories, missingness and matrix conditioning before EFA.")
  } else if (decision_kmo < .50) {
    qv_log("REVIEW", "Factorability", "Decision KMO",
           paste0("Decision KMO was ", sprintf("%.3f", decision_kmo), " using ", decision_kmo_source, "."),
           "Low KMO indicates weak factorability. Parallel analysis may still be inspected if the correlation matrix is admissible; do not treat any factor solution as confirmed.")
  } else if (decision_kmo < .60) {
    qv_log("REVIEW", "Factorability", "Decision KMO",
           paste0("Decision KMO was ", sprintf("%.3f", decision_kmo), " using ", decision_kmo_source, "."),
           "Factorability is marginal; review item-level MSA and matrix diagnostics.")
  } else {
    qv_log("PASS", "Factorability", "Decision KMO",
           paste0("Decision KMO was ", sprintf("%.3f", decision_kmo), " using ", decision_kmo_source, ", supporting adequate common variance for factor analysis."))
  }

  if (conditioning_problem) {
    qv_log("REVIEW", "Factorability", "Raw polychoric matrix conditioning",
           paste0("The raw polychoric matrix required conditioning (minimum eigenvalue = ",
                  signif(raw_stats$min_eig, 4), ", negative eigenvalues = ", raw_stats$neg_n,
                  ", condition number = ", signif(raw_stats$condition, 4), ")."),
           paste0("This is treated as a matrix-estimation/conditioning issue rather than automatic evidence of poor factorability. ",
                  "Pearson KMO/MSA from the same participants are used as the robustness gate. Smoothed-polychoric KMO is reported only as a sensitivity diagnostic."))
  }

  if (length(low_msa_items)) {
    qv_log("REVIEW", "Factorability", "Item-level MSA",
           paste0("Item-level decision MSA was <.50 for: ", paste(low_msa_items, collapse = ", "), "."),
           "Review these items before EFA; do not remove them on MSA alone.")
  } else if (is.finite(decision_kmo)) {
    qv_log("PASS", "Factorability", "Item-level MSA",
           "No included item had a decision MSA below .50.")
  }

  # ---------------------------------------------------------------------------
  # 5. Bartlett's test - use raw primary matrix if admissible, otherwise Pearson
  # ---------------------------------------------------------------------------
  n_bartlett <- nrow(QV$item_analysis_sample)
  R_bartlett <- if (raw_pd) R_raw else if (!is.null(R_pearson)) R_pearson else R_smooth
  bart_matrix_label <- if (raw_pd) "Primary inter-item correlation matrix" else if (!is.null(R_pearson)) {
    "Pearson robustness matrix because raw polychoric matrix was non-positive-definite"
  } else {
    "Smoothed primary matrix"
  }
  bart <- if (!is.null(R_bartlett)) tryCatch(
    suppressWarnings(psych::cortest.bartlett(R_bartlett, n = n_bartlett)),
    error = function(e) NULL
  ) else NULL
  bart_chisq <- if (!is.null(bart) && !is.null(bart$chisq)) as.numeric(bart$chisq) else NA_real_
  bart_df <- if (!is.null(bart) && !is.null(bart$df)) as.numeric(bart$df) else NA_real_
  bart_p <- if (!is.null(bart) && !is.null(bart$p.value)) as.numeric(bart$p.value) else NA_real_
  if (!is.finite(bart_p) || bart_p >= .05) {
    qv_log("REVIEW", "Factorability", "Bartlett test",
           if (is.finite(bart_p)) paste0("Bartlett p = ", sprintf("%.3f", bart_p), "; the test does not reject an identity correlation matrix.") else "Bartlett's test could not be estimated.",
           "Interpret factorability cautiously. A non-significant Bartlett test does not technically prevent parallel analysis.")
  }
  QV$factorability_bartlett <- data.frame(
    Chi_Square = round(bart_chisq, 3), df = bart_df, p_value = bart_p,
    N_used = n_bartlett, Matrix = bart_matrix_label,
    Interpretation = if (is.finite(bart_p) && bart_p < .05) {
      "Correlations differ from an identity matrix; interpret together with KMO/MSA and matrix diagnostics."
    } else if (is.finite(bart_p)) {
      "The test did not reject an identity correlation matrix; review factorability."
    } else {
      "Bartlett's test could not be calculated."
    }, stringsAsFactors = FALSE
  )

  # ---------------------------------------------------------------------------
  # 6. Eigenvalue comparison and high-correlation diagnostics
  # ---------------------------------------------------------------------------
  raw_eig <- safe_eigen(R_raw)
  pearson_eig <- if (!is.null(R_pearson)) safe_eigen(R_pearson) else rep(NA_real_, nrow(R_raw))
  smooth_eig <- if (!is.null(R_smooth)) safe_eigen(R_smooth) else rep(NA_real_, nrow(R_raw))
  QV$factorability_eigenvalues <- data.frame(
    Component = seq_len(nrow(R_raw)),
    Raw_Polychoric = round(raw_eig, 6),
    Pearson = round(pearson_eig, 6),
    Smoothed_Polychoric = round(smooth_eig, 6),
    stringsAsFactors = FALSE
  )

  pair_rows <- list(); k <- 0L
  for (i in seq_len(nrow(R_raw) - 1L)) {
    for (j in (i + 1L):ncol(R_raw)) {
      k <- k + 1L
      pair_rows[[k]] <- data.frame(
        Item_1 = item_names[i], Item_2 = item_names[j],
        Correlation = round(R_raw[i, j], 3), Absolute_Correlation = round(abs(R_raw[i, j]), 3),
        Review_ge_90 = abs(R_raw[i, j]) >= .90, Severe_ge_95 = abs(R_raw[i, j]) >= .95,
        stringsAsFactors = FALSE
      )
    }
  }
  all_pairs <- if (length(pair_rows)) do.call(rbind, pair_rows) else data.frame()
  high_pairs <- if (nrow(all_pairs)) all_pairs[all_pairs$Review_ge_90, , drop = FALSE] else data.frame()
  QV$factorability_high_pairs <- high_pairs

  diag_rows <- function(label, method, st) {
    data.frame(
      Matrix = label,
      Metric = c("Correlation method", "Minimum eigenvalue", "Maximum eigenvalue", "Negative eigenvalues", "Eigenvalues <= 1e-8", "Determinant", "Condition number"),
      Value = c(method, signif(st$min_eig, 6), signif(st$max_eig, 6), st$neg_n, st$nonpos_n, signif(st$determinant, 6), signif(st$condition, 6)),
      Interpretation = c(
        "Matrix role in the factorability audit.",
        "Values <=0 indicate non-positive-definiteness; small positive values indicate conditioning concerns.",
        "Largest eigenvalue; not used here to choose the number of factors.",
        "Negative eigenvalues indicate a non-positive-definite matrix.",
        "Near-zero eigenvalues can signal redundancy or numerical instability.",
        "Very small determinants can indicate near-singularity; interpret with eigenvalues and conditioning.",
        "Large values indicate numerical ill-conditioning; interpret contextually."
      ), stringsAsFactors = FALSE
    )
  }
  md <- diag_rows("Raw/primary", QV$item_cor_method, raw_stats)
  if (!is.null(R_pearson)) md <- rbind(md, diag_rows("Pearson robustness", "Pearson correlations from the same development participants", pearson_stats))
  if (!is.null(R_smooth)) md <- rbind(md, diag_rows("Smoothed polychoric", "psych::cor.smooth(raw polychoric); computational sensitivity/analysis matrix", smooth_stats))
  md <- rbind(md, data.frame(
    Matrix = "Raw/primary",
    Metric = c("Item pairs with |r| >= .90", "Item pairs with |r| >= .95"),
    Value = c(if (nrow(high_pairs)) sum(high_pairs$Review_ge_90) else 0L,
              if (nrow(high_pairs)) sum(high_pairs$Severe_ge_95) else 0L),
    Interpretation = c("Very high correlations can indicate redundancy/local dependence.",
                       "Extremely high pairs merit particular review before structural modelling."),
    stringsAsFactors = FALSE
  ))
  QV$factorability_matrix_diagnostics <- md

  # ---------------------------------------------------------------------------
  # 7. Choose the EFA matrix explicitly
  # ---------------------------------------------------------------------------
  # dev.315: a non-positive-definite primary matrix is not smoothed for EFA
  # (honest stop). An ill-conditioned but positive-definite matrix is used as is;
  # psych::cor.smooth leaves a positive-definite matrix unchanged anyway.
  QV$efa_npd_diagnosis <- NULL
  if (!raw_pd) {
    sample_items <- NULL
    if (pearson_available) {
      sample_items <- QV$item_analysis_sample[, scored_names, drop = FALSE]
      names(sample_items) <- item_names
    }
    npd <- qv315_npd_diagnosis(R_raw, sample_items)
    QV$efa_npd_diagnosis <- npd
    QV$efa_analysis_matrix <- NULL
    QV$efa_analysis_matrix_note <- "Not positive definite; EFA stopped (QVal does not smooth the matrix for EFA)."
    qv_log("CANNOT ANALYSE", "Factorability", "Non-positive-definite correlation matrix",
           npd$message, npd$action)
  } else {
    QV$efa_analysis_matrix <- R_raw
    QV$efa_analysis_matrix_note <- "Primary inter-item correlation matrix used for EFA."
  }

  # ---------------------------------------------------------------------------
  # 8. Overall decision before EFA
  # ---------------------------------------------------------------------------
  # dev.298: low/unavailable KMO is evidence for review, not a technical inability
  # to compute parallel analysis. Only the lack of an analysable matrix blocks.
  cannot <- is.null(QV$efa_analysis_matrix)
  review <- length(low_msa_items) > 0L ||
    (is.finite(decision_kmo) && decision_kmo < .60) ||
    (!is.finite(decision_kmo)) || (!is.finite(bart_p) || bart_p >= .05) ||
    nrow(high_pairs) > 0L || conditioning_problem

  low_factorability <- (!is.finite(decision_kmo) || decision_kmo < .50 ||
                        !is.finite(bart_p) || bart_p >= .05)
  decision <- if (cannot) {
    "CANNOT ANALYSE"
  } else if (low_factorability) {
    "LOW FACTORABILITY — EXPLORATORY ONLY"
  } else if (conditioning_problem) {
    "PROCEED WITH MATRIX-CONDITIONING REVIEW"
  } else if (review) {
    "PROCEED WITH REVIEW ITEMS"
  } else {
    "PROCEED"
  }
  QV$factorability_decision <- decision
  QV$factorability_blocking_reason <- if (cannot) {
    if (!is.null(QV$efa_npd_diagnosis)) QV$efa_npd_diagnosis$message
    else "A stable analysis matrix could not be created."
  } else NA_character_

  QV$factorability_summary <- data.frame(
    Metric = c(
      "Factorability decision", "Blocking reason", "Analysis sample", "Participants", "Included items",
      "Correlation matrix", "Decision KMO source", "Overall KMO", "Lowest item-level MSA", "Items with MSA < .50",
      "Raw polychoric positive definite", "Raw polychoric negative eigenvalues", "Raw polychoric KMO",
      "Pearson KMO", "Pearson lowest item-level MSA", "Pearson items with MSA < .50",
      "Smoothed polychoric KMO", "Smoothed polychoric lowest item-level MSA", "Smoothed polychoric items with MSA < .50",
      "Bartlett matrix", "Bartlett chi-square", "Bartlett df", "Bartlett p-value",
      "Minimum eigenvalue", "Determinant", "Condition number", "Pairs with |r| >= .90", "EFA matrix"
    ),
    Value = c(
      decision, QV$factorability_blocking_reason, QV$item_analysis_sample_label, nrow(QV$item_analysis_sample), nrow(R_raw),
      QV$item_cor_method, decision_kmo_source,
      if (is.finite(decision_kmo)) round(decision_kmo, 3) else NA,
      if (any(is.finite(decision_msa))) round(min(decision_msa, na.rm = TRUE), 3) else NA,
      length(low_msa_items), raw_pd, raw_stats$neg_n,
      if (is.finite(raw_kmo_value)) round(raw_kmo_value, 3) else NA,
      if (is.finite(pearson_kmo_value)) round(pearson_kmo_value, 3) else NA,
      if (any(is.finite(pearson_msa))) round(min(pearson_msa, na.rm = TRUE), 3) else NA,
      sum(is.finite(pearson_msa) & pearson_msa < .50),
      if (is.finite(smooth_kmo_value)) round(smooth_kmo_value, 3) else NA,
      if (any(is.finite(smooth_msa))) round(min(smooth_msa, na.rm = TRUE), 3) else NA,
      if (any(is.finite(smooth_msa))) sum(is.finite(smooth_msa) & smooth_msa < .50) else NA,
      bart_matrix_label, round(bart_chisq, 3), bart_df, bart_p,
      signif(raw_stats$min_eig, 6), signif(raw_stats$determinant, 6), signif(raw_stats$condition, 6),
      nrow(high_pairs), QV$efa_analysis_matrix_note
    ),
    Interpretation = c(
      "Program-level pre-EFA decision; scientific interpretation still requires review of the evidence.",
      "Populated only when EFA is blocked.",
      "Uses the development/EFA subset and preserves the CFA subset.",
      "Participants used for factorability diagnostics.",
      "Items included in the correlation matrix.",
      "Raw/primary matrix from Module 2; ordinal polychoric estimation is not silently smoothed.",
      "KMO source actually used for the stopping/review decision.",
      "Decision KMO. For conditioned ordinal matrices this is Pearson KMO, not smoothed-polychoric KMO.",
      "Lowest item-level MSA from the decision KMO source.",
      "No item is removed automatically on MSA alone.",
      "FALSE indicates a matrix-conditioning problem, not automatically lack of factorability.",
      "Negative eigenvalues quantify non-positive-definiteness of the raw ordinal matrix.",
      "Reported only when raw matrix is positive definite; otherwise not interpreted.",
      "Independent robustness diagnostic from the same participants/items.",
      "Pearson item-level sampling adequacy robustness diagnostic.",
      "Count of Pearson MSA values below .50.",
      "Sensitivity diagnostic only when explicit smoothing was required; never the sole stopping gate.",
      "Smoothed-polychoric MSA sensitivity diagnostic.",
      "Count of smoothed-polychoric MSA values below .50; can be distorted by near-singular inversion.",
      "Matrix used for Bartlett's test.",
      "Tests whether correlations differ from an identity matrix.",
      "Degrees of freedom for Bartlett's test.",
      "At large N, significance is expected easily; do not use Bartlett alone.",
      "Raw/primary matrix-conditioning diagnostic, not a factor-retention criterion.",
      "Raw/primary determinant; near-zero values indicate conditioning concerns.",
      "Raw/primary numerical conditioning diagnostic.",
      "Very high raw item associations may indicate redundancy/local dependence.",
      "Matrix that the next EFA module will actually use; any conditioning is stated explicitly."
    ), stringsAsFactors = FALSE
  )

  qv_set_module("Factorability",
                if (decision == "CANNOT ANALYSE") "CANNOT ANALYSE" else "COMPLETED",
                "Raw/primary, Pearson robustness and (when needed) explicitly smoothed matrix diagnostics calculated.",
                paste0("decision=", decision, "; decision_KMO=", ifelse(is.finite(decision_kmo), sprintf("%.3f", decision_kmo), "NA"),
                       "; source=", decision_kmo_source))

  decision != "CANNOT ANALYSE"
}
