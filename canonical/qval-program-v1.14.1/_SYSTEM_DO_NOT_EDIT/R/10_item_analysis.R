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
# QuestionnaireValidator - Module 2: Item Analysis
# ==============================================================================
# Primary principle:
#   If an independent EFA/development subset is available, item diagnostics that
#   may influence item reduction are calculated in that subset only. The CFA
#   subset is left untouched for later confirmatory validation.
# ==============================================================================

qv_skewness <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 3L) return(NA_real_)
  s <- stats::sd(x)
  if (!is.finite(s) || s == 0) return(NA_real_)
  z <- (x - mean(x)) / s
  n / ((n - 1) * (n - 2)) * sum(z^3)
}

qv_excess_kurtosis <- function(x) {
  x <- x[is.finite(x)]
  n <- length(x)
  if (n < 4L) return(NA_real_)
  s <- stats::sd(x)
  if (!is.finite(s) || s == 0) return(NA_real_)
  z <- (x - mean(x)) / s
  term1 <- (n * (n + 1)) / ((n - 1) * (n - 2) * (n - 3)) * sum(z^4)
  term2 <- 3 * (n - 1)^2 / ((n - 2) * (n - 3))
  term1 - term2
}

qv_safe_cor <- function(x, y, method = "pearson") {
  ok <- stats::complete.cases(x, y)
  if (sum(ok) < 3L) return(NA_real_)
  if (stats::sd(x[ok]) == 0 || stats::sd(y[ok]) == 0) return(NA_real_)
  suppressWarnings(stats::cor(x[ok], y[ok], method = method))
}

qv_choose_item_analysis_sample <- function() {
  dat <- QV$main_scored
  sample_var <- qv_get_setting("Analysis_Sample_Variable", NA_character_)
  efa_label <- qv_get_setting("EFA_Label", "EFA")

  if (!is.na(sample_var) && sample_var %in% names(dat)) {
    use <- !is.na(dat[[sample_var]]) & as.character(dat[[sample_var]]) == efa_label
    n_efa <- sum(use)
    QV$prespecified_efa_n <- as.integer(n_efa)
    if (n_efa >= 50L) {
      is_auto <- identical(toupper(qv_value(QV$structural_sample_source)), "AUTO_SPLIT")
      QV$item_analysis_sample_label <- if (is_auto) {
        paste0("AUTO_SPLIT development/EFA subset (n = ", n_efa, ")")
      } else {
        paste0("Prespecified development/EFA subset: ", efa_label)
      }
      QV$development_used_full_main <- FALSE
      QV$development_sample_reason <- if (is_auto) {
        paste0("AUTO_SPLIT development/EFA subset met the program feasibility floor and was isolated before exploratory analysis (n=", n_efa, ").")
      } else {
        "Prespecified EFA/development subset met the program feasibility floor."
      }
      return(dat[use, , drop = FALSE])
    }
    if (n_efa > 0L) {
      is_auto <- identical(toupper(qv_value(QV$structural_sample_source)), "AUTO_SPLIT")
      src <- if (is_auto) "AUTO_SPLIT EFA subset" else "prespecified EFA subset"
      QV$item_analysis_sample_label <- paste0("Full main sample used for exploratory development because ", src, " was below the program feasibility floor (", efa_label, " n = ", n_efa, "; minimum = 50)")
      QV$development_used_full_main <- TRUE
      QV$development_sample_reason <- paste0(src, " was available (n=", n_efa, ") but was below the program feasibility floor of 50; the full main sample was therefore used for exploratory development only.")
      return(dat)
    }
  }

  QV$item_analysis_sample_label <- "Full main sample (no usable independent EFA subset was available)"
  QV$development_used_full_main <- TRUE
  QV$development_sample_reason <- "No usable prespecified EFA/development subset was available; the full main sample was used for exploratory development."
  dat
}

qv_polychoric_or_fallback <- function(item_df) {
  # psych::polychoric prints a misleading console message when it internally drops
  # a zero-variance item. QuestionnaireValidator must never give the impression
  # that it deleted an item automatically. Detect constants first, estimate the
  # matrix only for variable items, then re-expand with NA rows/columns so the
  # later factorability gate can stop transparently.
  variable <- vapply(item_df, function(x) {
    z <- unique(x[is.finite(x)])
    length(z) >= 2L
  }, logical(1))
  constant_items <- names(item_df)[!variable]

  if (length(constant_items)) {
    qv_log(
      "CANNOT ANALYSE", "Item analysis", "Zero-variance items",
      paste0("Zero-variance item(s) detected: ", paste(constant_items, collapse = ", "), ". They were not deleted from the questionnaire or source data."),
      "Correlation/factor models cannot include a zero-variance item. Review the item/coding before EFA/CFA."
    )
  }

  make_full <- function(rho_small, method) {
    full <- matrix(NA_real_, nrow = ncol(item_df), ncol = ncol(item_df),
                   dimnames = list(names(item_df), names(item_df)))
    diag(full) <- 1
    if (sum(variable) >= 2L && !is.null(rho_small)) {
      full[variable, variable] <- rho_small
      diag(full)[variable] <- 1
    }
    list(matrix = full, method = method, constant_items = constant_items)
  }

  if (sum(variable) < 2L) {
    return(make_full(NULL, "Correlation matrix unavailable because fewer than two variable items remained"))
  }

  x <- item_df[, variable, drop = FALSE]
  # Keep the original R failure reason: a generic cannot-analyse message
  # makes it impossible to distinguish a numerical issue from a coding error.
  rho_failure <- NULL
  qv_log('PASS','Item analysis','Polychoric correlation method specification',
         paste0('psych::polychoric; missing=pairwise; global thresholds=TRUE; correction=0.5; smoothing=FALSE; items=',ncol(x),
                '; complete participant rows=',sum(stats::complete.cases(x)),
                '; item valid N range=',paste(range(colSums(!is.na(x))),collapse=' to ')),
         'No automatic Pearson/Spearman substitution is permitted.')
  rho <- tryCatch(
    qv_efa_shared_cor(x,rep('ordinal',ncol(x)),method='polychoric',missing='pairwise')$matrix,
    error=function(e) {rho_failure <<- conditionMessage(e); NULL}
  )

  if (!is.null(rho) && is.matrix(rho) && nrow(rho) == ncol(x) && all(is.finite(diag(rho)))) {
    all_binary <- all(vapply(x, function(v) {
      z <- sort(unique(v[is.finite(v)]))
      length(z) <= 2L
    }, logical(1)))
    method <- if (length(constant_items)) {
      if (all_binary) "Tetrachoric-equivalent binary correlations for nonconstant items (psych::polychoric; continuity correction = 0.5; smoothing = FALSE); zero-variance items retained as unavailable correlations" else "Raw polychoric for nonconstant items (psych::polychoric; continuity correction = 0.5; smoothing = FALSE); zero-variance items retained as unavailable correlations"
    } else {
      if (all_binary) "Tetrachoric-equivalent binary correlations (psych::polychoric; continuity correction = 0.5; smoothing = FALSE)" else "Raw polychoric (psych::polychoric; continuity correction = 0.5; smoothing = FALSE)"
    }
    return(make_full(rho, method))
  }

  qv_log(
    "CANNOT ANALYSE", "Item analysis", "Polychoric correlation estimation",
    paste0("Polychoric correlations could not be reliably estimated for all selected categorical items. No fallback was substituted.",
           if(!is.null(rho_failure)) paste0(" Technical cause: ",rho_failure) else
           " Technical cause: correlation matrix missing or invalid; inspect matrix entries."),
    "Review sparse categories and missingness; the chosen EFA matrix must be scientifically interpretable."
  )
  make_full(NULL, "Polychoric estimation unavailable; no automatic Spearman fallback")
}

qv_run_item_analysis <- function() {
  if (is.null(QV$main_scored) || nrow(QV$main_scored) == 0L ||
      is.null(QV$items) || nrow(QV$items) == 0L) {
    qv_log("CANNOT ANALYSE", "Item analysis", "Module 2 prerequisites",
           "Item analysis could not start because scored participant/item data are unavailable.",
           "Complete input validation and Module 1 first.")
    return(FALSE)
  }

  dat <- qv_choose_item_analysis_sample()
  QV$item_analysis_sample <- dat

  included <- QV$items[QV$items$Include == "YES" & !is.na(QV$items$Item), , drop = FALSE]
  item_names <- included$Item
  included$Domain_Analysis <- as.character(included$Domain)
  included$Domain_Analysis[is.na(included$Domain_Analysis) | trimws(included$Domain_Analysis) == ""] <- "Unspecified"
  scored_names <- paste0(item_names, "__SCORED")
  missing_scored <- setdiff(scored_names, names(dat))
  if (length(missing_scored) > 0L) {
    qv_log("CANNOT ANALYSE", "Item analysis", "Scored item columns",
           "One or more scored item columns created in Module 1 are unavailable.",
           "Re-run the complete validator from the beginning.", paste(missing_scored, collapse = ", "))
    return(FALSE)
  }

  item_df <- as.data.frame(dat[, scored_names, drop = FALSE])
  names(item_df) <- item_names
  item_df[] <- lapply(item_df, qv_safe_numeric)

  min_completion <- qv_num(qv_get_setting("Minimum_Item_Completion", "0.80"))
  if (is.na(min_completion) || min_completion <= 0 || min_completion > 1) min_completion <- 0.80

  # ---------------------------------------------------------------------------
  # 1. Item descriptives + provisional-domain corrected item-rest correlations
  # ---------------------------------------------------------------------------
  stat_rows <- vector("list", length(item_names))

  for (i in seq_along(item_names)) {
    item <- item_names[i]
    meta <- included[included$Item == item, , drop = FALSE][1, ]
    x <- item_df[[item]]
    valid <- x[!is.na(x)]
    domain <- included$Domain_Analysis[included$Item == item][1]
    domain_items <- included$Item[included$Domain_Analysis == domain]
    rest_items <- setdiff(domain_items, item)
    citc_scope <- "Provisional domain"
    if (domain == "Unspecified" || length(rest_items) < 1L) {
      rest_items <- setdiff(item_names, item)
      citc_scope <- "Total-item-rest fallback"
    }

    rest_score <- rep(NA_real_, nrow(item_df))
    if (length(rest_items) >= 1L) {
      rest_mat <- as.matrix(item_df[, rest_items, drop = FALSE])
      storage.mode(rest_mat) <- "numeric"
      rest_n <- rowSums(!is.na(rest_mat))
      need_n <- max(1L, ceiling(min_completion * length(rest_items)))
      rest_score[rest_n >= need_n] <- rowMeans(rest_mat[rest_n >= need_n, , drop = FALSE], na.rm = TRUE)
    }

    citc <- qv_safe_cor(x, rest_score, method = "pearson")
    citc_s <- qv_safe_cor(x, rest_score, method = "spearman")

    # Module 2 descriptives are calculated in the development/item-analysis sample.
    miss_pct <- 100 * mean(is.na(x))
    n_valid_x <- sum(!is.na(x))
    floor_pct <- if (n_valid_x > 0L) 100 * sum(x == meta$Min_Value_num, na.rm = TRUE) / n_valid_x else NA_real_
    ceiling_pct <- if (n_valid_x > 0L) 100 * sum(x == meta$Max_Value_num, na.rm = TRUE) / n_valid_x else NA_real_

    q25 <- if (length(valid)) stats::quantile(valid, .25, names = FALSE, type = 2) else NA_real_
    q75 <- if (length(valid)) stats::quantile(valid, .75, names = FALSE, type = 2) else NA_real_

    stat_rows[[i]] <- data.frame(
      Item = item,
      Domain = domain,
      Response_Type = as.character(meta$Response_Type),
      Reverse = as.character(meta$Reverse),
      N_Valid = sum(!is.na(x)),
      N_Missing = sum(is.na(x)),
      Missing_Percent = round(miss_pct, 2),
      Mean_Scored = if (length(valid)) round(mean(valid), 3) else NA_real_,
      SD_Scored = if (length(valid) >= 2L) round(stats::sd(valid), 3) else NA_real_,
      Median_Scored = if (length(valid)) round(stats::median(valid), 3) else NA_real_,
      Q1 = round(q25, 3),
      Q3 = round(q75, 3),
      IQR = if (length(valid)) round(stats::IQR(valid, type = 2), 3) else NA_real_,
      Min_Observed = if (length(valid)) min(valid) else NA_real_,
      Max_Observed = if (length(valid)) max(valid) else NA_real_,
      Skewness = round(qv_skewness(valid), 3),
      Excess_Kurtosis = round(qv_excess_kurtosis(valid), 3),
      Floor_Percent = round(floor_pct, 2),
      Ceiling_Percent = round(ceiling_pct, 2),
      CITC_Scope = citc_scope,
      Provisional_Domain_CITC = round(citc, 3),
      Provisional_Domain_ItemRest_Spearman = round(citc_s, 3),
      CITC_Review_lt_30 = !is.na(citc) && citc < .30,
      stringsAsFactors = FALSE
    )
  }

  item_stats <- do.call(rbind, stat_rows)

  # ---------------------------------------------------------------------------
  # 2. Inter-item association matrix: polychoric for ordinal/binary instruments
  # ---------------------------------------------------------------------------
  ordinal_only <- all(toupper(as.character(included$Response_Type)) %in% c("ORDINAL", "BINARY"))
  if (ordinal_only) {
    cor_obj <- qv_polychoric_or_fallback(item_df)
    cor_mat <- cor_obj$matrix
    cor_method <- cor_obj$method
    QV$item_analysis_zero_variance_items <- cor_obj$constant_items
  } else {
    if (any(toupper(as.character(included$Response_Type)) == 'CONTINUOUS') &&
        any(toupper(as.character(included$Response_Type)) %in% c('ORDINAL','BINARY'))) {
      types <- tolower(as.character(included$Response_Type))
      cor_result <- tryCatch(qv_efa_shared_cor(item_df,types,method='mixed',missing='pairwise'),
                              error=function(e) e)
      if (inherits(cor_result,'error')) {
        qv_log('CANNOT ANALYSE','Item analysis','Mixed-correlation matrix',
               conditionMessage(cor_result),
               'Mixed latent-response correlations could not be estimated. Check category sparsity and missingness. No Pearson substitution was applied.')
        return(FALSE)
      }
      cor_mat <- cor_result$matrix
      cor_method <- paste0('Mixed latent-response correlations (psych::mixedCor; pairwise; no smoothing): ',cor_result$note)
    } else {
      cor_mat <- suppressWarnings(stats::cor(item_df, use = 'pairwise.complete.obs', method = 'pearson'))
      cor_method <- 'Pearson (continuous indicators; pairwise.complete.obs)'
    }
  }
  diag(cor_mat) <- 1
  colnames(cor_mat) <- rownames(cor_mat) <- item_names
  QV$item_cor_matrix <- cor_mat
  QV$item_cor_method <- cor_method

  # Long form and pair table.
  long_rows <- list()
  pair_rows <- list()
  k <- 0L
  p <- 0L
  for (i in seq_along(item_names)) {
    for (j in seq_along(item_names)) {
      k <- k + 1L
      long_rows[[k]] <- data.frame(
        Item_1 = item_names[i], Item_2 = item_names[j],
        Correlation = round(cor_mat[i, j], 3),
        Same_Domain = included$Domain_Analysis[i] == included$Domain_Analysis[j],
        stringsAsFactors = FALSE
      )
      if (j > i) {
        p <- p + 1L
        pair_rows[[p]] <- data.frame(
          Item_1 = item_names[i], Domain_1 = included$Domain_Analysis[i],
          Item_2 = item_names[j], Domain_2 = included$Domain_Analysis[j],
          Correlation = round(cor_mat[i, j], 3),
          Absolute_Correlation = round(abs(cor_mat[i, j]), 3),
          Same_Domain = included$Domain_Analysis[i] == included$Domain_Analysis[j],
          Redundancy_Review_ge_80 = is.finite(cor_mat[i, j]) && abs(cor_mat[i, j]) >= .80,
          Negative_Association_Review_lt_minus20 = is.finite(cor_mat[i, j]) && cor_mat[i, j] < -.20,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  QV$item_cor_long <- do.call(rbind, long_rows)
  pairs <- do.call(rbind, pair_rows)
  QV$redundant_pairs <- pairs[pairs$Redundancy_Review_ge_80 | pairs$Negative_Association_Review_lt_minus20, , drop = FALSE]

  # ---------------------------------------------------------------------------
  # 3. Item-level correlation diagnostics and recommendation engine
  # ---------------------------------------------------------------------------
  rec_rows <- vector("list", length(item_names))
  for (i in seq_along(item_names)) {
    item <- item_names[i]
    own_domain <- included$Domain_Analysis[i]
    rvec <- cor_mat[i, ]
    rvec[i] <- NA_real_
    absvec <- abs(rvec)

    max_idx <- if (all(is.na(absvec))) NA_integer_ else which.max(absvec)
    max_r <- if (!is.na(max_idx)) rvec[max_idx] else NA_real_
    max_item <- if (!is.na(max_idx)) item_names[max_idx] else NA_character_

    same <- included$Domain_Analysis == own_domain
    same[i] <- FALSE
    cross <- !same
    cross[i] <- FALSE

    within_vals <- abs(rvec[same])
    cross_vals <- abs(rvec[cross])
    max_within <- if (any(is.finite(within_vals))) max(within_vals, na.rm = TRUE) else NA_real_
    max_cross <- if (any(is.finite(cross_vals))) max(cross_vals, na.rm = TRUE) else NA_real_
    max_cross_item <- NA_character_
    if (any(is.finite(cross_vals))) {
      idxs <- which(cross)
      idx2 <- idxs[which.max(abs(rvec[idxs]))]
      max_cross_item <- item_names[idx2]
    }

    row <- item_stats[item_stats$Item == item, , drop = FALSE][1, ]
    dq_global <- QV$item_quality[QV$item_quality$Item == item, , drop = FALSE]
    global_missing <- if (nrow(dq_global)) dq_global$Missing_Percent[1] else row$Missing_Percent
    global_floor <- if (nrow(dq_global)) dq_global$Floor_Percent[1] else row$Floor_Percent
    global_ceiling <- if (nrow(dq_global)) dq_global$Ceiling_Percent[1] else row$Ceiling_Percent
    sparse_category <- FALSE
    if (!is.null(QV$response_distributions) && nrow(QV$response_distributions) > 0L &&
        "Sparse_Category_lt3pct" %in% names(QV$response_distributions)) {
      sparse_category <- any(QV$response_distributions$Item == item &
                               QV$response_distributions$Sparse_Category_lt3pct, na.rm = TRUE)
    }

    flags <- character()
    response_type <- toupper(as.character(included$Response_Type[i]))
    is_binary_item <- identical(response_type, "BINARY")
    if (!is.na(global_missing) && global_missing > 10) flags <- c(flags, "elevated missingness in full-sample data quality")
    if (is_binary_item) {
      min_endpoint <- suppressWarnings(min(c(global_floor, global_ceiling), na.rm = TRUE))
      if (is.finite(min_endpoint) && min_endpoint < 5) {
        flags <- c(flags, "extreme binary endorsement prevalence (<5% at one endpoint)")
      } else if (is.finite(min_endpoint) && min_endpoint < 10) {
        flags <- c(flags, "imbalanced binary endorsement prevalence (5-<10% at one endpoint)")
      }
    } else {
      if (!is.na(global_floor) && global_floor > 15) flags <- c(flags, "floor effect in full-sample data quality")
      if (!is.na(global_ceiling) && global_ceiling > 15) flags <- c(flags, "ceiling effect in full-sample data quality")
    }
    if (isTRUE(sparse_category)) flags <- c(flags, "sparse response category in full-sample data quality")
    if (!is.na(row$Provisional_Domain_CITC) && row$Provisional_Domain_CITC < .30) flags <- c(flags, "weak provisional-domain CITC")
    if (!is.na(max_r) && abs(max_r) >= .80) flags <- c(flags, paste0("possible redundancy with ", max_item))
    if (any(is.finite(rvec)) && min(rvec, na.rm = TRUE) < -.20) flags <- c(flags, "unexpected negative item association")

    # This is only an EFA review cue, never a diagnosis of cross-loading.
    # Flag only when the strongest cross-domain association is substantial AND
    # at least as strong as the item's strongest within-domain association.
    # This avoids symmetrically flagging a well-behaved item merely because a
    # problematic item from another domain correlates with it.
    cross_domain_review <- !is.na(max_cross) && max_cross >= .40 &&
      (is.na(max_within) || max_cross >= max_within)
    if (cross_domain_review) flags <- c(flags, paste0("cross-domain association; inspect in EFA (", max_cross_item, ")"))

    priority <- if (!is.na(row$Provisional_Domain_CITC) && row$Provisional_Domain_CITC < .30) {
      "STRONG REVIEW"
    } else if (length(flags) > 0L) {
      "REVIEW"
    } else {
      "NO MAJOR ITEM-ANALYSIS FLAG"
    }

    rec_rows[[i]] <- data.frame(
      Item = item,
      Domain = own_domain,
      Full_Sample_Missing_Percent = round(global_missing, 2),
      Response_Type = response_type,
      Full_Sample_Floor_Percent = round(global_floor, 2),
      Full_Sample_Ceiling_Percent = round(global_ceiling, 2),
      Binary_Min_Endpoint_Percent = if (is_binary_item) round(min(c(global_floor, global_ceiling), na.rm = TRUE), 2) else NA_real_,
      Sparse_Response_Category = sparse_category,
      Provisional_Domain_CITC = row$Provisional_Domain_CITC,
      Max_Absolute_InterItem_r = if (!is.na(max_r)) round(abs(max_r), 3) else NA_real_,
      Strongest_Associated_Item = max_item,
      Max_Within_Domain_Absolute_r = round(max_within, 3),
      Max_Cross_Domain_Absolute_r = round(max_cross, 3),
      Strongest_Cross_Domain_Item = max_cross_item,
      Cross_Domain_Review = cross_domain_review,
      Recommendation = priority,
      Reasons = if (length(flags)) paste(unique(flags), collapse = "; ") else "No major review trigger in Module 2.",
      stringsAsFactors = FALSE
    )
  }
  recs <- do.call(rbind, rec_rows)

  # Add correlation summaries to item stats for a single publication/teaching table.
  item_stats$Max_Absolute_InterItem_r <- recs$Max_Absolute_InterItem_r
  item_stats$Strongest_Associated_Item <- recs$Strongest_Associated_Item
  item_stats$Recommendation <- recs$Recommendation
  item_stats$Recommendation_Reasons <- recs$Reasons

  QV$item_statistics <- item_stats
  QV$item_recommendations <- recs

  # ---------------------------------------------------------------------------
  # 4. Module summary
  # ---------------------------------------------------------------------------
  weak_n <- sum(item_stats$CITC_Review_lt_30, na.rm = TRUE)
  redundancy_n <- sum(pairs$Redundancy_Review_ge_80, na.rm = TRUE)
  negative_n <- sum(pairs$Negative_Association_Review_lt_minus20, na.rm = TRUE)
  cross_n <- sum(recs$Cross_Domain_Review, na.rm = TRUE)
  review_items <- sum(recs$Recommendation != "NO MAJOR ITEM-ANALYSIS FLAG", na.rm = TRUE)

  QV$item_analysis_summary <- data.frame(
    Metric = c(
      "Analysis sample",
      "Participants in item-analysis sample",
      "Included items",
      "Inter-item correlation method",
      "Items with provisional-domain CITC < .30",
      "Item pairs with |r| >= .80",
      "Item pairs with r < -.20 after scoring",
      "Items flagged for cross-domain review in EFA",
      "Items with any Module 2 review recommendation"
    ),
    Value = c(
      QV$item_analysis_sample_label,
      nrow(dat),
      length(item_names),
      cor_method,
      weak_n,
      redundancy_n,
      negative_n,
      cross_n,
      review_items
    ),
    Interpretation = c(
      "Development diagnostics use the EFA subset when available so the CFA subset remains independent.",
      "Rows used for Module 2.",
      "Items marked Include = YES.",
      "Ordinal items use polychoric correlations when estimation is feasible.",
      "CITC < .30 is a common review heuristic, not an automatic deletion rule.",
      "Very high inter-item association may indicate local redundancy.",
      "Negative associations after scoring may indicate coding/content problems and require review.",
      "This is only a correlation-pattern cue; cross-loading is evaluated in EFA.",
      "Recommendations combine multiple review signals; scientific decisions remain with the researcher."
    ),
    stringsAsFactors = FALSE
  )

  qv_set_module("Item analysis", "COMPLETED",
                "Descriptive item diagnostics, provisional-domain CITC and inter-item associations calculated.",
                paste0("n=", nrow(dat), "; items=", length(item_names), "; method=", cor_method))
  TRUE
}
