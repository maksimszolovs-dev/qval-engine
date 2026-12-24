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

# QVal Desktop dev.355 overlay (sourced after canonical 18_cfa.R and 18C_esem.R).
# Keeps the checksummed canonical v1.14.1 program untouched.
#  1) NEW Independent CFA: ESEM is run routinely as a diagnostic (it was
#     skipped because the EFA cross-loading flag is not carried into the
#     CFA stage and because it required a MODEL REQUIRES REVIEW decision).
#  2) Residual-covariance review: with categorical indicators (WLSMV) the
#     lavaan standardized EPC can have the wrong sign and size. For flagged
#     pairs QVal re-estimates the model with that one residual covariance
#     freed and reports the estimated residual correlation instead.
#  3) qv355_cross_loading_review(): one table per item x other factor with
#     the CFA modification index and the ESEM loading on that factor.
# Texts are ASCII only.

if (exists("qv_esem_eligibility", mode = "function") && is.null(attr(qv_esem_eligibility, "qv355"))) {
  qv355_canonical_esem_eligibility <- qv_esem_eligibility
  qv_esem_eligibility <- function() {
    elig <- qv355_canonical_esem_eligibility()
    if (!identical(elig$status, "NOT INDICATED")) return(elig)
    if (qv_is_revised_posthoc() || !qv_is_new_questionnaire()) return(elig)
    if (is.null(QV$efa_primary_loadings) || !nrow(QV$efa_primary_loadings))
      return(list(ok = FALSE, status = "NOT AVAILABLE", reason = "Primary EFA factor assignments are unavailable."))
    retained <- as.character(QV$cfa_retained_items)
    if (length(retained) < 6L) return(list(ok = FALSE, status = "NOT AVAILABLE", reason = "Too few retained indicators for the ESEM sensitivity model (at least 6 are needed)."))
    if (qv_has_continuous_and_categorical(retained))
      return(list(ok = FALSE, status = "NOT SUPPORTED", reason = "ESEM with mixed continuous and ordinal items is not available."))
    k <- suppressWarnings(as.integer(QV$efa_primary_n))
    if (!is.finite(k) || k < 2L) k <- suppressWarnings(as.integer(QV$efa_parallel_n))
    if (!is.finite(k) || k < 2L) return(list(ok = FALSE, status = "NOT AVAILABLE", reason = "ESEM needs at least two factors."))
    list(ok = TRUE, status = "ROUTINE DIAGNOSTIC",
         reason = paste0("QVal runs a target-rotated ", k, "-factor ESEM after every Independent CFA as a diagnostic. It never changes the CFA model."))
  }
  attr(qv_esem_eligibility, "qv355") <- TRUE
}

qv355_is_categorical <- function(fit) {
  isTRUE(tryCatch(lavaan::lavInspect(fit, "categorical"), error = function(e) FALSE))
}

# Re-estimate the model with one extra parameter and return its std.all value.
qv355_freed_estimate <- function(fit, lhs, op, rhs) {
  if (is.null(fit) || !inherits(fit, "lavaan")) return(NA_real_)
  # Refit from the stored data and options (the original call may reference
  # objects that no longer exist, so update() is not used).
  f1 <- tryCatch(suppressWarnings({
    pt <- lavaan::parTable(fit)
    pt <- lavaan::lav_partable_add(pt, add = list(lhs = lhs, op = op, rhs = rhs, user = 1L,
                                                  free = max(pt$free) + 1L, ustart = NA_real_))
    pt$est <- NULL; pt$se <- NULL; pt$start <- NULL
    lavaan::lavaan(model = pt, slotOptions = utils::modifyList(fit@Options, list(se = "none", test = "none")),
                   slotData = fit@Data, slotSampleStats = fit@SampleStats)
  }), error = function(e) NULL)
  if (is.null(f1) || !isTRUE(tryCatch(lavaan::lavInspect(f1, "converged"), error = function(e) FALSE))) return(NA_real_)
  ss <- tryCatch(lavaan::standardizedSolution(f1, type = "std.all", se = FALSE, zstat = FALSE, pvalue = FALSE, ci = FALSE), error = function(e) NULL)
  if (is.null(ss) || !nrow(ss)) return(NA_real_)
  j <- which(ss$op == op & ((ss$lhs == lhs & ss$rhs == rhs) | (op == "~~" & ss$lhs == rhs & ss$rhs == lhs)))
  if (!length(j)) return(NA_real_)
  as.numeric(ss$est.std[j[1]])
}

if (exists("qv_cfa_local_residual_review", mode = "function") && is.null(attr(qv_cfa_local_residual_review, "qv355"))) {
  qv355_canonical_local_residual_review <- qv_cfa_local_residual_review
  qv_cfa_local_residual_review <- function(mi, residual_long, item_domain, fit = QV$cfa_fit) {
    res <- qv355_canonical_local_residual_review(mi, residual_long, item_domain)
    out <- res$all
    if (!is.data.frame(out) || !nrow(out)) return(res)
    categorical <- !is.null(fit) && inherits(fit, "lavaan") && qv355_is_categorical(fit)
    out$Freed_Residual_r <- NA_real_
    out$Size_Basis <- if (categorical) "FREED_RESIDUAL_R" else "STANDARDIZED_EPC"
    if (categorical) {
      # Standardized EPC is not reliable for ordinal indicators; it is not shown.
      cand <- which(is.finite(out$MI) & out$MI >= 10)
      cand <- cand[order(-out$MI[cand])]
      cand <- head(cand, 12L)
      for (i in cand) out$Freed_Residual_r[i] <- round(qv355_freed_estimate(fit, out$Item_1[i], "~~", out$Item_2[i]), 3)
      size_ok <- is.finite(out$Freed_Residual_r) & abs(out$Freed_Residual_r) >= .10
      resid_ok <- is.finite(out$Standardized_Residual_r) & abs(out$Standardized_Residual_r) >= .10
      review <- is.finite(out$MI) & out$MI >= 10 & (size_ok | resid_ok)
      out$Status <- ifelse(review, "REVIEW \u2014 consider residual covariance", "TECHNICAL DIAGNOSTIC ONLY")
      out <- out[order(ifelse(review, 0, 1), -out$MI), , drop = FALSE]
    }
    rownames(out) <- NULL
    list(all = out, review = out[out$Status == "REVIEW \u2014 consider residual covariance", , drop = FALSE])
  }
  attr(qv_cfa_local_residual_review, "qv355") <- TRUE
}

# Item x other-factor review table for Guided Table E1.
# cfa_loadings: data.frame(Factor, Item, Standardized_Loading) of the active CFA.
# mi: QV$cfa_modification_indices (lhs, op, rhs, mi, sepc.all).
# esem_fit / target_info: from the ESEM run (may be NULL).
qv355_cross_loading_review <- function(cfa_fit, cfa_loadings, mi, esem_fit = NULL, target_info = NULL) {
  if (!is.data.frame(cfa_loadings) || !nrow(cfa_loadings)) return(data.frame())
  cl <- cfa_loadings[, intersect(c("Factor", "Item", "Standardized_Loading"), names(cfa_loadings)), drop = FALSE]
  cl$Factor <- as.character(cl$Factor); cl$Item <- as.character(cl$Item)
  items <- unique(cl$Item); factors <- unique(cl$Factor)
  if (length(factors) < 2L) return(data.frame())
  primary <- setNames(cl$Factor[match(items, cl$Item)], items)
  categorical <- !is.null(cfa_fit) && inherits(cfa_fit, "lavaan") && qv355_is_categorical(cfa_fit)
  # ESEM loadings mapped to CFA factor labels via the items' primary factors.
  esem_mat <- NULL
  key_map <- setNames(factors, factors)
  if (!is.null(esem_fit) && inherits(esem_fit, "lavaan") && !is.null(target_info)) {
    ss <- tryCatch(lavaan::standardizedSolution(esem_fit, type = "std.all", se = FALSE, zstat = FALSE, pvalue = FALSE, ci = FALSE), error = function(e) NULL)
    if (!is.null(ss) && nrow(ss)) {
      z <- ss[ss$op == "=~", c("lhs", "rhs", "est.std"), drop = FALSE]
      tgt_items <- rownames(target_info$target)
      pnum <- target_info$primary_number
      map <- character()
      for (j in seq_len(ncol(target_info$target))) {
        its <- tgt_items[is.finite(pnum) & pnum == j]
        labs <- unique(primary[its[its %in% names(primary)]])
        if (length(labs) == 1L) {
          map[paste0("Factor_", j)] <- labs
          lab_j <- if (!is.null(target_info$factor_labels) && length(target_info$factor_labels) >= j) as.character(target_info$factor_labels[j]) else labs
          key_map[labs] <- lab_j
        }
      }
      if (length(map)) {
        z <- z[z$lhs %in% names(map) & z$rhs %in% items, , drop = FALSE]
        esem_mat <- data.frame(Item = z$rhs, Factor = unname(map[z$lhs]), Loading = as.numeric(z$est.std), stringsAsFactors = FALSE)
      }
    }
  }
  mim <- if (is.data.frame(mi) && nrow(mi)) mi[mi$op == "=~", , drop = FALSE] else data.frame()
  rows <- list()
  for (it in items) for (f in setdiff(factors, primary[[it]])) {
    m <- if (nrow(mim)) mim[as.character(mim$lhs) == f & as.character(mim$rhs) == it, , drop = FALSE] else data.frame()
    mival <- if (nrow(m)) suppressWarnings(as.numeric(m$mi[1])) else NA_real_
    sepc <- if (nrow(m)) suppressWarnings(as.numeric(m$sepc.all[1])) else NA_real_
    el <- if (!is.null(esem_mat)) esem_mat$Loading[esem_mat$Item == it & esem_mat$Factor == f] else numeric()
    ep <- if (!is.null(esem_mat)) esem_mat$Loading[esem_mat$Item == it & esem_mat$Factor == primary[[it]]] else numeric()
    rows[[length(rows) + 1L]] <- data.frame(
      Item = it, Primary_Factor = primary[[it]],
      CFA_Loading = round(as.numeric(cl$Standardized_Loading[cl$Item == it & cl$Factor == primary[[it]]][1]), 3),
      Other_Factor = f, Primary_Factor_Key = unname(key_map[primary[[it]]]), Other_Factor_Key = unname(key_map[f]), CFA_MI = round(mival, 3),
      CFA_Std_EPC = if (categorical) NA_real_ else round(sepc, 3),
      ESEM_Primary_Loading = if (length(ep)) round(ep[1], 3) else NA_real_,
      ESEM_Other_Loading = if (length(el)) round(el[1], 3) else NA_real_,
      stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, rows)
  out$MI_Signal <- is.finite(out$CFA_MI) & out$CFA_MI >= 10
  out$ESEM_Signal <- is.finite(out$ESEM_Other_Loading) & abs(out$ESEM_Other_Loading) >= .30
  out$Reassignment_Signal <- out$ESEM_Signal & is.finite(out$ESEM_Primary_Loading) & abs(out$ESEM_Other_Loading) > abs(out$ESEM_Primary_Loading)
  out$Size_Basis <- if (categorical) "ESEM" else "ESEM_OR_STD_EPC"
  out <- out[out$MI_Signal | out$ESEM_Signal, , drop = FALSE]
  if (!nrow(out)) return(out)
  out <- out[order(-ifelse(is.finite(out$CFA_MI), out$CFA_MI, -1)), , drop = FALSE]
  rownames(out) <- NULL
  out
}
