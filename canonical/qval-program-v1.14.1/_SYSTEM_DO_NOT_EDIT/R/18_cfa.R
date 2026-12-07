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
# QuestionnaireValidator - Module 6: Independent Confirmatory Factor Analysis
# ==============================================================================
# Primary principle:
#   CFA uses the independent CFA subset for the first time. The primary model is
#   generated from the preferred development/refined-EFA scenario and the
#   provisional content-domain map. No MI-driven parameter is added automatically.
# ============================================================================== 

qv_cfa_safe_name <- function(x) {
  x <- gsub("[^A-Za-z0-9_]+", "_", trimws(as.character(x)))
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  ifelse(grepl("^[0-9]", x), paste0("F_", x), x)
}

qv_cfa_current_phase <- function() {
  if (qv_adaptation_revised_phase()) return("REVISED")
  if (qv_is_adaptation()) return("ORIGINAL")
  if (qv_is_revised_posthoc()) return("POSTHOC_REVISED")
  "CFA"
}

qv_cfa_residual_covariances_for_phase <- function(items_keep) {
  z <- QV$residual_covariances
  if (is.null(z) || !is.data.frame(z) || !nrow(z) || !isTRUE(QV$residual_covariances_valid)) return(data.frame())

  phase <- qv_cfa_current_phase()
  pre <- toupper(trimws(as.character(z$Prespecified)))

  # v2.2 phase inference:
  #   NEW / CFA       -> supplied rows apply to the current CFA.
  #   ADAPTATION / ORIGINAL -> prespecified source-model rows and any explicitly
  #                            entered post-hoc row are evaluated in ORIGINAL.
  #   ADAPTATION / REVISED  -> only post-hoc rows may apply; a prespecified
  #                            original/source covariance is not silently carried
  #                            into a redeveloped revised measurement model.
  phase_ok <- if (!qv_is_adaptation()) {
    rep(TRUE, nrow(z))
  } else if (identical(phase, "ORIGINAL")) {
    rep(TRUE, nrow(z))
  } else if (identical(phase, "REVISED")) {
    pre == "NO"
  } else {
    rep(FALSE, nrow(z))
  }

  keep <- phase_ok & z$Item_1 %in% items_keep & z$Item_2 %in% items_keep
  z <- z[keep,,drop=FALSE]
  if(!nrow(z)) return(z)
  z$Applied_Phase <- phase
  z
}

qv_cfa_local_residual_review <- function(mi, residual_long, item_domain) {
  if (is.null(mi) || !is.data.frame(mi) || !nrow(mi)) return(list(all=data.frame(), review=data.frame()))
  z <- mi[mi$op=="~~",,drop=FALSE]
  if(!nrow(z)) return(list(all=data.frame(), review=data.frame()))
  pair_key <- function(a,b) paste(pmin(as.character(a),as.character(b)),pmax(as.character(a),as.character(b)),sep="||")
  z$Pair_ID <- pair_key(z$lhs,z$rhs)
  rr <- residual_long
  resid <- rep(NA_real_,nrow(z))
  if(!is.null(rr) && is.data.frame(rr) && nrow(rr)) {
    rr$Pair_ID <- pair_key(rr$Item_1,rr$Item_2)
    j <- match(z$Pair_ID,rr$Pair_ID)
    ok <- !is.na(j)
    resid[ok] <- as.numeric(rr$Residual_Correlation[j[ok]])
  }
  std_epc <- if("sepc.all" %in% names(z)) suppressWarnings(as.numeric(z$sepc.all)) else rep(NA_real_,nrow(z))
  mi_val <- suppressWarnings(as.numeric(z$mi))
  same <- as.character(item_domain[z$lhs]) == as.character(item_domain[z$rhs])
  same[is.na(same)] <- FALSE
  review <- is.finite(mi_val) & mi_val >= 10 & ((is.finite(std_epc) & abs(std_epc) >= .10) | (is.finite(resid) & abs(resid) >= .10))
  out <- data.frame(
    Item_1=as.character(z$lhs), Item_2=as.character(z$rhs), MI=round(mi_val,3),
    Standardized_EPC=round(std_epc,3), Standardized_Residual_r=round(resid,3),
    Same_Factor=ifelse(same,"YES","NO"),
    Status=ifelse(review,"REVIEW — consider residual covariance","TECHNICAL DIAGNOSTIC ONLY"),
    stringsAsFactors=FALSE
  )
  out <- out[order(ifelse(out$Status=="REVIEW — consider residual covariance",0,1),-out$MI),,drop=FALSE]
  list(all=out,review=out[out$Status=="REVIEW — consider residual covariance",,drop=FALSE])
}

qv_cfa_choose_sample <- function() {
  dat <- QV$main_scored

  # v1.12.1-dev01: the ADAPTATION question is whether the established
  # measurement structure is reproduced in the available adaptation sample.
  # Therefore the ORIGINAL CFA uses all available participants.
  if (qv_is_adaptation() && !qv_adaptation_revised_phase()) {
    QV$cfa_sample_label <- paste0("Full ADAPTATION sample (n = ", nrow(dat), ")")
    QV$cfa_sample_status <- "FULL-SAMPLE ORIGINAL-MODEL CFA"
    QV$cfa_sample_reason <- "ADAPTATION uses the full main sample for the prespecified original-model CFA. No EFA/CFA split is required in this workflow."
    return(dat)
  }

  if (qv_is_revised_posthoc()) {
    QV$cfa_sample_label <- paste0("Full REVISED_POST_HOC developmental sample (n = ", nrow(dat), ")")
    QV$cfa_sample_status <- "POST-HOC DEVELOPMENTAL FULL SAMPLE"
    QV$cfa_sample_reason <- "The revised model was informed by previous analyses of this same overall dataset; full-sample CFA is therefore developmental rather than independent confirmation."
    return(dat)
  }

  sample_var <- qv_get_setting("Analysis_Sample_Variable", NA_character_)
  cfa_label <- qv_get_setting("CFA_Label", "CFA")
  min_n <- 50L
  QV$cfa_min_feasibility_n <- min_n

  # alpha3 ADAPTATION sample protection: when exploratory redevelopment has been
  # explicitly authorized, the original-model CFA/diagnostic review is performed
  # in the development-labelled subset so the prespecified CFA subset remains
  # untouched for independent confirmation of the revised candidate model.
  if (qv_is_adaptation() && !qv_adaptation_revised_phase() &&
      identical(toupper(trimws(qv_get_setting("Allow_Exploratory_Redevelopment","NO"))), "YES")) {
    efa_label <- qv_get_setting("EFA_Label", "EFA")
    if (!is.na(sample_var) && sample_var %in% names(dat)) {
      use_dev <- !is.na(dat[[sample_var]]) & as.character(dat[[sample_var]]) == efa_label
      n_dev <- sum(use_dev)
      QV$prespecified_efa_n <- as.integer(n_dev)
      if (n_dev >= min_n) {
        QV$cfa_sample_label <- paste0("Prespecified development subset for original-model CFA: ", efa_label)
        QV$cfa_sample_status <- "DEVELOPMENT / ORIGINAL-MODEL DIAGNOSTIC"
        QV$cfa_sample_reason <- paste0("Original-model CFA used the development-labelled subset (n=", n_dev, ") because exploratory redevelopment was explicitly authorized; the CFA-labelled subset was preserved untouched for revised-model confirmation.")
        return(dat[use_dev, , drop=FALSE])
      }
    }
  }
  if (!is.na(sample_var) && sample_var %in% names(dat)) {
    use <- !is.na(dat[[sample_var]]) & as.character(dat[[sample_var]]) == cfa_label
    n_cfa <- sum(use)
    is_auto <- identical(toupper(qv_value(QV$structural_sample_source)), "AUTO_SPLIT")
    if (is_auto) QV$auto_split_cfa_n <- as.integer(n_cfa) else QV$prespecified_cfa_n <- as.integer(n_cfa)
    if (n_cfa >= min_n && !isTRUE(QV$development_used_full_main)) {
      QV$cfa_sample_label <- if (is_auto) paste0("AUTO_SPLIT independent CFA subset (n = ", n_cfa, ")") else paste0("Prespecified independent CFA subset: ", cfa_label)
      QV$cfa_sample_status <- "ELIGIBLE"
      QV$cfa_sample_reason <- if (is_auto) {
        paste0("AUTO_SPLIT independent CFA subset met the program feasibility floor (n=", n_cfa, ") and remained untouched during development.")
      } else {
        paste0("Prespecified independent CFA subset met the program feasibility floor (n=", n_cfa, ") and remained untouched during development.")
      }
      return(dat[use, , drop = FALSE])
    }
    if (n_cfa > 0L) {
      src <- if (is_auto) "AUTO_SPLIT CFA subset" else "Prespecified CFA-labelled subset"
      QV$cfa_sample_label <- paste0(src, " not eligible for independent confirmation: ", cfa_label, " (n = ", n_cfa, ")")
      QV$cfa_sample_status <- "NOT ELIGIBLE FOR INDEPENDENT CONFIRMATION"
      if (isTRUE(QV$development_used_full_main)) {
        QV$cfa_sample_reason <- paste0(src, " existed (n=", n_cfa, "), but the full main sample was already used for exploratory development because the EFA subset was too small. These rows therefore no longer constitute an untouched independent confirmation sample.")
      } else {
        QV$cfa_sample_reason <- paste0(src, " was available (n=", n_cfa, ") but was below the program feasibility floor of ", min_n, "; independent confirmation was therefore not performed.")
      }
      return(NULL)
    }
  }
  QV$cfa_sample_label <- "No independent CFA subset available"
  QV$cfa_sample_status <- "UNAVAILABLE"
  QV$cfa_sample_reason <- "No prespecified independent CFA subset was available."
  NULL
}

qv_cfa_retained_items <- function() {
  if (qv_is_adaptation() && !qv_adaptation_revised_phase()) {
    return(as.character(QV$items$Item[toupper(as.character(QV$items$Include)) == "YES"]))
  }
  if (qv_adaptation_revised_phase()) {
    pref <- qv_value(QV$item_reduction_preferred_scenario)
    if (is.na(pref) || !pref %in% names(QV$item_reduction_results)) return(character())
    res <- QV$item_reduction_results[[pref]]
    if (is.null(res$loadings) || !nrow(res$loadings)) return(character())
    return(as.character(res$loadings$Item))
  }
  if (qv_is_revised_posthoc()) return(as.character(QV$revised_posthoc_map$Item))
  # NEW: every item in the primary EFA is retained for independent CFA.
  if (!is.null(QV$efa_primary_loadings) && nrow(QV$efa_primary_loadings))
    return(as.character(QV$efa_primary_loadings$Item))
  character()
}

qv_cfa_build_model <- function(items_keep, include_residual_covariances = TRUE, include_targeted_cross_loadings = TRUE) {
  meta <- QV$items[as.character(QV$items$Item) %in% items_keep, , drop = FALSE]
  meta <- meta[match(items_keep, as.character(meta$Item)), , drop = FALSE]
  if (qv_is_revised_posthoc()) {
    domains <- as.character(QV$revised_posthoc_map$Revised_Factor[match(items_keep,QV$revised_posthoc_map$Item)])
  } else if (!qv_is_adaptation()) {
    efa_map <- QV$efa_primary_loadings
    pf <- as.character(efa_map$Primary_Factor[match(items_keep, efa_map$Item)])
    nfac <- suppressWarnings(as.integer(sub("^F", "", pf)))
    domains <- ifelse(is.finite(nfac), paste0("Factor ", nfac), pf)
  } else if (qv_adaptation_revised_phase() && !is.null(QV$adaptation_revised_item_map) && nrow(QV$adaptation_revised_item_map)) {
    domains <- as.character(QV$adaptation_revised_item_map$Revised_Domain[match(items_keep, QV$adaptation_revised_item_map$Item)])
  } else {
    domain_field <- if ("Original_Domain" %in% names(meta)) "Original_Domain" else "Domain"
    domains <- as.character(meta[[domain_field]])
  }
  domains[is.na(domains) | trimws(domains) == ""] <- "Unspecified"
  domain_levels <- unique(domains)
  if (length(domain_levels) < 1L) return(list(model = NA_character_, map = data.frame()))

  rows <- lapply(domain_levels, function(d) {
    its <- as.character(meta$Item[domains == d])
    data.frame(Domain = d, Factor = qv_cfa_safe_name(d), N_Items = length(its),
               Items = paste(its, collapse = ", "), stringsAsFactors = FALSE)
  })
  map <- do.call(rbind, rows)
  cl <- data.frame()
  if(isTRUE(include_targeted_cross_loadings) && qv_is_revised_posthoc() && !is.null(QV$targeted_cross_loadings) && is.data.frame(QV$targeted_cross_loadings) && nrow(QV$targeted_cross_loadings)) {
    cl <- QV$targeted_cross_loadings[QV$targeted_cross_loadings$Item %in% items_keep,,drop=FALSE]
  }
  syntax <- vapply(seq_len(nrow(map)), function(i) {
    its <- strsplit(map$Items[i], ", ", fixed = TRUE)[[1]]
    if(nrow(cl)) {
      sec <- as.character(cl$Item[cl$Secondary_Factor == map$Domain[i]])
      its <- unique(c(its,sec))
    }
    paste0(map$Factor[i], " =~ ", paste(its, collapse = " + "))
  }, character(1))
  rc <- if(isTRUE(include_residual_covariances)) qv_cfa_residual_covariances_for_phase(items_keep) else data.frame()
  rc_syntax <- if(nrow(rc)) paste0(rc$Item_1," ~~ ",rc$Item_2) else character()
  list(model = paste(c(syntax,rc_syntax), collapse = "\n"), map = map, residual_covariances = rc, targeted_cross_loadings = cl)
}

qv_cfa_fit_one <- function(dat_items, model_syntax, ordered_items) {
  if(!exists('qv_cfa_shared_fit',mode='function')) stop('Shared CFA module was not loaded')
  types <- setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))
  ordered_names <- qv_cfa_shared_ordered_items(types,ordered_items)
  categorical <- length(ordered_names)>0L
  tryCatch(qv_cfa_shared_fit(model=model_syntax,data=dat_items,
    ordered=if(categorical)ordered_names else NULL,
    estimator=if(categorical)'WLSMV' else 'MLR',
    missing=if(categorical)'pairwise' else 'fiml',scaling='marker',parameterization='delta'),
    error=function(e)e)
}

qv_cfa_fit_measure <- function(fit, candidates) {
  fm <- tryCatch(lavaan::fitMeasures(fit), error=function(e)numeric())
  for(nm in candidates) {
    z <- suppressWarnings(as.numeric(fm[nm]))
    if(length(z)==1L && is.finite(z)) return(z)
  }
  NA_real_
}

qv_cfa_extract_fit <- function(fit, label, n_items) {
  empty <- data.frame(Model=label,Converged=FALSE,N=NA_integer_,Items=n_items,
    Chi_Square=NA_real_,df=NA_real_,p=NA_real_,CFI=NA_real_,TLI=NA_real_,
    RMSEA=NA_real_,RMSEA_90CI_Low=NA_real_,RMSEA_90CI_High=NA_real_,SRMR=NA_real_,
    Test_Type=NA_character_,Fit_Type=NA_character_,stringsAsFactors=FALSE)
  if(inherits(fit,'error') || !inherits(fit,'lavaan')) return(empty)
  estimator <- tryCatch(as.character(attr(fit,'qv_cfa_recipe')$estimator),error=function(e)NA_character_)
  if(length(estimator)!=1L || is.na(estimator) || !nzchar(estimator)) estimator <- tryCatch(as.character(lavaan::lavInspect(fit,'options')$estimator),error=function(e)NA_character_)
  variants <- qv_cfa_shared_fits(fit,variant='auto',estimator=estimator)
  primary <- variants$primary
  row <- empty
  row$Converged <- isTRUE(tryCatch(lavaan::lavInspect(fit,'converged'),error=function(e)FALSE))
  row$N <- tryCatch(as.integer(lavaan::lavInspect(fit,'nobs')),error=function(e)NA_integer_)
  row$Chi_Square <- primary$chisq; row$df <- primary$df; row$p <- primary$p
  row$CFI <- primary$cfi; row$TLI <- primary$tli;row$RMSEA <- primary$rmsea
  row$RMSEA_90CI_Low <- primary$rmsea_ci_lower;row$RMSEA_90CI_High <- primary$rmsea_ci_upper
  row$SRMR <- primary$srmr;row$Test_Type <- primary$test_type;row$Fit_Type <- primary$fit_type
  # Transparent unrounded standard/scaled/robust metrics; no silent substitution.
  for(kind in c('standard','scaled','robust')) {
    vv <- variants[[kind]]
    for(nm in intersect(c('chisq','df','p','cfi','tli','rmsea','rmsea_ci_lower','rmsea_ci_upper'),names(vv))) {
      row[[paste0(toupper(substring(kind,1,1)),substring(kind,2),'_',nm)]] <- vv[[nm]]
    }
  }
  row
}

qv_cfa_extract_loadings <- function(fit, item_domain) {
  # Keep unstandardized estimates for the technical workbook, but obtain the
  # inferential statistics for the reported standardized loading directly from
  # lavaan::standardizedSolution(type = "std.all"). This avoids pairing a
  # standardized loading with a confidence interval from a different scale.
  pe <- tryCatch(lavaan::parameterEstimates(fit, standardized = TRUE, ci = TRUE), error = function(e) data.frame())
  ss <- tryCatch(lavaan::standardizedSolution(fit, type = "std.all", se = TRUE, zstat = TRUE, pvalue = TRUE, ci = TRUE, level = .95), error = function(e) data.frame())
  if (!nrow(pe)) return(data.frame())
  x <- pe[pe$op == "=~", c("lhs", "rhs", "est", "se", "z", "pvalue", "ci.lower", "ci.upper", "std.lv", "std.all"), drop = FALSE]
  names(x) <- c("Factor", "Item", "Estimate", "SE", "z", "p", "CI95_Low", "CI95_High", "Std_lv", "Standardized_Loading")

  if (nrow(ss)) {
    sy <- ss[ss$op == "=~", intersect(c("lhs","rhs","est.std","se","z","pvalue","ci.lower","ci.upper"), names(ss)), drop = FALSE]
    key_x <- paste(x$Factor, x$Item, sep = "\r")
    key_s <- paste(sy$lhs, sy$rhs, sep = "\r")
    m <- match(key_x, key_s)
    if ("est.std" %in% names(sy)) x$Standardized_Loading <- as.numeric(sy$est.std[m])
    x$Std_SE <- if ("se" %in% names(sy)) as.numeric(sy$se[m]) else NA_real_
    x$Std_z <- if ("z" %in% names(sy)) as.numeric(sy$z[m]) else NA_real_
    x$Std_p <- if ("pvalue" %in% names(sy)) as.numeric(sy$pvalue[m]) else NA_real_
    x$Std_CI95_Low <- if ("ci.lower" %in% names(sy)) as.numeric(sy$ci.lower[m]) else NA_real_
    x$Std_CI95_High <- if ("ci.upper" %in% names(sy)) as.numeric(sy$ci.upper[m]) else NA_real_
  } else {
    # Fail-soft fallback: standardized point estimate is retained, while the
    # standardized CI is left unavailable rather than silently substituting an
    # unstandardized interval.
    x$Std_SE <- NA_real_
    x$Std_z <- NA_real_
    x$Std_p <- as.numeric(x$p)
    x$Std_CI95_Low <- NA_real_
    x$Std_CI95_High <- NA_real_
  }

  if (qv_is_adaptation()) x$Domain <- item_domain[match(x$Item, names(item_domain))] else x$Assigned_Factor_Label <- item_domain[match(x$Item, names(item_domain))]
  r2 <- tryCatch(lavaan::lavInspect(fit, "rsquare"), error = function(e) numeric())
  x$R2 <- if (length(r2)) as.numeric(r2[match(x$Item, names(r2))]) else NA_real_
  for (nm in intersect(c("Estimate","SE","z","CI95_Low","CI95_High","Std_lv","Standardized_Loading","Std_SE","Std_z","Std_CI95_Low","Std_CI95_High","R2"), names(x))) x[[nm]] <- round(as.numeric(x[[nm]]), 4)
  x$Loading_Review_lt_40 <- is.finite(x$Standardized_Loading) & abs(x$Standardized_Loading) < .40
  x$R2_Review_lt_20 <- is.finite(x$R2) & x$R2 < .20
  x
}

qv_cfa_extract_factor_correlations <- function(fit) {
  pe <- tryCatch(lavaan::parameterEstimates(fit, standardized = TRUE), error = function(e) data.frame())
  if (!nrow(pe)) return(data.frame())
  lv <- tryCatch(lavaan::lavNames(fit, type = "lv"), error = function(e) character())
  x <- pe[pe$op == "~~" & pe$lhs %in% lv & pe$rhs %in% lv & pe$lhs != pe$rhs,
          c("lhs","rhs","est","se","z","pvalue","std.all"), drop = FALSE]
  if (!nrow(x)) return(data.frame())
  names(x) <- c("Factor_1","Factor_2","Estimate","SE","z","p","Standardized_Correlation")
  x$Standardized_Correlation <- round(as.numeric(x$Standardized_Correlation), 4)
  x$High_Factor_Correlation_ge_85 <- abs(x$Standardized_Correlation) >= .85
  x
}

qv_cfa_extract_residuals <- function(fit) {
  rr <- tryCatch(lavaan::lavResiduals(fit, type = "cor"), error = function(e) NULL)
  mat <- NULL
  if (!is.null(rr)) {
    if (is.list(rr) && !is.null(rr$cov)) mat <- as.matrix(rr$cov)
    else if (is.matrix(rr)) mat <- rr
  }
  if (is.null(mat) || !nrow(mat)) return(list(matrix = matrix(numeric(),0,0), long = data.frame()))
  rn <- rownames(mat); cn <- colnames(mat)
  rows <- list(); k <- 0L
  for (i in seq_len(nrow(mat))) for (j in seq_len(ncol(mat))) if (j > i) {
    k <- k + 1L
    rows[[k]] <- data.frame(Item_1 = rn[i], Item_2 = cn[j], Residual_Correlation = round(mat[i,j],4),
                            Absolute_Residual = round(abs(mat[i,j]),4), Review_ge_10 = abs(mat[i,j]) >= .10,
                            stringsAsFactors = FALSE)
  }
  long <- if (length(rows)) do.call(rbind, rows) else data.frame()
  if (nrow(long)) long <- long[order(-long$Absolute_Residual), , drop = FALSE]
  list(matrix = mat, long = long)
}

qv_cfa_extract_mi <- function(fit, retained_items) {
  mi <- tryCatch(lavaan::modificationIndices(fit, standardized = TRUE, sort. = TRUE), error = function(e) data.frame())
  if (!nrow(mi)) return(data.frame())
  keep <- mi$op %in% c("=~", "~~")
  # Keep cross-loadings and item-item residual covariances only.
  keep <- keep & ((mi$op == "=~" & mi$rhs %in% retained_items) |
                    (mi$op == "~~" & mi$lhs %in% retained_items & mi$rhs %in% retained_items & mi$lhs != mi$rhs))
  x <- mi[keep, intersect(c("lhs","op","rhs","mi","epc","sepc.lv","sepc.all","sepc.nox"), names(mi)), drop = FALSE]
  if (!nrow(x)) return(x)
  x$MI_Review_ge_10 <- as.numeric(x$mi) >= 10
  x$Std_EPC_Abs_ge_10 <- abs(as.numeric(x$sepc.all)) >= .10
  x$EPC_Abs_ge_20 <- abs(as.numeric(x$sepc.all)) >= .20
  x <- x[order(-as.numeric(x$mi)), , drop = FALSE]
  rownames(x) <- NULL
  x
}

# dev.314: estimator-specific caveat for fixed fit-index cut-offs.
qv_cfa_fit_threshold_caveat <- function(response_mode) {
  if (identical(response_mode, "CONTINUOUS")) return("")
  paste0("CFI/TLI/RMSEA/SRMR cut-offs (.95/.95/.06/.08; .90/.90/.08/.08) were derived for continuous ",
         "indicators under ML (Hu & Bentler, 1999). With WLSMV and ordered indicators the same cut-offs ",
         "tend to overstate model fit (Xia & Yang, 2019). The SUPPORTED wording is therefore a descriptive ",
         "convention, not a validated decision rule for this estimator.")
}

qv_cfa_model_assessment <- function(fitrow) {
  if (!isTRUE(fitrow$Converged[1])) return("CANNOT ANALYSE")
  vals <- c(fitrow$CFI[1], fitrow$TLI[1], fitrow$RMSEA[1], fitrow$SRMR[1])
  if (any(!is.finite(vals))) return("PROCEED WITH REVIEW ITEMS")
  strong <- fitrow$CFI[1] >= .95 && fitrow$TLI[1] >= .95 && fitrow$RMSEA[1] <= .06 && fitrow$SRMR[1] <= .08
  acceptable <- fitrow$CFI[1] >= .90 && fitrow$TLI[1] >= .90 && fitrow$RMSEA[1] <= .08 && fitrow$SRMR[1] <= .08
  if (strong) "SUPPORTED / STRONG DESCRIPTIVE FIT" else if (acceptable) "SUPPORTED WITH REVIEW" else "MODEL REQUIRES REVIEW"
}

# v1.10.0: capture estimation warnings for post-hoc residual-covariance refinement.
qv_cfa_fit_one_capture <- function(dat_items, model_syntax, ordered_items) {
  fit <- qv_cfa_fit_one(dat_items, model_syntax, ordered_items)
  list(fit=fit,warnings=if(inherits(fit,'error')) conditionMessage(fit) else as.character(attr(fit,'qv_cfa_warnings')))
}

qv_cfa_warning_is_inadmissible <- function(x) {
  if(!length(x)) return(FALSE)
  any(grepl("correlation larger than 1|not positive definite|negative variance|could not compute standard errors|covariance matrix.*positive",
            x,ignore.case=TRUE))
}

# v1.10.0: complement captured warnings with final-solution admissibility checks.
# This prevents a warning emitted outside the immediate fit call from being silently lost.
qv_cfa_solution_admissibility_messages <- function(fit) {
  if(is.null(fit) || inherits(fit,"error") || !inherits(fit,"lavaan")) return(character())
  msg <- character()
  pe <- tryCatch(lavaan::parameterEstimates(fit, standardized=TRUE), error=function(e)data.frame())
  if(nrow(pe)) {
    negvar <- pe$op == "~~" & pe$lhs == pe$rhs & is.finite(pe$est) & pe$est < -1e-8
    if(any(negvar,na.rm=TRUE)) msg <- c(msg,paste0("Negative variance estimate: ",paste(unique(pe$lhs[negvar]),collapse=", ")))
    off <- pe$op == "~~" & pe$lhs != pe$rhs & is.finite(pe$std.all) & abs(pe$std.all) > 1.0001
    if(any(off,na.rm=TRUE)) msg <- c(msg,paste0("Standardized covariance/correlation larger than 1: ",paste(unique(paste0(pe$lhs[off],"–",pe$rhs[off])),collapse=", ")))
  }
  psi <- tryCatch(lavaan::lavInspect(fit,"cor.lv"), error=function(e)NULL)
  if(!is.null(psi) && length(psi)) {
    bad <- which(abs(psi) > 1.0001 & upper.tri(psi),arr.ind=TRUE)
    if(nrow(bad)) {
      labs <- apply(bad,1,function(z)paste0(rownames(psi)[z[1]],"–",colnames(psi)[z[2]]))
      msg <- c(msg,paste0("Latent correlation larger than 1: ",paste(unique(labs),collapse=", ")))
    }
  }
  unique(msg)
}

qv_cfa_refinement_comparison <- function(base_fitrow, refined_fitrow, warnings=character()) {
  base_assess <- qv_cfa_model_assessment(base_fitrow)
  ref_assess <- qv_cfa_model_assessment(refined_fitrow)
  bad_warning <- qv_cfa_warning_is_inadmissible(warnings)
  conv <- isTRUE(refined_fitrow$Converged[1])
  d_cfi <- suppressWarnings(as.numeric(refined_fitrow$CFI[1]) - as.numeric(base_fitrow$CFI[1]))
  d_tli <- suppressWarnings(as.numeric(refined_fitrow$TLI[1]) - as.numeric(base_fitrow$TLI[1]))
  d_rmsea <- suppressWarnings(as.numeric(refined_fitrow$RMSEA[1]) - as.numeric(base_fitrow$RMSEA[1]))
  d_srmr <- suppressWarnings(as.numeric(refined_fitrow$SRMR[1]) - as.numeric(base_fitrow$SRMR[1]))
  materially_worse <- (is.finite(d_cfi) && d_cfi < -.01) || (is.finite(d_tli) && d_tli < -.01) ||
                      (is.finite(d_rmsea) && d_rmsea > .015) || (is.finite(d_srmr) && d_srmr > .01)
  improved <- (is.finite(d_cfi) && d_cfi > .01) || (is.finite(d_tli) && d_tli > .01) ||
              (is.finite(d_rmsea) && d_rmsea < -.015) || (is.finite(d_srmr) && d_srmr < -.01)
  outcome <- if(!conv || bad_warning || materially_worse) {
    "POST-HOC REFINEMENT NOT SUPPORTED"
  } else if(ref_assess %in% c("SUPPORTED / STRONG DESCRIPTIVE FIT","SUPPORTED WITH REVIEW") && improved) {
    "POST-HOC REFINEMENT SUPPORTED — INDEPENDENT RECONFIRMATION RECOMMENDED"
  } else {
    "POST-HOC REFINEMENT REMAINS UNDER REVIEW — INDEPENDENT RECONFIRMATION RECOMMENDED"
  }
  data.frame(
    Baseline_Assessment=base_assess, Refined_Assessment=ref_assess,
    Delta_CFI=round(d_cfi,4), Delta_TLI=round(d_tli,4), Delta_RMSEA=round(d_rmsea,4), Delta_SRMR=round(d_srmr,4),
    Converged=conv, Inadmissibility_Warning=bad_warning, Materially_Worse=materially_worse, Improved=improved,
    Outcome=outcome, stringsAsFactors=FALSE
  )
}

qv_run_cfa <- function() {
  if (qv_adaptation_revised_phase() && (is.null(QV$item_reduction_results) || length(QV$item_reduction_results) == 0L)) {
    qv_log("CANNOT ANALYSE", "CFA", "Revised-model CFA prerequisites",
           "Independent revised-model CFA could not start because the redevelopment EFA/refined-EFA candidate is unavailable.",
           "Complete authorized redevelopment before revised confirmation.")
    return(FALSE)
  }
  if (!qv_is_adaptation() && !qv_is_revised_posthoc() && (is.null(QV$item_reduction_results) || length(QV$item_reduction_results) == 0L)) {
    qv_log("CANNOT ANALYSE", "CFA", "Module 6 prerequisites",
           "Independent CFA could not start because the preferred refined-EFA development model is unavailable.",
           "Complete Module 5 before running CFA.")
    qv_set_module("Confirmatory factor analysis", "CANNOT ANALYSE", "Preferred development model unavailable.", "")
    return(FALSE)
  }
  if (qv_is_adaptation()) {
    if (qv_adaptation_revised_phase()) QV$adaptation_revised_model <- TRUE else QV$adaptation_original_model <- TRUE
    QV$cfa_sample_label <- character()
  }

  dat <- qv_cfa_choose_sample()
  if (is.null(dat) || nrow(dat) < 50L) {
    reason <- qv_value(QV$cfa_sample_reason)
    if (is.na(reason) || !nzchar(reason)) reason <- "Independent CFA sample was not eligible for confirmatory analysis."
    QV$cfa_not_feasible <- TRUE
    QV$cfa_decision <- "NOT FEASIBLE — ADEQUATELY INDEPENDENT CFA SAMPLE NOT AVAILABLE"
    QV$cfa_unavailable_summary <- data.frame(
      Metric = c("CFA decision", "Prespecified CFA-labelled N", "Program feasibility floor", "Development used full main sample", "Independent confirmation performed", "Reason"),
      Value = c(QV$cfa_decision, ifelse(is.finite(QV$prespecified_cfa_n), as.character(QV$prespecified_cfa_n), "Not available"), "50", ifelse(isTRUE(QV$development_used_full_main),"YES","NO"), "NO", reason),
      stringsAsFactors = FALSE
    )
    qv_log("CANNOT ANALYSE", "CFA", "Independent CFA feasibility", reason,
           "Do not reuse the exploratory/development sample as confirmatory evidence. Collect a larger independent confirmation sample or treat the current work as exploratory development only.")
    qv_set_module("Confirmatory factor analysis", "CANNOT ANALYSE", reason, QV$cfa_decision)
    return(FALSE)
  }
  QV$cfa_sample <- dat

  retained <- qv_cfa_retained_items()
  if (length(retained) < 4L) {
    qv_log("CANNOT ANALYSE", "CFA", "Retained item set", "The preferred refined-EFA scenario did not provide a usable retained item set.",
           "Review Module 5 outputs and document the intended CFA item set.")
    return(FALSE)
  }
  QV$cfa_retained_items <- retained

  # dev.277: Mixed CFA is supported. Categorical items alone enter ordered=;
  # continuous items remain numeric. Guard unknown declarations explicitly.
  declared_types <- qv_item_response_types(retained)
  if(length(declared_types)!=length(retained) || anyNA(declared_types) ||
     any(!declared_types %in% c('CONTINUOUS','ORDINAL','BINARY'))) {
    qv_log('CANNOT ANALYSE','CFA','Indicator types',
           'Every retained item must have a supported, explicit response type.',
           'Review the item metadata; types must be Continuous, Ordinal or Binary.')
    return(FALSE)
  }
  QV$cfa_mixed_indicator_block <- FALSE

  if (!isTRUE(QV$residual_covariances_valid)) {
    qv_log("CANNOT ANALYSE","CFA","Residual-covariance specification",
           "11_RESIDUAL_COVARIANCES contains invalid specification rows.",
           "Correct the advanced CFA specification before fitting the confirmatory model; QVal will not silently ignore an invalid requested covariance.")
    qv_set_module("Confirmatory factor analysis","CANNOT ANALYSE","Invalid residual-covariance specification.","")
    return(FALSE)
  }
  model_obj <- qv_cfa_build_model(retained)
  QV$cfa_applied_residual_covariances <- model_obj$residual_covariances
  QV$cfa_applied_targeted_cross_loadings <- model_obj$targeted_cross_loadings
  QV$cfa_posthoc_residual_refinement <- !is.null(QV$cfa_applied_residual_covariances) && nrow(QV$cfa_applied_residual_covariances) && any(QV$cfa_applied_residual_covariances$Prespecified=="NO",na.rm=TRUE)
  QV$cfa_posthoc_cross_loading_refinement <- qv_is_revised_posthoc() && !is.null(QV$cfa_applied_targeted_cross_loadings) && nrow(QV$cfa_applied_targeted_cross_loadings)>0L
  QV$cfa_posthoc_model_refinement <- isTRUE(QV$cfa_posthoc_residual_refinement) || isTRUE(QV$cfa_posthoc_cross_loading_refinement)
  QV$cfa_residual_specification_status <- if(isTRUE(QV$cfa_posthoc_model_refinement)) "POST-HOC STRUCTURAL REFINEMENT — RECONFIRMATION RECOMMENDED" else if(!is.null(QV$cfa_applied_residual_covariances) && nrow(QV$cfa_applied_residual_covariances)) "DOCUMENTED RESIDUAL COVARIANCE(S) INCLUDED" else "NONE"
  if (is.na(model_obj$model) || !nrow(model_obj$map) || any(model_obj$map$N_Items < 2L)) {
    qv_log("CANNOT ANALYSE", "CFA", "Measurement model",
           "The retained item/domain map could not define a valid correlated-factor CFA model.",
           "Each intended factor should have at least two retained indicators; three or more are preferable for a stable teaching model.")
    return(FALSE)
  }
  QV$cfa_model_syntax <- model_obj$model
  QV$cfa_factor_map <- model_obj$map

  scored_cols <- paste0(retained, "__SCORED")
  if (any(!scored_cols %in% names(dat))) {
    qv_log("CANNOT ANALYSE", "CFA", "Scored item columns",
           "One or more retained scored item columns are unavailable in the independent CFA sample.",
           "Re-run Modules 1-5 from the same input workbook.", paste(setdiff(scored_cols, names(dat)), collapse = ", "))
    return(FALSE)
  }
  cfa_dat <- as.data.frame(dat[, scored_cols, drop = FALSE])
  names(cfa_dat) <- retained
  cfa_dat[] <- lapply(cfa_dat, qv_safe_numeric)

  response_mode <- qv_response_mode(retained)
  QV$cfa_response_mode <- response_mode

  # dev.277 per-item validation; continuous variables are never thresholded.
  type_lookup <- setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))
  cat_rows <- lapply(retained,function(it) {
    x <- cfa_dat[[it]]; v <- x[is.finite(x)]; tb <- table(v)
    categorical <- type_lookup[[it]] %in% c('ORDINAL','BINARY')
    if(length(unique(v))<2L) stop(paste('CFA item has fewer than two observed values:',it))
    if(categorical && any(abs(v-round(v))>1e-8)) stop(paste('Categorical item has non-integer values:',it))
    if(identical(type_lookup[[it]],'BINARY') && length(unique(v))!=2L)
      stop(paste('Binary indicator must have exactly two observed categories:',it))
    data.frame(Item=it,Response_Type=type_lookup[[it]],N_Valid=length(v),
      N_Missing=sum(!is.finite(x)),Observed_Categories=if(categorical)length(tb) else NA_integer_,
      Minimum_Category_n=if(categorical)min(tb) else NA_integer_,
      Minimum_Category_Percent=if(categorical)round(100*min(tb)/length(v),2) else NA_real_,
      Sparse_Category_lt_3pct=if(categorical)100*min(tb)/length(v)<3 else FALSE,
      stringsAsFactors=FALSE)
  })
  QV$cfa_category_checks <- do.call(rbind,cat_rows)
  if(any(QV$cfa_category_checks$Sparse_Category_lt_3pct)) {
    bad <- QV$cfa_category_checks$Item[QV$cfa_category_checks$Sparse_Category_lt_3pct]
    qv_log('REVIEW','CFA','Sparse ordinal categories',
      'Sparse categorical response levels (<3%) are present in the CFA sample.',
      'Do not collapse categories automatically; inspect estimation stability.',paste(bad,collapse=', '))
  }
  QV$cfa_indicator_type_ledger <- data.frame(Item=retained,Response_Type=unname(type_lookup[retained]),
    Ordered_In_Lavaan=unname(type_lookup[retained]) %in% c('ORDINAL','BINARY'),stringsAsFactors=FALSE)

  QV$cfa_refinement_baseline_fit_summary <- data.frame()
  QV$cfa_refined_fit_summary <- data.frame()
  QV$cfa_refinement_comparison <- data.frame()
  QV$cfa_estimation_warnings <- character()
  QV$cfa_refinement_active_model <- "PRIMARY"
  QV$cfa_refined_fit <- NULL
  fit_label <- if (qv_is_revised_posthoc()) paste0("Post-hoc developmental CFA of revised ",nrow(model_obj$map),"-factor candidate model") else if (qv_adaptation_revised_phase()) paste0("Independently confirmed revised ", nrow(model_obj$map), "-factor model") else if (qv_is_adaptation()) paste0("Prespecified original ", nrow(model_obj$map), "-factor model") else paste0("Independent CFA of EFA-derived ", nrow(model_obj$map), "-factor structure")

  if(isTRUE(QV$cfa_posthoc_model_refinement)) {
    baseline_obj <- qv_cfa_build_model(retained, include_residual_covariances = FALSE, include_targeted_cross_loadings = FALSE)
    bcap <- qv_cfa_fit_one_capture(cfa_dat, baseline_obj$model, retained)
    baseline_fit <- bcap$fit
    if(inherits(baseline_fit,"error")) {
      qv_log("CANNOT ANALYSE","CFA","Baseline CFA estimation",
             "The CFA without the post-hoc residual covariance could not be estimated, so a before-versus-after refinement comparison is not possible.",
             "Resolve the baseline CFA estimation problem before evaluating a post-hoc local refinement.",conditionMessage(baseline_fit))
      qv_set_module("Confirmatory factor analysis","CANNOT ANALYSE","Baseline CFA estimation failed.",conditionMessage(baseline_fit))
      return(FALSE)
    }
    QV$cfa_refinement_baseline_fit <- baseline_fit
    QV$cfa_refinement_baseline_fit_summary <- qv_cfa_extract_fit(baseline_fit, fit_label, length(retained))

    rcap <- qv_cfa_fit_one_capture(cfa_dat, model_obj$model, retained)
    refined_fit <- rcap$fit
    QV$cfa_refined_fit <- if(inherits(refined_fit,"error")) NULL else refined_fit
    QV$cfa_estimation_warnings <- unique(c(
      rcap$warnings,
      if(inherits(refined_fit,"error")) conditionMessage(refined_fit) else qv_cfa_solution_admissibility_messages(refined_fit)
    ))
    QV$cfa_refined_model_syntax <- model_obj$model
    refined_fitrow <- qv_cfa_extract_fit(refined_fit, paste0(fit_label," + researcher-specified post-hoc refinements"), length(retained))
    QV$cfa_refined_fit_summary <- refined_fitrow
    QV$cfa_refinement_comparison <- qv_cfa_refinement_comparison(QV$cfa_refinement_baseline_fit_summary,refined_fitrow,QV$cfa_estimation_warnings)
    QV$cfa_residual_specification_status <- as.character(QV$cfa_refinement_comparison$Outcome[1])

    # Only a clearly supported post-hoc refinement becomes the active measurement model.
    # NOT SUPPORTED and REMAINS UNDER REVIEW are sensitivity results; downstream analyses revert to baseline CFA.
    use_refined <- if(qv_is_revised_posthoc()) {
      !identical(QV$cfa_residual_specification_status,"POST-HOC REFINEMENT NOT SUPPORTED") && inherits(refined_fit,"lavaan")
    } else identical(QV$cfa_residual_specification_status,"POST-HOC REFINEMENT SUPPORTED — INDEPENDENT RECONFIRMATION RECOMMENDED")
    if(isTRUE(use_refined)) {
      fit <- refined_fit
      fitrow <- refined_fitrow
      QV$cfa_refinement_active_model <- "REFINED"
      QV$cfa_model_syntax <- model_obj$model
    } else {
      fit <- baseline_fit
      fitrow <- QV$cfa_refinement_baseline_fit_summary
      QV$cfa_refinement_active_model <- "BASELINE"
      QV$cfa_model_syntax <- baseline_obj$model
    }

    if(identical(QV$cfa_residual_specification_status,"POST-HOC REFINEMENT NOT SUPPORTED")) {
      qv_log("REVIEW","CFA","Post-hoc refinement outcome",
             "The researcher-specified post-hoc refinement was not supported because the refined solution was inadmissible, failed to converge, or materially worsened global fit. The baseline revised CFA remains the active model.",
             "Do not retain a residual covariance or targeted cross-loading solely because it improves fit. Reconsider the item relationship and broader model specification.",
             paste(QV$cfa_estimation_warnings,collapse=" | "))
    } else if(identical(QV$cfa_residual_specification_status,"POST-HOC REFINEMENT REMAINS UNDER REVIEW — INDEPENDENT RECONFIRMATION RECOMMENDED")) {
      qv_log("REVIEW","CFA","Post-hoc refinement outcome",
             if(qv_is_revised_posthoc()) "The post-hoc refinement remains under review. In REVISED_POST_HOC it is retained as the current provisional candidate for diagnostic stability assessment, not as independent confirmation." else "The post-hoc refinement remains under review and therefore did not replace the baseline CFA as the active model.",
             "Treat the refined model as provisional and data-informed; compare it with the baseline and independently reconfirm any retained refinement in a new sample.")
    } else {
      qv_log("REVIEW","CFA","Post-hoc refinement outcome",
             QV$cfa_residual_specification_status,
             "The refined CFA is used as the active model for downstream analyses, but independent reconfirmation remains recommended because the covariance was selected after inspection of confirmation-data diagnostics.")
    }
  } else {
    fit <- qv_cfa_fit_one(cfa_dat, model_obj$model, retained)
    fitrow <- qv_cfa_extract_fit(fit, fit_label, length(retained))
  }

  if (inherits(fit, "error")) {
    qv_log("CANNOT ANALYSE", "CFA", "Primary CFA estimation", "The active independent CFA model could not be estimated.",
           if (identical(response_mode, "CONTINUOUS")) "Review continuous-variable distributions, variance, missingness and the technical message." else "Review category distributions and the technical message.", conditionMessage(fit))
    qv_set_module("Confirmatory factor analysis", "CANNOT ANALYSE", "Active CFA estimation failed.", conditionMessage(fit))
    return(FALSE)
  }
  QV$cfa_fit <- fit
  QV$cfa_fit_summary <- fitrow
  if (!isTRUE(fitrow$Converged[1])) {
    qv_log("CANNOT ANALYSE", "CFA", "Convergence", "The independent CFA model did not converge.",
           "Do not interpret fit or modification indices until convergence is resolved.")
    qv_set_module("Confirmatory factor analysis", "CANNOT ANALYSE", "Primary CFA did not converge.", paste0("n=", nrow(cfa_dat)))
    return(FALSE)
  }

  meta <- QV$items[match(retained, as.character(QV$items$Item)), , drop = FALSE]
  if (qv_is_revised_posthoc()) {
    item_domain <- setNames(as.character(QV$revised_posthoc_map$Revised_Factor[match(retained,QV$revised_posthoc_map$Item)]),retained)
  } else if (qv_adaptation_revised_phase() && !is.null(QV$adaptation_revised_item_map) && nrow(QV$adaptation_revised_item_map)) {
    item_domain <- setNames(as.character(QV$adaptation_revised_item_map$Revised_Domain[match(retained, QV$adaptation_revised_item_map$Item)]), retained)
  } else if (!qv_is_adaptation()) {
    efa_map <- QV$efa_primary_loadings
    pf <- as.character(efa_map$Primary_Factor[match(retained, efa_map$Item)])
    nfac <- suppressWarnings(as.integer(sub("^F", "", pf)))
    item_domain <- setNames(ifelse(is.finite(nfac), paste0("Factor ", nfac), pf), retained)
  } else {
    domain_field <- if ("Original_Domain" %in% names(meta)) "Original_Domain" else "Domain"
    item_domain <- setNames(as.character(meta[[domain_field]]), retained)
  }
  QV$cfa_loadings <- qv_cfa_extract_loadings(fit, item_domain)
  QV$cfa_primary_loadings <- QV$cfa_loadings
  if(qv_is_revised_posthoc() && !is.null(QV$targeted_cross_loadings) && is.data.frame(QV$targeted_cross_loadings) && nrow(QV$targeted_cross_loadings) && nrow(QV$cfa_primary_loadings)) {
    pf <- as.character(QV$revised_posthoc_map$Revised_Factor[match(QV$cfa_primary_loadings$Item,QV$revised_posthoc_map$Item)])
    keep_primary <- QV$cfa_primary_loadings$Factor == vapply(pf,qv_cfa_safe_name,character(1))
    QV$cfa_primary_loadings <- QV$cfa_primary_loadings[keep_primary,,drop=FALSE]
  }
  QV$cfa_factor_correlations <- qv_cfa_extract_factor_correlations(fit)
  QV$cfa_targeted_cross_loading_estimates <- if (exists("qv_extract_targeted_cross_loading_estimates", mode = "function")) {
    qv_extract_targeted_cross_loading_estimates(fit)
  } else {
    # The targeted-cross-loading extractor belongs to the REVISED_POST_HOC module.
    # NEW and ADAPTATION CFA do not require it. Selective desktop module loading
    # must therefore not turn a completed CFA into a post-estimation pipeline error.
    data.frame()
  }
  rr <- qv_cfa_extract_residuals(fit)
  QV$cfa_residual_matrix <- rr$matrix
  QV$cfa_residual_long <- rr$long
  QV$cfa_modification_indices <- qv_cfa_extract_mi(fit, retained)

  # v1.12.0 reporting provenance. A post-hoc residual covariance must not erase
  # the baseline diagnostic evidence that motivated its review.
  use_baseline_mi_reporting <- isTRUE(QV$cfa_posthoc_residual_refinement) && !qv_is_revised_posthoc() &&
    !is.null(QV$cfa_refinement_baseline_fit) && inherits(QV$cfa_refinement_baseline_fit, "lavaan")
  mi_reporting_fit <- if(use_baseline_mi_reporting) QV$cfa_refinement_baseline_fit else fit
  QV$cfa_modification_indices_reporting <- qv_cfa_extract_mi(mi_reporting_fit, retained)
  rr_reporting <- qv_cfa_extract_residuals(mi_reporting_fit)
  QV$cfa_residual_long_reporting <- rr_reporting$long
  QV$cfa_mi_reporting_source <- if(use_baseline_mi_reporting)
    "Baseline CFA before post-hoc residual-covariance refinement" else "Active CFA model"

  local_rc <- qv_cfa_local_residual_review(QV$cfa_modification_indices,QV$cfa_residual_long,item_domain)
  QV$cfa_residual_covariance_diagnostics <- local_rc$all
  QV$cfa_residual_covariance_review <- local_rc$review
  if(nrow(QV$cfa_residual_covariance_review)) {
    qv_log("REVIEW","CFA","Data-suggested residual covariance",
           paste0(nrow(QV$cfa_residual_covariance_review)," item pair(s) met the QVal local-dependence review rule."),
           "REVIEW — consider residual covariance only when the pair has a defensible shared source of local dependence. Do not add a covariance solely to improve fit.",
           paste(paste0(QV$cfa_residual_covariance_review$Item_1,"–",QV$cfa_residual_covariance_review$Item_2),collapse=", "))
  }

  # Targeted independent review of development-stage structurally ambiguous items.
  # Candidates are derived from Module 5; no item name is hard-coded.
  targets <- character()
  dec <- QV$item_reduction_item_decisions
  if (!qv_is_adaptation() && !qv_is_revised_posthoc() && !is.null(dec) && nrow(dec) && all(c("Item","Structural_Sensitivity_Scenario","Preferred_Scenario_Temporarily_Excludes") %in% names(dec))) {
    targets <- as.character(dec$Item[
      dec$Structural_Sensitivity_Scenario %in% TRUE &
        !(dec$Preferred_Scenario_Temporarily_Excludes %in% TRUE)
    ])
    targets <- intersect(targets, retained)
  }
  QV$cfa_sensitivity_targets <- targets

  target_rows <- list()
  if (length(targets)) {
    for (target in targets) {
      ld <- QV$cfa_loadings[QV$cfa_loadings$Item == target, , drop = FALSE]
      miq <- QV$cfa_modification_indices[QV$cfa_modification_indices$lhs == target | QV$cfa_modification_indices$rhs == target, , drop = FALSE]
      max_mi <- if (nrow(miq)) max(as.numeric(miq$mi), na.rm = TRUE) else NA_real_
      max_res <- NA_real_
      if (nrow(QV$cfa_residual_long)) {
        z <- QV$cfa_residual_long[QV$cfa_residual_long$Item_1 == target | QV$cfa_residual_long$Item_2 == target, , drop = FALSE]
        if (nrow(z)) max_res <- max(z$Absolute_Residual, na.rm = TRUE)
      }
      target_rows[[length(target_rows)+1L]] <- data.frame(
        Item = target,
        Development_Rationale = "Retained in primary CFA despite convergent development-stage structural ambiguity; targeted independent confirmation.",
        Assigned_Factor = if (nrow(ld)) ld$Factor[1] else NA_character_,
        Standardized_Loading = if (nrow(ld)) ld$Standardized_Loading[1] else NA_real_,
        R2 = if (nrow(ld)) ld$R2[1] else NA_real_,
        Max_Absolute_Residual = round(max_res,4), Top_MI_Involving_Item = round(max_mi,3),
        stringsAsFactors = FALSE
      )
    }
  }
  QV$cfa_targeted_review <- if (length(target_rows)) do.call(rbind,target_rows) else data.frame()

  # Prespecified joint sensitivity model excluding all targeted development-stage candidates.
  QV$cfa_sensitivity_fit <- NULL
  QV$cfa_sensitivity_summary <- data.frame()
  if (length(targets)) {
    sens_items <- setdiff(retained, targets)
    if (length(sens_items) >= 4L) {
      sens_use_residual_covariances <- !isTRUE(QV$cfa_posthoc_residual_refinement) || identical(QV$cfa_refinement_active_model,"REFINED")
      sens_model <- qv_cfa_build_model(sens_items, include_residual_covariances = sens_use_residual_covariances)
      sens_dat <- cfa_dat[, sens_items, drop = FALSE]
      sfit <- qv_cfa_fit_one(sens_dat, sens_model$model, sens_items)
      if (!inherits(sfit, "error") && isTRUE(tryCatch(lavaan::lavInspect(sfit, "converged"), error = function(e) FALSE))) {
        QV$cfa_sensitivity_fit <- sfit
        QV$cfa_sensitivity_summary <- qv_cfa_extract_fit(
          sfit, paste0("Sensitivity: targeted item(s) excluded [", paste(targets, collapse=", "), "]"), length(sens_items)
        )
      } else {
        qv_log("REVIEW", "CFA", "Targeted sensitivity model",
               "The prespecified sensitivity CFA excluding development-stage targeted item(s) could not be estimated successfully.",
               "Primary CFA remains the confirmatory analysis; review the technical message only if this sensitivity comparison is needed.",
               if (inherits(sfit,"error")) conditionMessage(sfit) else "Model did not converge")
      }
    }
  }

  assessment <- qv_cfa_model_assessment(fitrow)
  QV$cfa_decision <- assessment
  if (qv_adaptation_revised_phase()) {
    QV$adaptation_revised_model_status <- assessment
    QV$adaptation_revised_model_supported <- assessment %in% c("SUPPORTED / STRONG DESCRIPTIVE FIT", "SUPPORTED WITH REVIEW")
  } else if (qv_is_adaptation()) {
    QV$adaptation_original_model_status <- assessment
    QV$adaptation_original_model_supported <- assessment %in% c("SUPPORTED / STRONG DESCRIPTIVE FIT", "SUPPORTED WITH REVIEW")
  }
  QV$cfa_summary <- data.frame(
    Metric = c("CFA sample", "Participants", "Primary retained items", "Factors", "Estimator", "Missing-data handling",
               "Primary model assessment", "Low standardized loadings <.40", "High factor correlations >=.85",
               "Residual pairs |r| >=.10", "MI entries >=10", "Data-suggested residual-covariance review pairs",
               "Applied documented residual covariances", "Residual-covariance specification status", "Automatic data-suggested model modifications"),
    Value = c(QV$cfa_sample_label, nrow(cfa_dat), length(retained), nrow(model_obj$map), if (identical(response_mode, "CONTINUOUS")) "MLR (continuous indicators)" else "WLSMV (per-item ordered; continuous retained numeric)", if (identical(response_mode, "CONTINUOUS")) "FIML for continuous CFA" else "Pairwise for categorical/mixed CFA",
              assessment,
              sum(QV$cfa_primary_loadings$Loading_Review_lt_40, na.rm=TRUE),
              if (nrow(QV$cfa_factor_correlations)) sum(QV$cfa_factor_correlations$High_Factor_Correlation_ge_85, na.rm=TRUE) else 0,
              if (nrow(QV$cfa_residual_long)) sum(QV$cfa_residual_long$Review_ge_10, na.rm=TRUE) else 0,
              if (nrow(QV$cfa_modification_indices)) sum(as.numeric(QV$cfa_modification_indices$mi)>=10, na.rm=TRUE) else 0,
              if(!is.null(QV$cfa_residual_covariance_review)) nrow(QV$cfa_residual_covariance_review) else 0,
              if(!is.null(QV$cfa_applied_residual_covariances)) nrow(QV$cfa_applied_residual_covariances) else 0,
              QV$cfa_residual_specification_status,
              "None — diagnostics are review prompts only"), stringsAsFactors = FALSE)

  # dev.314: fixed Hu-Bentler style cut-offs were derived for continuous ML
  # estimation. With WLSMV/ordered indicators they tend to overstate fit, so
  # the verdict wording is kept but explicitly labelled as descriptive.
  QV$cfa_fit_threshold_caveat <- qv_cfa_fit_threshold_caveat(response_mode)
  if (nzchar(QV$cfa_fit_threshold_caveat)) {
    QV$cfa_summary <- rbind(QV$cfa_summary, data.frame(Metric = "Fit-threshold caveat",
      Value = QV$cfa_fit_threshold_caveat, stringsAsFactors = FALSE))
    qv_log("REVIEW", "CFA", "Fit-index cut-offs with WLSMV", QV$cfa_fit_threshold_caveat,
           "Report the indices with this caveat; base the structural judgement also on loadings, residual correlations and local misfit.")
  }

  if (assessment == "MODEL REQUIRES REVIEW") {
    qv_log("REVIEW", "CFA", "Global model fit", "The prespecified independent CFA model does not meet all common descriptive fit heuristics.",
           "Inspect loadings, residuals, MI/EPC and substantive model assumptions. Do not add parameters automatically.")
  }
  if (any(QV$cfa_primary_loadings$Loading_Review_lt_40, na.rm=TRUE)) {
    qv_log("REVIEW", "CFA", "Standardized loadings", "One or more standardized CFA loadings are below .40.",
           "Review item content and convergent evidence; do not remove an item from the independent model solely from this threshold.",
           paste(QV$cfa_primary_loadings$Item[QV$cfa_primary_loadings$Loading_Review_lt_40], collapse=", "))
  }

  if(isTRUE(QV$cfa_posthoc_model_refinement)) {
    qv_log("REVIEW","CFA","Post-hoc refined CFA",
           paste0("The fitted CFA includes researcher-specified post-hoc structural refinement(s). Refinement outcome: ",QV$cfa_residual_specification_status,"."),
           if(identical(QV$cfa_residual_specification_status,"POST-HOC REFINEMENT NOT SUPPORTED"))
             "Do not retain a targeted cross-loading or covariance solely from data-driven evidence; reconsider substantive justification and broader model specification."
           else "Interpret the model as data-informed structural refinement and independently reconfirm it before treating the refinement as established.")
  }
  qv_set_module("Confirmatory factor analysis", if (assessment == "CANNOT ANALYSE") "CANNOT ANALYSE" else if(isTRUE(QV$cfa_posthoc_model_refinement)) "REVIEW" else "AVAILABLE",
                paste0(if(qv_is_adaptation() && !qv_adaptation_revised_phase()) "Full-sample original-model CFA completed: " else "Independent CFA completed: ", assessment, if(isTRUE(QV$cfa_posthoc_model_refinement)) paste0("; ",QV$cfa_residual_specification_status) else "."), paste0("n=", nrow(cfa_dat), "; items=", length(retained)))
  TRUE
}
