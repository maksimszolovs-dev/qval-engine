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
# QuestionnaireValidator v1.14.0 - ADAPTATION structural diagnostic review
# ==============================================================================

qv_adaptation_original_status <- function(item) {
  if (is.null(QV$items) || !nrow(QV$items) || !"Original_Item_Status" %in% names(QV$items)) return(NA_character_)
  z <- QV$items$Original_Item_Status[match(item, as.character(QV$items$Item))]
  z <- qv_value(z)
  if (is.na(z)) NA_character_ else z
}

qv_adaptation_data_gate_signal <- function() {
  reasons <- character()
  if (!is.null(QV$item_quality) && nrow(QV$item_quality)) {
    q <- QV$item_quality
    if (any(q$N_Valid < 50, na.rm=TRUE)) reasons <- c(reasons, "one or more items have fewer than 50 valid applicable responses")
    if (any(q$Missing_Percent > 20, na.rm=TRUE)) reasons <- c(reasons, "one or more items have >20% ordinary missingness among eligible participants")
    if ("Binary_Strong_Review" %in% names(q) && any(q$Binary_Strong_Review %in% TRUE, na.rm=TRUE)) reasons <- c(reasons, "one or more binary items have an endpoint prevalence <5%")
  }
  if (!is.null(QV$response_distributions) && nrow(QV$response_distributions) && "Unused_Category" %in% names(QV$response_distributions)) {
    if (any(QV$response_distributions$Unused_Category %in% TRUE, na.rm=TRUE)) reasons <- c(reasons, "one or more declared categorical response categories are unobserved")
  }
  if (!is.null(QV$invalid_values) && nrow(QV$invalid_values) > 0L) reasons <- c(reasons, "invalid raw responses were converted to NA in the analysis copy")
  unique(reasons)
}

# v1.14.0: student-facing ADAPTATION structural diagnostic tables ----------------
# The diagnostic layer locates structural tension but never changes the model.

qv_adaptation_original_domain_map <- function(items = NULL) {
  if (is.null(items)) items <- as.character(QV$cfa_retained_items)
  meta <- QV$items[match(items, as.character(QV$items$Item)),,drop=FALSE]
  field <- if ("Original_Domain" %in% names(meta)) "Original_Domain" else "Domain"
  dom <- as.character(meta[[field]])
  dom[is.na(dom) | trimws(dom)==""] <- "Unspecified"
  setNames(dom, items)
}

qv_adaptation_residual_candidates <- function() {
  z <- QV$cfa_residual_covariance_diagnostics
  if (is.null(z) || !is.data.frame(z) || !nrow(z)) {
    return(data.frame(Message="No item-pair residual diagnostics were available.",stringsAsFactors=FALSE))
  }
  dm <- qv_adaptation_original_domain_map(unique(c(as.character(z$Item_1),as.character(z$Item_2))))
  z$Factor_1 <- unname(dm[as.character(z$Item_1)])
  z$Factor_2 <- unname(dm[as.character(z$Item_2)])
  z$Diagnostic_Pattern <- ifelse(
    z$Status == "REVIEW — consider residual covariance" & z$Same_Factor == "YES",
    "LOCAL DEPENDENCE CANDIDATE",
    ifelse(z$Status == "REVIEW — consider residual covariance",
           "CROSS-FACTOR RESIDUAL TENSION",
           "TECHNICAL DIAGNOSTIC ONLY")
  )
  z$Researcher_Review <- ifelse(
    z$Diagnostic_Pattern == "LOCAL DEPENDENCE CANDIDATE",
    "Review shared wording/content, common stem, method effect or a narrow shared facet before considering residual covariance.",
    ifelse(z$Diagnostic_Pattern == "CROSS-FACTOR RESIDUAL TENSION",
           "Review item overlap or broader factor misspecification; do not add a cross-factor residual covariance mechanically.",
           "No model change is suggested by this diagnostic alone.")
  )
  keep <- c("Item_1","Item_2","Factor_1","Factor_2","Same_Factor","MI","Standardized_EPC","Standardized_Residual_r","Diagnostic_Pattern","Researcher_Review")
  z <- z[,intersect(keep,names(z)),drop=FALSE]
  rank <- ifelse(z$Diagnostic_Pattern=="LOCAL DEPENDENCE CANDIDATE",0,
                 ifelse(z$Diagnostic_Pattern=="CROSS-FACTOR RESIDUAL TENSION",1,2))
  z <- z[order(rank,-suppressWarnings(as.numeric(z$MI))),,drop=FALSE]
  rownames(z) <- NULL
  z
}

qv_adaptation_esem_target <- function(items) {
  dm <- qv_adaptation_original_domain_map(items)
  labels <- unique(unname(dm[items]))
  k <- length(labels)
  facs <- paste0("Factor_",seq_len(k))
  target <- matrix(0,nrow=length(items),ncol=k,dimnames=list(items,facs))
  mask <- matrix(1,nrow=length(items),ncol=k,dimnames=list(items,facs))
  pnum <- match(unname(dm[items]),labels)
  for(i in seq_along(items)) if(is.finite(pnum[i])) mask[i,pnum[i]] <- 0
  list(target=target,mask=mask,primary_number=pnum,factors=facs,factor_labels=labels,assignments=unname(dm[items]))
}

qv_run_adaptation_diagnostic_esem <- function() {
  QV$adaptation_diagnostic_esem_status <- "NOT INDICATED"
  QV$adaptation_diagnostic_esem_reason <- "Diagnostic ESEM is reserved for ADAPTATION models with structural review signals."
  QV$adaptation_diagnostic_esem_fit_summary <- data.frame()
  QV$adaptation_diagnostic_esem_loadings <- data.frame()
  QV$adaptation_crossloading_candidates <- data.frame()
  QV$adaptation_reassignment_candidates <- data.frame()

  if(!qv_is_adaptation() || is.null(QV$cfa_fit) || !inherits(QV$cfa_fit,"lavaan")) return(FALSE)
  dec <- qv_value(QV$cfa_decision)

  # v1.14.0: global fit alone must not suppress a local structural scan.
  # A model can show strong overall fit while still containing a clearly
  # localized omitted loading. Diagnostic ESEM is therefore also allowed when
  # CFA modification indices show at least one substantial factor-loading
  # signal (MI >= 20 and |standardized EPC| >= 0.20), or when a latent-factor
  # correlation is >= 0.85. These are triggers for diagnosis only; they do not
  # authorize any model change.
  mi_loading_signal <- FALSE
  if (is.data.frame(QV$cfa_modification_indices) && nrow(QV$cfa_modification_indices)) {
    zmi <- QV$cfa_modification_indices
    zmi <- zmi[zmi$op == "=~", , drop = FALSE]
    if (nrow(zmi)) {
      mi_val <- suppressWarnings(as.numeric(zmi$mi))
      sepc <- if ("sepc.all" %in% names(zmi)) suppressWarnings(as.numeric(zmi$sepc.all)) else rep(NA_real_, nrow(zmi))
      mi_loading_signal <- any(is.finite(mi_val) & mi_val >= 20 & is.finite(sepc) & abs(sepc) >= .20, na.rm = TRUE)
    }
  }
  high_factor_signal <- FALSE
  if (is.data.frame(QV$cfa_factor_correlations) && nrow(QV$cfa_factor_correlations) &&
      "High_Factor_Correlation_ge_85" %in% names(QV$cfa_factor_correlations)) {
    high_factor_signal <- any(QV$cfa_factor_correlations$High_Factor_Correlation_ge_85 %in% TRUE, na.rm = TRUE)
  }
  review_decision <- dec %in% c("SUPPORTED WITH REVIEW","MODEL REQUIRES REVIEW","PROCEED WITH REVIEW ITEMS")
  diagnostic_trigger <- review_decision || mi_loading_signal || high_factor_signal

  if(!diagnostic_trigger) {
    QV$adaptation_diagnostic_esem_status <- "NOT INDICATED — NO MATERIAL STRUCTURAL TENSION"
    QV$adaptation_diagnostic_esem_reason <- "The original CFA did not show review-level global misfit, a substantial omitted factor-loading signal, or high factor overlap requiring a less restrictive diagnostic ESEM."
    return(FALSE)
  }

  items <- as.character(QV$cfa_retained_items)
  if(length(items)<6L || length(unique(unname(qv_adaptation_original_domain_map(items))))<2L) {
    QV$adaptation_diagnostic_esem_status <- "NOT AVAILABLE"
    QV$adaptation_diagnostic_esem_reason <- "At least two factors and six retained items are required for the diagnostic ESEM scan."
    return(FALSE)
  }
  if(qv_has_continuous_and_categorical(items)) {
    QV$adaptation_diagnostic_esem_status <- "NOT AUTOMATED — MIXED INDICATORS"
    QV$adaptation_diagnostic_esem_reason <- "Mixed continuous and categorical indicators require a manually specified diagnostic ESEM estimator."
    return(FALSE)
  }
  lv <- tryCatch(utils::packageVersion("lavaan"),error=function(e)package_version("0.0-0"))
  if(lv < package_version("0.6-19")) {
    QV$adaptation_diagnostic_esem_status <- "UPDATE REQUIRED"
    QV$adaptation_diagnostic_esem_reason <- paste0("lavaan ",lv," is too old for the diagnostic ESEM scan; version >= 0.6-19 is required.")
    return(FALSE)
  }

  scored <- paste0(items,"__SCORED")
  if(any(!scored %in% names(QV$main_scored))) {
    QV$adaptation_diagnostic_esem_status <- "NOT AVAILABLE"
    QV$adaptation_diagnostic_esem_reason <- "Scored item columns are unavailable in the ADAPTATION sample."
    return(FALSE)
  }
  dat <- as.data.frame(QV$main_scored[,scored,drop=FALSE]); names(dat) <- items; dat[] <- lapply(dat,qv_safe_numeric)
  targ <- qv_adaptation_esem_target(items)
  k <- length(targ$factor_labels)
  model <- qv_esem_build_model(items,k,include_documented_residuals=FALSE)
  cap <- qv_esem_fit_capture(dat,model,items,targ$target,targ$mask,rstarts=50L)
  fit <- cap$fit
  if(inherits(fit,"error") || !inherits(fit,"lavaan")) {
    QV$adaptation_diagnostic_esem_status <- "DIAGNOSTIC ESEM COULD NOT BE ESTIMATED"
    QV$adaptation_diagnostic_esem_reason <- if(inherits(fit,"error")) conditionMessage(fit) else "Unknown ESEM estimation failure."
    return(FALSE)
  }
  fitrow <- qv_cfa_extract_fit(fit,paste0("Diagnostic target-rotated ",k,"-factor ESEM for ADAPTATION"),length(items))
  if(!isTRUE(fitrow$Converged[1])) {
    QV$adaptation_diagnostic_esem_status <- "DIAGNOSTIC ESEM DID NOT CONVERGE"
    QV$adaptation_diagnostic_esem_reason <- "The less restrictive diagnostic ESEM did not converge."
    return(FALSE)
  }
  load <- qv_esem_extract_loadings(fit,items,targ)
  QV$adaptation_diagnostic_esem_fit <- fit
  QV$adaptation_diagnostic_esem_fit_summary <- fitrow
  QV$adaptation_diagnostic_esem_loadings <- load
  QV$adaptation_diagnostic_esem_status <- "AVAILABLE — DIAGNOSTIC ONLY"
  QV$adaptation_diagnostic_esem_reason <- "A target-rotated ESEM was estimated only to localize cross-loading and factor-assignment tension. It does not replace the original CFA and does not change scoring automatically."

  if(nrow(load)) {
    prim <- suppressWarnings(as.numeric(load$Primary_Loading))
    sec <- if("Strongest_Secondary_Loading_All" %in% names(load)) suppressWarnings(as.numeric(load$Strongest_Secondary_Loading_All)) else suppressWarnings(as.numeric(load$Secondary_Loading))
    sf <- if("Strongest_Secondary_Factor_All" %in% names(load)) as.character(load$Strongest_Secondary_Factor_All) else as.character(load$Secondary_Factor)
    # fallback to displayed secondary factor if all-secondary labels are unavailable
    sf[is.na(sf) | sf==""] <- as.character(load$Secondary_Factor[is.na(sf) | sf==""])
    absprim <- abs(prim); abssec <- abs(sec)
    target <- as.character(load$Factor)

    cross <- is.finite(abssec) & abssec >= .30 & is.finite(absprim) & absprim >= .40 & absprim >= abssec
    near <- cross & (absprim-abssec) < .10
    ctab <- data.frame()
    if(any(cross,na.rm=TRUE)) {
      ctab <- data.frame(
        Item=as.character(load$Item[cross]),
        Prespecified_Factor=target[cross],
        Candidate_Secondary_Factor=sf[cross],
        Target_Loading=round(prim[cross],3),
        Secondary_Loading=round(sec[cross],3),
        Absolute_Difference=round(absprim[cross]-abssec[cross],3),
        Diagnostic_Pattern=ifelse(near[cross],"NEAR-EQUAL — REVIEW CROSS-LOADING VS REASSIGNMENT","MEANINGFUL CROSS-LOADING CANDIDATE"),
        Researcher_Review=rep("Review item wording and construct meaning before specifying a targeted cross-loading. Do not free it automatically.",sum(cross,na.rm=TRUE)),
        stringsAsFactors=FALSE
      )
      ctab <- ctab[order(-abs(ctab$Secondary_Loading)),,drop=FALSE]
    }
    QV$adaptation_crossloading_candidates <- ctab

    reassign <- is.finite(abssec) & is.finite(absprim) & (((abssec-absprim) >= .15 & abssec >= .30) | (absprim < .40 & abssec >= .40))
    rtab <- data.frame()
    if(any(reassign,na.rm=TRUE)) {
      rtab <- data.frame(
        Item=as.character(load$Item[reassign]),
        Current_Factor=target[reassign],
        Alternative_Factor=sf[reassign],
        Current_Loading=round(prim[reassign],3),
        Alternative_Loading=round(sec[reassign],3),
        Alternative_Minus_Current=round(abssec[reassign]-absprim[reassign],3),
        Diagnostic_Pattern=rep("POSSIBLE REASSIGNMENT — ALTERNATIVE FACTOR STRONGER",sum(reassign,na.rm=TRUE)),
        Researcher_Review=rep("Check whether item content primarily represents the alternative factor. Reassignment is a researcher decision, not an automatic QVal action.",sum(reassign,na.rm=TRUE)),
        stringsAsFactors=FALSE
      )
      rtab <- rtab[order(-rtab$Alternative_Minus_Current),,drop=FALSE]
    }
    QV$adaptation_reassignment_candidates <- rtab
  }
  TRUE
}

qv_adaptation_structural_issues_summary <- function() {
  rows <- list()
  rc <- QV$adaptation_residual_candidates
  if(is.data.frame(rc) && nrow(rc) && "Diagnostic_Pattern" %in% names(rc)) {
    z <- rc[rc$Diagnostic_Pattern %in% c("LOCAL DEPENDENCE CANDIDATE","CROSS-FACTOR RESIDUAL TENSION"),,drop=FALSE]
    if(nrow(z)) for(i in seq_len(min(nrow(z),20L))) rows[[length(rows)+1L]] <- data.frame(
      Signal_Type=if(z$Diagnostic_Pattern[i]=="LOCAL DEPENDENCE CANDIDATE")"Residual covariance candidate" else "Cross-factor residual tension",
      Item_or_Pair=paste0(z$Item_1[i],"–",z$Item_2[i]),
      Current_Factor=as.character(z$Factor_1[i]),
      Alternative_or_Paired_Factor=as.character(z$Factor_2[i]),
      Evidence=paste0("MI=",sprintf("%.2f",z$MI[i]),"; std EPC=",sprintf("%.3f",z$Standardized_EPC[i]),"; residual r=",sprintf("%.3f",z$Standardized_Residual_r[i])),
      Diagnostic_Interpretation=as.character(z$Diagnostic_Pattern[i]),
      Researcher_Review=as.character(z$Researcher_Review[i]),stringsAsFactors=FALSE)
  }
  cl <- QV$adaptation_crossloading_candidates
  if(is.data.frame(cl) && nrow(cl)) for(i in seq_len(nrow(cl))) rows[[length(rows)+1L]] <- data.frame(
    Signal_Type="Cross-loading candidate",Item_or_Pair=as.character(cl$Item[i]),Current_Factor=as.character(cl$Prespecified_Factor[i]),
    Alternative_or_Paired_Factor=as.character(cl$Candidate_Secondary_Factor[i]),
    Evidence=paste0("target=",sprintf("%.3f",cl$Target_Loading[i]),"; secondary=",sprintf("%.3f",cl$Secondary_Loading[i])),
    Diagnostic_Interpretation=as.character(cl$Diagnostic_Pattern[i]),Researcher_Review=as.character(cl$Researcher_Review[i]),stringsAsFactors=FALSE)
  ra <- QV$adaptation_reassignment_candidates
  if(is.data.frame(ra) && nrow(ra)) for(i in seq_len(nrow(ra))) rows[[length(rows)+1L]] <- data.frame(
    Signal_Type="Reassignment candidate",Item_or_Pair=as.character(ra$Item[i]),Current_Factor=as.character(ra$Current_Factor[i]),
    Alternative_or_Paired_Factor=as.character(ra$Alternative_Factor[i]),
    Evidence=paste0("current=",sprintf("%.3f",ra$Current_Loading[i]),"; alternative=",sprintf("%.3f",ra$Alternative_Loading[i])),
    Diagnostic_Interpretation=as.character(ra$Diagnostic_Pattern[i]),Researcher_Review=as.character(ra$Researcher_Review[i]),stringsAsFactors=FALSE)
  hf <- QV$cfa_factor_correlations
  if(is.data.frame(hf) && nrow(hf) && "High_Factor_Correlation_ge_85" %in% names(hf)) {
    z <- hf[hf$High_Factor_Correlation_ge_85 %in% TRUE,,drop=FALSE]
    if(nrow(z)) for(i in seq_len(nrow(z))) rows[[length(rows)+1L]] <- data.frame(
      Signal_Type="Factor-overlap concern",Item_or_Pair=paste0(z$Factor_1[i],"–",z$Factor_2[i]),Current_Factor=as.character(z$Factor_1[i]),
      Alternative_or_Paired_Factor=as.character(z$Factor_2[i]),Evidence=paste0("latent r=",sprintf("%.3f",z$Standardized_Correlation[i])),
      Diagnostic_Interpretation="HIGH FACTOR CORRELATION — REVIEW CONSTRUCT DISTINCTNESS",Researcher_Review="Review theoretical distinctness and discriminant validity; do not merge factors automatically.",stringsAsFactors=FALSE)
  }
  if(length(rows)) do.call(rbind,rows) else data.frame(Message="No structural issue met the v1.14 diagnostic candidate rules.",stringsAsFactors=FALSE)
}

qv_run_adaptation_diagnostic_review <- function() {
  if (!qv_is_adaptation()) return(FALSE)
  if (is.null(QV$cfa_fit) || is.null(QV$cfa_fit_summary) || !nrow(QV$cfa_fit_summary)) {
    QV$adaptation_redevelopment_decision <- "NOT ELIGIBLE — ORIGINAL CFA NOT ESTIMATED"
    QV$adaptation_diagnostic_reason <- "Structural redevelopment cannot be justified from a CFA that was not successfully estimated."
    qv_set_module("Adaptation structural diagnostic review", "CANNOT ANALYSE", QV$adaptation_diagnostic_reason, QV$adaptation_redevelopment_decision)
    return(FALSE)
  }

  fit <- QV$cfa_fit_summary[1,,drop=FALSE]
  converged <- isTRUE(fit$Converged[1])
  low <- if (!is.null(QV$cfa_loadings) && nrow(QV$cfa_loadings)) QV$cfa_loadings[QV$cfa_loadings$Loading_Review_lt_40 %in% TRUE,,drop=FALSE] else data.frame()
  highfc <- if (!is.null(QV$cfa_factor_correlations) && nrow(QV$cfa_factor_correlations)) QV$cfa_factor_correlations[QV$cfa_factor_correlations$High_Factor_Correlation_ge_85 %in% TRUE,,drop=FALSE] else data.frame()
  resid <- if (!is.null(QV$cfa_residual_long) && nrow(QV$cfa_residual_long)) QV$cfa_residual_long[QV$cfa_residual_long$Review_ge_10 %in% TRUE,,drop=FALSE] else data.frame()
  mi <- if (!is.null(QV$cfa_modification_indices) && nrow(QV$cfa_modification_indices)) QV$cfa_modification_indices[as.numeric(QV$cfa_modification_indices$mi) >= 10,,drop=FALSE] else data.frame()
  data_gate <- qv_adaptation_data_gate_signal()

  item_names <- unique(c(if(nrow(low)) as.character(low$Item) else character(),
                         if(nrow(mi)) c(as.character(mi$lhs),as.character(mi$rhs)) else character(),
                         if(nrow(resid)) c(as.character(resid$Item_1),as.character(resid$Item_2)) else character()))
  item_names <- intersect(item_names, QV$cfa_retained_items)
  item_rows <- lapply(item_names, function(it) {
    ld <- if(nrow(QV$cfa_loadings)) QV$cfa_loadings[QV$cfa_loadings$Item==it,,drop=FALSE] else data.frame()
    im <- if(nrow(QV$cfa_modification_indices)) QV$cfa_modification_indices[QV$cfa_modification_indices$lhs==it | QV$cfa_modification_indices$rhs==it,,drop=FALSE] else data.frame()
    rr <- if(nrow(QV$cfa_residual_long)) QV$cfa_residual_long[QV$cfa_residual_long$Item_1==it | QV$cfa_residual_long$Item_2==it,,drop=FALSE] else data.frame()
    data.frame(
      Item=it,
      Original_Domain=if(nrow(ld)) as.character(ld$Factor[1]) else NA_character_,
      Original_Item_Status=qv_adaptation_original_status(it),
      Standardized_Loading=if(nrow(ld)) round(as.numeric(ld$Standardized_Loading[1]),3) else NA_real_,
      Loading_lt_40=if(nrow(ld)) isTRUE(ld$Loading_Review_lt_40[1]) else FALSE,
      Max_MI=if(nrow(im)) round(max(as.numeric(im$mi),na.rm=TRUE),2) else NA_real_,
      Max_Absolute_Residual=if(nrow(rr)) round(max(as.numeric(rr$Absolute_Residual),na.rm=TRUE),3) else NA_real_,
      stringsAsFactors=FALSE
    )
  })
  QV$adaptation_diagnostic_items <- if(length(item_rows)) do.call(rbind,item_rows) else data.frame()

  # v1.14.0: always create a student-facing residual-candidate table.
  QV$adaptation_residual_candidates <- qv_adaptation_residual_candidates()

  # When the original CFA carries review-level structural tension, fit a
  # diagnostic target-rotated ESEM to distinguish likely cross-loading from
  # possible factor-assignment tension. This model is diagnostic only and never
  # replaces the original CFA or changes the scoring map.
  tryCatch(qv_run_adaptation_diagnostic_esem(),error=function(e){
    QV$adaptation_diagnostic_esem_status <- "DIAGNOSTIC ESEM TECHNICAL ERROR"
    QV$adaptation_diagnostic_esem_reason <- conditionMessage(e)
    QV$adaptation_crossloading_candidates <- data.frame()
    QV$adaptation_reassignment_candidates <- data.frame()
    qv_log("REVIEW","Adaptation workflow","Diagnostic ESEM technical error",
           "The original CFA completed, but the ADAPTATION diagnostic ESEM scan encountered a technical error.",
           "CFA residual diagnostics remain available; no model modification was made.",conditionMessage(e))
    FALSE
  })
  QV$adaptation_structural_issues_summary <- qv_adaptation_structural_issues_summary()

  global_bad <- identical(QV$cfa_decision, "MODEL REQUIRES REVIEW")
  structural_signal_count <- sum(c(nrow(low)>0L, nrow(highfc)>0L, nrow(mi)>=2L,
                                   if(nrow(resid)) sum(resid$Absolute_Residual >= .15,na.rm=TRUE)>0L else FALSE))
  technical_block <- !converged || length(data_gate) > 0L
  allow <- toupper(trimws(as.character(qv_get_setting("Allow_Exploratory_Redevelopment","NO"))))
  QV$adaptation_redevelopment_authorized <- identical(allow,"YES")

  if (technical_block) {
    decision <- "NOT ELIGIBLE — RESOLVE DATA / ESTIMATION PROBLEMS FIRST"
    eligible <- FALSE
    reason <- paste0("The original model is not being treated as structurally redevelopable because technical/data-quality concerns could explain the poor confirmation. ", paste(data_gate, collapse="; "))
  } else if (global_bad && structural_signal_count >= 1L) {
    eligible <- TRUE
    if (identical(allow,"NO")) {
      decision <- "ELIGIBLE FOR EXPLORATORY REDEVELOPMENT — NOT AUTHORIZED"
      reason <- "The original CFA shows structural misfit with localized structural signals, but exploratory redevelopment is not authorized in SETUP."
    } else if (identical(allow,"YES")) {
      decision <- "ELIGIBLE FOR EXPLORATORY REDEVELOPMENT — AUTHORIZED"
      reason <- "The original CFA shows structural misfit with localized structural signals and the investigator has authorized exploratory redevelopment. Beta may proceed to exploratory redevelopment only because the investigator explicitly authorized it."
    } else {
      decision <- "ELIGIBLE FOR EXPLORATORY REDEVELOPMENT — HUMAN DECISION REQUIRED"
      reason <- "The original CFA shows structural misfit with localized structural signals. AUTO may recommend eligibility, but the instrument is not redefined without explicit human authorization."
    }
  } else {
    eligible <- FALSE
    if (identical(QV$cfa_decision, "SUPPORTED / STRONG DESCRIPTIVE FIT")) {
      decision <- "REDEVELOPMENT NOT INDICATED — ORIGINAL CFA STRONGLY SUPPORTED"
      reason <- "The prespecified original CFA is strongly supported and the structural diagnostic review did not identify a reason to redevelop the measurement model."
    } else if (identical(QV$cfa_decision, "SUPPORTED")) {
      decision <- "REDEVELOPMENT NOT INDICATED — ORIGINAL CFA SUPPORTED"
      reason <- "The prespecified original CFA is supported and the structural diagnostic review did not identify sufficient evidence to justify redevelopment."
    } else {
      decision <- "REDEVELOPMENT NOT JUSTIFIED BY CURRENT STRUCTURAL EVIDENCE"
      reason <- "The original CFA was not strongly supported, but the diagnostic evidence does not show enough convergent structural signals to justify data-driven redevelopment."
    }
  }

  QV$adaptation_redevelopment_eligible <- eligible
  QV$adaptation_redevelopment_decision <- decision
  QV$adaptation_diagnostic_reason <- reason
  QV$adaptation_diagnostic_summary <- data.frame(
    Metric=c("Original-model CFA decision","Converged","CFI","TLI","RMSEA","SRMR","Low loadings <.40","High factor correlations >=.85","MI entries >=10","Residual pairs |r| >=.10","Residual covariance candidates","Cross-loading candidates","Reassignment candidates","Diagnostic ESEM status","Data/technical gate signals","Redevelopment setting","Redevelopment decision"),
    Value=c(as.character(QV$cfa_decision),ifelse(converged,"YES","NO"),round(fit$CFI[1],3),round(fit$TLI[1],3),round(fit$RMSEA[1],3),round(fit$SRMR[1],3),nrow(low),nrow(highfc),nrow(mi),nrow(resid),
            if(is.data.frame(QV$adaptation_residual_candidates)&&"Diagnostic_Pattern"%in%names(QV$adaptation_residual_candidates)) sum(QV$adaptation_residual_candidates$Diagnostic_Pattern=="LOCAL DEPENDENCE CANDIDATE",na.rm=TRUE) else 0,
            if(is.data.frame(QV$adaptation_crossloading_candidates)) nrow(QV$adaptation_crossloading_candidates) else 0,
            if(is.data.frame(QV$adaptation_reassignment_candidates)) nrow(QV$adaptation_reassignment_candidates) else 0,
            qv_value(QV$adaptation_diagnostic_esem_status),
            if(length(data_gate)) paste(data_gate,collapse="; ") else "None",allow,decision),
    stringsAsFactors=FALSE
  )
  qv_set_module("Adaptation structural diagnostic review", "AVAILABLE", reason, decision)
  qv_log(if(eligible) "REVIEW" else "INFO", "Adaptation workflow", "Structural diagnostic review", reason,
         "Do not change the original factor structure automatically. Redevelopment proceeds only when explicitly authorized; AUTO remains a human-decision gate.", decision)
  TRUE
}
