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
# QuestionnaireValidator v1.14.0 - ESEM structural representation
# NEW: target-rotated sensitivity in the untouched CFA sample.
# REVISED_POST_HOC: target-rotated post-hoc structural representation of the
# researcher-specified retained item/factor map as a routine post-hoc
# structural sensitivity analysis whenever technically eligible.
# ==============================================================================

qv_esem_factor_number <- function(x) {
  suppressWarnings(as.integer(gsub("[^0-9]", "", as.character(x))))
}

qv_esem_mode <- function() {
  if(qv_is_revised_posthoc()) "REVISED_POST_HOC" else "NEW_SENSITIVITY"
}

qv_esem_eligibility <- function() {
  lv <- tryCatch(utils::packageVersion("lavaan"), error=function(e) package_version("0.0-0"))
  if (lv < package_version("0.6-19"))
    return(list(ok=FALSE,status="UPDATE REQUIRED",reason=paste0("Installed lavaan version ",lv," is too old for the QVal ESEM implementation. Update lavaan to >= 0.6-19.")))

  if(qv_is_revised_posthoc()) {
    if (is.null(QV$cfa_fit) || !inherits(QV$cfa_fit,"lavaan") || is.null(QV$cfa_fit_summary) || !nrow(QV$cfa_fit_summary))
      return(list(ok=FALSE,status="NOT AVAILABLE",reason="The revised post-hoc CFA was not successfully estimated."))
    retained <- as.character(QV$revised_posthoc_map$Item)
    if (length(retained) < 6L) return(list(ok=FALSE,status="NOT AVAILABLE",reason="Too few retained indicators for the post-hoc ESEM representation."))
    if (qv_has_continuous_and_categorical(retained))
      return(list(ok=FALSE,status="NOT SUPPORTED",reason="Mixed-indicator ESEM has not passed numerical validation; this optional sensitivity analysis is unavailable, while Revised CFA remains supported."))
    k <- length(unique(as.character(QV$revised_posthoc_map$Revised_Factor)))
    if (!is.finite(k) || k < 2L) return(list(ok=FALSE,status="NOT AVAILABLE",reason="At least two researcher-specified factors are required."))
    return(list(ok=TRUE,status="ROUTINE REVISED-POST-HOC DIAGNOSTIC",reason=paste0("REVISED_POST_HOC routinely evaluates a target-rotated ",k,"-factor ESEM representation after the researcher-specified CFA. ESEM is diagnostic post-hoc evidence and never changes scoring automatically.")))
  }

  if (!qv_is_new_questionnaire()) return(list(ok=FALSE,status="NOT APPLICABLE",reason="ESEM is available for NEW and REVISED_POST_HOC workflows only."))
  if (is.null(QV$cfa_fit) || !inherits(QV$cfa_fit,"lavaan") || is.null(QV$cfa_fit_summary) || !nrow(QV$cfa_fit_summary))
    return(list(ok=FALSE,status="NOT AVAILABLE",reason="Independent CFA was not successfully estimated."))
  if (!identical(qv_value(QV$cfa_decision), "MODEL REQUIRES REVIEW"))
    return(list(ok=FALSE,status="NOT INDICATED",reason="Independent CFA did not require structural review; ESEM is not run routinely."))
  if (is.null(QV$efa_primary_loadings) || !nrow(QV$efa_primary_loadings))
    return(list(ok=FALSE,status="NOT AVAILABLE",reason="Primary EFA loadings are unavailable."))
  cross_n <- if ("Cross_Loading_ge_30" %in% names(QV$efa_primary_loadings)) sum(QV$efa_primary_loadings$Cross_Loading_ge_30 %in% TRUE,na.rm=TRUE) else 0L
  if (cross_n < 1L)
    return(list(ok=FALSE,status="NOT INDICATED",reason="The EFA did not identify a meaningful cross-loading (secondary |loading| >= .30)."))
  retained <- as.character(QV$cfa_retained_items)
  if (length(retained) < 6L) return(list(ok=FALSE,status="NOT AVAILABLE",reason="Too few retained indicators for the ESEM sensitivity model."))
  if (qv_has_continuous_and_categorical(retained))
    return(list(ok=FALSE,status="NOT SUPPORTED",reason="Mixed-indicator ESEM has not passed numerical validation; this optional sensitivity analysis is unavailable, while Revised CFA remains supported."))
  k <- suppressWarnings(as.integer(QV$efa_primary_n))
  if (!is.finite(k) || k < 2L) k <- suppressWarnings(as.integer(QV$efa_parallel_n))
  if (!is.finite(k) || k < 2L) return(list(ok=FALSE,status="NOT AVAILABLE",reason="At least two EFA-derived factors are required."))
  list(ok=TRUE,status="ELIGIBLE",reason=paste0("CFA requires review and EFA identified ",cross_n," meaningful cross-loading item(s)."))
}

qv_esem_target_assignments <- function(items) {
  if(qv_is_revised_posthoc()) {
    labs <- unique(as.character(QV$revised_posthoc_map$Revised_Factor))
    a <- as.character(QV$revised_posthoc_map$Revised_Factor[match(items,QV$revised_posthoc_map$Item)])
    return(list(assignments=a,labels=labs))
  }
  pf <- as.character(QV$efa_primary_loadings$Primary_Factor[match(items,QV$efa_primary_loadings$Item)])
  k <- suppressWarnings(as.integer(QV$efa_primary_n)); if(!is.finite(k)||k<2L) k <- suppressWarnings(as.integer(QV$efa_parallel_n))
  labs <- paste0("F",seq_len(k))
  list(assignments=gsub("^Factor_","F",pf),labels=labs)
}

qv_esem_build_target <- function(items, k=NULL) {
  ta <- qv_esem_target_assignments(items)
  labels <- as.character(ta$labels)
  if(is.null(k) || !is.finite(k)) k <- length(labels)
  if(length(labels)!=k) labels <- labels[seq_len(min(length(labels),k))]
  facs <- paste0("Factor_",seq_len(k))
  target <- matrix(0,nrow=length(items),ncol=k,dimnames=list(items,facs))
  mask <- matrix(1,nrow=length(items),ncol=k,dimnames=list(items,facs))
  pnum <- match(as.character(ta$assignments),labels)
  for(i in seq_along(items)) {
    if(is.finite(pnum[i]) && pnum[i] >= 1L && pnum[i] <= k) {
      target[i,pnum[i]] <- 0
      mask[i,pnum[i]] <- 0
    }
  }
  list(target=target,mask=mask,primary_number=pnum,factors=facs,factor_labels=labels,assignments=as.character(ta$assignments))
}

qv_esem_build_model <- function(items,k,include_documented_residuals=FALSE) {
  facs <- paste0("Factor_",seq_len(k))
  lhs <- paste0('efa("esem")*',facs,collapse=" + ")
  lines <- paste0(lhs," =~ ",paste(items,collapse=" + "))
  if(isTRUE(include_documented_residuals) && !is.null(QV$cfa_applied_residual_covariances) && is.data.frame(QV$cfa_applied_residual_covariances) && nrow(QV$cfa_applied_residual_covariances)) {
    rc <- QV$cfa_applied_residual_covariances
    rr <- paste0(as.character(rc$Item_1)," ~~ ",as.character(rc$Item_2))
    lines <- paste(c(lines,rr),collapse="\n")
  }
  lines
}

qv_esem_fit_capture <- function(dat_items, model_syntax, retained, target, mask, rstarts=50L) {
  warns <- character()
  mode <- qv_response_mode(retained)
  fit <- withCallingHandlers(
    tryCatch({
      args <- list(
        model=model_syntax, data=dat_items,
        rotation="pst",
        rotation.args=list(target=target,target.mask=mask,rstarts=as.integer(rstarts),row.weights="none",std.ov=TRUE,order.lv.by="none"),
        std.lv=FALSE
      )
      if (identical(mode,"CONTINUOUS")) {
        args$estimator <- "MLR"; args$missing <- "fiml"
      } else {
        args$ordered <- retained; args$estimator <- "WLSMV"; args$missing <- "pairwise"; args$parameterization <- "delta"
      }
      do.call("cfa", args, envir = asNamespace("lavaan"))
    }, error=function(e)e),
    warning=function(w){ warns <<- c(warns,conditionMessage(w)); invokeRestart("muffleWarning") }
  )
  list(fit=fit,warnings=unique(warns))
}

qv_esem_display_factor <- function(lhs,target_info) {
  j <- match(as.character(lhs),target_info$factors)
  out <- as.character(lhs)
  ok <- !is.na(j) & j>=1L & j<=length(target_info$factor_labels)
  out[ok] <- target_info$factor_labels[j[ok]]
  out
}

qv_esem_extract_loadings <- function(fit, items, target_info) {
  ss <- tryCatch(lavaan::standardizedSolution(fit,type="std.all",se=TRUE,zstat=TRUE,pvalue=TRUE,ci=TRUE,level=.95),error=function(e)data.frame())
  if(!nrow(ss)) return(data.frame())
  z <- ss[ss$op=="=~" & ss$rhs %in% items,intersect(c("lhs","rhs","est.std","se","z","pvalue","ci.lower","ci.upper"),names(ss)),drop=FALSE]
  if(!nrow(z)) return(data.frame())
  out <- lapply(seq_along(items),function(i){
    it <- items[i]; expected_num <- target_info$primary_number[i]; expected <- if(is.finite(expected_num)) paste0("Factor_",expected_num) else NA_character_
    q <- z[z$rhs==it,,drop=FALSE]
    vals <- suppressWarnings(as.numeric(q$est.std)); names(vals) <- as.character(q$lhs)
    prim <- if(!is.na(expected) && expected %in% names(vals)) vals[expected] else NA_real_
    others <- vals[names(vals)!=expected]
    if(length(others) && any(is.finite(others))) {
      j <- which.max(abs(others)); sf_internal <- names(others)[j]; sl <- as.numeric(others[j])
    } else { sf_internal <- NA_character_; sl <- NA_real_ }
    meaningful <- is.finite(sl) && abs(sl)>=.30
    near_equal <- meaningful && is.finite(prim) && abs(abs(prim)-abs(sl))<.10
    exceeds <- meaningful && is.finite(prim) && abs(sl)>abs(prim)
    review <- if(exceeds) "Secondary loading exceeds target loading" else if(near_equal) "Near-equal cross-loading" else if(meaningful) "Meaningful cross-loading" else if(is.finite(prim) && abs(prim)<.40) "Target loading < .40" else ""
    prow <- q[q$lhs==expected,,drop=FALSE]
    pf_display <- if(is.finite(expected_num) && expected_num<=length(target_info$factor_labels)) target_info$factor_labels[expected_num] else expected
    sf_display <- if(meaningful) qv_esem_display_factor(sf_internal,target_info) else NA_character_
    data.frame(
      Factor=pf_display,Item=it,
      Primary_Loading=round(prim,3),
      Primary_95CI=if(nrow(prow)&&all(c("ci.lower","ci.upper")%in%names(prow))&&is.finite(prow$ci.lower[1])&&is.finite(prow$ci.upper[1])) paste0("[",sprintf("%.3f",prow$ci.lower[1]),", ",sprintf("%.3f",prow$ci.upper[1]),"]") else "NA",
      Secondary_Factor=if(meaningful) sf_display else NA_character_,
      Secondary_Loading=if(meaningful) round(sl,3) else NA_real_,
      Strongest_Secondary_Factor_All=if(!is.na(sf_internal)) qv_esem_display_factor(sf_internal,target_info) else NA_character_,
      Strongest_Secondary_Loading_All=round(sl,3),
      Review=review,
      stringsAsFactors=FALSE
    )
  })
  do.call(rbind,out)
}

qv_esem_extract_crossloading_signals <- function(fit, items, target_info, threshold=.30) {
  ss <- tryCatch(lavaan::standardizedSolution(fit,type="std.all",se=TRUE,zstat=TRUE,pvalue=TRUE,ci=TRUE,level=.95),error=function(e)data.frame())
  if(!nrow(ss)) return(data.frame())
  z <- ss[ss$op=="=~" & ss$rhs %in% items,intersect(c("lhs","rhs","est.std"),names(ss)),drop=FALSE]
  if(!nrow(z)) return(data.frame())
  out <- list(); kk <- 0L
  for(i in seq_along(items)) {
    it <- items[i]; expected_num <- target_info$primary_number[i]; expected <- if(is.finite(expected_num)) paste0("Factor_",expected_num) else NA_character_
    q <- z[z$rhs==it,,drop=FALSE]; vals <- suppressWarnings(as.numeric(q$est.std)); names(vals) <- as.character(q$lhs)
    prim <- if(!is.na(expected) && expected %in% names(vals)) vals[expected] else NA_real_
    if(!is.finite(prim)) next
    pf <- if(is.finite(expected_num) && expected_num<=length(target_info$factor_labels)) target_info$factor_labels[expected_num] else expected
    others <- vals[names(vals)!=expected]
    if(!length(others)) next
    for(sf_internal in names(others)) {
      sl <- as.numeric(others[[sf_internal]])
      if(!is.finite(sl) || abs(sl) < threshold || abs(sl) > abs(prim)) next
      kk <- kk + 1L
      out[[kk]] <- data.frame(
        Item=it, Factor=pf, Primary_Loading=round(prim,3),
        Secondary_Factor=qv_esem_display_factor(sf_internal,target_info),
        Secondary_Loading=round(sl,3),
        Review=if(abs(abs(prim)-abs(sl))<.10) "Near-equal cross-loading" else "Meaningful cross-loading",
        stringsAsFactors=FALSE
      )
    }
  }
  if(length(out)) do.call(rbind,out) else data.frame()
}

qv_esem_extract_factor_correlations <- function(fit,target_info=NULL) {
  m <- tryCatch(lavaan::lavInspect(fit,"cor.lv"),error=function(e)NULL)
  if(is.list(m) && length(m)) m <- m[[1]]
  if(is.null(m) || !is.matrix(m) || nrow(m)<2L) return(qv_cfa_extract_factor_correlations(fit))
  rn <- rownames(m); cn <- colnames(m)
  if(!is.null(target_info)) { rn <- qv_esem_display_factor(rn,target_info); cn <- qv_esem_display_factor(cn,target_info) }
  rows <- list(); kk <- 0L
  for(i in seq_len(nrow(m)-1L)) for(j in (i+1L):ncol(m)) {
    kk <- kk+1L; r <- suppressWarnings(as.numeric(m[i,j]))
    rows[[kk]] <- data.frame(Factor_1=rn[i],Factor_2=cn[j],Estimate=NA_real_,SE=NA_real_,z=NA_real_,p=NA_real_,Standardized_Correlation=round(r,4),High_Factor_Correlation_ge_85=is.finite(r)&&abs(r)>=.85,stringsAsFactors=FALSE)
  }
  if(length(rows)) do.call(rbind,rows) else data.frame()
}

qv_esem_max_abs_factor_correlation <- function(tab) {
  if(is.null(tab)||!is.data.frame(tab)||!nrow(tab)||!"Standardized_Correlation"%in%names(tab)) return(NA_real_)
  x <- abs(suppressWarnings(as.numeric(tab$Standardized_Correlation)))
  if(any(is.finite(x))) max(x,na.rm=TRUE) else NA_real_
}

qv_esem_fit_assessment <- function(fitrow) {
  a <- qv_cfa_model_assessment(fitrow)
  if(a=="SUPPORTED / STRONG DESCRIPTIVE FIT") "Good fit"
  else if(a=="SUPPORTED WITH REVIEW") "Acceptable fit with review"
  else if(a=="CANNOT ANALYSE") "Could not be evaluated"
  else "Poor fit"
}

# Absence of incremental fit improvement is not evidence of misspecification.
qv_esem_limited_improvement_message <- function(cfa) {
  assessment <- qv_esem_fit_assessment(cfa)
  if(assessment %in% c("Good fit", "Acceptable fit with review"))
    "ESEM PROVIDES LIMITED ADDITIONAL FIT IMPROVEMENT — CFA GLOBAL FIT IS ADEQUATE; REVIEW ITEM-LEVEL COMPLEXITY AND FACTOR DISTINCTNESS"
  else
    "ESEM PROVIDES LIMITED FIT IMPROVEMENT — CFA FIT REQUIRES REVIEW; THE SOURCE OF MISFIT IS NOT ESTABLISHED BY THIS COMPARISON"
}

qv_esem_primary_retention_summary <- function(loadings) {
  if(is.null(loadings)||!is.data.frame(loadings)||!nrow(loadings)) return(data.frame())
  prim_ok <- is.finite(loadings$Primary_Loading) & abs(loadings$Primary_Loading)>=.40
  sec <- if("Strongest_Secondary_Loading_All" %in% names(loadings)) suppressWarnings(as.numeric(loadings$Strongest_Secondary_Loading_All)) else suppressWarnings(as.numeric(loadings$Secondary_Loading))
  primary_strongest <- !is.finite(sec) | !is.finite(loadings$Primary_Loading) | abs(loadings$Primary_Loading)>=abs(sec)
  data.frame(
    Metric=c("Items with target loading >= .40","Items whose strongest displayed loading remains on target factor","Meaningful secondary loadings >= .30","Secondary loading exceeds target loading"),
    Value=c(sum(prim_ok,na.rm=TRUE),sum(primary_strongest,na.rm=TRUE),sum(is.finite(sec)&abs(sec)>=.30,na.rm=TRUE),sum(is.finite(sec)&is.finite(loadings$Primary_Loading)&abs(sec)>abs(loadings$Primary_Loading),na.rm=TRUE)),
    Denominator=c(nrow(loadings),nrow(loadings),nrow(loadings),nrow(loadings)),
    Percent=round(100*c(mean(prim_ok,na.rm=TRUE),mean(primary_strongest,na.rm=TRUE),mean(is.finite(sec)&abs(sec)>=.30,na.rm=TRUE),mean(is.finite(sec)&is.finite(loadings$Primary_Loading)&abs(sec)>abs(loadings$Primary_Loading),na.rm=TRUE)),1),
    stringsAsFactors=FALSE)
}

qv_esem_split_stability <- function(items,k,targ,model,dat) {
  # ESEM is computationally intensive. QVal uses 10 repeated 50:50 splits
  # (20 fits) as a screening-level internal stability audit; parameters are fixed.
  B <- 10L; seed <- 2026L; n <- nrow(dat)
  if(n < 2L*max(50L,length(items))) {
    QV$esem_stability_status <- "NOT RECOMMENDED — HALF-SAMPLES TOO SMALL FOR SCREENING-LEVEL ESEM STABILITY"
    QV$esem_stability_summary <- data.frame()
    QV$esem_stability_loadings <- data.frame()
    return(FALSE)
  }
  set.seed(seed)
  rows <- list(); loads <- list(); idx <- 0L
  for(b in seq_len(B)) {
    a <- sort(sample.int(n,floor(n/2),replace=FALSE)); halves <- list(A=a,B=setdiff(seq_len(n),a))
    for(h in names(halves)) {
      idx <- idx+1L; dd <- dat[halves[[h]],,drop=FALSE]
      cap <- qv_esem_fit_capture(dd,model,items,targ$target,targ$mask,rstarts=10L)
      fit <- cap$fit
      if(inherits(fit,"lavaan")) {
        adm <- qv_revised_posthoc_admissibility(fit,cap$warnings)
        fr <- qv_cfa_extract_fit(fit,paste0("ESEM split ",b,h),length(items))
        rows[[idx]] <- data.frame(Split=b,Half=h,Converged=isTRUE(adm$Converged),Admissible=isTRUE(adm$Admissible),CFI=fr$CFI[1],TLI=fr$TLI[1],RMSEA=fr$RMSEA[1],SRMR=fr$SRMR[1],stringsAsFactors=FALSE)
        if(isTRUE(adm$Admissible)) {
          ld <- qv_esem_extract_loadings(fit,items,targ)
          if(nrow(ld)) { ld$Split<-b; ld$Half<-h; loads[[length(loads)+1L]]<-ld }
        }
      } else {
        rows[[idx]] <- data.frame(Split=b,Half=h,Converged=FALSE,Admissible=FALSE,CFI=NA_real_,TLI=NA_real_,RMSEA=NA_real_,SRMR=NA_real_,stringsAsFactors=FALSE)
      }
    }
  }
  rr <- do.call(rbind,rows); QV$esem_split_results <- rr
  adm <- rr$Admissible %in% TRUE; conv <- rr$Converged %in% TRUE
  qq <- function(x,p){x<-x[is.finite(x)];if(!length(x))NA_real_ else as.numeric(stats::quantile(x,p,na.rm=TRUE,names=FALSE))}
  mt <- do.call(rbind,lapply(c("CFI","TLI","RMSEA","SRMR"),function(m){x<-rr[[m]][adm];data.frame(Metric=m,Median=round(if(length(x))median(x,na.rm=TRUE)else NA_real_,3),P10=round(qq(x,.10),3),P90=round(qq(x,.90),3),stringsAsFactors=FALSE)}))
  mt <- rbind(mt,data.frame(Metric="Converged ESEM fits",Median=paste0(sum(conv),"/",nrow(rr)," (",sprintf("%.1f",100*mean(conv)),"%)"),P10="—",P90="—",stringsAsFactors=FALSE),data.frame(Metric="Admissible ESEM fits",Median=paste0(sum(adm),"/",nrow(rr)," (",sprintf("%.1f",100*mean(adm)),"%)"),P10="—",P90="—",stringsAsFactors=FALSE))
  QV$esem_stability_summary <- mt
  if(length(loads)) {
    ll <- do.call(rbind,loads)
    itab <- do.call(rbind,lapply(items,function(it){
      z<-ll[ll$Item==it,,drop=FALSE]; p<-suppressWarnings(as.numeric(z$Primary_Loading)); s<-suppressWarnings(as.numeric(z$Strongest_Secondary_Loading_All));
      p<-p[is.finite(p)]; s2<-s[is.finite(s)]
      data.frame(Item=it,Target_Factor=targ$assignments[match(it,items)],Median_Target_Loading=round(if(length(p))median(p)else NA_real_,3),Target_P10=round(qq(p,.10),3),Target_P90=round(qq(p,.90),3),Target_Loading_ge_40_Percent=round(if(length(p))100*mean(abs(p)>=.40)else NA_real_,1),Meaningful_Secondary_ge_30_Percent=round(if(length(s2))100*mean(abs(s2)>=.30)else 0,1),stringsAsFactors=FALSE)
    }))
    QV$esem_stability_loadings <- itab
  } else QV$esem_stability_loadings <- data.frame()
  admpct <- 100*mean(adm)
  # Screening-level stability must reflect both admissibility and between-split
  # variability. A high admissibility rate alone is not sufficient when the
  # lower/upper tails of the fit distribution are highly variable. These are
  # descriptive internal-stability guides, not universal psychometric cut-offs.
  cfi_p10 <- qq(rr$CFI[adm], .10)
  tli_p10 <- qq(rr$TLI[adm], .10)
  rmsea_p90 <- qq(rr$RMSEA[adm], .90)
  srmr_p90 <- qq(rr$SRMR[adm], .90)
  fit_tail_stable <- is.finite(cfi_p10) && is.finite(tli_p10) && is.finite(rmsea_p90) && is.finite(srmr_p90) &&
    cfi_p10 >= .85 && tli_p10 >= .80 && rmsea_p90 <= .10 && srmr_p90 <= .10
  QV$esem_stability_status <- if(admpct >= 90 && fit_tail_stable) {
    "SCREENING-LEVEL INTERNAL ESEM STABILITY SUPPORTED"
  } else if(admpct >= 90) {
    "SCREENING-LEVEL ESEM STABILITY MIXED — FIT VARIES ACROSS SPLITS"
  } else if(admpct >= 75) {
    "SCREENING-LEVEL ESEM STABILITY REQUIRES CAUTION"
  } else {
    "SCREENING-LEVEL ESEM STABILITY NOT SUPPORTED"
  }
  TRUE
}

qv_run_esem <- function() {
  elig <- qv_esem_eligibility()
  QV$esem_mode <- qv_esem_mode()
  QV$esem_eligible <- isTRUE(elig$ok); QV$esem_eligibility_status <- elig$status; QV$esem_eligibility_reason <- elig$reason
  if(!isTRUE(elig$ok)) {
    qv_set_module("ESEM structural sensitivity","SKIPPED",elig$reason,elig$status)
    QV$esem_decision <- elig$status
    return(FALSE)
  }
  if(qv_is_revised_posthoc()) {
    items <- as.character(QV$revised_posthoc_map$Item)
    k <- length(unique(as.character(QV$revised_posthoc_map$Revised_Factor)))
    sample_dat <- QV$main_scored
  } else {
    items <- as.character(QV$cfa_retained_items)
    k <- suppressWarnings(as.integer(QV$efa_primary_n)); if(!is.finite(k)||k<2L) k <- suppressWarnings(as.integer(QV$efa_parallel_n))
    sample_dat <- QV$cfa_sample
  }
  n <- nrow(sample_dat); ratio <- if(length(items)) n/length(items) else NA_real_
  complexity <- if(is.finite(ratio)&&ratio<5) "HIGH COMPLEXITY — INTERPRET AS SENSITIVITY ONLY" else if(is.finite(ratio)&&ratio<8) "MODERATE COMPLEXITY" else "STANDARD COMPLEXITY"
  QV$esem_complexity_status <- complexity
  scored <- paste0(items,"__SCORED")
  if(any(!scored %in% names(sample_dat))) {
    QV$esem_decision <- "NOT AVAILABLE"; QV$esem_eligibility_reason <- "Scored item columns are unavailable in the ESEM analysis sample."
    qv_set_module("ESEM structural sensitivity","SKIPPED",QV$esem_eligibility_reason,QV$esem_decision); return(FALSE)
  }
  dat <- as.data.frame(sample_dat[,scored,drop=FALSE]); names(dat)<-items; dat[]<-lapply(dat,qv_safe_numeric)
  targ <- qv_esem_build_target(items,k)
  model <- qv_esem_build_model(items,k,include_documented_residuals=qv_is_revised_posthoc())
  QV$esem_target_info <- targ; QV$esem_target_matrix <- targ$target; QV$esem_target_mask <- targ$mask; QV$esem_model_syntax <- model
  cap <- qv_esem_fit_capture(dat,model,items,targ$target,targ$mask,rstarts=50L); QV$esem_estimation_warnings <- cap$warnings
  fit <- cap$fit
  if(inherits(fit,"error") || !inherits(fit,"lavaan")) {
    msg <- if(inherits(fit,"error")) conditionMessage(fit) else "Unknown ESEM estimation failure."
    QV$esem_decision <- "ESEM COULD NOT BE ESTIMATED"
    qv_log("REVIEW","ESEM","Estimation",QV$esem_decision,if(qv_is_revised_posthoc())"Keep the current revised CFA as the active provisional scoring model; ESEM is a structural representation diagnostic." else "Keep CFA as the primary confirmatory result; ESEM is an optional sensitivity analysis.",msg)
    qv_set_module("ESEM structural sensitivity","REVIEW",msg,QV$esem_decision); return(FALSE)
  }
  fitrow <- qv_cfa_extract_fit(fit,if(qv_is_revised_posthoc())paste0("Target-rotated ",k,"-factor post-hoc ESEM representation") else paste0("Target-rotated ",k,"-factor ESEM sensitivity"),length(items))
  if(!isTRUE(fitrow$Converged[1])) {
    QV$esem_decision <- "ESEM DID NOT CONVERGE"; qv_set_module("ESEM structural sensitivity","REVIEW","ESEM did not converge.",QV$esem_decision); return(FALSE)
  }
  adm <- if(qv_is_revised_posthoc()) qv_revised_posthoc_admissibility(fit,cap$warnings) else list(Admissible=TRUE)
  if(qv_is_revised_posthoc() && !isTRUE(adm$Admissible)) {
    QV$esem_decision <- "POST-HOC ESEM SOLUTION IS INADMISSIBLE"
    qv_set_module("ESEM structural sensitivity","REVIEW","The post-hoc ESEM converged but produced an inadmissible solution.",QV$esem_decision)
    return(FALSE)
  }
  QV$esem_fit <- fit; QV$esem_fit_summary <- fitrow
  QV$esem_loadings <- qv_esem_extract_loadings(fit,items,targ)
  QV$esem_crossloading_signals <- qv_esem_extract_crossloading_signals(fit,items,targ)
  QV$esem_factor_correlations <- qv_esem_extract_factor_correlations(fit,targ)
  QV$esem_primary_retention <- qv_esem_primary_retention_summary(QV$esem_loadings)
  cfa <- QV$cfa_fit_summary[1,,drop=FALSE]; esem <- fitrow[1,,drop=FALSE]
  cfa_max <- qv_esem_max_abs_factor_correlation(QV$cfa_factor_correlations)
  esem_max <- qv_esem_max_abs_factor_correlation(QV$esem_factor_correlations)
  cross_n <- if(nrow(QV$esem_loadings)) sum(is.finite(QV$esem_loadings$Secondary_Loading) & abs(QV$esem_loadings$Secondary_Loading)>=.30,na.rm=TRUE) else NA_integer_
  QV$esem_comparison <- data.frame(
    Metric=c("CFI","TLI","RMSEA","SRMR","Maximum absolute factor correlation","Meaningful cross-loadings"),
    CFA=c(round(cfa$CFI[1],3),round(cfa$TLI[1],3),round(cfa$RMSEA[1],3),round(cfa$SRMR[1],3),round(cfa_max,3),0),
    ESEM=c(round(esem$CFI[1],3),round(esem$TLI[1],3),round(esem$RMSEA[1],3),round(esem$SRMR[1],3),round(esem_max,3),cross_n),
    Interpretation=c("Higher is better","Higher is better","Lower is better","Lower is better","Lower may indicate better factor distinctness","CFA restricts non-specified cross-loadings; ESEM estimates them"),
    stringsAsFactors=FALSE
  )
  delta_cfi <- esem$CFI[1]-cfa$CFI[1]; delta_rmsea <- cfa$RMSEA[1]-esem$RMSEA[1]; delta_srmr <- cfa$SRMR[1]-esem$SRMR[1]
  esem_assess <- qv_esem_fit_assessment(esem)
  substantial <- is.finite(delta_cfi)&&is.finite(delta_rmsea)&&is.finite(delta_srmr) && (delta_cfi>=.03 || delta_rmsea>=.03 || delta_srmr>=.03)
  if(qv_is_revised_posthoc()) {
    retained_target <- if(nrow(QV$esem_loadings)) mean(is.finite(QV$esem_loadings$Primary_Loading) & abs(QV$esem_loadings$Primary_Loading)>=.40,na.rm=TRUE) else 0
    sec_all <- if(nrow(QV$esem_loadings) && "Strongest_Secondary_Loading_All" %in% names(QV$esem_loadings)) suppressWarnings(as.numeric(QV$esem_loadings$Strongest_Secondary_Loading_All)) else suppressWarnings(as.numeric(QV$esem_loadings$Secondary_Loading))
    exceeds <- if(nrow(QV$esem_loadings)) mean(is.finite(sec_all)&is.finite(QV$esem_loadings$Primary_Loading)&abs(sec_all)>abs(QV$esem_loadings$Primary_Loading),na.rm=TRUE) else 1
    if(esem_assess %in% c("Good fit","Acceptable fit with review") && substantial && retained_target>=.75 && exceeds<=.25) {
      QV$esem_decision <- "ESEM BETTER REPRESENTS THE PROVISIONAL STRUCTURE — STRICT SIMPLE-STRUCTURE CFA APPEARS TOO RESTRICTIVE"
    } else if(substantial && retained_target>=.60) {
      QV$esem_decision <- paste0("ESEM IMPROVES FIT BUT THE ",k,"-FACTOR REPRESENTATION STILL REQUIRES REVIEW")
    } else if(substantial) {
      QV$esem_decision <- "ESEM IMPROVES FIT BUT TARGET-FACTOR ORGANIZATION IS UNSTABLE"
    } else {
      QV$esem_decision <- qv_esem_limited_improvement_message(cfa)
    }
    qv_esem_split_stability(items,k,targ,model,dat)
  } else {
    if(esem_assess %in% c("Good fit","Acceptable fit with review") && substantial) QV$esem_decision <- "ESEM SUBSTANTIALLY IMPROVES STRUCTURAL FIT — STRICT CFA MAY BE TOO RESTRICTIVE"
    else if(substantial) QV$esem_decision <- "ESEM IMPROVES FIT BUT STRUCTURE STILL REQUIRES REVIEW"
    else QV$esem_decision <- "ESEM PROVIDES LIMITED IMPROVEMENT — CANDIDATE STRUCTURE STILL REQUIRES REVIEW"
  }
  QV$esem_summary <- data.frame(
    Metric=c("Mode","Eligibility","Rationale","Complexity","Factors","Items","Estimator","Rotation","ESEM assessment","Meaningful cross-loadings","Decision"),
    Value=c(QV$esem_mode,elig$status,elig$reason,complexity,k,length(items),if(identical(qv_response_mode(items),"CONTINUOUS"))"MLR" else "WLSMV",if(qv_is_revised_posthoc())"Partially specified target rotation based on the researcher-specified revised factor map; all secondary loadings targeted near zero but estimated" else "Partially specified target rotation (primary EFA loading untargeted; secondary loadings targeted near zero)",esem_assess,cross_n,QV$esem_decision),
    stringsAsFactors=FALSE
  )
  qv_log("REVIEW","ESEM",if(qv_is_revised_posthoc())"Post-hoc structural representation" else "Advanced structural sensitivity",QV$esem_decision,if(qv_is_revised_posthoc())"Interpret ESEM as a post-hoc representation diagnostic. It may show that strict simple-structure CFA is too restrictive, but it does not create independently confirmed scores." else "Interpret ESEM as a sensitivity analysis of the CFA zero-cross-loading assumption; it does not automatically replace the CFA or define final scoring.",complexity)
  qv_set_module("ESEM structural sensitivity","AVAILABLE",elig$reason,QV$esem_decision)
  TRUE
}
