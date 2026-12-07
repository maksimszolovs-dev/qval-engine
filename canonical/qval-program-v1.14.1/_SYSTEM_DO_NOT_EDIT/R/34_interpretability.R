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
# MODULE 14 — SCORE INTERPRETABILITY & REFERENCE VALUES
# ==============================================================================

qv_int_skew <- function(x) {
  x <- qv_safe_numeric(x); x <- x[is.finite(x)]
  n <- length(x); if (n < 3L) return(NA_real_)
  s <- stats::sd(x); if (!is.finite(s) || s == 0) return(NA_real_)
  m <- mean(x)
  (n/((n-1)*(n-2))) * sum(((x-m)/s)^3)
}

qv_int_percentiles <- function(x, probs=c(.05,.10,.25,.50,.75,.90,.95)) {
  x <- qv_safe_numeric(x); x <- x[is.finite(x)]
  if (!length(x)) return(rep(NA_real_,length(probs)))
  as.numeric(stats::quantile(x,probs=probs,na.rm=TRUE,names=FALSE,type=7))
}

qv_int_native_range <- function(score) {
  method <- toupper(qv_get_setting("Final_Score_Method", qv_get_setting("Provisional_Score_Method","Mean")))
  if (score == "Score_Total") {
    # Total is equal-domain mean by default and therefore remains on native item scale.
    mins <- suppressWarnings(as.numeric(QV$items$Min_Value[match(QV$final_items,as.character(QV$items$Item))]))
    maxs <- suppressWarnings(as.numeric(QV$items$Max_Value[match(QV$final_items,as.character(QV$items$Item))]))
    return(c(min=min(mins,na.rm=TRUE),max=max(maxs,na.rm=TRUE)))
  }
  dom <- sub("^Score_","",score)
  idx <- match(dom,QV$final_score_map$Factor)
  if (is.na(idx)) return(c(min=NA_real_,max=NA_real_))
  its <- strsplit(QV$final_score_map$Items[idx],", ",fixed=TRUE)[[1]]
  mins <- suppressWarnings(as.numeric(QV$items$Min_Value[match(its,as.character(QV$items$Item))]))
  maxs <- suppressWarnings(as.numeric(QV$items$Max_Value[match(its,as.character(QV$items$Item))]))
  if (method == "SUM") return(c(min=sum(mins,na.rm=TRUE),max=sum(maxs,na.rm=TRUE)))
  c(min=min(mins,na.rm=TRUE),max=max(maxs,na.rm=TRUE))
}

qv_int_grouping_allowed <- function(var) {
  if (is.null(QV$mi_summary) || !nrow(QV$mi_summary)) return(list(ok=FALSE,reason="Measurement-invariance results unavailable."))
  z <- QV$mi_summary[as.character(QV$mi_summary$Group_Variable)==var,,drop=FALSE]
  if (!nrow(z)) return(list(ok=FALSE,reason="Grouping variable was not evaluated for measurement invariance."))
  dec <- paste(z$Overall_Decision,collapse="; ")
  ok <- grepl("STRICT INVARIANCE SUPPORTED",dec,fixed=TRUE) ||
    grepl("SCALAR/STRONG INVARIANCE SUPPORTED",dec,fixed=TRUE) ||
    grepl("SCALAR INVARIANCE SUPPORTED",dec,fixed=TRUE) ||
    grepl("BINARY JOINT STRONG INVARIANCE SUPPORTED",dec,fixed=TRUE)
  list(ok=ok,reason=if(ok) dec else paste0("Reference comparisons withheld because a strong/scalar-equivalent invariance level was not supported: ",dec))
}

qv_run_interpretability <- function() {
  if (is.null(QV$final_scores) || !nrow(QV$final_scores)) {
    qv_set_module("Score interpretability & reference values","SKIPPED","Final scores are unavailable.","")
    return(FALSE)
  }
  ids <- qv_get_setting("ID_Variable","ID")
  score_cols <- grep("^Score_",names(QV$final_scores),value=TRUE)
  score_cols <- score_cols[!grepl("_0_100$",score_cols)]
  if (!length(score_cols)) return(FALSE)

  # Overall score distributions and empirical reference percentiles.
  rows <- list(); pct_rows <- list(); ctx_rows <- list()
  probs <- c(.05,.10,.25,.50,.75,.90,.95); labs <- c("P5","P10","P25","P50","P75","P90","P95")
  for (i in seq_along(score_cols)) {
    sc <- score_cols[i]; x <- qv_safe_numeric(QV$final_scores[[sc]]); v <- x[is.finite(x)]
    nr <- qv_int_native_range(sc); span <- nr["max"]-nr["min"]
    floor_p <- if(length(v)&&is.finite(nr["min"])) 100*mean(abs(v-nr["min"])<1e-8) else NA_real_
    ceil_p <- if(length(v)&&is.finite(nr["max"])) 100*mean(abs(v-nr["max"])<1e-8) else NA_real_
    q <- qv_int_percentiles(v,probs)
    score_domain <- sub("^Score_","",sc)
    jmap <- match(score_domain, QV$final_score_map$Factor)
    score_items <- if(!is.na(jmap)) strsplit(QV$final_score_map$Items[jmap],", ",fixed=TRUE)[[1]] else character()
    pop_label <- if(length(score_items) && any(score_items %in% qv_conditional_items(QV$final_items))) "ELIGIBLE PARTICIPANTS ONLY" else "ALL PARTICIPANTS WITH SCORABLE DATA"
    rows[[i]] <- data.frame(Score=sc,N=length(v),Eligibility_Population=pop_label,Mean=round(mean(v),3),SD=round(stats::sd(v),3),Median=round(stats::median(v),3),Q1=round(q[3],3),Q3=round(q[5],3),IQR=round(q[5]-q[3],3),Skewness=round(qv_int_skew(v),3),Observed_Min=round(min(v),3),Observed_Max=round(max(v),3),Theoretical_Min=round(nr["min"],3),Theoretical_Max=round(nr["max"],3),Floor_Percent=round(floor_p,2),Ceiling_Percent=round(ceil_p,2),Floor_Ceiling_Assessment=ifelse((is.finite(floor_p)&&floor_p>15)||(is.finite(ceil_p)&&ceil_p>15),"REVIEW >15% AT SCORE BOUNDARY","NO MAJOR SCORE-LEVEL FLOOR/CEILING"),stringsAsFactors=FALSE)
    pct_rows[[i]] <- data.frame(Score=sc,Percentile=labs,Probability=probs,Reference_Value=round(q,3),Reference_Sample_N=length(v),Interpretation="Empirical study-sample percentile; not a clinical or normative threshold",stringsAsFactors=FALSE)
    sem <- mdc <- mic <- NA_real_; micstat <- "Not available"
    if(!is.null(QV$test_retest_reliability)&&nrow(QV$test_retest_reliability)) {j<-match(sc,QV$test_retest_reliability$Score);if(!is.na(j)){sem<-QV$test_retest_reliability$SEM[j];mdc<-QV$test_retest_reliability$MDC95[j]}}
    if(!is.null(QV$responsiveness_mic)&&nrow(QV$responsiveness_mic)) {j<-match(sc,QV$responsiveness_mic$Score);if(!is.na(j)){mic<-QV$responsiveness_mic$Candidate_MIC[j];if(is.finite(mic)&&mic>0)micstat<-"Candidate MIC available" else {mic<-NA_real_;micstat<-"MIC not estimable/interpretable"}}}
    ctx_rows[[i]] <- data.frame(Score=sc,Native_Range=round(span,3),SEM=round(sem,3),MDC95=round(mdc,3),MDC95_Percent_Range=ifelse(is.finite(mdc)&&is.finite(span)&&span>0,round(100*mdc/span,1),NA_real_),Candidate_MIC=round(mic,3),MIC_Status=micstat,Individual_Interpretation=if(!is.finite(mdc))"Measurement-error context unavailable" else if(!is.finite(mic))"Use MDC95 for detectable-change context; no defensible MIC available" else if(mic>mdc)"Candidate MIC exceeds MDC95" else "Candidate MIC is below MDC95 — minimal important individual change is not distinguishable from error",stringsAsFactors=FALSE)
  }
  QV$interpretability_distributions <- do.call(rbind,rows)
  QV$interpretability_percentiles <- do.call(rbind,pct_rows)
  QV$interpretability_measurement_context <- do.call(rbind,ctx_rows)

  # Reference values by grouping variables are produced only after scalar/strong invariance.
  refs <- list(); ref_status <- list(); k <- 0L
  group_dat <- qv_group_equivalence_join(QV$main_scored)
  group_vars <- qv_group_equivalence_selected("Measurement_Invariance")
  group_vars <- group_vars[group_vars %in% names(group_dat)]
  for (g in group_vars) {
    allow <- qv_int_grouping_allowed(g)
    ref_status[[length(ref_status)+1L]] <- data.frame(Grouping_Variable=g,Reference_Values_Allowed=ifelse(allow$ok,"YES","NO"),Reason=allow$reason,stringsAsFactors=FALSE)
    if (!allow$ok) next
    gv <- as.character(group_dat[[g]])
    for (lev in unique(gv[!is.na(gv)&nzchar(gv)])) for (sc in score_cols) {
      x <- qv_safe_numeric(QV$final_scores[[sc]]); v <- x[gv==lev & is.finite(x)]
      if(!length(v)) next
      q <- qv_int_percentiles(v,c(.10,.25,.50,.75,.90))
      k<-k+1L; refs[[k]]<-data.frame(Grouping_Variable=g,Group=lev,Score=sc,N=length(v),Mean=round(mean(v),3),SD=round(stats::sd(v),3),Median=round(q[3],3),P10=round(q[1],3),P25=round(q[2],3),P75=round(q[4],3),P90=round(q[5],3),Interpretation="Descriptive study-sample reference only; group comparisons are permissible because a strong/scalar-equivalent invariance level was supported",stringsAsFactors=FALSE)
    }
  }
  QV$interpretability_group_references <- if(length(refs))do.call(rbind,refs) else data.frame(Message="No invariant grouping variable available for stratified reference values.")
  QV$interpretability_reference_status <- if(length(ref_status))do.call(rbind,ref_status) else data.frame(Message="No grouping variables requested for reference values.")

  QV$interpretability_summary <- data.frame(Metric=c("Final scores summarized","Reference sample","Empirical percentile set","Score-level floor/ceiling review threshold","Stratified reference values","Clinical/normative cut-offs generated","Automatic qualitative labels"),Value=c(length(score_cols),if(qv_has_conditional_items(QV$final_items)) "Score-specific eligible populations; conditional-domain reference values use eligible participants only" else paste0("Full final-score study sample; N up to ",nrow(QV$final_scores)),"P5, P10, P25, P50, P75, P90, P95","15% at exact theoretical score boundary",ifelse(length(refs),paste(unique(QV$interpretability_group_references$Grouping_Variable),collapse=", "),"None — invariance requirement not met or no grouping variable"),"NO","NO"),stringsAsFactors=FALSE)
  QV$interpretability_decision <- "REFERENCE VALUES AVAILABLE — DESCRIPTIVE / STUDY-SAMPLE INTERPRETATION ONLY"
  qv_set_module("Score interpretability & reference values","AVAILABLE",QV$interpretability_decision,paste0("scores=",length(score_cols)))
  TRUE
}
