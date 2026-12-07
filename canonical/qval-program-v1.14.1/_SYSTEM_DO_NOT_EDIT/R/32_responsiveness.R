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
# QuestionnaireValidator v1.12.0 - Module 13: Longitudinal Responsiveness + Change Interpretation
# ==============================================================================
# Primary concepts:
#   * Paired baseline-to-follow-up change on the frozen final scoring structure.
#   * Distribution-based responsiveness: Effect Size (mean change / baseline SD)
#     and SRM (mean change / SD of change).
#   * Anchor association: Spearman correlation between ordinal global-change
#     anchor and score change.
#   * Anchor-based candidate MIC: ROC discrimination of "minimally improved"
#     versus "stable/no important change" participants, using Youden's J.
#   * Measurement-error comparison: candidate MIC versus previously estimated
#     test-retest MDC95.
# Important: MIC and MDC answer different questions. No responsiveness result
# changes the final item set or scoring structure automatically.
# ==============================================================================

qv_resp_num_setting <- function(name, default) {
  x <- suppressWarnings(as.numeric(qv_get_setting(name, as.character(default))))
  if (!is.finite(x)) default else x
}

qv_resp_boot_B <- function() {
  max(200L, min(as.integer(qv_resp_num_setting("Responsiveness_Bootstrap_Iterations", 1000)), 5000L))
}

qv_resp_anchor_code <- function(labels) {
  # Input Architecture v2.2 uses a deliberately simple anchor vocabulary.
  # The workbook dropdown restricts values to Stable / Minimally improved.
  lab <- unique(as.character(labels[!is.na(labels) & nzchar(trimws(as.character(labels)))]))
  out <- rep(NA_real_, length(lab)); names(out) <- lab
  z <- toupper(trimws(lab))
  out[z == "STABLE"] <- 0
  out[z == "MINIMALLY IMPROVED"] <- 1
  attr(out, "mode") <- "V2.2 FIXED ANCHOR LABELS"
  out
}

qv_resp_mean_ci <- function(x, conf = .95) {
  x <- x[is.finite(x)]; n <- length(x)
  if (n < 2L) return(c(mean = ifelse(n, mean(x), NA_real_), low = NA_real_, high = NA_real_))
  m <- mean(x); se <- stats::sd(x) / sqrt(n); t <- stats::qt(1 - (1-conf)/2, df = n-1)
  c(mean=m, low=m-t*se, high=m+t*se)
}

qv_resp_auc <- function(y, x) {
  ok <- is.finite(x) & !is.na(y); y <- as.integer(y[ok]); x <- x[ok]
  if (length(unique(y)) != 2L || !all(sort(unique(y)) == c(0L,1L))) return(NA_real_)
  pos <- x[y==1L]; neg <- x[y==0L]
  if (!length(pos) || !length(neg)) return(NA_real_)
  r <- rank(c(pos, neg), ties.method = "average")
  n1 <- length(pos); n0 <- length(neg)
  (sum(r[seq_len(n1)]) - n1*(n1+1)/2) / (n1*n0)
}

qv_resp_auc_boot_ci <- function(y, x, B=1000L, seed=2026L) {
  ok <- is.finite(x) & !is.na(y); y <- as.integer(y[ok]); x <- x[ok]; n <- length(x)
  if (n < 30L || length(unique(y)) != 2L) return(c(NA_real_, NA_real_))
  set.seed(seed)
  vals <- replicate(B, {
    ii <- sample.int(n, n, replace=TRUE)
    qv_resp_auc(y[ii], x[ii])
  })
  vals <- vals[is.finite(vals)]
  if (length(vals) < max(100L, floor(B*.5))) return(c(NA_real_, NA_real_))
  as.numeric(stats::quantile(vals, c(.025,.975), na.rm=TRUE, names=FALSE, type=6))
}

qv_resp_threshold_boot_ci <- function(y, x, B=1000L, seed=2026L) {
  ok <- is.finite(x) & !is.na(y); y <- as.integer(y[ok]); x <- x[ok]
  pos <- which(y==1L); neg <- which(y==0L)
  if(length(pos)<10L || length(neg)<10L) return(c(MIC_Low=NA_real_,MIC_High=NA_real_,Sensitivity_Low=NA_real_,Sensitivity_High=NA_real_,Specificity_Low=NA_real_,Specificity_High=NA_real_))
  set.seed(seed)
  vals <- replicate(B, {
    ii <- c(sample(pos,length(pos),replace=TRUE),sample(neg,length(neg),replace=TRUE))
    z <- qv_resp_youden(y[ii],x[ii])
    c(MIC=unname(z["threshold"]),Sensitivity=unname(z["sensitivity"]),Specificity=unname(z["specificity"]))
  })
  if(is.null(dim(vals))) return(c(MIC_Low=NA_real_,MIC_High=NA_real_,Sensitivity_Low=NA_real_,Sensitivity_High=NA_real_,Specificity_Low=NA_real_,Specificity_High=NA_real_))
  qci <- function(v) {
    v <- v[is.finite(v)]
    if(length(v)<max(100L,floor(B*.5))) return(c(NA_real_,NA_real_))
    as.numeric(stats::quantile(v,c(.025,.975),na.rm=TRUE,names=FALSE,type=6))
  }
  a<-qci(vals["MIC",]); b<-qci(vals["Sensitivity",]); c<-qci(vals["Specificity",])
  c(MIC_Low=a[1],MIC_High=a[2],Sensitivity_Low=b[1],Sensitivity_High=b[2],Specificity_Low=c[1],Specificity_High=c[2])
}

qv_resp_nominal_increment <- function(score_name) {
  # Nominal minimum score increment is defined only for integer-coded ordinal/binary
  # final scores. It is a granularity diagnostic, not a universal mathematical bound
  # when missing-item averaging or continuous indicators are present.
  if(is.null(QV$final_score_map)||!nrow(QV$final_score_map)||identical(score_name,"Score_Total")) return(NA_real_)
  dn <- sub("^Score_","",score_name)
  j <- match(dn,qv_cfa_safe_name(QV$final_score_map$Domain))
  if(is.na(j)) return(NA_real_)
  its <- strsplit(as.character(QV$final_score_map$Items[j]),",\\s*")[[1]]
  meta <- QV$items[QV$items$Item %in% its,,drop=FALSE]
  if(!nrow(meta)) return(NA_real_)
  rt <- toupper(trimws(as.character(meta$Response_Type)))
  if(any(!rt %in% c("ORDINAL","BINARY"))) return(NA_real_)
  mn <- suppressWarnings(as.numeric(meta$Min_Value)); mx <- suppressWarnings(as.numeric(meta$Max_Value))
  if(any(!is.finite(mn)|!is.finite(mx)) || any(abs(mn-round(mn))>1e-8) || any(abs(mx-round(mx))>1e-8)) return(NA_real_)
  method <- toupper(qv_get_setting("Score_Method", qv_get_setting("Provisional_Score_Method","MEAN")))
  if(method=="SUM") 1 else 1/max(1L,length(its))
}

qv_resp_mic_utility <- function(mic, mdc, sens, spec, granularity_flag) {
  if(!is.finite(mic) || mic<=0) return("NOT ESTIMABLE")
  if(is.finite(mdc) && mic <= mdc) return("NOT SUPPORTED FOR INDIVIDUAL CHANGE — MIC <= MDC95")
  if(isTRUE(granularity_flag)) return("REVIEW — MIC AT NOMINAL MINIMUM SCORE INCREMENT")
  if((is.finite(sens)&&sens<.70)||(is.finite(spec)&&spec<.60)) return("REVIEW — LIMITED SENSITIVITY/SPECIFICITY")
  "PROVISIONALLY INTERPRETABLE — EXTERNAL VALIDATION REQUIRED"
}

qv_resp_youden <- function(y, x) {
  ok <- is.finite(x) & !is.na(y); y <- as.integer(y[ok]); x <- x[ok]
  if (length(unique(y)) != 2L) return(c(threshold=NA_real_, sensitivity=NA_real_, specificity=NA_real_, youden=NA_real_))
  cand <- sort(unique(x))
  if (!length(cand)) return(c(threshold=NA_real_, sensitivity=NA_real_, specificity=NA_real_, youden=NA_real_))
  best <- c(threshold=NA_real_, sensitivity=NA_real_, specificity=NA_real_, youden=-Inf)
  for (t in cand) {
    pred <- x >= t
    sens <- mean(pred[y==1L]); spec <- mean(!pred[y==0L]); j <- sens + spec - 1
    # Tie-break toward the threshold with the best balance, then smaller positive threshold.
    if (is.finite(j) && (j > best["youden"] + 1e-12 || (abs(j-best["youden"]) < 1e-12 && abs(sens-spec) < abs(best["sensitivity"]-best["specificity"])))) {
      best <- c(threshold=t, sensitivity=sens, specificity=spec, youden=j)
    }
  }
  best
}

qv_resp_auc_assessment <- function(auc, anchor_r) {
  min_auc <- qv_resp_num_setting("Responsiveness_Min_AUC", .70)
  min_anchor <- qv_resp_num_setting("Responsiveness_Min_Anchor_Correlation", .30)
  if (!is.finite(auc) || !is.finite(anchor_r)) return("CANNOT INTERPRET")
  if (auc >= min_auc && abs(anchor_r) >= min_anchor) "SUPPORTED" else if (auc >= .60 || abs(anchor_r) >= min_anchor) "PARTIAL / REVIEW" else "NOT SUPPORTED"
}

qv_resp_orientation_from_anchor <- function(anchor_code, raw_change) {
  ok <- is.finite(anchor_code) & is.finite(raw_change)
  if (sum(ok) < 10L || length(unique(anchor_code[ok])) < 2L) {
    return(list(sign = 1, label = "NOT INFERRED — RAW CHANGE REPORTED", rho = NA_real_))
  }
  rho <- suppressWarnings(stats::cor(anchor_code[ok], raw_change[ok], method = "spearman", use = "complete.obs"))
  if (!is.finite(rho)) return(list(sign = 1, label = "NOT INFERRED — RAW CHANGE REPORTED", rho = NA_real_))
  if (rho >= 0) list(sign = 1, label = "HIGHER SCORE CHANGE = IMPROVEMENT — DATA-DERIVED FROM ANCHOR", rho = rho)
  else list(sign = -1, label = "LOWER SCORE CHANGE = IMPROVEMENT — DATA-DERIVED FROM ANCHOR", rho = rho)
}

qv_run_responsiveness <- function() {
  lon <- QV$optional$longitudinal
  if (is.null(lon) || !nrow(lon) || !length(QV$final_items) || is.null(QV$final_score_map)) {
    QV$responsiveness_decision <- "SKIPPED — longitudinal data or final scoring structure unavailable"
    qv_set_module("Responsiveness & change interpretation", "SKIPPED", QV$responsiveness_decision, "")
    return(FALSE)
  }
  id <- qv_get_setting("ID_Variable", "ID"); tv <- qv_get_setting("Longitudinal_Time_Variable", "Time")
  bl <- qv_get_setting("Baseline_Label", "Baseline"); fu <- qv_get_setting("Followup_Label", "Follow_up")
  anchor <- "Global_Change_Anchor"
  if (!all(c(id,tv) %in% names(lon))) {
    QV$responsiveness_decision <- "CANNOT ANALYSE — ID/time variables unavailable"
    qv_set_module("Responsiveness & change interpretation", "SKIPPED", QV$responsiveness_decision, "")
    return(FALSE)
  }
  time_values <- trimws(as.character(lon[[tv]]))
  observed_time <- sort(unique(time_values[!is.na(time_values) & nzchar(time_values)]))
  invalid_time <- setdiff(observed_time, c(bl,fu))
  if(length(invalid_time)) {
    detail <- paste0("Allowed Time labels are ",bl," and ",fu,"; observed unsupported label(s): ",paste(invalid_time,collapse=", "),". No longitudinal rows were discarded silently.")
    qv_log("REVIEW","Responsiveness","Invalid longitudinal Time labels",detail,"Correct the Time labels before estimating responsiveness or MIC.")
    QV$responsiveness_decision <- paste0("REVIEW — INVALID TIME LABELS: ",paste(invalid_time,collapse=", "))
    qv_set_module("Responsiveness & change interpretation","REVIEW","Invalid longitudinal Time labels; responsiveness not estimated.",detail)
    return(FALSE)
  }
  lon <- lon[as.character(lon[[tv]]) %in% c(bl,fu),,drop=FALSE]
  if (any(duplicated(paste(as.character(lon[[id]]), as.character(lon[[tv]]), sep="__")))) {
    qv_log("REVIEW","Responsiveness","Duplicate longitudinal occasion rows","Duplicate participant-time rows were found.","Resolve duplicates before interpreting responsiveness.")
    QV$responsiveness_decision <- "REVIEW — duplicate participant-time rows"
    qv_set_module("Responsiveness & change interpretation","REVIEW",QV$responsiveness_decision,"Resolve duplicate ID-Time rows before estimating responsiveness or MIC.")
    return(FALSE)
  }

  # Validate the optional global-change anchor before any anchor-based or distribution-based
  # responsiveness result is interpreted. Invalid anchor labels must never be silently
  # dropped while the remaining rows proceed to ROC/MIC analysis.
  anc_pre <- QV$optional$responsiveness_anchor
  if (!is.null(anc_pre) && nrow(anc_pre)) {
    req_anchor <- c("ID", anchor)
    miss_anchor <- setdiff(req_anchor, names(anc_pre))
    if (length(miss_anchor)) {
      detail <- paste0("10A_RESPONSIVENESS_ANCHOR lacks required column(s): ",paste(miss_anchor,collapse=", "),".")
      qv_log("REVIEW","Responsiveness","Invalid responsiveness anchor",detail,"Correct the anchor sheet before estimating responsiveness or MIC.")
      QV$responsiveness_decision <- "REVIEW — INVALID ANCHOR SPECIFICATION"
      qv_set_module("Responsiveness & change interpretation","REVIEW",QV$responsiveness_decision,detail)
      return(FALSE)
    }
    if (anyDuplicated(as.character(anc_pre$ID))) {
      detail <- "10A_RESPONSIVENESS_ANCHOR contains duplicate participant IDs. Each ID must occur at most once."
      qv_log("REVIEW","Responsiveness","Duplicate responsiveness-anchor IDs",detail,"Resolve duplicates before estimating responsiveness or MIC.")
      QV$responsiveness_decision <- "REVIEW — DUPLICATE ANCHOR IDS"
      qv_set_module("Responsiveness & change interpretation","REVIEW",QV$responsiveness_decision,detail)
      return(FALSE)
    }
    anchor_values <- toupper(trimws(as.character(anc_pre[[anchor]])))
    anchor_values <- anchor_values[!is.na(anchor_values) & nzchar(anchor_values)]
    invalid_anchor <- sort(setdiff(unique(anchor_values), c("STABLE","MINIMALLY IMPROVED")))
    if (length(invalid_anchor)) {
      detail <- paste0("Allowed Global_Change_Anchor labels are Stable and Minimally improved; observed unsupported label(s): ",paste(invalid_anchor,collapse=", "),". No anchor rows were discarded silently.")
      qv_log("REVIEW","Responsiveness","Invalid responsiveness-anchor labels",detail,"Correct the anchor labels before estimating responsiveness, anchor ROC, or MIC.")
      QV$responsiveness_decision <- paste0("REVIEW — INVALID ANCHOR LABELS: ",paste(invalid_anchor,collapse=", "))
      qv_set_module("Responsiveness & change interpretation","REVIEW","Invalid responsiveness-anchor labels; responsiveness not estimated.",detail)
      return(FALSE)
    }
    unmatched_anchor <- setdiff(as.character(anc_pre$ID), unique(as.character(lon[[id]])))
    if (length(unmatched_anchor)) {
      detail <- paste0("10A_RESPONSIVENESS_ANCHOR contains ",length(unmatched_anchor)," ID(s) not present in 10_LONGITUDINAL.")
      qv_log("REVIEW","Responsiveness","Unmatched responsiveness-anchor IDs",detail,"Resolve ID linkage before estimating responsiveness or MIC.")
      QV$responsiveness_decision <- "REVIEW — ANCHOR ID LINKAGE MISMATCH"
      qv_set_module("Responsiveness & change interpretation","REVIEW",QV$responsiveness_decision,detail)
      return(FALSE)
    }
  }

  sc <- qv_tr_make_final_scores(lon)
  score_dat <- cbind(lon[,c(id,tv),drop=FALSE], sc$scores[,-1,drop=FALSE])
  QV$responsiveness_scores_long <- score_dat
  B <- qv_resp_boot_B(); seed <- as.integer(qv_resp_num_setting("Random_Seed",2026))

  # Paired wide dataset with follow-up anchor.
  bdat <- score_dat[as.character(score_dat[[tv]])==bl,,drop=FALSE]
  fdat <- score_dat[as.character(score_dat[[tv]])==fu,,drop=FALSE]
  keepb <- c(id,sc$score_cols); keepf <- c(id,sc$score_cols)
  bdat <- bdat[,keepb,drop=FALSE]; fdat <- fdat[,keepf,drop=FALSE]
  names(bdat)[match(sc$score_cols,names(bdat))] <- paste0(sc$score_cols,"_Baseline")
  names(fdat)[match(sc$score_cols,names(fdat))] <- paste0(sc$score_cols,"_Followup")
  w <- merge(bdat,fdat,by=id,all=FALSE)
  anc <- QV$optional$responsiveness_anchor
  if (!is.null(anc) && nrow(anc) && all(c("ID", anchor) %in% names(anc)) && !anyDuplicated(as.character(anc$ID))) {
    aa <- anc[,c("ID",anchor),drop=FALSE]
    names(aa)[1] <- id
    w <- merge(w, aa, by=id, all.x=TRUE, sort=FALSE)
  }
  QV$responsiveness_paired_n <- nrow(w)

  anchor_ok <- anchor %in% names(w) && any(!is.na(w[[anchor]]) & nzchar(trimws(as.character(w[[anchor]]))))
  amap <- if(anchor_ok) qv_resp_anchor_code(w[[anchor]]) else numeric()
  if(anchor_ok) {
    w$Anchor_Code <- unname(amap[as.character(w[[anchor]])])
    QV$responsiveness_anchor_map <- data.frame(Anchor_Level=names(amap),Anchor_Code=as.numeric(amap),Mapping_Mode=attr(amap,"mode"),stringsAsFactors=FALSE)
  } else {
    w$Anchor_Code <- NA_real_; QV$responsiveness_anchor_map <- data.frame(Message="No usable global-change anchor was supplied.")
  }
  QV$responsiveness_paired <- w

  overall_rows <- list(); anchor_rows <- list(); mic_rows <- list()
  for (i in seq_along(sc$score_cols)) {
    nm <- sc$score_cols[i]; xb <- qv_safe_numeric(w[[paste0(nm,"_Baseline")]]); xf <- qv_safe_numeric(w[[paste0(nm,"_Followup")]])
    rawchg <- xf-xb; ok <- is.finite(xb)&is.finite(xf)
    orient <- if(anchor_ok) qv_resp_orientation_from_anchor(w$Anchor_Code, rawchg) else list(sign=1,label="NOT INFERRED — RAW CHANGE REPORTED",rho=NA_real_)
    chg <- orient$sign*rawchg
    ci <- qv_resp_mean_ci(rawchg[ok]); base_sd <- stats::sd(xb[ok]); ch_sd <- stats::sd(rawchg[ok])
    es <- if(is.finite(base_sd)&&base_sd>0) mean(chg[ok])/base_sd else NA_real_
    srm <- if(is.finite(ch_sd)&&ch_sd>0) mean(chg[ok])/ch_sd else NA_real_
    anchor_r <- orient$rho
    overall_rows[[i]] <- data.frame(Score=nm,N_Paired=sum(ok),Improvement_Direction=orient$label,Baseline_Mean=round(mean(xb[ok]),4),Baseline_SD=round(base_sd,4),Followup_Mean=round(mean(xf[ok]),4),Followup_SD=round(stats::sd(xf[ok]),4),Mean_Raw_Change=round(ci["mean"],4),Change_CI95_Low=round(ci["low"],4),Change_CI95_High=round(ci["high"],4),SD_Change=round(ch_sd,4),Effect_Size_ES=round(es,4),Standardized_Response_Mean_SRM=round(srm,4),Anchor_Spearman_r=round(anchor_r,4),stringsAsFactors=FALSE)

    if (anchor_ok) {
      levs <- names(amap)
      for (lev in levs) {
        ii <- ok & as.character(w[[anchor]])==lev
        if (!any(ii)) next
        gci <- qv_resp_mean_ci(rawchg[ii]); gsd <- stats::sd(rawchg[ii]); gbase <- stats::sd(xb[ii])
        ges <- if(is.finite(gbase)&&gbase>0) orient$sign*mean(rawchg[ii])/gbase else NA_real_
        gsrm <- if(is.finite(gsd)&&gsd>0) orient$sign*mean(rawchg[ii])/gsd else NA_real_
        anchor_rows[[length(anchor_rows)+1L]] <- data.frame(Score=nm,Anchor_Level=lev,Anchor_Code=unname(amap[lev]),N=sum(ii),Mean_Raw_Change=round(gci["mean"],4),Change_CI95_Low=round(gci["low"],4),Change_CI95_High=round(gci["high"],4),Effect_Size_ES=round(ges,4),SRM=round(gsrm,4),stringsAsFactors=FALSE)
      }

      # Primary anchor MIC: minimally improved (code 1) versus stable (code 0).
      ii <- ok & w$Anchor_Code %in% c(0,1)
      yy <- ifelse(w$Anchor_Code[ii]==1,1L,0L); xx <- chg[ii]
      auc <- qv_resp_auc(yy,xx); auc_ci <- qv_resp_auc_boot_ci(yy,xx,B,seed+i*71L); yd <- qv_resp_youden(yy,xx)
      boot_thr <- qv_resp_threshold_boot_ci(yy,xx,B,seed+i*97L)
      mic <- unname(yd["threshold"])
      # A non-positive threshold cannot serve as a positive minimal-improvement MIC when higher change means improvement.
      mic_interpretable <- is.finite(mic) && mic > 0
      mdc <- NA_real_; mdc_pct <- NA_real_
      if (!is.null(QV$test_retest_reliability) && nrow(QV$test_retest_reliability)) {
        jj <- match(nm,QV$test_retest_reliability$Score)
        if (!is.na(jj)) { mdc <- QV$test_retest_reliability$MDC95[jj]; mdc_pct <- QV$test_retest_reliability$MDC95_Percent_Native_Range[jj] }
      }
      assess <- qv_resp_auc_assessment(auc,anchor_r)
      indiv <- if(!mic_interpretable) "MIC NOT INTERPRETABLE" else if(!is.finite(mdc)) "MDC95 UNAVAILABLE" else if(mic > mdc) "MIC EXCEEDS MDC95 — INDIVIDUAL CHANGE DISTINGUISHABLE" else "MIC BELOW MDC95 — MINIMAL INDIVIDUAL CHANGE NOT DISTINGUISHABLE FROM ERROR"
      inc <- qv_resp_nominal_increment(nm)
      gran_flag <- mic_interpretable && is.finite(inc) && abs(mic-inc) <= max(1e-6,abs(inc)*.01)
      gran_assess <- if(!mic_interpretable) "NOT APPLICABLE" else if(!is.finite(inc)) "NOT ASSESSED — NONDISCRETE/COMPLEX SCORE" else if(gran_flag) "REVIEW — MIC EQUALS NOMINAL MINIMUM SCORE INCREMENT" else "NO GRANULARITY FLAG"
      mic_util <- qv_resp_mic_utility(mic,mdc,unname(yd["sensitivity"]),unname(yd["specificity"]),gran_flag)
      prev_p <- sum(yy==1)/max(1,length(yy)); prev_warn <- if(is.finite(prev_p) && (prev_p<.30 || prev_p>.70)) sprintf("Minimally improved group is %.0f%% of the MIC sample (outside 30-70%%): the ROC-based MIC is biased toward the larger group (Terluin et al., 2019).",100*prev_p) else ""
      if(nzchar(prev_warn)) qv_log("REVIEW","Responsiveness","MIC prevalence",paste(nm,prev_warn),"Treat the candidate MIC with extra caution; a prevalence-adjusted MIC is planned after QVal 1.0.")
      mic_rows[[i]] <- data.frame(Score=nm,N_Minimal_vs_Stable=sum(ii),N_Minimally_Improved=sum(yy==1),N_Stable=sum(yy==0),Proportion_Minimally_Improved=round(prev_p,4),MIC_Prevalence_Warning=prev_warn,Anchor_Spearman_r=round(anchor_r,4),AUC_Minimal_vs_Stable=round(auc,4),AUC_CI95_Low=round(auc_ci[1],4),AUC_CI95_High=round(auc_ci[2],4),Candidate_MIC=if(mic_interpretable) round(mic,4) else NA_real_,MIC_CI95_Low=if(mic_interpretable)round(unname(boot_thr["MIC_Low"]),4) else NA_real_,MIC_CI95_High=if(mic_interpretable)round(unname(boot_thr["MIC_High"]),4) else NA_real_,MIC_Estimability=if(mic_interpretable) "ESTIMABLE" else "NOT ESTIMABLE — NON-POSITIVE ROC THRESHOLD",Nominal_Minimum_Score_Increment=round(inc,4),MIC_Granularity_Assessment=gran_assess,Sensitivity=round(unname(yd["sensitivity"]),4),Sensitivity_CI95_Low=round(unname(boot_thr["Sensitivity_Low"]),4),Sensitivity_CI95_High=round(unname(boot_thr["Sensitivity_High"]),4),Specificity=round(unname(yd["specificity"]),4),Specificity_CI95_Low=round(unname(boot_thr["Specificity_Low"]),4),Specificity_CI95_High=round(unname(boot_thr["Specificity_High"]),4),Youden_J=round(unname(yd["youden"]),4),MDC95=round(mdc,4),MDC95_Percent_Native_Range=round(mdc_pct,2),Responsiveness_Assessment=assess,Individual_Change_Interpretation=indiv,MIC_Threshold_Utility=mic_util,stringsAsFactors=FALSE)
    }
  }
  QV$responsiveness_overall <- do.call(rbind,overall_rows)
  QV$responsiveness_anchor_groups <- if(length(anchor_rows))do.call(rbind,anchor_rows) else data.frame()
  QV$responsiveness_mic <- if(length(mic_rows))do.call(rbind,mic_rows) else data.frame()

  if (!anchor_ok) {
    QV$responsiveness_decision <- "DISTRIBUTION-BASED ONLY — ANCHOR MIC NOT AVAILABLE"
  } else if (!nrow(QV$responsiveness_mic)) {
    QV$responsiveness_decision <- "REVIEW — ANCHOR AVAILABLE BUT MIC COMPARISON NOT ESTIMABLE"
  } else {
    s <- as.character(QV$responsiveness_mic$Responsiveness_Assessment)
    s <- s[!is.na(s) & nzchar(s)]
    if(length(s) && all(s == "SUPPORTED")) {
      QV$responsiveness_decision <- "SUPPORTED"
    } else if(length(s) && any(s %in% c("SUPPORTED","PARTIAL / REVIEW"))) {
      QV$responsiveness_decision <- "PARTIALLY SUPPORTED / SCORE-SPECIFIC REVIEW"
    } else {
      QV$responsiveness_decision <- "NOT SUPPORTED / REVIEW"
    }
  }

  # Score-impact summary: how many candidate MICs can be distinguished from MDC95?
  distinguishable <- if(nrow(QV$responsiveness_mic)) sum(grepl("MIC EXCEEDS MDC95",QV$responsiveness_mic$Individual_Change_Interpretation),na.rm=TRUE) else 0
  QV$responsiveness_summary <- data.frame(
    Metric=c("Paired longitudinal participants","Final scores evaluated","Anchor variable","Anchor mapping mode","Bootstrap iterations","Scores meeting primary responsiveness rule","Candidate MICs exceeding MDC95","Overall teaching decision","Automatic score/item modification"),
    Value=c(nrow(w),nrow(QV$responsiveness_overall),ifelse(anchor_ok,anchor,"None"),if(anchor_ok)attr(amap,"mode") else "Not applicable",B,if(nrow(QV$responsiveness_mic))sum(QV$responsiveness_mic$Responsiveness_Assessment=="SUPPORTED",na.rm=TRUE) else 0,distinguishable,QV$responsiveness_decision,"None"), stringsAsFactors=FALSE)

  if(anchor_ok && any(is.na(amap))) qv_log("REVIEW","Responsiveness","Anchor coding","10A_RESPONSIVENESS_ANCHOR contains values outside the v2.2 dropdown vocabulary.","Use only Stable or Minimally improved.",paste(names(amap)[is.na(amap)],collapse=", "))
  if(nrow(QV$responsiveness_mic) && any(grepl("MIC BELOW MDC95",QV$responsiveness_mic$Individual_Change_Interpretation))) qv_log("REVIEW","Responsiveness","MIC versus measurement error","At least one candidate MIC was smaller than the corresponding MDC95.","Do not interpret such a minimal individual change as reliably distinguishable from measurement error; group-level responsiveness can still be informative.")
  if(nrow(QV$responsiveness_mic) && any(grepl("MIC EQUALS NOMINAL MINIMUM",QV$responsiveness_mic$MIC_Granularity_Assessment),na.rm=TRUE)) qv_log("REVIEW","Responsiveness","MIC granularity","At least one candidate MIC coincided with the nominal minimum attainable increment of the final score.","Treat that candidate MIC cautiously as a sample-dependent threshold; it may reflect score granularity rather than a stable meaningful-change boundary.")
  qv_set_module("Responsiveness & change interpretation","AVAILABLE",paste0("Responsiveness completed: ",QV$responsiveness_decision,"."),paste0("paired n=",nrow(w),if(anchor_ok)paste0("; anchor=",anchor) else "; no anchor"))
  TRUE
}
