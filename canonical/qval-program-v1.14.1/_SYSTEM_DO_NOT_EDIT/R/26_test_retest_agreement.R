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
# QuestionnaireValidator v1.12.0 - Module 10: Test-Retest Reliability + Measurement Error
# ==============================================================================
# Primary score-level analysis:
#   * ICC(A,1) / ICC(2,1): two-way random-effects, absolute agreement,
#     single measurement.
#   * F-based 95% CI for ICC (McGraw & Wong, 1996); bootstrap CI secondary.
#   * dev.316: SEM(agreement) = sqrt(occasion + error variance) from the
#     two-way ANOVA (de Vet et al., 2006), shared with Manual via
#     qval_test_retest_shared_v293.R. SEM(consistency) reported alongside.
#   * MDC95 = 1.96 * sqrt(2) * SEM(agreement).
#   * Paired mean change + 95% CI and Bland-Altman limits of agreement.
# Supplementary item-level analysis:
#   * Quadratic weighted kappa for ordinal retained items.
# No reliability statistic changes item retention or score definitions.
# ==============================================================================

qv_tr_num_setting <- function(name, default) {
  x <- suppressWarnings(as.numeric(qv_get_setting(name, as.character(default))))
  if (!is.finite(x)) default else x
}

qv_tr_boot_B <- function() {
  max(200L, min(as.integer(qv_tr_num_setting("Test_Retest_Bootstrap_Iterations", 1000)), 5000L))
}

qv_tr_score_one_domain <- function(dat, items, method, min_prop) {
  x <- as.data.frame(dat[, items, drop=FALSE])
  x[] <- lapply(x, qv_safe_numeric)
  n_obs <- rowSums(is.finite(as.matrix(x)))
  required <- max(1L, ceiling(length(items) * min_prop))
  m <- rowMeans(x, na.rm=TRUE)
  m[n_obs < required] <- NA_real_
  if (toupper(method) == "SUM") m <- m * length(items)
  list(score=m, n_obs=n_obs, required=required)
}

qv_tr_prepare_scored_items <- function(dat) {
  out <- as.data.frame(dat, stringsAsFactors=FALSE)
  for (it in QV$final_items) {
    meta <- QV$items[as.character(QV$items$Item)==it,,drop=FALSE]
    if (!nrow(meta) || !it %in% names(out)) next
    x <- qv_safe_numeric(out[[it]])
    mn <- suppressWarnings(as.numeric(meta$Min_Value[1])); mx <- suppressWarnings(as.numeric(meta$Max_Value[1]))
    if (!is.finite(mn)) mn <- suppressWarnings(min(x,na.rm=TRUE))
    if (!is.finite(mx)) mx <- suppressWarnings(max(x,na.rm=TRUE))
    bad <- is.finite(x) & (x < mn | x > mx)
    x[bad] <- NA_real_
    revflag <- toupper(trimws(as.character(meta$Reverse[1]))) %in% c("YES","Y","TRUE","1")
    if (revflag && is.finite(mn) && is.finite(mx)) x <- mn + mx - x
    app <- qv_item_applicable_mask(it, out, "none")
    x[!app] <- NA_real_
    out[[paste0(it,"__SCORED")]] <- x
  }
  out
}

qv_tr_make_final_scores <- function(dat) {
  method <- toupper(qv_get_setting("Score_Method", qv_get_setting("Provisional_Score_Method","MEAN")))
  if (!method %in% c("MEAN","SUM")) method <- "MEAN"
  min_prop <- qv_tr_num_setting("Minimum_Domain_Completion", qv_tr_num_setting("Minimum_Item_Completion", .80))
  min_prop <- max(.5,min(1,min_prop))
  transformed <- qv_tr_prepare_scored_items(dat)
  scores <- data.frame(row_id=seq_len(nrow(transformed)), stringsAsFactors=FALSE)
  domain_cols <- character()
  domain_n <- numeric()
  for (i in seq_len(nrow(QV$final_score_map))) {
    domain <- as.character(QV$final_score_map$Domain[i])
    its <- strsplit(as.character(QV$final_score_map$Items[i]), ",\\s*")[[1]]
    its <- its[its %in% QV$final_items]
    cols <- paste0(its,"__SCORED")
    cols <- cols[cols %in% names(transformed)]
    if (!length(cols)) next
    ss <- qv_score_items_with_eligibility(transformed, its, method=method, min_prop=min_prop, scored_suffix=TRUE)
    nm <- paste0("Score_",qv_cfa_safe_name(domain))
    scores[[nm]] <- ss$score
    domain_cols <- c(domain_cols,nm); domain_n <- c(domain_n,length(cols))
  }
  allow_total <- identical(QV$total_score_status,"PROVISIONALLY SUPPORTED")
  if (allow_total && length(domain_cols)>=2L) {
    dm <- as.data.frame(scores[,domain_cols,drop=FALSE]); dm[] <- lapply(dm,qv_safe_numeric)
    ok <- apply(dm,1,function(z) all(is.finite(z)))
    scores$Score_Total <- NA_real_
    weighting <- toupper(qv_get_setting("Total_Score_Weighting","EQUAL_DOMAINS"))
    if (!weighting %in% c("EQUAL_DOMAINS","ITEM_WEIGHTED")) weighting <- "EQUAL_DOMAINS"
    if (weighting=="ITEM_WEIGHTED") {
      # Reconstruct an item-weighted total from the retained scored items, but require all domains to be eligible.
      retained_cols <- paste0(QV$final_items,"__SCORED"); retained_cols <- retained_cols[retained_cols %in% names(transformed)]
      ss_total <- qv_tr_score_one_domain(transformed,retained_cols,method,min_prop)
      scores$Score_Total[ok] <- ss_total$score[ok]
    } else {
      # Equal-domain total uses subscale means, even when reported subscales are sums.
      if (method=="SUM") for(j in seq_along(domain_cols)) dm[[j]] <- dm[[j]]/domain_n[j]
      scores$Score_Total[ok] <- rowMeans(dm[ok,,drop=FALSE])
    }
  }
  list(scored_items=transformed,scores=scores,score_cols=setdiff(names(scores),"row_id"))
}

qv_tr_icc_a1 <- function(t1,t2) {
  ok <- is.finite(t1)&is.finite(t2); y <- cbind(t1[ok],t2[ok]); n <- nrow(y); k <- 2L
  if (n < 5L) return(NA_real_)
  grand <- mean(y); rowm <- rowMeans(y); colm <- colMeans(y)
  ssr <- k*sum((rowm-grand)^2); ssc <- n*sum((colm-grand)^2)
  sse <- sum((y-rowm)^2) - n*sum((colm-grand)^2)
  msr <- ssr/(n-1); msc <- ssc/(k-1); mse <- sse/((n-1)*(k-1))
  den <- msr + (k-1)*mse + k*(msc-mse)/n
  if (!is.finite(den) || den==0) return(NA_real_)
  (msr-mse)/den
}

qv_tr_icc_boot_ci <- function(t1,t2,B=1000L,seed=2026L) {
  ok <- is.finite(t1)&is.finite(t2); a<-t1[ok]; b<-t2[ok]; n<-length(a)
  if(n<20L) return(c(NA_real_,NA_real_))
  set.seed(as.integer(seed)); vals <- replicate(B,{ii<-sample.int(n,n,replace=TRUE); qv_tr_icc_a1(a[ii],b[ii])})
  vals<-vals[is.finite(vals)]; if(length(vals)<max(100L,floor(B*.5))) return(c(NA_real_,NA_real_))
  as.numeric(quantile(vals,c(.025,.975),na.rm=TRUE,names=FALSE,type=6))
}

qv_tr_icc_assessment <- function(icc) {
  if(!is.finite(icc)) return("CANNOT INTERPRET")
  if(icc < .50) "POOR / REVIEW" else if(icc < .75) "MODERATE" else if(icc < .90) "GOOD" else "EXCELLENT"
}

qv_tr_quad_kappa <- function(x,y,levels) {
  ok<-!is.na(x)&!is.na(y); x<-as.character(x[ok]); y<-as.character(y[ok]); n<-length(x); m<-length(levels)
  if(n<10L||m<2L) return(NA_real_)
  tab<-table(factor(x,levels=levels),factor(y,levels=levels)); O<-tab/sum(tab)
  pe<-outer(rowSums(O),colSums(O)); idx<-seq_len(m); W<-1-(outer(idx,idx,"-")^2/(m-1)^2)
  po<-sum(W*O); pexp<-sum(W*pe); if(!is.finite(pexp)||abs(1-pexp)<1e-12) return(NA_real_)
  (po-pexp)/(1-pexp)
}

qv_tr_kappa_assessment <- function(k) {
  if(!is.finite(k)) return("CANNOT INTERPRET")
  if(k<.40) "REVIEW" else if(k<.60) "MODERATE" else if(k<.80) "SUBSTANTIAL" else "STRONG"
}


qv_tr_find_date_variable <- function(dat) {
  requested <- trimws(qv_get_setting("Test_Retest_Date_Variable",""))
  if(nzchar(requested) && requested %in% names(dat)) return(requested)
  candidates <- c("Assessment_Date","Visit_Date","Test_Date","Date","assessment_date","visit_date","test_date","date")
  hit <- candidates[candidates %in% names(dat)]
  if(length(hit)) hit[1] else ""
}

qv_tr_parse_date <- function(x) {
  if(inherits(x,"Date")) return(x)
  if(inherits(x,"POSIXt")) return(as.Date(x))
  if(is.numeric(x)) {
    z <- suppressWarnings(as.Date(x,origin="1899-12-30"))
    return(z)
  }
  ch <- trimws(as.character(x)); out <- as.Date(rep(NA_character_,length(ch)))
  fmts <- c("%Y-%m-%d","%d/%m/%Y","%m/%d/%Y","%d.%m.%Y","%Y/%m/%d")
  for(f in fmts) {
    miss <- is.na(out) & nzchar(ch)
    if(!any(miss)) break
    out[miss] <- suppressWarnings(as.Date(ch[miss],format=f))
  }
  out
}

qv_run_test_retest_agreement <- function() {
  tr <- QV$optional$test_retest
  if (is.null(tr) || !nrow(tr) || !length(QV$final_items)) {
    QV$test_retest_decision <- "SKIPPED — test-retest data or final scores unavailable"
    qv_set_module("Test-retest reliability & agreement","SKIPPED",QV$test_retest_decision,"")
    return(FALSE)
  }
  id <- qv_get_setting("ID_Variable","ID"); tv<-qv_get_setting("Test_Retest_Time_Variable","Time")
  t1lab<-qv_get_setting("Test_Retest_T1_Label","T1"); t2lab<-qv_get_setting("Test_Retest_T2_Label","T2")
  if(!all(c(id,tv)%in%names(tr))) {QV$test_retest_decision<-"CANNOT ANALYSE — ID/time columns unavailable";qv_set_module("Test-retest reliability & agreement","SKIPPED",QV$test_retest_decision,"");return(FALSE)}
  time_values <- trimws(as.character(tr[[tv]]))
  observed_time <- sort(unique(time_values[!is.na(time_values) & nzchar(time_values)]))
  invalid_time <- setdiff(observed_time, c(t1lab,t2lab))
  if(length(invalid_time)) {
    detail <- paste0("Allowed Time labels are ",t1lab," and ",t2lab,"; observed unsupported label(s): ",paste(invalid_time,collapse=", "),". No test-retest rows were discarded silently.")
    qv_log("REVIEW","Test-retest reliability & agreement","Invalid Time labels",detail,"Correct the Time labels before estimating ICC, SEM, MDC95 or Bland-Altman agreement.")
    QV$test_retest_decision <- paste0("REVIEW — INVALID TIME LABELS: ",paste(invalid_time,collapse=", "))
    qv_set_module("Test-retest reliability & agreement","REVIEW","Invalid test-retest Time labels; analysis not estimated.",detail)
    return(FALSE)
  }
  tr<-tr[as.character(tr[[tv]])%in%c(t1lab,t2lab),,drop=FALSE]
  # Technical design context: when a date variable is available, retain the
  # T1-to-T2 interval in the Excel report. It is intentionally not promoted to
  # the manuscript-facing Word table.
  date_var <- qv_tr_find_date_variable(tr)
  QV$test_retest_interval <- data.frame(Message="Test-retest date variable unavailable; interval not calculated.")
  QV$test_retest_interval_summary <- data.frame(Metric=c("Date variable","Paired intervals with valid dates"),Value=c(ifelse(nzchar(date_var),date_var,"Not available"),0),stringsAsFactors=FALSE)
  if(nzchar(date_var)) {
    dd <- data.frame(ID=as.character(tr[[id]]),Time=as.character(tr[[tv]]),Date=qv_tr_parse_date(tr[[date_var]]),stringsAsFactors=FALSE)
    d1 <- dd[dd$Time==t1lab,c("ID","Date"),drop=FALSE]; d2 <- dd[dd$Time==t2lab,c("ID","Date"),drop=FALSE]
    names(d1)[2] <- "T1_Date"; names(d2)[2] <- "T2_Date"; dw <- merge(d1,d2,by="ID",all=FALSE)
    dw$Interval_Days <- as.numeric(dw$T2_Date-dw$T1_Date)
    QV$test_retest_interval <- dw
    iv <- dw$Interval_Days[is.finite(dw$Interval_Days)]
    QV$test_retest_interval_summary <- data.frame(Metric=c("Date variable","Paired intervals with valid dates","Mean interval days","SD interval days","Median interval days","Minimum interval days","Maximum interval days","Negative intervals"),Value=c(date_var,length(iv),if(length(iv))round(mean(iv),2) else NA,if(length(iv)>1)round(sd(iv),2) else NA,if(length(iv))round(median(iv),2) else NA,if(length(iv))round(min(iv),2) else NA,if(length(iv))round(max(iv),2) else NA,if(length(iv))sum(iv<0) else 0),stringsAsFactors=FALSE)
  }
  if(any(duplicated(paste(as.character(tr[[id]]),as.character(tr[[tv]]),sep="__")))) {
    qv_log("REVIEW","Test-retest reliability & agreement","Duplicate occasion rows","Duplicate participant-time rows were found.","Resolve duplicate occasion records before interpreting temporal reliability.")
    QV$test_retest_decision<-"REVIEW — duplicate participant-time rows"; return(FALSE)
  }
  sc <- qv_tr_make_final_scores(tr); score_dat <- cbind(tr[,c(id,tv),drop=FALSE],sc$scores[,-1,drop=FALSE])
  QV$test_retest_scores_long <- score_dat
  ids <- intersect(as.character(score_dat[[id]][as.character(score_dat[[tv]])==t1lab]),as.character(score_dat[[id]][as.character(score_dat[[tv]])==t2lab]))
  B<-qv_tr_boot_B(); seed<-as.integer(qv_tr_num_setting("Random_Seed",2026)); rows<-list(); agr<-list()
  for(i in seq_along(sc$score_cols)) {
    nm<-sc$score_cols[i]; d1<-score_dat[as.character(score_dat[[tv]])==t1lab,c(id,nm),drop=FALSE]; d2<-score_dat[as.character(score_dat[[tv]])==t2lab,c(id,nm),drop=FALSE]
    names(d1)[2]<-"T1"; names(d2)[2]<-"T2"; w<-merge(d1,d2,by=id,all=FALSE); a<-qv_safe_numeric(w$T1); b<-qv_safe_numeric(w$T2); ok<-is.finite(a)&is.finite(b);a<-a[ok];b<-b[ok]
    n<-length(a); icc<-qv_tr_icc_a1(a,b); boot_ci<-qv_tr_icc_boot_ci(a,b,B,seed+i*53L); pooled_sd<-sqrt((var(a)+var(b))/2)
    ci<-if(is.finite(icc)) unname(qv_tr_icc_fci(a,b,'absolute')) else c(NA_real_,NA_real_)
    se<-qv_tr_sem(a,b); sem<-if(is.finite(icc)) se$sem_agreement else NA_real_; mdc<-if(is.finite(sem))1.96*sqrt(2)*sem else NA_real_
    sem_c<-if(is.finite(icc)) se$sem_consistency else NA_real_; ci_span<-qv_tr_icc_ci_span(ci[1],ci[2]); diff<-b-a
    md<-mean(diff); sdd<-sd(diff); se_md<-sdd/sqrt(n); tcrit<-if(n>1)qt(.975,n-1) else NA_real_; md_ci<-c(md-tcrit*se_md,md+tcrit*se_md); loa<-c(md-1.96*sdd,md+1.96*sdd)
    paired_p<-tryCatch(t.test(b,a,paired=TRUE)$p.value,error=function(e)NA_real_)
    mean_ab <- (a+b)/2
    prop_r <- round(suppressWarnings(cor(mean_ab,diff,use="complete.obs")),4)
    pb_slope <- pb_low <- pb_high <- pb_p <- NA_real_
    het_slope <- het_low <- het_high <- het_p <- NA_real_
    if(n >= 10L && is.finite(stats::sd(mean_ab)) && stats::sd(mean_ab) > 0) {
      pb_fit <- tryCatch(stats::lm(diff ~ mean_ab), error=function(e) NULL)
      if(!is.null(pb_fit)) {
        cf <- tryCatch(summary(pb_fit)$coefficients, error=function(e) NULL)
        ci_pb <- tryCatch(stats::confint(pb_fit, "mean_ab", level=.95), error=function(e) c(NA_real_,NA_real_))
        if(!is.null(cf) && "mean_ab" %in% rownames(cf)) {
          pb_slope <- unname(cf["mean_ab","Estimate"]); pb_p <- unname(cf["mean_ab","Pr(>|t|)"])
          pb_low <- ci_pb[1]; pb_high <- ci_pb[2]
        }
      }
      # Technical heteroscedasticity review: regress absolute centered
      # differences on the participant mean. This is a screening diagnostic,
      # retained in Excel rather than the manuscript-facing table.
      abs_dev <- abs(diff-mean(diff,na.rm=TRUE))
      het_fit <- tryCatch(stats::lm(abs_dev ~ mean_ab), error=function(e) NULL)
      if(!is.null(het_fit)) {
        cf_h <- tryCatch(summary(het_fit)$coefficients,error=function(e)NULL)
        ci_h <- tryCatch(stats::confint(het_fit,"mean_ab",level=.95),error=function(e)c(NA_real_,NA_real_))
        if(!is.null(cf_h) && "mean_ab" %in% rownames(cf_h)) {
          het_slope <- unname(cf_h["mean_ab","Estimate"]); het_p <- unname(cf_h["mean_ab","Pr(>|t|)"])
          het_low <- ci_h[1]; het_high <- ci_h[2]
        }
      }
    }
    rows[[i]]<-data.frame(Score=nm,N_Paired=n,ICC_Model="ICC(A,1) / ICC(2,1): two-way random-effects, absolute agreement, single measurement",ICC=round(icc,4),ICC_CI95_Low=round(ci[1],4),ICC_CI95_High=round(ci[2],4),ICC_CI_Method="F-based (McGraw & Wong, 1996)",ICC_Boot_CI95_Low=round(boot_ci[1],4),ICC_Boot_CI95_High=round(boot_ci[2],4),ICC_Assessment=qv_tr_icc_assessment(icc),ICC_CI_Span=ci_span,T1_Mean=round(mean(a),3),T1_SD=round(sd(a),3),T2_Mean=round(mean(b),3),T2_SD=round(sd(b),3),Pooled_SD=round(pooled_sd,3),SEM=round(sem,4),SEM_Consistency=round(sem_c,4),MDC95=round(mdc,4),MDC95_Percent_Native_Range=NA_real_,stringsAsFactors=FALSE)
    agr[[i]]<-data.frame(Score=nm,N_Paired=n,Mean_Change_T2_minus_T1=round(md,4),Change_CI95_Low=round(md_ci[1],4),Change_CI95_High=round(md_ci[2],4),Paired_t_p_value=paired_p,SD_Difference=round(sdd,4),Lower_LoA=round(loa[1],4),Upper_LoA=round(loa[2],4),Proportional_Bias_r=prop_r,Proportional_Bias_Slope=round(pb_slope,4),Proportional_Bias_CI95_Low=round(pb_low,4),Proportional_Bias_CI95_High=round(pb_high,4),Proportional_Bias_p=pb_p,Proportional_Bias_Assessment=if(is.finite(pb_p)&&pb_p<.05)"REVIEW — EVIDENCE OF PROPORTIONAL BIAS" else if(is.finite(pb_p))"NO STATISTICAL EVIDENCE OF PROPORTIONAL BIAS" else "CANNOT INTERPRET",Heteroscedasticity_Screen="ABS(CENTERED DIFFERENCE) ~ PARTICIPANT MEAN",Heteroscedasticity_Slope=round(het_slope,4),Heteroscedasticity_CI95_Low=round(het_low,4),Heteroscedasticity_CI95_High=round(het_high,4),Heteroscedasticity_p=het_p,Heteroscedasticity_Assessment=if(is.finite(het_p)&&het_p<.05)"REVIEW — DIFFERENCE DISPERSION VARIES WITH SCORE MAGNITUDE" else if(is.finite(het_p))"NO STATISTICAL HETEROSCEDASTICITY SIGNAL" else "CANNOT INTERPRET",stringsAsFactors=FALSE)
  }
  QV$test_retest_reliability<-do.call(rbind,rows); QV$test_retest_agreement<-do.call(rbind,agr)
  # Native-score range percentage.
  for(i in seq_len(nrow(QV$test_retest_reliability))) {
    nm<-QV$test_retest_reliability$Score[i]
    if(nm=="Score_Total") rng<-max(QV$items$Max_Value,na.rm=TRUE)-min(QV$items$Min_Value,na.rm=TRUE)
    else {dn<-sub("^Score_","",nm); j<-match(dn,qv_cfa_safe_name(QV$final_score_map$Domain)); its<-strsplit(as.character(QV$final_score_map$Items[j]),",\\s*")[[1]]; meta<-QV$items[QV$items$Item%in%its,,drop=FALSE]; rng<-max(meta$Max_Value,na.rm=TRUE)-min(meta$Min_Value,na.rm=TRUE); if(toupper(qv_get_setting("Score_Method", qv_get_setting("Provisional_Score_Method","MEAN")))=="SUM") rng<-rng*length(its)}
    if(is.finite(rng)&&rng>0) QV$test_retest_reliability$MDC95_Percent_Native_Range[i]<-round(100*QV$test_retest_reliability$MDC95[i]/rng,2)
  }
  # Supplementary item-level weighted kappa on scored ordinal retained items.
  tr_sc<-sc$scored_items; tr_sc[[id]]<-tr[[id]]; tr_sc[[tv]]<-tr[[tv]]; kres<-list()
  for(j in seq_along(QV$final_items)) {
    it<-QV$final_items[j]; col<-paste0(it,"__SCORED"); if(!col%in%names(tr_sc)) next
    meta<-QV$items[QV$items$Item==it,,drop=FALSE]
    if(!nrow(meta) || toupper(trimws(as.character(meta$Response_Type[1]))) != "ORDINAL") next
    a<-tr_sc[as.character(tr_sc[[tv]])==t1lab,c(id,col),drop=FALSE];b<-tr_sc[as.character(tr_sc[[tv]])==t2lab,c(id,col),drop=FALSE];names(a)[2]<-"x";names(b)[2]<-"y";w<-merge(a,b,by=id); lev<-as.character(seq(as.integer(meta$Min_Value[1]),as.integer(meta$Max_Value[1])))
    k<-qv_tr_quad_kappa(w$x,w$y,lev); kres[[length(kres)+1L]]<-data.frame(Item=it,N_Paired=sum(!is.na(w$x)&!is.na(w$y)),Weighted_Kappa=round(k,4),Assessment=qv_tr_kappa_assessment(k),Weighting="Quadratic",Role="Supplementary ordinal-item agreement diagnostic",stringsAsFactors=FALSE)
  }
  QV$test_retest_item_kappa<-if(length(kres))do.call(rbind,kres) else data.frame()
  good_prop<-mean(QV$test_retest_reliability$ICC>=.75,na.rm=TRUE)
  QV$test_retest_decision<-if(!nrow(QV$test_retest_reliability))"CANNOT ANALYSE" else if(good_prop>=.75)"SUPPORTED" else if(good_prop>=.50)"PARTIALLY SUPPORTED / REVIEW" else "REVIEW — TEMPORAL RELIABILITY"
  QV$test_retest_summary<-data.frame(Metric=c("Test-retest paired participants available","Final scores evaluated","Primary ICC formulation","ICC 95% CI method","SEM definition","Bootstrap iterations (secondary ICC CI)","Scores with ICC >= .75","Overall teaching decision","Automatic score/item modification"),Value=c(length(ids),nrow(QV$test_retest_reliability),"ICC(A,1) / ICC(2,1), two-way random-effects, absolute agreement, single measurement","F-based (McGraw & Wong, 1996)","SEM(agreement) = sqrt(occasion + error variance), two-way ANOVA",B,sum(QV$test_retest_reliability$ICC>=.75,na.rm=TRUE),QV$test_retest_decision,"None"),stringsAsFactors=FALSE)
  qv_set_module("Test-retest reliability & agreement","AVAILABLE",paste0("Test-retest reliability/agreement completed: ",QV$test_retest_decision,"."),paste0("paired n=",length(ids),"; scores=",nrow(QV$test_retest_reliability)))
  TRUE
}
