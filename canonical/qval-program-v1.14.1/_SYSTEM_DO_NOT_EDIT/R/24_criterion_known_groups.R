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
# QuestionnaireValidator - Module 9: Criterion Validity + Known-Groups Validity
# ==============================================================================
# Principles:
#   * Criterion validity is evaluated only against a prespecified external
#     criterion; ROC cut-points are sample-dependent diagnostics, not clinical
#     cut-offs unless independently validated.
#   * Known-groups validity is hypothesis-driven. The program may select the
#     comparison test automatically, but it will not invent a scientific
#     direction when one cannot be resolved transparently.
#   * Effect magnitude + 95% CI are primary interpretive outputs; p values are
#     supplementary and never the sole definition of validity.
# ==============================================================================

qv_cg_num_setting <- function(name, default) {
  x <- suppressWarnings(as.numeric(qv_get_setting(name, as.character(default))))
  if (!is.finite(x)) default else x
}

qv_cg_boot_B <- function() {
  max(200L, min(as.integer(qv_cg_num_setting("Validity_Bootstrap_Iterations", 1000)), 5000L))
}

qv_cg_score_columns <- function() {
  x <- grep("^Score_", names(QV$final_scores), value=TRUE)
  x[!grepl("_0_100$", x)]
}

qv_cg_auc <- function(score, y) {
  ok <- is.finite(score) & !is.na(y)
  score <- score[ok]; y <- as.integer(y[ok])
  n1 <- sum(y==1L); n0 <- sum(y==0L)
  if (n1 < 2L || n0 < 2L) return(NA_real_)
  r <- rank(score, ties.method="average")
  (sum(r[y==1L]) - n1*(n1+1)/2) / (n1*n0)
}

qv_cg_auc_boot_ci <- function(score, y, B=1000L, seed=2026L) {
  ok <- is.finite(score) & !is.na(y)
  score <- score[ok]; y <- as.integer(y[ok])
  i1 <- which(y==1L); i0 <- which(y==0L)
  if (length(i1)<5L || length(i0)<5L) return(c(NA_real_,NA_real_))
  set.seed(as.integer(seed))
  vals <- replicate(B, {
    ii <- c(sample(i1,length(i1),replace=TRUE), sample(i0,length(i0),replace=TRUE))
    qv_cg_auc(score[ii],y[ii])
  })
  vals <- vals[is.finite(vals)]
  if (length(vals)<max(100L,floor(B*.5))) return(c(NA_real_,NA_real_))
  as.numeric(stats::quantile(vals,c(.025,.975),na.rm=TRUE,names=FALSE,type=6))
}

qv_cg_threshold_table <- function(score, y, higher = TRUE) {
  ok <- is.finite(score) & !is.na(y)
  score <- as.numeric(score[ok]); y <- as.integer(y[ok])
  if (length(score) < 4L || sum(y == 1L) < 2L || sum(y == 0L) < 2L) return(data.frame())
  thresholds <- sort(unique(score))
  rows <- lapply(thresholds, function(th) {
    pred <- if (isTRUE(higher)) score >= th else score <= th
    tp <- sum(pred & y == 1L); fn <- sum(!pred & y == 1L)
    tn <- sum(!pred & y == 0L); fp <- sum(pred & y == 0L)
    sens <- if ((tp + fn) > 0L) tp / (tp + fn) else NA_real_
    spec <- if ((tn + fp) > 0L) tn / (tn + fp) else NA_real_
    ppv  <- if ((tp + fp) > 0L) tp / (tp + fp) else NA_real_
    npv  <- if ((tn + fn) > 0L) tn / (tn + fn) else NA_real_
    data.frame(Threshold = th, Sensitivity = sens, Specificity = spec, PPV = ppv, NPV = npv,
               Youden_J = if (is.finite(sens) && is.finite(spec)) sens + spec - 1 else NA_real_,
               stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

qv_cg_scalar <- function(x) {
  z <- qv_value(x)
  if (is.na(z)) "" else trimws(as.character(z))
}

qv_cg_score_lookup <- function(questionnaire_score) {
  # Reuse the finalized score/domain resolution introduced in Module 8.
  if (exists("qv_cv_score_lookup", mode="function")) return(qv_cv_score_lookup(questionnaire_score))
  requested <- qv_cg_scalar(questionnaire_score)
  if (toupper(requested)=="TOTAL SCORE" && "Score_Total" %in% names(QV$final_scores))
    return(list(ok=TRUE, requested=requested, column="Score_Total", label="Total score", reason=""))
  col <- paste0("Score_", qv_cfa_safe_name(requested))
  if (col %in% names(QV$final_scores)) return(list(ok=TRUE, requested=requested, column=col, label=requested, reason=""))
  list(ok=FALSE, requested=requested, column=NA_character_, label=requested, reason="Questionnaire_Score does not match Total score or a final questionnaire domain.")
}

qv_cg_criterion_joined <- function() {
  dat <- QV$input_v22$criterion_data
  if (is.null(dat) || !is.data.frame(dat) || !nrow(dat) || !"ID" %in% names(dat)) return(data.frame())
  ids <- as.character(QV$final_scores$ID)
  idx <- match(ids, as.character(dat$ID))
  ext <- dat[idx, setdiff(names(dat), "ID"), drop=FALSE]
  data.frame(QV$final_scores, ext, check.names=FALSE, stringsAsFactors=FALSE)
}

qv_cg_binary_01 <- function(x) {
  z <- x[!is.na(x)]
  if (!length(z)) return(list(ok=FALSE, reason="Criterion has no observed values."))
  zz <- suppressWarnings(as.numeric(as.character(z)))
  if (any(!is.finite(zz))) return(list(ok=FALSE, reason="Binary criterion must be coded numerically as 0 and 1."))
  lev <- sort(unique(zz))
  if (!identical(lev, c(0,1)) && !identical(lev, c(0L,1L)))
    return(list(ok=FALSE, reason=paste0("Binary criterion must use 0 = criterion negative and 1 = criterion positive; observed values: ", paste(lev,collapse=", "), ".")))
  y <- ifelse(is.na(x), NA_integer_, as.integer(as.numeric(as.character(x))))
  list(ok=TRUE, y=y, positive="1", negative="0", reason="")
}

qv_cg_cor_boot_ci <- function(x,y,method="spearman",B=1000L,seed=2026L) {
  ok <- is.finite(x) & is.finite(y); x<-x[ok]; y<-y[ok]; n<-length(x)
  if(n<10L || length(unique(x))<2L || length(unique(y))<2L) return(c(NA_real_,NA_real_))
  set.seed(as.integer(seed)); B<-max(200L,min(as.integer(B),5000L))
  vals<-replicate(B,{ii<-sample.int(n,n,replace=TRUE); suppressWarnings(cor(x[ii],y[ii],method=method,use="complete.obs"))})
  vals<-vals[is.finite(vals)]
  if(length(vals)<max(100L,floor(B*.5))) return(c(NA_real_,NA_real_))
  as.numeric(stats::quantile(vals,c(.025,.975),na.rm=TRUE,names=FALSE,type=6))
}

qv_cg_direction_ok <- function(estimate, expected) {
  if(!is.finite(estimate)) return(FALSE)
  expected<-toupper(expected)
  if(expected=="POSITIVE") return(estimate>0)
  if(expected=="NEGATIVE") return(estimate<0)
  if(expected=="NOT PRESPECIFIED") return(NA)
  FALSE
}

qv_cg_criterion_analysis <- function() {
  plan <- QV$input_v22$criterion_plan
  joined <- qv_cg_criterion_joined()
  QV$criterion_results <- data.frame(); QV$criterion_roc_summary <- data.frame(); QV$criterion_association_summary <- data.frame(); QV$criterion_thresholds <- data.frame()
  if (is.null(plan) || !is.data.frame(plan) || !nrow(plan) || !nrow(joined)) {
    QV$criterion_decision <- "SKIPPED — criterion plan/data unavailable"
    return(FALSE)
  }

  auc_min <- qv_cg_num_setting("Criterion_Min_AUC",.70)
  corr_min <- qv_cg_num_setting("Criterion_Min_Abs_Correlation",.30)
  B <- qv_cg_boot_B(); seed <- as.integer(qv_cg_num_setting("Random_Seed",2026))
  rows<-vector("list",nrow(plan)); rocs<-list(); assocs<-list(); threshold_rows<-list()

  for(i in seq_len(nrow(plan))) {
    requested_score <- qv_cg_scalar(plan$Questionnaire_Score[i])
    criterion <- qv_cg_scalar(plan$Criterion_Variable[i])
    ctype <- toupper(qv_cg_scalar(plan$Criterion_Type[i]))
    expected <- toupper(qv_cg_scalar(plan$Expected_Direction[i]))
    score_info <- qv_cg_score_lookup(requested_score)
    problems <- character()
    if(!ctype %in% c("BINARY","ORDINAL","CONTINUOUS")) problems<-c(problems,"Criterion_Type must be Binary, Ordinal, or Continuous.")
    if(!expected %in% c("POSITIVE","NEGATIVE","NOT PRESPECIFIED")) problems<-c(problems,"Expected_Direction must be Positive, Negative, or Not prespecified.")
    if(!criterion %in% names(joined)) problems<-c(problems,paste0("Criterion variable not found: ",criterion,"."))
    if(!isTRUE(score_info$ok)) problems<-c(problems,score_info$reason)
    if(length(problems)) {
      rows[[i]]<-data.frame(Hypothesis_ID=sprintf("CR_%03d",i),Plan_Row=i,Questionnaire_Score=requested_score,Final_Score=ifelse(is.na(score_info$column),"",score_info$column),Criterion_Variable=criterion,Criterion_Type=tools::toTitleCase(tolower(ctype)),Expected_Direction=tools::toTitleCase(tolower(expected)),Method="NOT EVALUATED",N=NA_integer_,Estimate=NA_real_,CI95_Low=NA_real_,CI95_High=NA_real_,p_value=NA_real_,Reference="",Direction_Met="NOT EVALUATED",Magnitude_Met="NOT EVALUATED",Hypothesis_Result="NOT EVALUATED",Input_Status="REVIEW",Review_Reason=paste(unique(problems),collapse=" "),stringsAsFactors=FALSE)
      next
    }

    score <- qv_safe_numeric(joined[[score_info$column]])
    crit_raw <- joined[[criterion]]

    if(ctype=="BINARY") {
      bc<-qv_cg_binary_01(crit_raw)
      if(!isTRUE(bc$ok)) {
        rows[[i]]<-data.frame(Hypothesis_ID=sprintf("CR_%03d",i),Plan_Row=i,Questionnaire_Score=requested_score,Final_Score=score_info$column,Criterion_Variable=criterion,Criterion_Type="Binary",Expected_Direction=tools::toTitleCase(tolower(expected)),Method="ROC/AUC",N=NA_integer_,Estimate=NA_real_,CI95_Low=NA_real_,CI95_High=NA_real_,p_value=NA_real_,Reference=paste0("AUC >= ",sprintf("%.2f",auc_min)),Direction_Met="NOT EVALUATED",Magnitude_Met="NOT EVALUATED",Hypothesis_Result="NOT EVALUATED",Input_Status="REVIEW",Review_Reason=bc$reason,stringsAsFactors=FALSE)
        next
      }
      ok<-is.finite(score)&!is.na(bc$y); n<-sum(ok)
      raw_auc<-qv_cg_auc(score[ok],bc$y[ok])
      oriented <- if(expected=="NEGATIVE") -score else score
      auc<-qv_cg_auc(oriented[ok],bc$y[ok]); ci<-qv_cg_auc_boot_ci(oriented[ok],bc$y[ok],B,seed+i*101L)
      higher <- expected!="NEGATIVE"
      tab<-qv_cg_threshold_table(score[ok],bc$y[ok],higher=higher)
      best<-if(nrow(tab)) tab[which.max(ifelse(is.finite(tab$Youden_J),tab$Youden_J,-Inf)),,drop=FALSE] else data.frame()
      dir_ok<-if(expected=="NOT PRESPECIFIED") NA else if(expected=="POSITIVE") raw_auc>=.5 else raw_auc<=.5
      mag_ok<-is.finite(auc)&&auc>=auc_min
      result<-if(expected=="NOT PRESPECIFIED") "DIRECTION NOT PRESPECIFIED" else if(isTRUE(dir_ok)&&mag_ok) "SUPPORTED" else "NOT SUPPORTED"
      rocrow<-data.frame(Hypothesis_ID=sprintf("CR_%03d",i),Questionnaire_Score=requested_score,Final_Score=score_info$column,Criterion_Variable=criterion,Positive_Class="1",Negative_Class="0",Expected_Direction=tools::toTitleCase(tolower(expected)),N=n,Positive_N=sum(bc$y[ok]==1L),Negative_N=sum(bc$y[ok]==0L),Raw_AUC=round(raw_auc,4),AUC=round(auc,4),AUC_CI95_Low=round(ci[1],4),AUC_CI95_High=round(ci[2],4),AUC_Hypothesis=paste0("AUC >= ",sprintf("%.2f",auc_min)),Hypothesis_Result=result,Youden_Threshold=if(nrow(best))round(best$Threshold[1],4)else NA_real_,Sensitivity=if(nrow(best))round(best$Sensitivity[1],4)else NA_real_,Specificity=if(nrow(best))round(best$Specificity[1],4)else NA_real_,PPV=if(nrow(best))round(best$PPV[1],4)else NA_real_,NPV=if(nrow(best))round(best$NPV[1],4)else NA_real_,Youden_J=if(nrow(best))round(best$Youden_J[1],4)else NA_real_,Cutpoint_Interpretation="Sample-dependent Youden diagnostic only — not a clinical cut-off without independent validation",stringsAsFactors=FALSE)
      rocs[[length(rocs)+1L]]<-rocrow
      if(nrow(tab)){tab$Hypothesis_ID<-sprintf("CR_%03d",i);tab$Final_Score<-score_info$column;tab$Criterion_Variable<-criterion;threshold_rows[[length(threshold_rows)+1L]]<-tab}
      rows[[i]]<-data.frame(Hypothesis_ID=sprintf("CR_%03d",i),Plan_Row=i,Questionnaire_Score=requested_score,Final_Score=score_info$column,Criterion_Variable=criterion,Criterion_Type="Binary",Expected_Direction=tools::toTitleCase(tolower(expected)),Method="ROC/AUC",N=n,Estimate=round(auc,4),CI95_Low=round(ci[1],4),CI95_High=round(ci[2],4),p_value=NA_real_,Reference=paste0("AUC >= ",sprintf("%.2f",auc_min)),Direction_Met=if(expected=="NOT PRESPECIFIED")"NOT PRESPECIFIED"else ifelse(isTRUE(dir_ok),"YES","NO"),Magnitude_Met=ifelse(mag_ok,"YES","NO"),Hypothesis_Result=result,Input_Status="OK",Review_Reason=if(expected=="NOT PRESPECIFIED")"Expected direction was not prespecified; ROC is descriptive/exploratory."else"",stringsAsFactors=FALSE)
    } else {
      crit<-qv_safe_numeric(crit_raw); ok<-is.finite(score)&is.finite(crit); n<-sum(ok)
      if(ctype=="ORDINAL") {
        lev<-sort(unique(crit[ok])); coding_ok<-length(lev)>=2L && all(abs(lev-round(lev))<1e-10)
        if(!coding_ok) {
          rows[[i]]<-data.frame(Hypothesis_ID=sprintf("CR_%03d",i),Plan_Row=i,Questionnaire_Score=requested_score,Final_Score=score_info$column,Criterion_Variable=criterion,Criterion_Type="Ordinal",Expected_Direction=tools::toTitleCase(tolower(expected)),Method="Spearman correlation",N=n,Estimate=NA_real_,CI95_Low=NA_real_,CI95_High=NA_real_,p_value=NA_real_,Reference=paste0("|rho| >= ",sprintf("%.2f",corr_min)),Direction_Met="NOT EVALUATED",Magnitude_Met="NOT EVALUATED",Hypothesis_Result="NOT EVALUATED",Input_Status="REVIEW",Review_Reason="Ordinal criterion must be numerically coded in increasing order (for example 1 < 2 < 3).",stringsAsFactors=FALSE); next
        }
        tt<-tryCatch(suppressWarnings(cor.test(score[ok],crit[ok],method="spearman",exact=FALSE)),error=function(e)NULL)
        est<-if(is.null(tt)) suppressWarnings(cor(score[ok],crit[ok],method="spearman")) else unname(tt$estimate[1]); pv<-if(is.null(tt))NA_real_ else tt$p.value
        ci<-qv_cg_cor_boot_ci(score[ok],crit[ok],"spearman",B,seed+i*137L); method_name<-"Spearman correlation"; slope<-NA_real_; r2<-NA_real_
      } else {
        tt<-tryCatch(suppressWarnings(cor.test(score[ok],crit[ok],method="pearson")),error=function(e)NULL)
        est<-if(is.null(tt)) suppressWarnings(cor(score[ok],crit[ok],method="pearson")) else unname(tt$estimate[1]); pv<-if(is.null(tt))NA_real_ else tt$p.value
        ci<-qv_cg_cor_boot_ci(score[ok],crit[ok],"pearson",B,seed+i*137L); method_name<-"Pearson correlation + simple linear regression"
        fit<-tryCatch(lm(crit[ok]~score[ok]),error=function(e)NULL); slope<-if(is.null(fit))NA_real_ else unname(coef(fit)[2]); r2<-if(is.null(fit))NA_real_ else summary(fit)$r.squared
      }
      dir_ok<-qv_cg_direction_ok(est,expected); mag_ok<-is.finite(est)&&abs(est)>=corr_min
      result<-if(expected=="NOT PRESPECIFIED")"DIRECTION NOT PRESPECIFIED" else if(isTRUE(dir_ok)&&mag_ok)"SUPPORTED" else "NOT SUPPORTED"
      assocrow<-data.frame(Hypothesis_ID=sprintf("CR_%03d",i),Questionnaire_Score=requested_score,Final_Score=score_info$column,Criterion_Variable=criterion,Criterion_Type=tools::toTitleCase(tolower(ctype)),Method=method_name,N=n,Correlation=round(est,4),CI95_Low=round(ci[1],4),CI95_High=round(ci[2],4),p_value=pv,Regression_Slope=round(slope,4),R2=round(r2,4),Expected_Direction=tools::toTitleCase(tolower(expected)),Reference=paste0("|r| >= ",sprintf("%.2f",corr_min)," teaching heuristic"),Hypothesis_Result=result,stringsAsFactors=FALSE)
      assocs[[length(assocs)+1L]]<-assocrow
      rows[[i]]<-data.frame(Hypothesis_ID=sprintf("CR_%03d",i),Plan_Row=i,Questionnaire_Score=requested_score,Final_Score=score_info$column,Criterion_Variable=criterion,Criterion_Type=tools::toTitleCase(tolower(ctype)),Expected_Direction=tools::toTitleCase(tolower(expected)),Method=method_name,N=n,Estimate=round(est,4),CI95_Low=round(ci[1],4),CI95_High=round(ci[2],4),p_value=pv,Reference=paste0("|r| >= ",sprintf("%.2f",corr_min)," teaching heuristic"),Direction_Met=if(expected=="NOT PRESPECIFIED")"NOT PRESPECIFIED"else ifelse(isTRUE(dir_ok),"YES","NO"),Magnitude_Met=ifelse(mag_ok,"YES","NO"),Hypothesis_Result=result,Input_Status=ifelse(is.finite(est),"OK","REVIEW"),Review_Reason=if(!is.finite(est))"Insufficient paired numeric observations or no variation."else if(expected=="NOT PRESPECIFIED")"Expected direction was not prespecified; association is descriptive/exploratory."else"",stringsAsFactors=FALSE)
    }
  }

  QV$criterion_results<-do.call(rbind,rows)
  QV$criterion_roc_summary<-if(length(rocs))do.call(rbind,rocs)else data.frame()
  QV$criterion_association_summary<-if(length(assocs))do.call(rbind,assocs)else data.frame()
  QV$criterion_thresholds<-if(length(threshold_rows))do.call(rbind,threshold_rows)else data.frame()
  eval<-QV$criterion_results$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED")
  if(!any(eval)) QV$criterion_decision<-"REVIEW — no confirmatory criterion hypothesis evaluated"
  else {
    prop<-mean(QV$criterion_results$Hypothesis_Result[eval]=="SUPPORTED")
    incomplete<-sum(!eval)>0
    base<-if(prop>=.75)"SUPPORTED" else if(prop>=.50)"PARTIALLY SUPPORTED / REVIEW" else "NOT SUPPORTED"
    QV$criterion_decision<-if(incomplete && base=="SUPPORTED")"SUPPORTED WITH REVIEW" else if(incomplete)paste0(base," / INCOMPLETE") else base
  }
  TRUE
}

qv_cg_skew <- function(x) {
  x<-x[is.finite(x)]; n<-length(x); if(n<3L||sd(x)==0) return(NA_real_)
  m<-mean(x); s<-sd(x); n/((n-1)*(n-2))*sum(((x-m)/s)^3)
}

qv_cg_hedges_g <- function(x1,x2) {
  x1<-x1[is.finite(x1)]; x2<-x2[is.finite(x2)]; n1<-length(x1); n2<-length(x2)
  if(n1<2L||n2<2L) return(NA_real_)
  sp<-sqrt(((n1-1)*var(x1)+(n2-1)*var(x2))/(n1+n2-2)); if(!is.finite(sp)||sp==0) return(NA_real_)
  d<-(mean(x1)-mean(x2))/sp; J<-1-3/(4*(n1+n2)-9); J*d
}

qv_cg_rank_biserial <- function(x1,x2) {
  x1<-x1[is.finite(x1)]; x2<-x2[is.finite(x2)]; n1<-length(x1); n2<-length(x2)
  if(!n1||!n2) return(NA_real_)
  # For a two-sample wilcox.test, R reports the Mann-Whitney/Wilcoxon rank-sum
  # statistic on the 0..n1*n2 scale; use it directly for rank-biserial r.
  u1<-as.numeric(suppressWarnings(stats::wilcox.test(x1,x2,exact=FALSE)$statistic))
  2*u1/(n1*n2)-1
}

qv_cg_effect_boot_ci <- function(x1,x2,fun,B,seed) {
  x1<-x1[is.finite(x1)];x2<-x2[is.finite(x2)]
  if(length(x1)<5L||length(x2)<5L) return(c(NA_real_,NA_real_))
  set.seed(as.integer(seed)); vals<-replicate(B,fun(sample(x1,length(x1),TRUE),sample(x2,length(x2),TRUE)));vals<-vals[is.finite(vals)]
  if(length(vals)<max(100L,floor(B*.5))) return(c(NA_real_,NA_real_))
  as.numeric(stats::quantile(vals,c(.025,.975),na.rm=TRUE,names=FALSE,type=6))
}

qv_cg_eta_squared <- function(x,g) {
  ok<-is.finite(x)&!is.na(g);x<-x[ok];g<-as.factor(g[ok])
  if(length(x)<3L||nlevels(g)<2L) return(NA_real_)
  grand<-mean(x); ss_total<-sum((x-grand)^2)
  if(!is.finite(ss_total)||ss_total<=0) return(NA_real_)
  means<-tapply(x,g,mean); ns<-table(g)
  ss_between<-sum(as.numeric(ns[names(means)])*(means-grand)^2)
  ss_between/ss_total
}

qv_cg_group_effect_boot_ci <- function(x,g,fun,B,seed) {
  ok<-is.finite(x)&!is.na(g);x<-x[ok];g<-g[ok];n<-length(x)
  if(n<15L||length(unique(g))<2L) return(c(NA_real_,NA_real_))
  set.seed(as.integer(seed)); vals<-replicate(B,{ii<-sample.int(n,n,replace=TRUE);fun(x[ii],g[ii])});vals<-vals[is.finite(vals)]
  if(length(vals)<max(100L,floor(B*.5))) return(c(NA_real_,NA_real_))
  as.numeric(stats::quantile(vals,c(.025,.975),na.rm=TRUE,names=FALSE,type=6))
}

qv_cg_known_joined <- function() {
  dat <- QV$input_v22$known_groups_data
  if (is.null(dat) || !is.data.frame(dat) || !nrow(dat) || !"ID" %in% names(dat)) return(data.frame())
  ids <- as.character(QV$final_scores$ID)
  idx <- match(ids, as.character(dat$ID))
  ext <- dat[idx, setdiff(names(dat), "ID"), drop=FALSE]
  data.frame(QV$final_scores, ext, check.names=FALSE, stringsAsFactors=FALSE)
}

qv_cg_binary_group <- function(x) {
  z<-x[!is.na(x)]
  if(!length(z)) return(list(ok=FALSE,reason="Grouping variable has no observed values."))
  zz<-suppressWarnings(as.numeric(as.character(z)))
  if(any(!is.finite(zz))) return(list(ok=FALSE,reason="Binary known-groups variable must be coded numerically as 0 and 1."))
  lev<-sort(unique(zz))
  if(!identical(lev,c(0,1))&&!identical(lev,c(0L,1L))) return(list(ok=FALSE,reason=paste0("Binary known-groups variable must use 0 and 1; observed values: ",paste(lev,collapse=", "),".")))
  list(ok=TRUE,g=ifelse(is.na(x),NA_integer_,as.integer(as.numeric(as.character(x)))),reason="")
}

qv_cg_ordinal_group <- function(x) {
  z<-x[!is.na(x)]
  if(!length(z)) return(list(ok=FALSE,reason="Grouping variable has no observed values."))
  zz<-suppressWarnings(as.numeric(as.character(z)))
  if(any(!is.finite(zz))) return(list(ok=FALSE,reason="Ordinal known-groups variable must use increasing numeric codes such as 1 < 2 < 3."))
  lev<-sort(unique(zz))
  if(length(lev)<2L) return(list(ok=FALSE,reason="Ordinal known-groups variable must contain at least two observed ordered levels."))
  list(ok=TRUE,g=ifelse(is.na(x),NA_real_,as.numeric(as.character(x))),levels=lev,reason="")
}

qv_cg_nominal_group <- function(x) {
  z<-as.character(x);lev<-sort(unique(z[!is.na(z)&nzchar(trimws(z))]))
  if(length(lev)<3L) return(list(ok=FALSE,reason=paste0("Nominal known-groups analysis requires at least three observed groups; found ",length(lev),".")))
  list(ok=TRUE,g=z,levels=lev,reason="")
}

qv_cg_known_groups_analysis <- function() {
  plan<-QV$input_v22$known_groups_plan
  joined<-qv_cg_known_joined()
  QV$known_groups_results<-data.frame();QV$known_groups_descriptives<-data.frame()
  if(is.null(plan)||!is.data.frame(plan)||!nrow(plan)||!nrow(joined)){
    QV$known_groups_decision<-"SKIPPED — known-groups plan/data unavailable";return(FALSE)
  }

  B<-qv_cg_boot_B(); seed<-as.integer(qv_cg_num_setting("Random_Seed",2026))
  min_binary<-qv_cg_num_setting("Known_Groups_Min_Abs_Effect",.20)
  min_nominal<-qv_cg_num_setting("Known_Groups_Min_Eta2",.01)
  min_ordinal<-qv_cg_num_setting("Known_Groups_Min_Abs_Trend",.20)
  rows<-vector("list",nrow(plan));desc<-list()

  for(i in seq_len(nrow(plan))){
    requested_score<-qv_cg_scalar(plan$Questionnaire_Score[i])
    gv<-qv_cg_scalar(plan$Group_Variable[i])
    gtype<-toupper(qv_cg_scalar(plan$Group_Type[i]))
    expected<-toupper(qv_cg_scalar(plan$Expected_Pattern[i]))
    score_info<-qv_cg_score_lookup(requested_score)
    problems<-character()
    if(!gtype%in%c("BINARY","NOMINAL","ORDINAL")) problems<-c(problems,"Group_Type must be Binary, Nominal, or Ordinal.")
    allowed_patterns<-c("HIGHER IN GROUP 1","HIGHER IN GROUP 0","ANY GROUP DIFFERENCE","INCREASES WITH GROUP LEVEL","DECREASES WITH GROUP LEVEL")
    if(!expected%in%allowed_patterns) problems<-c(problems,"Expected_Pattern is not one of the allowed dropdown values.")
    if(!gv%in%names(joined)) problems<-c(problems,paste0("Known-groups variable not found: ",gv,"."))
    if(!isTRUE(score_info$ok)) problems<-c(problems,score_info$reason)
    if(gtype=="BINARY"&&!expected%in%c("HIGHER IN GROUP 1","HIGHER IN GROUP 0")) problems<-c(problems,"Binary Group_Type requires Higher in group 1 or Higher in group 0.")
    if(gtype=="NOMINAL"&&expected!="ANY GROUP DIFFERENCE") problems<-c(problems,"Nominal Group_Type uses Any group difference in the core course/program.")
    if(gtype=="ORDINAL"&&!expected%in%c("INCREASES WITH GROUP LEVEL","DECREASES WITH GROUP LEVEL")) problems<-c(problems,"Ordinal Group_Type requires an increasing or decreasing score trend.")
    if(length(problems)){
      rows[[i]]<-data.frame(Hypothesis_ID=sprintf("KG_%03d",i),Plan_Row=i,Questionnaire_Score=requested_score,Final_Score=ifelse(is.na(score_info$column),"",score_info$column),Grouping_Variable=gv,Group_Type=tools::toTitleCase(tolower(gtype)),Expected_Pattern=tools::toTitleCase(tolower(expected)),Method="NOT EVALUATED",N=NA_integer_,Groups_Observed=NA_integer_,Expected_Group=NA_character_,Comparison_Group=NA_character_,Statistic=NA_real_,p_value=NA_real_,Effect_Size_Type="",Effect_Size=NA_real_,Effect_CI95_Low=NA_real_,Effect_CI95_High=NA_real_,Magnitude_Rule="",Direction_Met="NOT EVALUATED",Magnitude_Met="NOT EVALUATED",Hypothesis_Result="NOT EVALUATED",Input_Status="REVIEW",Review_Reason=paste(unique(problems),collapse=" "),stringsAsFactors=FALSE)
      next
    }

    score<-qv_safe_numeric(joined[[score_info$column]]);graw<-joined[[gv]]
    method<-"";stat<-NA_real_;pval<-NA_real_;eff_type<-"";eff<-NA_real_;ci<-c(NA_real_,NA_real_);dir_ok<-NA;mag_ok<-FALSE;expected_group<-NA_character_;comparison_group<-NA_character_;n<-0L;ng<-0L;rule<-"";review_reason<-""

    if(gtype=="BINARY"){
      bg<-qv_cg_binary_group(graw)
      if(!isTRUE(bg$ok)){review_reason<-bg$reason}else{
        higher<-if(expected=="HIGHER IN GROUP 1")1L else 0L;lower<-1L-higher
        a<-score[bg$g==higher & is.finite(score)];b<-score[bg$g==lower & is.finite(score)]
        n<-length(a)+length(b);ng<-2L;expected_group<-as.character(higher);comparison_group<-as.character(lower)
        approx<-length(a)>=30L&&length(b)>=30L&&is.finite(qv_cg_skew(a))&&is.finite(qv_cg_skew(b))&&abs(qv_cg_skew(a))<=1&&abs(qv_cg_skew(b))<=1
        if(approx){tt<-tryCatch(stats::t.test(a,b,var.equal=FALSE),error=function(e)NULL);eff<-qv_cg_hedges_g(a,b);ci<-qv_cg_effect_boot_ci(a,b,qv_cg_hedges_g,B,seed+i*37L);method<-"Welch two-sample t-test";eff_type<-"Hedges g";stat<-if(is.null(tt))NA_real_ else unname(tt$statistic);pval<-if(is.null(tt))NA_real_ else tt$p.value}
        else{wt<-tryCatch(stats::wilcox.test(a,b,exact=FALSE),error=function(e)NULL);eff<-qv_cg_rank_biserial(a,b);ci<-qv_cg_effect_boot_ci(a,b,qv_cg_rank_biserial,B,seed+i*37L);method<-"Mann-Whitney U";eff_type<-"Rank-biserial r";stat<-if(is.null(wt))NA_real_ else unname(wt$statistic);pval<-if(is.null(wt))NA_real_ else wt$p.value}
        dir_ok<-is.finite(eff)&&eff>0;mag_ok<-is.finite(eff)&&abs(eff)>=min_binary;rule<-paste0("|effect| >= ",sprintf("%.2f",min_binary)," teaching heuristic")
        for(gr in c(0,1)){xx<-score[bg$g==gr & is.finite(score)];if(length(xx))desc[[length(desc)+1L]]<-data.frame(Hypothesis_ID=sprintf("KG_%03d",i),Final_Score=score_info$column,Grouping_Variable=gv,Group_Type="Binary",Group=as.character(gr),Group_Order=gr,N=length(xx),Mean=mean(xx),SD=stats::sd(xx),Median=stats::median(xx),Q1=as.numeric(stats::quantile(xx,.25)),Q3=as.numeric(stats::quantile(xx,.75)),Skewness=qv_cg_skew(xx),stringsAsFactors=FALSE)}
      }
    }

    if(gtype=="NOMINAL"){
      ngp<-qv_cg_nominal_group(graw)
      if(!isTRUE(ngp$ok)){review_reason<-ngp$reason}else{
        ok<-is.finite(score)&!is.na(ngp$g)&nzchar(trimws(ngp$g));x<-score[ok];g<-as.factor(ngp$g[ok]);n<-length(x);ng<-nlevels(g)
        counts<-table(g);if(any(counts<2L)){review_reason<-"Each nominal group must contain at least two evaluable questionnaire scores."}else{
          sk<-tapply(x,g,qv_cg_skew);approx<-all(counts>=20L)&all(is.finite(sk))&all(abs(sk)<=1)
          if(approx){tt<-tryCatch(stats::oneway.test(x~g,var.equal=FALSE),error=function(e)NULL);method<-"Welch one-way ANOVA";stat<-if(is.null(tt))NA_real_ else unname(tt$statistic);pval<-if(is.null(tt))NA_real_ else tt$p.value}
          else{kt<-tryCatch(stats::kruskal.test(x~g),error=function(e)NULL);method<-"Kruskal-Wallis test";stat<-if(is.null(kt))NA_real_ else unname(kt$statistic);pval<-if(is.null(kt))NA_real_ else kt$p.value}
          eff<-qv_cg_eta_squared(x,g);ci<-qv_cg_group_effect_boot_ci(x,g,qv_cg_eta_squared,B,seed+i*41L);eff_type<-"Eta-squared";dir_ok<-TRUE;mag_ok<-is.finite(eff)&&eff>=min_nominal;rule<-paste0("eta-squared >= ",sprintf("%.2f",min_nominal)," teaching heuristic")
          for(j in seq_along(levels(g))){gr<-levels(g)[j];xx<-x[g==gr];desc[[length(desc)+1L]]<-data.frame(Hypothesis_ID=sprintf("KG_%03d",i),Final_Score=score_info$column,Grouping_Variable=gv,Group_Type="Nominal",Group=gr,Group_Order=j,N=length(xx),Mean=mean(xx),SD=stats::sd(xx),Median=stats::median(xx),Q1=as.numeric(stats::quantile(xx,.25)),Q3=as.numeric(stats::quantile(xx,.75)),Skewness=qv_cg_skew(xx),stringsAsFactors=FALSE)}
        }
      }
    }

    if(gtype=="ORDINAL"){
      og<-qv_cg_ordinal_group(graw)
      if(!isTRUE(og$ok)){review_reason<-og$reason}else{
        ok<-is.finite(score)&is.finite(og$g);x<-score[ok];g<-og$g[ok];n<-length(x);ng<-length(unique(g))
        if(n<10L||ng<2L){review_reason<-"Ordinal trend analysis requires at least 10 evaluable observations across at least two ordered groups."}else{
          rho<-suppressWarnings(stats::cor(x,g,method="spearman",use="complete.obs"));ci<-qv_cg_cor_boot_ci(x,g,"spearman",B,seed+i*43L)
          ct<-tryCatch(suppressWarnings(stats::cor.test(x,g,method="spearman",exact=FALSE)),error=function(e)NULL);method<-"Spearman ordered-group trend";stat<-rho;pval<-if(is.null(ct))NA_real_ else ct$p.value;eff_type<-"Spearman rho";eff<-rho
          dir_ok<-if(expected=="INCREASES WITH GROUP LEVEL")is.finite(rho)&&rho>0 else is.finite(rho)&&rho<0;mag_ok<-is.finite(rho)&&abs(rho)>=min_ordinal;rule<-paste0("|rho| >= ",sprintf("%.2f",min_ordinal)," teaching heuristic")
          for(j in seq_along(og$levels)){gr<-og$levels[j];xx<-score[is.finite(score)&og$g==gr];if(length(xx))desc[[length(desc)+1L]]<-data.frame(Hypothesis_ID=sprintf("KG_%03d",i),Final_Score=score_info$column,Grouping_Variable=gv,Group_Type="Ordinal",Group=as.character(gr),Group_Order=j,N=length(xx),Mean=mean(xx),SD=stats::sd(xx),Median=stats::median(xx),Q1=as.numeric(stats::quantile(xx,.25)),Q3=as.numeric(stats::quantile(xx,.75)),Skewness=qv_cg_skew(xx),stringsAsFactors=FALSE)}
        }
      }
    }

    if(nzchar(review_reason)){
      result<-"NOT EVALUATED";input_status<-"REVIEW";dir_txt<-"NOT EVALUATED";mag_txt<-"NOT EVALUATED"
    } else {
      result<-if(isTRUE(dir_ok)&&isTRUE(mag_ok))"SUPPORTED" else "NOT SUPPORTED";input_status<-"OK";dir_txt<-if(isTRUE(dir_ok))"YES" else "NO";mag_txt<-if(isTRUE(mag_ok))"YES" else "NO"
    }
    rows[[i]]<-data.frame(Hypothesis_ID=sprintf("KG_%03d",i),Plan_Row=i,Questionnaire_Score=requested_score,Final_Score=score_info$column,Grouping_Variable=gv,Group_Type=tools::toTitleCase(tolower(gtype)),Expected_Pattern=tools::toTitleCase(tolower(expected)),Method=if(nzchar(method))method else "NOT EVALUATED",N=n,Groups_Observed=ng,Expected_Group=expected_group,Comparison_Group=comparison_group,Statistic=round(stat,4),p_value=pval,Effect_Size_Type=eff_type,Effect_Size=round(eff,4),Effect_CI95_Low=round(ci[1],4),Effect_CI95_High=round(ci[2],4),Magnitude_Rule=rule,Direction_Met=dir_txt,Magnitude_Met=mag_txt,Hypothesis_Result=result,Input_Status=input_status,Review_Reason=review_reason,stringsAsFactors=FALSE)
  }

  QV$known_groups_results<-do.call(rbind,rows)
  QV$known_groups_descriptives<-if(length(desc))do.call(rbind,desc) else data.frame()
  evaluated<-QV$known_groups_results$Hypothesis_Result%in%c("SUPPORTED","NOT SUPPORTED")
  if(!any(evaluated)){QV$known_groups_decision<-"REVIEW — no known-groups hypothesis could be evaluated";return(FALSE)}
  prop<-mean(QV$known_groups_results$Hypothesis_Result[evaluated]=="SUPPORTED")
  QV$known_groups_decision<-if(prop>=.75)"SUPPORTED" else if(prop>=.50)"PARTIALLY SUPPORTED / REVIEW" else "NOT SUPPORTED"
  TRUE
}

qv_run_criterion_known_groups <- function() {
  if(is.null(QV$final_scores)||!nrow(QV$final_scores)){qv_set_module("Criterion & known-groups validity","SKIPPED","Final scores are unavailable.","");return(FALSE)}
  criterion_ok<-qv_cg_criterion_analysis(); kg_ok<-qv_cg_known_groups_analysis()
  QV$criterion_known_groups_summary<-data.frame(
    Metric=c("Criterion validity status","Known-groups validity status","Criterion hypotheses planned","Criterion hypotheses evaluated","Binary ROC hypotheses","Ordinal/continuous association hypotheses","Known-groups hypotheses planned","Known-groups hypotheses evaluated","Automatic score/item modification"),
    Value=c(QV$criterion_decision,QV$known_groups_decision,
            if(is.null(QV$input_v22$criterion_plan))0 else nrow(QV$input_v22$criterion_plan),
            if(is.null(QV$criterion_results))0 else sum(QV$criterion_results$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED")),
            nrow(QV$criterion_roc_summary),nrow(QV$criterion_association_summary),if(is.null(QV$input_v22$known_groups_plan))0 else nrow(QV$input_v22$known_groups_plan),if(is.null(QV$known_groups_results))0 else sum(QV$known_groups_results$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED")),"None"),stringsAsFactors=FALSE)
  qv_set_module("Criterion & known-groups validity","AVAILABLE",paste0("Criterion: ",QV$criterion_decision,"; known-groups: ",QV$known_groups_decision,"."),paste0("criterion hypotheses=",nrow(QV$criterion_results),"; known-groups rows=",nrow(QV$known_groups_results)))
  isTRUE(criterion_ok)||isTRUE(kg_ok)
}
