#!/usr/bin/env Rscript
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

args <- commandArgs(trailingOnly=TRUE)
get_arg <- function(prefix, default=NULL){ hit <- args[startsWith(args,prefix)]; if(!length(hit)) return(default); sub(prefix,"",hit[[1]],fixed=TRUE) }
request_path <- get_arg("--request=")
result_path <- get_arg("--result=")
if (is.null(request_path) || is.null(result_path)) stop("--request and --result are required", call.=FALSE)
if (!requireNamespace("jsonlite", quietly=TRUE)) stop("jsonlite is required", call.=FALSE)
req <- jsonlite::fromJSON(request_path, simplifyVector=FALSE)
`%||%` <- function(x,y) if(is.null(x)||length(x)==0) y else x
qv284_script_path <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly=FALSE), value=TRUE)[1])
source(file.path(dirname(normalizePath(qv284_script_path,winslash="/",mustWork=TRUE)),"qval_score_core_v284.R"),local=TRUE)
source(file.path(dirname(normalizePath(qv284_script_path,winslash="/",mustWork=TRUE)),"qval_association_core_v284.R"),local=TRUE)
scalar <- function(x,d=""){ if(is.null(x)||!length(x)) return(d); as.character(x[[1]]) }
num <- function(x,d=NA_real_){ z<-suppressWarnings(as.numeric(x)); if(!length(z)||!is.finite(z[1])) d else z[1] }
read_source <- function(path){
  ext <- tolower(tools::file_ext(path))
  if(ext=="csv") return(utils::read.csv(path,check.names=FALSE,stringsAsFactors=FALSE))
  if(ext %in% c("xlsx","xls")){
    if(!requireNamespace("readxl",quietly=TRUE)) stop("readxl is required for Excel input",call.=FALSE)
    sheets <- readxl::excel_sheets(path)
    if(!length(sheets)) stop("The Excel file contains no worksheets.",call.=FALSE)
    sheet_scores <- vapply(seq_along(sheets),function(i){
      probe <- tryCatch(readxl::read_excel(path,sheet=sheets[[i]],n_max=50,.name_repair="minimal"),error=function(e)NULL)
      if(is.null(probe)) -Inf else ncol(probe)*1000+nrow(probe)
    },numeric(1))
    pick <- which.max(sheet_scores)
    return(as.data.frame(readxl::read_excel(path,sheet=sheets[[pick]],.name_repair="minimal"),check.names=FALSE,stringsAsFactors=FALSE))
  }
  stop("Criterion validity supports CSV/XLSX/XLS source files.",call.=FALSE)
}
clean_numeric <- function(x) suppressWarnings(as.numeric(as.character(x)))
boot_spearman <- function(x,y,B=1000,seed=2026){
  ok<-is.finite(x)&is.finite(y);x<-x[ok];y<-y[ok];n<-length(x)
  if(n<4)return(c(NA_real_,NA_real_));set.seed(seed);z<-rep(NA_real_,B)
  for(i in seq_len(B)){ii<-sample.int(n,n,replace=TRUE);z[i]<-suppressWarnings(stats::cor(x[ii],y[ii],method="spearman",use="complete.obs"))}
  if(sum(is.finite(z))<max(100,B*.5)) return(c(NA_real_,NA_real_))
  as.numeric(stats::quantile(z,c(.025,.975),na.rm=TRUE,type=7))
}
auc_rank <- function(score,y){
  ok<-is.finite(score)&!is.na(y);score<-score[ok];y<-y[ok]
  n1<-sum(y==1L);n0<-sum(y==0L);if(n1<1||n0<1)return(NA_real_)
  r<-rank(score,ties.method="average");(sum(r[y==1L])-n1*(n1+1)/2)/(n1*n0)
}
boot_auc <- function(score,y,B=1000,seed=2026){
  pos<-which(y==1L & is.finite(score));neg<-which(y==0L & is.finite(score));if(length(pos)<2||length(neg)<2)return(c(NA_real_,NA_real_))
  set.seed(seed);z<-rep(NA_real_,B)
  for(i in seq_len(B)){ii<-c(sample(pos,length(pos),replace=TRUE),sample(neg,length(neg),replace=TRUE));z[i]<-auc_rank(score[ii],y[ii])}
  if(sum(is.finite(z))<max(100,B*.5))return(c(NA_real_,NA_real_));as.numeric(stats::quantile(z,c(.025,.975),na.rm=TRUE,type=7))
}
youden_best <- function(score,y,direction="Higher"){
  ok<-is.finite(score)&!is.na(y);x<-score[ok];yy<-y[ok];if(length(unique(yy))<2||length(unique(x))<2)return(NULL)
  orient<-if(toupper(direction)=="LOWER") -1 else 1; xo<-orient*x
  qs<-sort(unique(xo)); mids<-if(length(qs)>1)(qs[-length(qs)]+qs[-1])/2 else qs
  cand<-unique(c(-Inf,mids,Inf));best<-NULL
  for(t in cand){pred<-as.integer(xo>=t);sens<-sum(pred==1&yy==1)/sum(yy==1);spec<-sum(pred==0&yy==0)/sum(yy==0);j<-sens+spec-1
    if(is.null(best)||is.finite(j)&&j>best$J){thr_orig<-if(is.finite(t)) orient*t else if(t==-Inf) -Inf else Inf;best<-list(Threshold=thr_orig,Sensitivity=sens,Specificity=spec,J=j)}}
  best
}
source_file<-scalar(req$source_file);id_col<-scalar(req$id_column)
if(!nzchar(source_file)||!file.exists(source_file))stop("Source dataset was not found.",call.=FALSE)
df<-read_source(source_file);if(!id_col%in%names(df))stop("Selected participant ID column was not found.",call.=FALSE)
item_defs<-req$items%||%list();score_defs<-req$scores%||%list();analyses<-req$analyses%||%list();structure<-req$structure%||%list();B<-as.integer(num(req$bootstrap_iterations,1000));if(!is.finite(B)||B<500)B<-1000L
if(!length(score_defs))stop("No finalized questionnaire scores were supplied.",call.=FALSE);if(!length(analyses))stop("No criterion-validity analyses were specified.",call.=FALSE)
meta_map<-setNames(item_defs,vapply(item_defs,function(z)scalar(z$name),character(1)));score_cache<-list()
score_provenance <- list()
for(sd in score_defs){
 nm<-scalar(sd$name);if(!nzchar(nm)) next
 z<-qv284_score(df,sd,meta_map,default_min_fraction=1)
 score_cache[[nm]]<-z$values
 score_provenance[[nm]]<-list(source=z$source,source_column=z$source_column,valid_n=z$n,method=z$score_method,minimum_fraction=z$min_fraction)
}
rows<-list();rocrows<-list();rr<-0L;rb<-0L;benchmark<-.70
ci_level<-num(req$ci_level,.95);if(!is.finite(ci_level)||ci_level<=.5||ci_level>=1)stop("Invalid CI level.",call.=FALSE)
p_adjust<-scalar(req$p_adjustment,"holm");if(!p_adjust%in%c("none","holm","BH","bonferroni"))stop("Unknown p adjustment.",call.=FALSE)
seed<-as.integer(num(req$seed,2026))
for(i in seq_along(analyses)){
 a<-analyses[[i]]
 benchmark<-num(a$magnitude_threshold,.70)
 if(!is.finite(benchmark)||benchmark<0||benchmark>1)stop("Hypothesis benchmark must lie between 0 and 1.",call.=FALSE)
 score_name<-scalar(a$score);crit<-scalar(a$criterion_variable);ctype<-toupper(scalar(a$criterion_type,"CONTINUOUS"));timing<-tools::toTitleCase(tolower(scalar(a$timing,"Concurrent")))
 if(is.null(score_cache[[score_name]]))stop(paste0("Analysis refers to unavailable finalized score: ",score_name),call.=FALSE);if(!crit%in%names(df))stop(paste0("Criterion variable not found: ",crit),call.=FALSE)
 x<-score_cache[[score_name]];method<-"";est<-lo<-hi<-pv<-NA_real_;n<-0L;decision<-"NOT EVALUATED";precision<-"NOT EVALUATED";reason<-"";pos_n<-neg_n<-NA_integer_;method_selection<-"";method_reason<-"";alt_method<-"";alt_r<-NA_real_;alt_decision<-"NOT EVALUATED";expected_dir_label<-if(ctype=="BINARY")"—" else if(toupper(scalar(a$expected_direction,"Positive"))=="NEGATIVE")"Negative" else "Positive"
 if(ctype=="BINARY"){
   raw<-as.character(df[[crit]]);positive<-scalar(a$positive_class);if(!nzchar(positive)){reason<-"The criterion-positive category was not specified."} else {
     keep<-!is.na(raw)&nzchar(trimws(raw))&is.finite(x);classes<-unique(trimws(raw[keep]));negative<-setdiff(classes,positive)
     if(length(classes)!=2||length(negative)!=1){reason<-"Binary criterion must contain exactly two observed categories and a valid positive category."} else {
       y<-rep(NA_integer_,length(raw));y[trimws(raw)==positive]<-1L;y[trimws(raw)==negative[1]]<-0L;ok<-is.finite(x)&!is.na(y);xx<-x[ok];yy<-y[ok];n<-length(xx);pos_n<-sum(yy==1);neg_n<-sum(yy==0);direction<-scalar(a$score_direction,"Higher");xo<-if(toupper(direction)=="LOWER")-xx else xx;method<-"ROC AUC"
       if(n<30){reason<-"Fewer than 30 participants had non-missing score and criterion values."} else if(min(pos_n,neg_n)<10){reason<-"The smaller binary criterion class contained fewer than 10 participants."} else if(length(unique(xx))<3){reason<-"The finalized questionnaire score had insufficient variability for ROC analysis."} else {
         auc<-qv284_assoc_roc(xo,yy,B,seed+i*137L,ci_level)
         est<-auc$estimate;lo<-auc$ci[1];hi<-auc$ci[2];pv<-auc$p
         decision<-if(is.finite(est)&&est>=benchmark)"SUPPORTED" else "NOT SUPPORTED"
         precision<-if(is.finite(lo)&&lo>=benchmark)"ABOVE PRESPECIFIED BENCHMARK" else if(is.finite(hi)&&hi<benchmark)"CI ENTIRELY BELOW BENCHMARK" else "BENCHMARK NOT CLEARLY EXCEEDED" # dev.318: third state
         best<-youden_best(xx,yy,direction);if(!is.null(best)){rb<-rb+1L;rocrows[[rb]]<-data.frame(Questionnaire_Score=score_name,Reference_Criterion=crit,Positive_Class=positive,Negative_Class=negative[1],Score_Direction=direction,N=n,Positive_N=pos_n,Negative_N=neg_n,Threshold=best$Threshold,Sensitivity=best$Sensitivity,Specificity=best$Specificity,Youden_J=best$J,stringsAsFactors=FALSE)}
       }
     }
   }
 } else {
   y<-qv284_numeric(df[[crit]],paste('Reference criterion',crit))
   ok<-is.finite(x)&is.finite(y);xx<-x[ok];yy<-y[ok];n<-length(xx)
   # dev.329: continuous criterion defaults to "Auto" (predefined distribution rule, qv329_auto_method);
   # an ordinal criterion keeps Spearman; an explicit Pearson/Spearman is a researcher choice.
   req_method<-tolower(scalar(a$correlation_method,if(ctype=='ORDINAL')'Spearman' else 'Auto'))
   if(!req_method%in%c('pearson','spearman','auto'))stop('Guided correlation method must be Auto, Pearson or Spearman.',call.=FALSE)
   if(req_method=='auto'){
     am<-qv329_auto_method(xx,yy,paste0("the ",score_name," score"),crit)
     assoc_method<-am$method;method_selection<-"Automatic (QVal rule)";method_reason<-am$reason
   } else if(ctype=='ORDINAL'&&req_method=='spearman'&&is.null(a$correlation_method)){
     assoc_method<-req_method;method_selection<-"Automatic (QVal rule)";method_reason<-"Spearman, because the reference criterion is ordinal."
   } else {
     assoc_method<-req_method;method_selection<-"Researcher choice";method_reason<-paste0(tools::toTitleCase(req_method),", chosen by the researcher.")
   }
   alt_method<-if(assoc_method=='pearson')'spearman' else 'pearson'
   method<-paste(tools::toTitleCase(assoc_method),'correlation')
   if(n<30){reason<-"Fewer than 30 participants had non-missing values for both the questionnaire score and reference criterion."} else if(length(unique(xx))<3||length(unique(yy))<3){reason<-"The questionnaire score or reference criterion had insufficient numeric variability for a stable correlation."} else {
     assoc<-qv284_assoc_cor(xx,yy,assoc_method,B,seed+i*137L,ci_level)
     est<-assoc$estimate;pv<-assoc$p;lo<-assoc$ci[1];hi<-assoc$ci[2]
     # dev.319: the expected sign is part of the hypothesis (default positive). The CI is
     # judged on the signed scale: s*r must reach the benchmark.
     sgn<-if(toupper(scalar(a$expected_direction,"Positive"))=="NEGATIVE") -1 else 1
     expected_dir_label<-if(sgn<0)"Negative" else "Positive"
     se<-sgn*est; slo<-min(sgn*lo,sgn*hi); shi<-max(sgn*lo,sgn*hi)
     decision<-if(is.finite(se)&&se>=benchmark)"SUPPORTED" else "NOT SUPPORTED"
     if(is.finite(est)&&decision=="NOT SUPPORTED"&&abs(est)>=benchmark)reason<-"The correlation reaches the benchmark in size but has the opposite sign to the prespecified direction."
     alt_r<-suppressWarnings(stats::cor(xx,yy,method=alt_method))
     if(is.finite(alt_r)) alt_decision<-if(sgn*alt_r>=benchmark)"SUPPORTED" else "NOT SUPPORTED"
     precision<-if(is.finite(slo)&&slo>=benchmark)"ABOVE PRESPECIFIED BENCHMARK" else if(is.finite(shi)&&shi<benchmark)"CI ENTIRELY BELOW BENCHMARK" else "BENCHMARK NOT CLEARLY EXCEEDED"
   }
 }
 if(decision!="NOT EVALUATED"&&n<50)precision<-paste(precision,"SMALL N",sep="; ") else if(decision!="NOT EVALUATED"&&n<100)precision<-paste(precision,"N CAUTION",sep="; ")
 rr<-rr+1L;rows[[rr]]<-data.frame(Questionnaire_Score=score_name,Reference_Criterion=crit,Criterion_Type=tools::toTitleCase(tolower(ctype)),Timing=timing,Method=method,N=n,Estimate=est,CI95_Low=lo,CI95_High=hi,p_value=pv,Benchmark=benchmark,Expected_Direction=expected_dir_label,Decision=decision,Precision=precision,Reason=reason,Positive_N=pos_n,Negative_N=neg_n,Method_Selection=method_selection,Method_Reason=method_reason,Alternative_Method=if(nzchar(alt_method))tools::toTitleCase(alt_method) else "",Alternative_r=alt_r,Alternative_Decision=alt_decision,Method_Sensitive=(decision!="NOT EVALUATED"&&alt_decision!="NOT EVALUATED"&&alt_decision!=decision),stringsAsFactors=FALSE)
}
res_df<-do.call(rbind,rows)
res_df$Adjusted_p<-rep(NA_real_,nrow(res_df))
valid_p<-which(is.finite(res_df$p_value))
if(length(valid_p))res_df$Adjusted_p[valid_p]<-if(p_adjust=='none')res_df$p_value[valid_p] else stats::p.adjust(res_df$p_value[valid_p],method=p_adjust)
roc_df<-if(length(rocrows))do.call(rbind,rocrows)else data.frame()
structure_rows<-lapply(structure,function(z)list(factor=scalar(z$factor),items=as.list(as.character(unlist(z$items%||%list(),use.names=FALSE)))))
status<-if(any(res_df$Decision=="NOT EVALUATED"))"REVIEW_REQUIRED" else if(all(res_df$Decision=="SUPPORTED"))"SUPPORTED" else "REVIEW_REQUIRED"
res<-list(schema_version="0.1.0",status=status,module="CRITERION_VALIDITY",module_label="Criterion validity",benchmark_policy="Researcher-configured per-analysis benchmark; not a universal validity criterion",p_adjustment=p_adjust,ci_level=ci_level,seed=seed,bootstrap_iterations=B,structural_basis=scalar(req$structural_basis,"ORIGINAL_CFA"),structural_basis_label=scalar(req$structural_basis_label,"Original independent CFA"),analysis_sample_n=nrow(df),final_items_n=length(unique(unlist(lapply(structure_rows,function(z)unlist(z$items)),use.names=FALSE))),factors_n=length(structure_rows),structure_snapshot=structure_rows,score_provenance=score_provenance,evidence=jsonlite::fromJSON(jsonlite::toJSON(res_df,na="null",dataframe="rows",auto_unbox=TRUE),simplifyVector=FALSE),roc_thresholds=if(nrow(roc_df))jsonlite::fromJSON(jsonlite::toJSON(roc_df,na="null",dataframe="rows",auto_unbox=TRUE),simplifyVector=FALSE)else list(),safeguards=list(benchmark_policy="Hypothesis-specific; default 0.70 is illustrative, not proof",min_pairwise_n=30,binary_min_class_n=10,strong_caution_below=50,caution_below=100,guided_continuous_ordinal_method="Continuous: automatic predefined rule (Pearson if both variables have >= 11 distinct values, |skewness| <= 1 and no extreme outliers (3*IQR); otherwise Spearman) unless the researcher chooses; ordinal: Spearman",binary_method="ROC AUC",youden_warning="Sample-derived diagnostic only; not a validated clinical cut-off without independent external validation."))
jsonlite::write_json(res,result_path,auto_unbox=TRUE,pretty=TRUE,na="null",digits=15)
