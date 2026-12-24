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
  stop("Construct validity supports CSV/XLSX/XLS source files.",call.=FALSE)
}
clean_numeric <- function(x) suppressWarnings(as.numeric(as.character(x)))
spearman_boot_ci <- function(x,y,B=1000,seed=2026){
  ok <- is.finite(x)&is.finite(y); x<-x[ok]; y<-y[ok]; n<-length(x)
  if(n<4) return(c(NA_real_,NA_real_))
  set.seed(seed); z<-rep(NA_real_,B)
  for(i in seq_len(B)){
    ii<-sample.int(n,n,replace=TRUE)
    z[i]<-suppressWarnings(stats::cor(x[ii],y[ii],method="spearman",use="complete.obs"))
  }
  if(sum(is.finite(z))<max(100,B*.5)) return(c(NA_real_,NA_real_))
  as.numeric(stats::quantile(z,c(.025,.975),na.rm=TRUE,type=7))
}
direction_ok <- function(r, direction){
  d<-toupper(trimws(direction))
  if(d=="POSITIVE") return(is.finite(r)&&r>0)
  if(d=="NEGATIVE") return(is.finite(r)&&r<0)
  TRUE
}
precision_flag <- function(r,lo,hi,type,direction,thr,n){
  if(n<30) return("NOT EVALUATED")
  caution <- character()
  if(n<50) caution<-c(caution,"SMALL N") else if(n<100) caution<-c(caution,"N CAUTION")
  d<-toupper(trimws(direction)); vt<-toupper(trimws(type))
  if(is.finite(lo)&&is.finite(hi)){
    if(d=="POSITIVE" && lo<=0) caution<-c(caution,"DIRECTION UNCERTAIN")
    if(d=="NEGATIVE" && hi>=0) caution<-c(caution,"DIRECTION UNCERTAIN")
    if(is.finite(thr)){
      # dev.318: three states for the CI relative to the supported range.
      # INSIDE: the whole CI meets the magnitude criterion; OUTSIDE: no value in the CI meets it;
      # otherwise the CI crosses the threshold. Previously OUTSIDE was also labelled "crosses".
      if(vt=="CONVERGENT"){
        inside <- if(d=="POSITIVE") lo>=thr else if(d=="NEGATIVE") hi<=-thr else (lo>=thr || hi<=-thr)
        outside <- if(d=="POSITIVE") hi<thr else if(d=="NEGATIVE") lo>-thr else (lo>-thr && hi<thr)
      } else {
        inside <- lo>-thr && hi<thr
        outside <- lo>=thr || hi<=-thr
      }
      if(outside) caution<-c(caution,"MAGNITUDE CI ENTIRELY OUTSIDE SUPPORTED RANGE")
      else if(!inside) caution<-c(caution,"MAGNITUDE CI CROSSES THRESHOLD")
    }
  }
  if(length(caution)) paste(unique(caution),collapse="; ") else "CLEAR"
}

source_file <- scalar(req$source_file)
id_col <- scalar(req$id_column)
if(!nzchar(source_file)||!file.exists(source_file)) stop("Source dataset was not found.",call.=FALSE)
df <- read_source(source_file)
if(!id_col %in% names(df)) stop("Selected participant ID column was not found.",call.=FALSE)
item_defs <- req$items %||% list()
score_defs <- req$scores %||% list()
hypotheses <- req$hypotheses %||% list()
structure <- req$structure %||% list()
B <- as.integer(num(req$bootstrap_iterations,1000)); if(!is.finite(B)||B<500) B<-1000L
if(!length(score_defs)) stop("No finalized questionnaire scores were supplied.",call.=FALSE)
if(!length(hypotheses)) stop("No construct-validity hypotheses were specified.",call.=FALSE)

# Metadata map for deterministic reverse scoring.
meta_map <- setNames(item_defs,vapply(item_defs,function(z)scalar(z$name),character(1)))
score_cache <- list(); score_provenance <- list()
for(sd in score_defs){
  nm<-scalar(sd$name);if(!nzchar(nm)) next
  z<-qv284_score(df,sd,meta_map,default_min_fraction=1)
  score_cache[[nm]]<-z$values
  score_provenance[[nm]]<-list(source=z$source,source_column=z$source_column,valid_n=z$n,method=z$score_method,minimum_fraction=z$min_fraction)
}

rows<-list(); rr<-0L
for(i in seq_along(hypotheses)){
  h<-hypotheses[[i]]; score_name<-scalar(h$score); ext<-scalar(h$external_variable); vt<-toupper(scalar(h$validity_type,"CONVERGENT")); dir<-toupper(scalar(h$expected_direction,"ANY")); thr<-num(h$magnitude_threshold)
  if(is.null(score_cache[[score_name]])) stop(paste0("Hypothesis refers to unavailable finalized score: ",score_name),call.=FALSE)
  if(!ext %in% names(df)) stop(paste0("External variable not found: ",ext),call.=FALSE)
  x<-score_cache[[score_name]]; y<-qv284_numeric(df[[ext]],paste('External variable',ext)); ok<-is.finite(x)&is.finite(y); x<-x[ok]; y<-y[ok]; n<-length(x)
  # dev.329: "Auto" (Guided default) = predefined distribution rule (qv329_auto_method); Pearson/Spearman = researcher choice.
  req_method<-tolower(scalar(h$correlation_method,'Auto'))
  if(!req_method%in%c('pearson','spearman','auto'))stop('Guided association method must be Auto, Pearson or Spearman.',call.=FALSE)
  if(req_method=='auto'){
    am<-qv329_auto_method(x,y,paste0("the ",score_name," score"),ext)
    assoc_method<-am$method; method_selection<-"Automatic (QVal rule)"; method_reason<-am$reason
  } else {
    assoc_method<-req_method; method_selection<-"Researcher choice"; method_reason<-paste0(tools::toTitleCase(req_method),", chosen by the researcher.")
  }
  alt_method<-if(assoc_method=='pearson')'spearman' else 'pearson'
  alt_r<-NA_real_; alt_result<-"NOT EVALUATED"
  r<-p<-lo<-hi<-NA_real_; result<-"NOT EVALUATED"; reason<-""
  if(n<30){
    reason<-"Fewer than 30 participants had non-missing values for both variables."
  } else if(length(unique(x))<3 || length(unique(y))<3){
    reason<-"One variable had insufficient numeric variability for a stable correlation."
  } else {
    assoc<-qv284_assoc_cor(x,y,assoc_method,B,2026+i*137L,.95)
    r<-assoc$estimate;p<-assoc$p;lo<-assoc$ci[1];hi<-assoc$ci[2]
    d_ok<-direction_ok(r,dir)
    mag_ok<-if(vt=="DISCRIMINANT") is.finite(thr)&&abs(r)<abs(thr) else is.finite(thr)&&abs(r)>=abs(thr)
    result<-if(d_ok&&mag_ok) "SUPPORTED" else "NOT SUPPORTED"
    # dev.329: sensitivity check - the other coefficient, judged by the same point-estimate rule.
    alt_r<-suppressWarnings(stats::cor(x,y,method=alt_method))
    if(is.finite(alt_r)){
      alt_mag<-if(vt=="DISCRIMINANT") is.finite(thr)&&abs(alt_r)<abs(thr) else is.finite(thr)&&abs(alt_r)>=abs(thr)
      alt_result<-if(direction_ok(alt_r,dir)&&alt_mag) "SUPPORTED" else "NOT SUPPORTED"
    }
  }
  prec<-precision_flag(r,lo,hi,vt,dir,thr,n)
  rr<-rr+1L
  rows[[rr]]<-data.frame(Type=if(vt=="DISCRIMINANT")"Discriminant" else "Convergent",Questionnaire_Score=score_name,External_Variable=ext,N=n,Correlation_Method=tools::toTitleCase(assoc_method),Spearman_r=r,CI95_Low=lo,CI95_High=hi,p_value=p,Expected_Direction=if(dir=="ANY")"Any" else tools::toTitleCase(tolower(dir)),Magnitude_Threshold=thr,Hypothesis_Result=result,Precision=prec,Reason=reason,Method_Selection=method_selection,Method_Reason=method_reason,Alternative_Method=tools::toTitleCase(alt_method),Alternative_r=alt_r,Alternative_Result=alt_result,Method_Sensitive=(result!="NOT EVALUATED"&&alt_result!="NOT EVALUATED"&&alt_result!=result),stringsAsFactors=FALSE)
}
res_df<-do.call(rbind,rows)
res_df$Adjusted_p<-rep(NA_real_,nrow(res_df))
valid_p<-which(is.finite(res_df$p_value))
if(length(valid_p))res_df$Adjusted_p[valid_p]<-stats::p.adjust(res_df$p_value[valid_p],method='holm')
# Family-level summary; NOT EVALUATED rows are excluded from denominator.
fams<-c("Convergent","Discriminant","Overall")
sums<-list()
for(fi in seq_along(fams)){
  fam<-fams[fi]; d<-if(fam=="Overall") res_df else res_df[res_df$Type==fam,,drop=FALSE]
  d<-d[d$Hypothesis_Result!="NOT EVALUATED",,drop=FALSE]; ne<-nrow(d); ns<-sum(d$Hypothesis_Result=="SUPPORTED"); prop<-if(ne)ns/ne else NA_real_
  interp<-if(!ne)"NOT ESTABLISHED" else if(prop>=.75)"SUPPORTED" else if(prop>=.50)"PARTIALLY SUPPORTED" else "NOT SUPPORTED"
  sums[[fi]]<-data.frame(Evidence_Family=fam,Hypotheses_Evaluated=ne,Supported=ns,Proportion_Supported=prop,Interpretation=interp,stringsAsFactors=FALSE)
}
sum_df<-do.call(rbind,sums)
structure_rows<-lapply(structure,function(z)list(factor=scalar(z$factor),items=as.list(as.character(unlist(z$items %||% list(),use.names=FALSE)))))
status<-if(any(res_df$Hypothesis_Result=="NOT EVALUATED"))"REVIEW_REQUIRED" else if(sum_df$Interpretation[sum_df$Evidence_Family=="Overall"]=="SUPPORTED")"SUPPORTED" else "REVIEW_REQUIRED"
res<-list(schema_version="0.1.0",status=status,module="CONSTRUCT_VALIDITY",module_label="Construct validity",correlation_method="Pearson/Spearman per hypothesis: automatic predefined rule (Guided default) or researcher choice",method_rule="Pearson if both variables have >= 11 distinct values, |skewness| <= 1 and no extreme outliers (3*IQR); otherwise Spearman",p_adjustment="Holm within all requested hypotheses",bootstrap_iterations=B,structural_basis=scalar(req$structural_basis,"ORIGINAL_CFA"),structural_basis_label=scalar(req$structural_basis_label,"Original independent CFA"),analysis_sample_n=nrow(df),final_items_n=length(unique(unlist(lapply(structure_rows,function(z)unlist(z$items)),use.names=FALSE))),factors_n=length(structure_rows),structure_snapshot=structure_rows,score_provenance=score_provenance,hypotheses=jsonlite::fromJSON(jsonlite::toJSON(res_df,na="null",dataframe="rows",auto_unbox=TRUE),simplifyVector=FALSE),summary=jsonlite::fromJSON(jsonlite::toJSON(sum_df,na="null",dataframe="rows",auto_unbox=TRUE),simplifyVector=FALSE),safeguards=list(min_pairwise_n=30,strong_caution_below=50,caution_below=100,correlation_method="Pearson/Spearman selected per hypothesis",bootstrap_ci="nonparametric paired bootstrap 95% CI",family_support_rule=">=75% supported; 50-74% partially supported; <50% not supported",p_value_role="reported but not used to determine hypothesis support"))
jsonlite::write_json(res,result_path,auto_unbox=TRUE,pretty=TRUE,na="null",digits=15)
