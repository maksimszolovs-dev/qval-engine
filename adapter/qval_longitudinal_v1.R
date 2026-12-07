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

# QVal Desktop LONGITUDINAL v1 — independent post-structural-analysis adapter.
# Uses the researcher-frozen factor/item map; it does not estimate or modify CFA.
suppressPackageStartupMessages({ library(jsonlite); library(readxl) })
args <- commandArgs(trailingOnly=TRUE)
argval <- function(name) { a<-args[startsWith(args,paste0('--',name,'='))]; if(!length(a)) '' else sub(paste0('^--',name,'='),'',a[1]) }
request_path<-argval('request'); result_path<-argval('result')
if(!nzchar(request_path)||!nzchar(result_path)) stop('--request and --result are required',call.=FALSE)
req<-jsonlite::fromJSON(request_path,simplifyVector=FALSE)
`%||%`<-function(x,y) if(is.null(x)||!length(x))y else x
scalar<-function(x,d='') if(is.null(x)||!length(x))d else as.character(x[[1]])
num<-function(x,d=NA_real_){v<-suppressWarnings(as.numeric(x));if(length(v)&&is.finite(v[1]))v[1] else d}
read_any<-function(path){
 ext<-tolower(tools::file_ext(path));
 if(ext=='csv')return(read.csv(path,check.names=FALSE,stringsAsFactors=FALSE));
 if(ext %in% c('xlsx','xls')){
  sheets<-readxl::excel_sheets(path); if(!length(sheets))stop('The Excel file contains no worksheets.',call.=FALSE)
  # QVal test fixtures and many research workbooks place README/dictionary sheets first.
  # Select the most data-like worksheet by observed rectangular size, preserving first-sheet
  # behavior when it is already the dominant table.
  scored<-lapply(seq_along(sheets),function(i){x<-tryCatch(readxl::read_excel(path,sheet=sheets[[i]],n_max=50,.name_repair='minimal'),error=function(e)NULL);if(is.null(x))return(c(i=i,score=-Inf));c(i=i,score=ncol(x)*1000+nrow(x))})
  z<-do.call(rbind,scored);pick<-as.integer(z[which.max(z[,'score']),'i']);
  out<-as.data.frame(readxl::read_excel(path,sheet=sheets[[pick]],.name_repair='minimal'),check.names=FALSE,stringsAsFactors=FALSE);attr(out,'source_sheet')<-sheets[[pick]];return(out)
 }
 stop('LONGITUDINAL supports CSV/XLSX/XLS.',call.=FALSE)
}
# The same numerical estimators and bootstrap scheme are used by Manual.
script_args<-grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)
script_dir<-if(length(script_args))dirname(normalizePath(sub('^--file=','',script_args[1]),mustWork=TRUE))else getwd()
source(file.path(script_dir,'qval_longitudinal_shared_v294.R'),local=TRUE)
qnum<-function(x)suppressWarnings(as.numeric(as.character(x)))
qval<-function(x,p)if(length(x))as.numeric(quantile(x,p,names=FALSE,na.rm=TRUE,type=7))else NA_real_
json_rows<-function(df)if(!nrow(df))list() else jsonlite::fromJSON(jsonlite::toJSON(df,auto_unbox=TRUE,dataframe='rows',na='null',digits=15),simplifyVector=FALSE)
safe<-function(z)if(length(z)==1L&&is.finite(z))as.numeric(z)else NA_real_
ci_at<-function(obj,part)if(!is.null(obj)&&!is.null(obj$ci))as.numeric(obj$ci[[part]])else NA_real_
score_vec<-function(df,its,meta,method,minprop){
  cols<-lapply(its,function(it){
    if(!it%in%names(df))stop(paste('Missing longitudinal item column:',it),call.=FALSE)
    m<-meta[[it]];if(is.null(m))stop(paste('Missing frozen item metadata:',it),call.=FALSE)
    raw<-trimws(as.character(df[[it]]));raw[raw%in%m$missing_codes]<-NA_character_
    x<-qnum(raw);bad<-!is.na(raw)&!is.finite(x);if(any(bad))stop(paste('Invalid numeric response in longitudinal item:',it),call.=FALSE)
    if(any(is.finite(x)&(x<m$min|x>m$max)))stop(paste('Out-of-range response in longitudinal item:',it),call.=FALSE)
    if(m$reverse)x<-ifelse(is.finite(x),m$min+m$max-x,NA_real_)
    x
  })
  qv_lg_score(do.call(cbind,cols),method,minprop)
}
source_file<-scalar(req$source_file);if(!file.exists(source_file))stop('Longitudinal source file not found.',call.=FALSE)
df<-read_any(source_file);source_sheet<-attr(df,'source_sheet');id<-scalar(req$id_column);tv<-scalar(req$time_column);t1<-scalar(req$t1_label);t2<-scalar(req$t2_label)
if(!all(c(id,tv)%in%names(df))||id==tv)stop('Specify valid, distinct ID and Time columns.',call.=FALSE)
if(!nzchar(t1)||!nzchar(t2)||identical(t1,t2))stop('Choose two distinct time-point values.',call.=FALSE)
ident<-trimws(as.character(df[[id]]));time<-trimws(as.character(df[[tv]]))
if(any(is.na(ident)|!nzchar(ident)|is.na(time)|!nzchar(time)))stop('Missing participant IDs/time values are not allowed.',call.=FALSE)
ix<-time%in%c(t1,t2);if(anyDuplicated(paste(ident[ix],time[ix],sep='\034')))stop('Duplicate Participant ID + selected Time point rows.',call.=FALSE)
if(!all(c(t1,t2)%in%time))stop('T1/T2 values must occur in longitudinal data.',call.=FALSE)
df<-df[ix,,drop=FALSE];ident<-ident[ix];time<-time[ix]
meta<-list();for(m in req$items%||%list()){
 nm<-scalar(m$name);codes<-as.character(unlist(m$missing_codes%||%list(),use.names=FALSE));codes<-trimws(codes)
 meta[[nm]]<-list(min=num(m$min_value,-Inf),max=num(m$max_value,Inf),reverse=isTRUE(m$reverse),missing_codes=codes)
}
scores<-req$scores%||%list();if(!length(scores))stop('Select at least one finalized score.',call.=FALSE)
B<-as.integer(num(req$bootstrap_iterations,1000));B<-max(200L,min(B,5000L));seed<-as.integer(num(req$seed,2026L));if(!is.finite(seed))stop('Invalid bootstrap seed.',call.=FALSE)
minprop<-num(req$min_proportion,0.8);if(!is.finite(minprop)||minprop<=0||minprop>1)stop('min_proportion must be in (0,1].',call.=FALSE)
test<-scalar(req$paired_test,'wilcoxon');if(!test%in%c('wilcoxon','t'))stop('Invalid paired test.',call.=FALSE)
base_ids<-unique(ident[time==t1]);follow_ids<-unique(ident[time==t2]);common_ids<-sort(intersect(base_ids,follow_ids));if(length(common_ids)<3L)stop('At least 3 matched participant IDs are required.',call.=FALSE)
rows_a<-list();rows_b<-list();rows_c<-list();rows_d<-list();flags<-list();plot_data<-list()
for(si in seq_along(scores)){
 s<-scores[[si]];nm<-scalar(s$name);its<-as.character(unlist(s$items%||%list(),use.names=FALSE))
 method<-scalar(s$score_method,'Mean');aggregation<-switch(tolower(method),'mean'='mean','sum'='sum','prorated sum'='prorated_sum',stop('Unsupported aggregation: ',method))
 dir<-scalar(s$improvement_direction,'Higher');direction<-if(toupper(dir)=='LOWER')-1 else 1
 mode<-tolower(scalar(s$anchor_mode,'improvement'));if(!mode%in%c('improvement','worsening'))stop('Invalid anchor mode')
 if(!length(its))stop(paste('No items assigned to score:',nm),call.=FALSE)
 z<-score_vec(df,its,meta,aggregation,minprop)
 a<-data.frame(id=ident[time==t1],T1=z[time==t1],stringsAsFactors=FALSE)
 b<-data.frame(id=ident[time==t2],T2=z[time==t2],stringsAsFactors=FALSE)
 w<-merge(a,b,by='id',sort=FALSE);w<-w[order(w$id),,drop=FALSE];w<-w[is.finite(w$T1)&is.finite(w$T2),,drop=FALSE]
 u<-w$T1;v<-w$T2;d<-v-u;n<-length(d)
 flag<-if(n<3L)'NOT EVALUATED' else if(n<30L)'SMALL N — REVIEW' else 'OK'
 rows_a[[si]]<-data.frame(Score=nm,N_Paired=n,Excluded_Matched_N=length(common_ids)-n,T1_Mean=if(n)mean(u)else NA_real_,T1_SD=if(n>1)sd(u)else NA_real_,T1_Median=if(n)median(u)else NA_real_,T1_Q1=qval(u,.25),T1_Q3=qval(u,.75),T2_Mean=if(n)mean(v)else NA_real_,T2_SD=if(n>1)sd(v)else NA_real_,T2_Median=if(n)median(v)else NA_real_,T2_Q1=qval(v,.25),T2_Q3=qval(v,.75),Sample_Flag=flag)
 if(n<3L){rows_b[[si]]<-data.frame(Score=nm,N_Paired=n,Mean_Change=NA_real_,CI95_Low=NA_real_,CI95_High=NA_real_,Median_Change=NA_real_,Paired_t_p=NA_real_,Wilcoxon_p=NA_real_,Paired_Test=test,Paired_Test_p=NA_real_,ES=NA_real_,ES_CI_Low=NA_real_,ES_CI_High=NA_real_,SRM=NA_real_,SRM_CI_Low=NA_real_,SRM_CI_High=NA_real_,Improvement_Direction=dir,Status='NOT EVALUATED');next}
 st<-qv_lg_change(u,v,B,seed+si*100L,test)
 rows_b[[si]]<-data.frame(Score=nm,N_Paired=n,Mean_Change=st$mean_change,CI95_Low=st$change_ci[1],CI95_High=st$change_ci[2],Median_Change=st$median_change,Paired_t_p=st$t_p,Wilcoxon_p=st$wilcoxon_p,Paired_Test=test,Paired_Test_p=st$paired_test_p,ES=st$es,ES_CI_Low=ci_at(st$es_bootstrap,'lower'),ES_CI_High=ci_at(st$es_bootstrap,'upper'),SRM=st$srm,SRM_CI_Low=ci_at(st$srm_bootstrap,'lower'),SRM_CI_High=ci_at(st$srm_bootstrap,'upper'),Improvement_Direction=dir,Status=if(n<30L)'SMALL N — REVIEW' else 'EVALUATED')
 plot_data[[nm]]<-list(individual=lapply(seq_len(n),function(i)list(t1=u[i],t2=v[i])),baseline_change=lapply(seq_len(n),function(i)list(baseline=u[i],change=d[i])))
 anchor<-scalar(s$anchor_variable);stable<-scalar(s$stable_class);changed<-scalar(s$changed_class,scalar(s$improved_class))
 if(!nzchar(anchor)){flags[[si]]<-list(score=nm,anchor_status='NOT SELECTED');next}
 if(!anchor%in%names(df)||anchor%in%its||anchor%in%c(id,tv))stop(paste('Invalid external anchor:',anchor),call.=FALSE)
 if(!nzchar(stable)||!nzchar(changed)||identical(stable,changed))stop('Choose distinct stable/change anchor categories.',call.=FALSE)
 aa<-data.frame(id=ident[time==t2],value=trimws(as.character(df[[anchor]][time==t2])))
 aw<-merge(w,aa,by='id',sort=FALSE);aw<-aw[order(aw$id),,drop=FALSE];aw<-aw[!is.na(aw$value)&aw$value%in%c(stable,changed),,drop=FALSE]
 nn<-nrow(aw);n0<-sum(aw$value==stable);n1<-sum(aw$value==changed)
 if(n0<3L||n1<3L){rows_c[[length(rows_c)+1L]]<-data.frame(Score=nm,Anchor=anchor,N=nn,Stable_N=n0,Improved_N=n1,Comparison=mode,Spearman_rho=NA_real_,Spearman_p=NA_real_,Rho_CI_Low=NA_real_,Rho_CI_High=NA_real_,AUC=NA_real_,AUC_CI_Low=NA_real_,AUC_CI_High=NA_real_,Decision='NOT EVALUATED',Reason='Fewer than 3 participants in an anchor class.');next}
 sign<-direction*if(mode=='worsening')-1 else 1
 xx<-(aw$T2-aw$T1)*sign;yy<-as.integer(aw$value==changed)
 ref<-qv_lg_anchor(xx,yy,B,seed+si*1000L)
 rows_c[[length(rows_c)+1L]]<-data.frame(Score=nm,Anchor=anchor,N=nn,Stable_N=n0,Improved_N=n1,Comparison=mode,Spearman_rho=ref$rho,Spearman_p=ref$rho_p,Rho_CI_Low=ci_at(ref$rho_ci,'lower'),Rho_CI_High=ci_at(ref$rho_ci,'upper'),AUC=ref$auc,AUC_CI_Low=ci_at(ref$auc_ci,'lower'),AUC_CI_High=ci_at(ref$auc_ci,'upper'),Decision='EXPLORATORY',Reason=ref$caution)
 if(!is.null(ref$mic)){
  mic<-ref$mic;ci<-ref$mic_ci
  rows_d[[length(rows_d)+1L]]<-data.frame(Score=nm,Anchor=anchor,N=nn,Proportion_Changed=ref$proportion_changed,MIC_Prevalence_Warning=ref$mic_prevalence_warning,Candidate_MIC=mic$threshold,MIC_CI_Low=ci_at(ci,'lower'),MIC_CI_High=ci_at(ci,'upper'),Candidate_MIC_Signed=mic$threshold*sign,MIC_Signed_CI_Low=if(is.finite(ci_at(ci,'lower')))min(c(ci_at(ci,'lower'),ci_at(ci,'upper'))*sign)else NA_real_,MIC_Signed_CI_High=if(is.finite(ci_at(ci,'upper')))max(c(ci_at(ci,'lower'),ci_at(ci,'upper'))*sign)else NA_real_,Sensitivity=mic$sensitivity,Sensitivity_CI_Low=ci_at(ref$sensitivity_ci,'lower'),Sensitivity_CI_High=ci_at(ref$sensitivity_ci,'upper'),Specificity=mic$specificity,Specificity_CI_Low=ci_at(ref$specificity_ci,'lower'),Specificity_CI_High=ci_at(ref$specificity_ci,'upper'),Youden_J=mic$J,Comparison=mode,Improvement_Direction=dir,MIC_Status='SAMPLE-DERIVED CANDIDATE')
 }
 thresholds<-c(Inf,sort(unique(xx),decreasing=TRUE),-Inf)
 if(length(thresholds)>500L)thresholds<-unique(c(Inf,as.numeric(quantile(xx,seq(0,1,length.out=250))),-Inf))
 plot_data[[nm]]$roc<-lapply(thresholds,function(cut){pred<-xx>=cut;list(fpr=sum(pred&yy==0)/n0,tpr=sum(pred&yy==1)/n1)})
}
rows<-function(z)if(length(z))do.call(rbind,z)else data.frame()
a_df<-rows(rows_a);b_df<-rows(rows_b);c_df<-rows(rows_c);d_df<-rows(rows_d)
structure<-lapply(req$structure%||%list(),function(z)list(factor=scalar(z$factor),items=as.list(as.character(unlist(z$items%||%list(),use.names=FALSE)))))
result<-list(schema_version='0.1.0',engine_version='shared-v294',status=if(any(b_df$Status=='NOT EVALUATED')||(nrow(c_df)&&any(c_df$Decision=='NOT EVALUATED')))'REVIEW_REQUIRED'else'READY',module='LONGITUDINAL',module_label='Longitudinal change & responsiveness',source_file=basename(source_file),source_sheet=source_sheet,
 structural_basis=scalar(req$structural_basis,'ORIGINAL_CFA'),structural_basis_label=scalar(req$structural_basis_label,'Original independent CFA'),final_items_n=length(unique(unlist(lapply(structure,function(z)unlist(z$items)),use.names=FALSE))),factors_n=length(structure),structure_snapshot=structure,analysis_sample_n=length(unique(ident)),t1_n=length(base_ids),t2_n=length(follow_ids),paired_id_n=length(common_ids),unpaired_t1_n=length(setdiff(base_ids,follow_ids)),t1_label=t1,t2_label=t2,time_point_variable=tv,bootstrap_iterations=B,bootstrap_seed=seed,paired_test=test,min_proportion=minprop,descriptives=json_rows(a_df),changes=json_rows(b_df),responsiveness=json_rows(c_df),mic=json_rows(d_df),plot_data=plot_data,safeguards=list(min_paired_n=3,small_n_caution_below=30,min_anchor_class_n=3,small_class_caution_below=10,anchor_optional=TRUE,candidate_mic_sample_derived=TRUE,dates_not_used=TRUE,missing_codes_applied=TRUE,bootstrap_stratified_anchor=TRUE))
jsonlite::write_json(result,result_path,auto_unbox=TRUE,pretty=TRUE,na='null',digits=15)
