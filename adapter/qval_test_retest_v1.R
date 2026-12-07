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

suppressPackageStartupMessages({library(jsonlite); library(readxl)})
args <- commandArgs(trailingOnly=TRUE)
argval <- function(prefix){ x<-args[startsWith(args,paste0('--',prefix,'='))]; if(!length(x)) return(''); sub(paste0('^--',prefix,'='),'',x[1]) }
req_path<-argval('request'); res_path<-argval('result')
if(!nzchar(req_path)||!nzchar(res_path)) stop('--request and --result are required',call.=FALSE)
req<-fromJSON(req_path,simplifyVector=FALSE)
qv_tr_script_arg<-grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)
qv_tr_script_dir<-if(length(qv_tr_script_arg))dirname(normalizePath(sub('^--file=','',qv_tr_script_arg[[1]]),winslash='/',mustWork=TRUE))else getwd()
source(file.path(qv_tr_script_dir,'qval_test_retest_shared_v293.R'),local=TRUE)
scalar<-function(x,d=''){ if(is.null(x)||!length(x))d else as.character(x[[1]]) }
num<-function(x,d=NA_real_){ y<-suppressWarnings(as.numeric(x)); if(length(y)&&is.finite(y[1]))y[1] else d }
read_any<-function(path){ ext<-tolower(tools::file_ext(path)); if(ext=='csv') return(read.csv(path,check.names=FALSE,stringsAsFactors=FALSE)); if(ext %in% c('xlsx','xls')){ sheets<-readxl::excel_sheets(path); if(!length(sheets))stop('The Excel file contains no worksheets.',call.=FALSE); scores<-vapply(seq_along(sheets),function(i){z<-tryCatch(readxl::read_excel(path,sheet=sheets[[i]],n_max=50,.name_repair='minimal'),error=function(e)NULL);if(is.null(z))-Inf else ncol(z)*1000+nrow(z)},numeric(1)); pick<-which.max(scores); return(as.data.frame(readxl::read_excel(path,sheet=sheets[[pick]],.name_repair='minimal'),check.names=FALSE,stringsAsFactors=FALSE)) }; stop('Test–Retest supports CSV/XLSX/XLS source files.',call.=FALSE) }
qnum<-function(x) suppressWarnings(as.numeric(x))
`%||%`<-function(x,y)if(is.null(x))y else x
clamp_score<-function(x,mn,mx,rev,missing_codes=character()){
 y<-qnum(x); codes<-suppressWarnings(as.numeric(unlist(missing_codes,use.names=FALSE)))
 codes<-codes[is.finite(codes)]; if(length(codes))y[!is.na(y)&y%in%codes]<-NA_real_
 y[is.finite(y)&(y<mn|y>mx)]<-NA_real_
 if(isTRUE(rev))y[is.finite(y)]<-mn+mx-y[is.finite(y)]
 y
}
score_vec<-function(df,items,meta,method,min_fraction=.80){
 cols<-list();for(it in items){m<-meta[[it]];if(is.null(m)||!it%in%names(df))stop(paste('Missing configured score item:',it),call.=FALSE);cols[[it]]<-clamp_score(df[[it]],m$min,m$max,m$reverse,m$missing_codes)}
 if(!length(cols))return(rep(NA_real_,nrow(df)))
 mat<-as.matrix(as.data.frame(cols,check.names=FALSE));qv_tr_score(mat,method,min_fraction)
}
icc_a1<-function(a,b)qv_tr_icc(a,b,'absolute')
boot_icc<-function(a,b,B,seed){z<-qv_tr_boot_ci(a,b,B,seed,function(x,y)icc_a1(x,y));c(z$lower,z$upper)}
icc_label<-function(x){ if(!is.finite(x))'NOT EVALUATED' else if(x<.50)'Poor' else if(x<.75)'Moderate' else if(x<.90)'Good' else 'Excellent' }
kappa_quad<-function(x,y,levels){ ok<-!is.na(x)&!is.na(y); x<-as.character(x[ok]);y<-as.character(y[ok]); if(length(x)<5)return(NA_real_); L<-length(levels); if(L<2)return(NA_real_); tab<-table(factor(x,levels=levels),factor(y,levels=levels)); n<-sum(tab); if(n==0)return(NA_real_); w<-outer(seq_len(L),seq_len(L),function(i,j)1-((i-j)/(L-1))^2); po<-sum(w*tab)/n; er<-outer(rowSums(tab),colSums(tab))/n; pe<-sum(w*er)/n; if(abs(1-pe)<1e-12)NA_real_ else (po-pe)/(1-pe) }
kappa_label<-function(k){ if(!is.finite(k))'NOT EVALUATED' else if(k<.40)'Low' else if(k<.60)'Moderate' else if(k<.80)'Substantial' else 'Strong' }
# Paired ordinal agreement diagnostics. Exact/close agreement are based on valid pairs only.
paired_wilcoxon_result<-function(x,y){d<-y-x;ok<-is.finite(d);d<-d[ok];if(length(d)<5)return(c(stat=NA_real_,p=NA_real_));if(all(d==0))return(c(stat=0,p=1));tryCatch({r<-suppressWarnings(wilcox.test(d,mu=0,exact=FALSE,correct=TRUE));c(stat=unname(r$statistic),p=r$p.value)},error=function(e)c(stat=NA_real_,p=NA_real_)) }
paired_t_result<-function(x,y){ d<-y-x;d<-d[is.finite(d)];if(length(d)<3||!is.finite(sd(d))||sd(d)==0)return(c(stat=NA_real_,p=NA_real_));tryCatch({r<-t.test(d,mu=0);c(stat=unname(r$statistic),p=r$p.value)},error=function(e)c(stat=NA_real_,p=NA_real_)) }
# Stuart-Maxwell generalized marginal homogeneity test with rank-aware df.
stuart_maxwell<-function(x,y,levels)qv_tr_stuart(x,y,levels)
boot_kappa_ci<-function(x,y,levels,B,seed){n<-length(x);if(n<8)return(c(NA_real_,NA_real_));set.seed(seed);vals<-rep(NA_real_,B);for(bi in seq_len(B)){ix<-sample.int(n,n,replace=TRUE);vals[bi]<-kappa_quad(x[ix],y[ix],levels)};valid<-vals[is.finite(vals)];if(length(valid)<ceiling(B*.80))return(c(NA_real_,NA_real_));as.numeric(quantile(valid,c(.025,.975),names=FALSE,type=7)) }
fmtq<-function(x,p) if(length(x)) as.numeric(quantile(x,p,na.rm=TRUE,names=FALSE,type=7)) else NA_real_

path<-scalar(req$source_file); df<-read_any(path)
id<-scalar(req$id_column); tv<-scalar(req$time_column); t1<-scalar(req$t1_label); t2<-scalar(req$t2_label)
if(!all(c(id,tv)%in%names(df))) stop('Participant ID and Time point columns must exist in the repeated-measures file.',call.=FALSE)
if(!nzchar(t1)||!nzchar(t2)||t1==t2) stop('Choose two distinct Time point labels.',call.=FALSE)
ids<-trimws(as.character(df[[id]])); times<-trimws(as.character(df[[tv]])); if(anyNA(ids)||any(!nzchar(ids))||anyNA(times)||any(!nzchar(times)))stop('Participant IDs and time labels must not be blank or missing.',call.=FALSE)
keep<-times%in%c(t1,t2)
key<-paste(ids[keep],times[keep],sep='\034')
if(any(duplicated(key))) stop('Duplicate Participant ID + Time point rows were found. Resolve duplicates before Test–Retest analysis.',call.=FALSE)
df[[id]]<-ids;df[[tv]]<-times
items<-req$items %||% list()
meta<-list(); for(m in items){ nm<-scalar(m$name); meta[[nm]]<-list(min=num(m$min_value,-Inf),max=num(m$max_value,Inf),reverse=isTRUE(m$reverse),response_type=toupper(scalar(m$response_type,'ORDINAL')),missing_codes=unlist(m$missing_codes %||% list(),use.names=FALSE)) }
structure<-req$structure %||% list(); scores<-req$scores %||% list()
scored<-data.frame(row_id=seq_len(nrow(df)))
for(s in scores){ nm<-scalar(s$name); its<-unlist(s$items,use.names=FALSE); scored[[nm]]<-score_vec(df,its,meta,scalar(s$score_method,'Mean'),num(s$min_fraction,.80)) }
base<-cbind(df[,c(id,tv),drop=FALSE],scored[,-1,drop=FALSE])
B<-as.integer(num(req$bootstrap_iterations,1000)); B<-max(200L,min(B,5000L));boot_seed<-as.integer(num(req$bootstrap_seed,2026))
reli<-list(); agr<-list(); paired_summary<-list()
for(i in seq_along(scores)){
 s<-scores[[i]]; nm<-scalar(s$name); its<-unlist(s$items,use.names=FALSE); method<-scalar(s$score_method,'Mean')
 a<-base[as.character(base[[tv]])==t1,c(id,nm),drop=FALSE]; b<-base[as.character(base[[tv]])==t2,c(id,nm),drop=FALSE]; names(a)[2]<-'T1';names(b)[2]<-'T2'; w<-merge(a,b,by=id,all=FALSE); x<-qnum(w$T1);y<-qnum(w$T2);ok<-is.finite(x)&is.finite(y);x<-x[ok];y<-y[ok]; n<-length(x)
 t1mean<-if(n)mean(x)else NA;t1sd<-if(n>1)sd(x)else NA;t1med<-if(n)median(x)else NA;t1q1<-fmtq(x,.25);t1q3<-fmtq(x,.75)
 t2mean<-if(n)mean(y)else NA;t2sd<-if(n>1)sd(y)else NA;t2med<-if(n)median(y)else NA;t2q1<-fmtq(y,.25);t2q3<-fmtq(y,.75)
 semc<-sdcc<-NA_real_;bci<-c(NA_real_,NA_real_);span<-NA_character_
 if(n<8){ ic<-NA;ci<-c(NA,NA);sem<-sdc<-NA; assess<-'NOT EVALUATED'; sampleflag<-'N < 8: NOT ESTIMABLE' } else { ic<-icc_a1(x,y);ci<-unname(qv_tr_icc_fci(x,y,'absolute'));bci<-boot_icc(x,y,B,boot_seed+i);err<-qv_tr_sem(x,y);sem<-err$sem_agreement;sdc<-err$mdc95;semc<-err$sem_consistency;sdcc<-err$mdc95_consistency;span<-qv_tr_icc_ci_span(ci[1],ci[2]); assess<-icc_label(ic); sampleflag<-if(n<30)'VERY SMALL SAMPLE' else if(n<50)'STRONG CAUTION' else if(n<100)'CAUTION' else 'OK' }
 mins<-sapply(its,function(it)meta[[it]]$min);maxs<-sapply(its,function(it)meta[[it]]$max); rng<-if(tolower(method)%in%c('sum','complete_sum','prorated_sum','prorated sum'))sum(maxs-mins) else mean(maxs)-mean(mins); sdc_pct<-if(is.finite(sdc)&&is.finite(rng)&&rng>0)100*sdc/rng else NA
 reli[[i]]<-data.frame(Score=nm,N_Paired=n,ICC=ic,ICC_CI95_Low=ci[1],ICC_CI95_High=ci[2],ICC_CI_Method='F-based (McGraw & Wong, 1996)',ICC_Boot_CI95_Low=bci[1],ICC_Boot_CI95_High=bci[2],Reliability=assess,ICC_CI_Span=span,SEM=sem,SDC95=sdc,SDC95_Percent_Scale_Range=sdc_pct,SEM_Consistency=semc,SDC95_Consistency=sdcc,Sample_Flag=sampleflag,T1_Mean=t1mean,T1_SD=t1sd,T1_Median=t1med,T1_Q1=t1q1,T1_Q3=t1q3,T2_Mean=t2mean,T2_SD=t2sd,T2_Median=t2med,T2_Q1=t2q1,T2_Q3=t2q3,stringsAsFactors=FALSE)
 if(n>=2){ d<-y-x; md<-mean(d);sdd<-sd(d);tc<-qt(.975,n-1); ci_md<-md+c(-1,1)*tc*sdd/sqrt(n); loa<-md+c(-1,1)*1.96*sdd; mm<-(x+y)/2; pb<-tryCatch(summary(lm(d~mm))$coef['mm',],error=function(e)c(NA,NA,NA,NA)); absdev<-abs(d-md); hs<-qv_tr_hetero(x,y);ht<-c(NA_real_,NA_real_,hs['r'],hs['p']); } else {md<-sdd<-NA;ci_md<-loa<-c(NA,NA);pb<-ht<-c(NA,NA,NA,NA);mm<-numeric();d<-numeric()}
 pt<-if(n>=8)paired_t_result(x,y) else c(stat=NA_real_,p=NA_real_); pw<-if(n>=8)paired_wilcoxon_result(x,y) else c(stat=NA_real_,p=NA_real_)
 loab<-qv_tr_loa_ci(x,y);loa_ci_l<-loab$lower_ci;loa_ci_u<-loab$upper_ci
 paired_summary[[nm]]<-lapply(seq_along(d),function(j)list(mean=mm[j],difference=d[j]))
 agr[[i]]<-data.frame(Score=nm,N_Paired=n,T1_Mean=t1mean,T1_SD=t1sd,T1_Median=t1med,T1_Q1=t1q1,T1_Q3=t1q3,T2_Mean=t2mean,T2_SD=t2sd,T2_Median=t2med,T2_Q1=t2q1,T2_Q3=t2q3,Mean_Change_T2_minus_T1=md,Paired_t_stat=pt["stat"],Paired_t_p=pt["p"],Wilcoxon_stat=pw["stat"],Wilcoxon_p=pw["p"],Change_CI95_Low=ci_md[1],Change_CI95_High=ci_md[2],Lower_LoA=loa[1],Upper_LoA=loa[2],Lower_LoA_CI95_Low=loa_ci_l[1],Lower_LoA_CI95_High=loa_ci_l[2],Upper_LoA_CI95_Low=loa_ci_u[1],Upper_LoA_CI95_High=loa_ci_u[2],Proportional_Bias_Slope=pb[1],Proportional_Bias_p=pb[4],Proportional_Bias_Assessment=if(is.finite(pb[4])&&pb[4]<.05)'REVIEW' else if(is.finite(pb[4]))'NO EVIDENCE' else 'NOT EVALUATED',Heteroscedasticity_Slope=NA_real_,Heteroscedasticity_r=ht[3],Heteroscedasticity_p=ht[4],Heteroscedasticity_Assessment=if(is.finite(ht[4])&&ht[4]<.05)'REVIEW' else if(is.finite(ht[4]))'NO SIGNAL' else 'NOT EVALUATED',stringsAsFactors=FALSE)
}
rel_df<-if(length(reli))do.call(rbind,reli)else data.frame(); agr_df<-if(length(agr))do.call(rbind,agr)else data.frame()
# Supplementary binary/ordinal agreement using the pooled observed category support.
kap<-list();final_items<-unique(unlist(lapply(structure,function(z)unlist(z$items,use.names=FALSE)),use.names=FALSE))
for(it in final_items){
 m<-meta[[it]];if(is.null(m)||!m$response_type%in%c('ORDINAL','BINARY')||!it%in%names(df))next
 tmp<-df[,c(id,tv,it),drop=FALSE];tmp[[it]]<-clamp_score(tmp[[it]],m$min,m$max,m$reverse,m$missing_codes)
 a<-tmp[times==t1,c(id,it),drop=FALSE];b<-tmp[times==t2,c(id,it),drop=FALSE];names(a)[2]<-'x';names(b)[2]<-'y'
 w<-merge(a,b,by=id);xv<-qnum(w$x);yv<-qnum(w$y);valid<-is.finite(xv)&is.finite(yv);xv<-xv[valid];yv<-yv[valid];nn<-length(xv)
 lev<-as.character(sort(unique(c(xv,yv))));L<-length(lev);if(L<2)next
 if(m$response_type=='BINARY'&&L!=2)stop(paste('Binary item has more than two observed levels:',it),call.=FALSE)
 k<-if(nn>=8)kappa_quad(xv,yv,lev) else NA_real_
 ci<-if(nn>=8)boot_kappa_ci(xv,yv,lev,B,boot_seed+1000+match(it,final_items))else c(NA_real_,NA_real_)
 sm<-if(nn>=8&&m$response_type=='ORDINAL')stuart_maxwell(xv,yv,lev)else c(stat=NA_real_,df=NA_real_,p=NA_real_)
 exact<-if(nn)100*mean(xv==yv)else NA_real_;close<-if(nn&&m$response_type=='ORDINAL')100*mean(abs(match(as.character(xv),lev)-match(as.character(yv),lev))<=1)else NA_real_
 tab<-table(factor(as.character(xv),levels=lev),factor(as.character(yv),levels=lev))
 discordant<-if(L==2)tab[1,2]+tab[2,1]else NA_real_
 mcn<-if(m$response_type=='BINARY'&&nn>=8&&discordant>0)binom.test(tab[1,2],discordant,p=.5)$p.value else if(m$response_type=='BINARY'&&nn>=8)1 else NA_real_
 pos<-if(m$response_type=='BINARY'&&2*tab[2,2]+discordant>0)100*2*tab[2,2]/(2*tab[2,2]+discordant)else NA_real_
 neg<-if(m$response_type=='BINARY'&&2*tab[1,1]+discordant>0)100*2*tab[1,1]/(2*tab[1,1]+discordant)else NA_real_
 wp<-if(nn>=8&&m$response_type=='ORDINAL')paired_wilcoxon_result(xv,yv)else c(stat=NA_real_,p=NA_real_)
 kap[[length(kap)+1]]<-data.frame(Item=it,Type=if(m$response_type=='BINARY')'Binary'else'Ordinal',N_Paired=nn,Weighted_Kappa=k,Kappa_CI95_Low=ci[1],Kappa_CI95_High=ci[2],Exact_Agreement_Pct=exact,Close_Agreement_Pct=close,Positive_Agreement_Pct=pos,Negative_Agreement_Pct=neg,McNemar_Exact_p=mcn,Stuart_Maxwell_Statistic=sm['stat'],Stuart_Maxwell_df=sm['df'],Stuart_Maxwell_p=sm['p'],Wilcoxon_stat=wp['stat'],Wilcoxon_p=wp['p'],Assessment=kappa_label(k),stringsAsFactors=FALSE)
}
kap_df<-if(length(kap))do.call(rbind,kap)else data.frame()
structure_rows<-lapply(structure,function(z)list(factor=scalar(z$factor),items=as.list(unlist(z$items,use.names=FALSE))))
status<-if(nrow(rel_df)&&all(rel_df$N_Paired<8))'CANNOT_ANALYSE' else if(any(rel_df$Reliability%in%c('Poor','Moderate'))||any(agr_df$Proportional_Bias_Assessment=='REVIEW')||any(agr_df$Heteroscedasticity_Assessment=='REVIEW')||toupper(scalar(req$stability_assumption))!='STABLE')'REVIEW_REQUIRED' else 'SUPPORTED'
res<-list(schema_version='0.1.0',status=status,module='TEST_RETEST',module_label='Test–Retest reliability & agreement',stability_assumption=scalar(req$stability_assumption,'Not assessed'),assessment_interval=qv_tr_intervals(df,id,tv,t1,t2,scalar(req$assessment_date_column)),structural_basis=scalar(req$structural_basis,'ORIGINAL_CFA'),structural_basis_label=scalar(req$structural_basis_label,'Original independent CFA'),analysis_sample_n=length(unique(ids)),n_matched=length(intersect(ids[times==t1],ids[times==t2])),bland_altman_points=paired_summary,final_items_n=length(final_items),factors_n=length(structure_rows),structure_snapshot=structure_rows,time_point_variable=tv,t1_label=t1,t2_label=t2,reliability=jsonlite::fromJSON(toJSON(rel_df,na='null',dataframe='rows',auto_unbox=TRUE),simplifyVector=FALSE),agreement=jsonlite::fromJSON(toJSON(agr_df,na='null',dataframe='rows',auto_unbox=TRUE),simplifyVector=FALSE),item_weighted_kappa=if(nrow(kap_df))jsonlite::fromJSON(toJSON(kap_df,na='null',dataframe='rows',auto_unbox=TRUE),simplifyVector=FALSE)else list(),safeguards=list(min_paired_n=8,review_below_n=30,strong_caution_below=50,caution_below=100,icc_model='ICC(A,1) / ICC(2,1): two-way random-effects, absolute agreement, single measurement',bootstrap_iterations=B,bootstrap_seed=boot_seed,bootstrap_ci_quantile_type=7,bootstrap_min_success=.80,stability_not_verified=toupper(scalar(req$stability_assumption,'Not assessed'))!='STABLE',item_agreement_binary=TRUE,item_agreement_ordinal=TRUE,icc_ci='F-based 95% CI (McGraw & Wong, 1996); participant bootstrap percentile CI reported as secondary check',sem='SEM(agreement) = sqrt(occasion variance + error variance), two-way ANOVA (de Vet et al., 2006); SEM(consistency) = sqrt(error variance) = SD(T2-T1)/sqrt(2)',sdc95='SDC95 (MDC95) = 1.96 × sqrt(2) × SEM(agreement)'))
write(toJSON(res,pretty=TRUE,auto_unbox=TRUE,na='null'),res_path)
