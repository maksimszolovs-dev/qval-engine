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

# QVal dev.293 — shared test–retest estimands used by Guided and Manual.
# Scoring and inference are only equivalent if the selected items, coding, paired
# records, ICC definition and bootstrap settings match.
qv_tr_score <- function(z, method='mean', min_fraction=.80) {
 z<-as.matrix(z);storage.mode(z)<-'numeric'
 if(!length(dim(z))||ncol(z)<1L)stop('Test-retest score requires at least one item.',call.=FALSE)
 if(!is.finite(min_fraction)||min_fraction<=0||min_fraction>1)stop('Invalid valid-item fraction.',call.=FALSE)
 k<-ncol(z);nobs<-rowSums(is.finite(z));meth<-tolower(trimws(as.character(method)))
 ans<-rowMeans(z,na.rm=TRUE);ans[nobs<ceiling(k*min_fraction)]<-NA_real_
 if(meth%in%c('sum','complete_sum')){ans<-rowSums(z,na.rm=FALSE);ans[nobs<k]<-NA_real_}
 else if(meth%in%c('prorated_sum','prorated sum'))ans<-ans*k
 else if(meth!='mean')stop(paste('Unsupported score aggregation:',meth),call.=FALSE)
 ans
}
qv_tr_icc <- function(u,v,type='absolute') {
 ok<-is.finite(u)&is.finite(v);u<-u[ok];v<-v[ok];n<-length(u);if(n<3L)return(NA_real_)
 if(!type%in%c('absolute','consistency'))stop('Unsupported ICC estimand.',call.=FALSE)
 y<-cbind(u,v);k<-2;gm<-mean(y);rows<-rowMeans(y);cols<-colMeans(y)
 ms_sub<-k*sum((rows-gm)^2)/(n-1)
 ms_time<-n*sum((cols-gm)^2)/(k-1)
 resid<-y-rows-matrix(rep(cols,each=n),nrow=n)+gm
 ms_err<-sum(resid^2)/((n-1)*(k-1))
 den<-ms_sub+(k-1)*ms_err+(if(type=='absolute')k*(ms_time-ms_err)/n else 0)
 if(!is.finite(den)||den<=0)return(NA_real_)
 (ms_sub-ms_err)/den
}
qv_tr_error <- function(u,v) {
 d<-v-u;d<-d[is.finite(d)]
 sem<-if(length(d)>1L)stats::sd(d)/sqrt(2)else NA_real_
 list(sem=sem,sdc95=1.96*sqrt(2)*sem,definition='SD(T2-T1) / sqrt(2)')
}
# dev.316 — two-way ANOVA decomposition for n subjects x k = 2 occasions.
# Shared by Guided (26_test_retest_agreement.R), Manual and the standalone
# test-retest runner, so SEM, MDC95 and ICC confidence limits are identical.
qv_tr_anova <- function(u,v) {
 ok<-is.finite(u)&is.finite(v);u<-u[ok];v<-v[ok];n<-length(u);k<-2
 if(n<3L)return(NULL)
 y<-cbind(u,v);gm<-mean(y);rows<-rowMeans(y);cols<-colMeans(y)
 ms_sub<-k*sum((rows-gm)^2)/(n-1)
 ms_time<-n*sum((cols-gm)^2)/(k-1)
 resid<-y-rows-matrix(rep(cols,each=n),nrow=n)+gm
 ms_err<-sum(resid^2)/((n-1)*(k-1))
 list(n=n,k=k,ms_subjects=ms_sub,ms_time=ms_time,ms_error=ms_err,
      var_subjects=max(0,(ms_sub-ms_err)/k),
      var_time=max(0,(ms_time-ms_err)/n),
      var_error=ms_err)
}
# Standard error of measurement from the ANOVA variance components
# (de Vet et al., 2006). Agreement SEM includes systematic occasion variance;
# consistency SEM is residual error only (= SD(T2-T1)/sqrt(2) when k = 2).
# A negative occasion variance component is truncated at zero.
qv_tr_sem <- function(u,v) {
 a<-qv_tr_anova(u,v)
 if(is.null(a))return(list(sem_agreement=NA_real_,sem_consistency=NA_real_,mdc95=NA_real_,mdc95_consistency=NA_real_,var_time=NA_real_,var_error=NA_real_,
   definition='SEM(agreement) = sqrt(var_occasion + var_error), two-way ANOVA; MDC95 = 1.96 x sqrt(2) x SEM(agreement)'))
 sa<-sqrt(a$var_time+a$var_error);sc<-sqrt(a$var_error)
 list(sem_agreement=sa,sem_consistency=sc,mdc95=1.96*sqrt(2)*sa,mdc95_consistency=1.96*sqrt(2)*sc,var_time=a$var_time,var_error=a$var_error,
   definition='SEM(agreement) = sqrt(var_occasion + var_error), two-way ANOVA; MDC95 = 1.96 x sqrt(2) x SEM(agreement)')
}
# Analytic F-based confidence interval for single-measure ICC
# (McGraw & Wong, 1996; Shrout & Fleiss, 1979). Same formulas as psych::ICC.
qv_tr_icc_fci <- function(u,v,type='absolute',level=.95) {
 a<-qv_tr_anova(u,v);na<-c(lower=NA_real_,upper=NA_real_)
 if(is.null(a)||!is.finite(level)||level<=0||level>=1)return(na)
 n<-a$n;k<-a$k;msr<-a$ms_subjects;msc<-a$ms_time;mse<-a$ms_error;al<-1-level
 if(!is.finite(mse)||mse<=0)return(na)
 if(type=='consistency'){
  f<-msr/mse;fl<-f/stats::qf(1-al/2,n-1,(n-1)*(k-1));fu<-f*stats::qf(1-al/2,(n-1)*(k-1),n-1)
  return(c(lower=(fl-1)/(fl+k-1),upper=(fu-1)/(fu+k-1)))
 }
 if(type!='absolute')stop('Unsupported ICC estimand.',call.=FALSE)
 icc<-qv_tr_icc(u,v,'absolute');if(!is.finite(icc))return(na)
 fj<-msc/mse
 vn<-(k-1)*(n-1)*((k*icc*fj+n*(1+(k-1)*icc)-k*icc))^2
 vd<-(n-1)*k^2*icc^2*fj^2+(n*(1+(k-1)*icc)-k*icc)^2
 df2<-vn/vd;if(!is.finite(df2)||df2<=0)return(na)
 fu<-stats::qf(1-al/2,n-1,df2);fl<-stats::qf(1-al/2,df2,n-1)
 lo<-n*(msr-fu*mse)/(fu*(k*msc+(k*n-k-n)*mse)+n*msr)
 hi<-n*(fl*msr-mse)/(k*msc+(k*n-k-n)*mse+n*fl*msr)
 c(lower=lo,upper=hi)
}
# dev.316 — Koo & Li (2016) bands. The label follows the point estimate; the
# CI span is reported separately so users see the uncertainty of the label.
qv_tr_icc_band <- function(x) { if(!is.finite(x))NA_character_ else if(x<.50)'poor' else if(x<.75)'moderate' else if(x<.90)'good' else 'excellent' }
qv_tr_icc_ci_span <- function(lo,hi) {
 if(!is.finite(lo)||!is.finite(hi))return(NA_character_)
 a<-qv_tr_icc_band(lo);b<-qv_tr_icc_band(hi)
 if(identical(a,b))paste0('95% CI lies within ',a,' reliability') else paste0('95% CI spans ',a,' to ',b,' reliability')
}
qv_tr_boot_ci <- function(u,v,B,seed,statfun,min_success=.80) {
 n<-length(u);if(n<3L||B<2L)return(list(lower=NA_real_,upper=NA_real_,requested=B,successful=0L,failed=B,status='Unavailable'))
 set.seed(seed);replicates<-rep(NA_real_,B)
 for(j in seq_len(B)){
  ix<-sample.int(n,n,replace=TRUE)
  replicates[j]<-tryCatch(statfun(u[ix],v[ix]),error=function(e)NA_real_)
 }
 valid<-replicates[is.finite(replicates)];success<-length(valid)
 ci<-if(success>=ceiling(min_success*B))as.numeric(stats::quantile(valid,c(.025,.975),names=FALSE,type=7))else c(NA_real_,NA_real_)
 list(lower=ci[1],upper=ci[2],requested=B,successful=success,failed=B-success,status=if(all(is.finite(ci)))'Available'else'Unavailable')
}
qv_tr_hetero <- function(u,v) {
 dif<-v-u;avg<-(u+v)/2;good<-is.finite(dif)&is.finite(avg);dif<-dif[good];avg<-avg[good]
 if(length(dif)<4L||!is.finite(stats::sd(avg))||!is.finite(stats::sd(abs(dif)))||stats::sd(avg)<=0||stats::sd(abs(dif))<=0)return(c(r=NA_real_,p=NA_real_))
 z<-tryCatch(suppressWarnings(stats::cor.test(abs(dif),avg,method='spearman',exact=FALSE)),error=function(e)NULL)
 if(is.null(z))c(r=NA_real_,p=NA_real_)else c(r=unname(z$estimate),p=z$p.value)
}
qv_tr_loa_ci <- function(u,v) {
 d<-v-u;d<-d[is.finite(d)];n<-length(d)
 if(n<3L)return(list(lower=NA_real_,upper=NA_real_,lower_ci=c(NA_real_,NA_real_),upper_ci=c(NA_real_,NA_real_)))
 bias<-mean(d);sdd<-stats::sd(d);limits<-bias+c(-1,1)*1.96*sdd
 se<-sdd*sqrt(1/n+1.96^2/(2*(n-1)))
 list(lower=limits[1],upper=limits[2],lower_ci=limits[1]+c(-1,1)*1.96*se,upper_ci=limits[2]+c(-1,1)*1.96*se)
}
qv_tr_intervals <- function(df,id_col,time_col,t1,t2,date_col) {
 if(is.null(date_col)||!nzchar(date_col))return(NULL)
 if(!date_col%in%names(df)||date_col%in%c(id_col,time_col))stop('Invalid assessment date column.',call.=FALSE)
 dates<-as.Date(as.character(df[[date_col]]),format='%Y-%m-%d')
 raw<-trimws(as.character(df[[date_col]]));bad<-!is.na(raw)&nzchar(raw)&is.na(dates)
 if(any(bad))stop('Assessment dates must follow YYYY-MM-DD; invalid dates found.',call.=FALSE)
 ids<-trimws(as.character(df[[id_col]]));tm<-trimws(as.character(df[[time_col]]))
 a<-data.frame(id=ids[tm==t1],date=dates[tm==t1]);b<-data.frame(id=ids[tm==t2],date=dates[tm==t2]);ab<-merge(a,b,by='id',suffixes=c('_t1','_t2'))
 dd<-as.numeric(ab$date_t2-ab$date_t1);nn<-sum(is.finite(dd));vals<-dd[is.finite(dd)]
 if(any(vals<0))stop('Assessment date T2 precedes T1 for at least one matched participant.',call.=FALSE)
 list(date_column=date_col,n_matched=nrow(ab),n_valid=nn,n_missing=nrow(ab)-nn,median_days=if(nn)stats::median(vals)else NULL,
      q1_days=if(nn)unname(stats::quantile(vals,.25))else NULL,q3_days=if(nn)unname(stats::quantile(vals,.75))else NULL,
      min_days=if(nn)min(vals)else NULL,max_days=if(nn)max(vals)else NULL)
}

# Rank-aware Stuart-Maxwell generalized marginal homogeneity across ordinal categories.
qv_tr_stuart<-function(x,y,levels){z<-table(factor(as.character(x),levels=levels),factor(as.character(y),levels=levels)); k<-nrow(z);if(k<2||sum(z)<10)return(c(stat=NA_real_,df=NA_real_,p=NA_real_)); d<-rowSums(z)-colSums(z);cov<-diag(rowSums(z)+colSums(z)-2*diag(z));off<-z+t(z);diag(off)<-0;cov<-cov-off;cov<-cov[-k,-k,drop=FALSE];d<-d[-k];eg<-eigen(cov,symmetric=TRUE);tol<-max(dim(cov))*max(abs(eg$values),1)*.Machine$double.eps*100;keep<-eg$values>tol;r<-sum(keep);if(!r)return(c(stat=NA_real_,df=NA_real_,p=NA_real_)); proj<-crossprod(eg$vectors[,keep,drop=FALSE],d);stat<-sum(proj^2/eg$values[keep]);c(stat=stat,df=r,p=pchisq(stat,r,lower.tail=FALSE)) }
