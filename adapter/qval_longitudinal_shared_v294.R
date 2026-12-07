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

# QVal dev.294 — shared longitudinal numerical definitions used by Guided and Manual.
# All resampling is at the *paired participant* level; no independent T1/T2 draws.
qv_lg_score <- function(z,aggregation='mean',min_proportion=0.8) {
  z<-as.matrix(z);storage.mode(z)<-'double';if(!ncol(z))stop('No score items')
  if(!aggregation%in%c('mean','sum','prorated_sum'))stop('Unsupported score aggregation')
  if(!is.finite(min_proportion)||min_proportion<=0||min_proportion>1)stop('Invalid min_proportion')
  nvalid<-rowSums(is.finite(z));m<-rowMeans(z,na.rm=TRUE)
  if(aggregation=='sum')m<-rowSums(z,na.rm=FALSE)
  if(aggregation=='prorated_sum')m<-m*ncol(z)
  required <- if(aggregation=='sum')ncol(z) else max(1L,ceiling(ncol(z)*min_proportion))
  m[nvalid < required]<-NA_real_
  m[!is.finite(m)]<-NA_real_;m
}
qv_lg_auc <- function(v,y) {
  good<-is.finite(v)&!is.na(y);v<-v[good];y<-y[good]
  n1<-sum(y==1);n0<-sum(y==0);if(!n1||!n0)return(NA_real_)
  (sum(rank(v,ties.method='average')[y==1])-n1*(n1+1)/2)/(n1*n0)
}
qv_lg_youden <- function(v,y) {
  if(length(unique(v))<2L||length(unique(y))<2L)return(NULL)
  a<-sort(unique(v));cuts<-(head(a,-1L)+tail(a,-1L))/2
  values<-lapply(cuts,function(cut){pos<-v>=cut;se<-mean(pos[y==1]);sp<-mean(!pos[y==0]);list(threshold=cut,sensitivity=se,specificity=sp,J=se+sp-1)})
  values[[which.max(vapply(values,function(z)z$J,numeric(1)))]]
}
qv_lg_boot <- function(u,v,fun,B=1000L,seed=2026L,stratified=FALSE,minimum_success=0.8) {
  n<-length(u);if(length(v)!=n||n<3L||B<1L)stop('Invalid bootstrap input')
  set.seed(seed);z<-rep(NA_real_,B)
  if(stratified) { i0<-which(v==0);i1<-which(v==1);if(!length(i0)||!length(i1))return(list(ci=NULL,valid=0L,requested=B,failed=B)) }
  for(j in seq_len(B)) {
    ii<-if(stratified)c(sample(i0,length(i0),TRUE),sample(i1,length(i1),TRUE)) else sample.int(n,n,TRUE)
    z[j]<-tryCatch(as.numeric(fun(u[ii],v[ii]))[1],error=function(e)NA_real_)
  }
  finite<-z[is.finite(z)];ci<-if(length(finite)>=ceiling(minimum_success*B))as.numeric(quantile(finite,c(.025,.975),type=7,names=FALSE))else c(NA_real_,NA_real_)
  list(ci=if(all(is.finite(ci)))list(lower=ci[1],upper=ci[2]) else NULL,valid=length(finite),requested=B,failed=B-length(finite))
}
qv_lg_change <- function(u,v,B=1000L,seed=2026L,test='wilcoxon') {
  if(length(u)!=length(v)||length(u)<3L||any(!is.finite(u))||any(!is.finite(v)))stop('At least three finite complete pairs are required')
  d<-v-u;n<-length(d);md<-mean(d);sdd<-sd(d);base_sd<-sd(u)
  ci<-md+c(-1,1)*qt(.975,n-1)*sdd/sqrt(n)
  es<-if(is.finite(base_sd)&&base_sd>0)md/base_sd else NA_real_
  srm<-if(is.finite(sdd)&&sdd>0)md/sdd else NA_real_
  ec<-if(is.finite(es))qv_lg_boot(u,v,function(a,b)if(sd(a)>0)mean(b-a)/sd(a)else NA_real_,B,seed+1L)else NULL
  sc<-if(is.finite(srm))qv_lg_boot(u,v,function(a,b)if(sd(b-a)>0)mean(b-a)/sd(b-a)else NA_real_,B,seed+2L)else NULL
  tp<-tryCatch(t.test(d)$p.value,error=function(e)NA_real_)
  wp<-tryCatch(suppressWarnings(wilcox.test(d,mu=0,exact=FALSE)$p.value),error=function(e)NA_real_)
  list(n=n,mean_change=md,change_ci=ci,median_change=median(d),es=es,srm=srm,es_ci=if(is.null(ec))NULL else ec$ci,srm_ci=if(is.null(sc))NULL else sc$ci,es_bootstrap=ec,srm_bootstrap=sc,t_p=tp,wilcoxon_p=wp,paired_test=test,paired_test_p=if(test=='t')tp else wp)
}
# dev.316: ROC/Youden MIC is biased when the changed group is much smaller or
# larger than the stable group (Terluin et al., 2019). QVal 1.0 only warns;
# the prevalence-adjusted MIC is planned after 1.0.
qv_lg_mic_prevalence_warning <- function(n0,n1) {
  p<-n1/(n0+n1); if(!is.finite(p)) return('')
  if(p<.30||p>.70) sprintf('Changed group is %.0f%% of the anchor sample (outside 30-70%%): the ROC-based MIC is biased toward the larger group (Terluin et al., 2019). Treat the candidate MIC with extra caution.',100*p) else ''
}
qv_lg_anchor <- function(oriented,y,B=1000L,seed=2026L) {
  n0<-sum(y==0);n1<-sum(y==1)
  if(n0<3L||n1<3L)return(NULL)
  rho<-suppressWarnings(cor(oriented,y,method='spearman'))
  rp<-tryCatch(suppressWarnings(cor.test(oriented,y,method='spearman',exact=FALSE)$p.value),error=function(e)NA_real_)
  rho_ci<-qv_lg_boot(oriented,y,function(a,b)if(length(unique(b))<2L)NA_real_ else suppressWarnings(cor(a,b,method='spearman')),B,seed+1L,TRUE)
  ac<-qv_lg_auc(oriented,y)
  auc_ci<-qv_lg_boot(oriented,y,qv_lg_auc,B,seed+2L,TRUE)
  mic<-qv_lg_youden(oriented,y)
  mic_ci<-if(!is.null(mic))qv_lg_boot(oriented,y,function(a,b){x<-qv_lg_youden(a,b);if(is.null(x))NA_real_ else x$threshold},B,seed+3L,TRUE) else NULL
  # Intervals at the *fixed in-sample* candidate threshold. Exploratory, NOT externally validated.
  sens_ci<-if(!is.null(mic))qv_lg_boot(oriented,y,function(a,b)mean(a[b==1]>=mic$threshold),B,seed+4L,TRUE)else NULL
  spec_ci<-if(!is.null(mic))qv_lg_boot(oriented,y,function(a,b)mean(a[b==0]<mic$threshold),B,seed+5L,TRUE)else NULL
  list(rho=rho,rho_p=rp,rho_ci=rho_ci,auc=ac,auc_ci=auc_ci,mic=mic,mic_ci=mic_ci,sensitivity_ci=sens_ci,specificity_ci=spec_ci,n_stable=n0,n_changed=n1,
       caution=if(n0<10||n1<10)'SMALL ANCHOR CLASS' else if(n0+n1<30)'SMALL MATCHED SAMPLE' else '',
       proportion_changed=n1/(n0+n1),mic_prevalence_warning=qv_lg_mic_prevalence_warning(n0,n1),
       interpretation='EXPLORATORY — NO AUTOMATIC RESPONSIVENESS VERDICT')
}
