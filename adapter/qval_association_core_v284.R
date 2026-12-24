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

# dev.284 shared association and ROC inference used by Manual/Guided.
# Deliberately no hypothesis-support judgement here: Guided applies its own
# prespecified hypothesis logic; Manual returns estimates and inference only.
qv284_assoc_cor <- function(x,y,method='spearman',B=1000L,seed=2026L,level=.95) {
  method<-tolower(as.character(method)[1]);if(!method%in%c('pearson','spearman','kendall'))stop('Unsupported correlation method.')
  if(!is.finite(level)||level<=.5||level>=1||length(level)!=1L)stop('Invalid CI level.')
  if(!is.finite(B)||B<200L||B>5000L)stop('Bootstrap iterations must be 200–5000.')
  if(length(x)!=length(y))stop('Correlation variables have different lengths.')
  ok<-is.finite(x)&is.finite(y);x<-x[ok];y<-y[ok];n<-length(x)
  if(n<5L||length(unique(x))<2L||length(unique(y))<2L)stop('Correlation needs >=5 complete pairs and nonconstant variables.')
  tst<-suppressWarnings(stats::cor.test(x,y,method=method,exact=FALSE))
  if(!is.finite(unname(tst$estimate))||!is.finite(tst$p.value))stop('Correlation estimation returned nonfinite results.')
  set.seed(as.integer(seed)); z<-rep(NA_real_,as.integer(B))
  for(b in seq_len(B)){
    ii<-sample.int(n,n,replace=TRUE)
    z[b]<-suppressWarnings(stats::cor(x[ii],y[ii],method=method))
  }
  z<-z[is.finite(z)]
  ci<-if(length(z)>=ceiling(.8*B))as.numeric(stats::quantile(z,c((1-level)/2,(1+level)/2),type=6,names=FALSE))else c(NA_real_,NA_real_)
  list(n=n,estimate=as.numeric(unname(tst$estimate)),p=tst$p.value,ci=ci,bootstrap_success=length(z),bootstrap_requested=B,method=method,
       ci_method='Percentile bootstrap, paired observations; type=6',missing_policy='Pairwise complete cases')
}
qv284_auc <- function(score,y){
  if(length(score)!=length(y)||anyNA(score)||anyNA(y)||!all(y%in%c(0,1)))stop('ROC requires complete score and binary 0/1 criterion.')
  n1<-sum(y==1L);n0<-sum(y==0L);if(n1<1L||n0<1L)return(NA_real_)
  r<-rank(score,ties.method='average')
  (sum(r[y==1L])-n1*(n1+1)/2)/(n1*n0)
}
qv284_assoc_roc <- function(score,y,B=1000L,seed=2026L,level=.95){
  if(length(score)!=length(y))stop('Score/criterion lengths differ.')
  if(!all(y%in%c(0L,1L))||anyNA(y)||any(!is.finite(score)))stop('ROC needs complete binary outcome and finite score.')
  if(length(score)<10L||min(sum(y==0),sum(y==1))<5L||length(unique(score))<2)stop('ROC class sizes or score variability insufficient.')
  if(!is.finite(level)||level<=.5||level>=1||B<200L||B>5000L)stop('Invalid bootstrap configuration.')
  auc<-qv284_auc(score,y)
  pos<-which(y==1L);neg<-which(y==0L)
  set.seed(as.integer(seed)); boot<-rep(NA_real_,as.integer(B))
  for(b in seq_len(B)){
    ii<-c(sample(pos,length(pos),replace=TRUE),sample(neg,length(neg),replace=TRUE))
    boot[b]<-qv284_auc(score[ii],y[ii])
  }
  boot<-boot[is.finite(boot)];ci<-if(length(boot)>=ceiling(.8*B))as.numeric(stats::quantile(boot,c((1-level)/2,(1+level)/2),type=6,names=FALSE))else c(NA_real_,NA_real_)
  p<-suppressWarnings(stats::wilcox.test(score[y==1],score[y==0],exact=FALSE,correct=TRUE)$p.value)
  list(n=length(score),estimate=auc,p=p,ci=ci,bootstrap_success=length(boot),bootstrap_requested=B,
       positive_n=length(pos),negative_n=length(neg),ci_method='Stratified percentile bootstrap; type=6')
}

# dev.329: predefined automatic choice between Pearson and Spearman (Guided construct/criterion validity).
# Pearson only when BOTH variables (pairwise complete cases) have >= 11 distinct values,
# |skewness| <= 1 (adjusted Fisher-Pearson G1, as in Known groups) and no extreme outliers
# (beyond Q1 - 3*IQR or Q3 + 3*IQR). Otherwise Spearman. The rule uses only the distribution
# of each variable, never the correlation itself, so it is fixed before the result is seen.
qv329_skewness <- function(x){ x<-x[is.finite(x)]; n<-length(x); if(n<3) return(NA_real_); s<-stats::sd(x); if(!is.finite(s)||s==0) return(0); m<-mean(x); (n/((n-1)*(n-2))) * sum(((x-m)/s)^3) }
qv329_extreme_outliers <- function(x){ x<-x[is.finite(x)]; if(length(x)<4) return(0L); q<-stats::quantile(x,c(.25,.75),type=7,names=FALSE); iq<-q[2]-q[1]; if(!is.finite(iq)||iq==0) return(0L); as.integer(sum(x < q[1]-3*iq | x > q[2]+3*iq)) }
qv329_var_check <- function(x,label){
  x<-x[is.finite(x)]; k<-length(unique(x)); sk<-qv329_skewness(x); eo<-qv329_extreme_outliers(x)
  problems<-character()
  if(k<11) problems<-c(problems,paste0(label," has only ",k," distinct values"))
  if(is.finite(sk)&&abs(sk)>1) problems<-c(problems,paste0(label," is skewed (skewness ",formatC(sk,format="f",digits=2),")"))
  if(eo>0) problems<-c(problems,paste0(label," has ",eo," extreme outlier",if(eo==1)"" else "s"))
  list(label=label,distinct=k,skewness=sk,extreme_outliers=eo,ok=!length(problems),problems=problems)
}
qv329_auto_method <- function(x,y,x_label,y_label){
  ok<-is.finite(x)&is.finite(y); cx<-qv329_var_check(x[ok],x_label); cy<-qv329_var_check(y[ok],y_label)
  if(cx$ok&&cy$ok){
    method<-"pearson"
    reason<-paste0("Pearson, because both ",x_label," and ",y_label," have at least 11 distinct values, |skewness| <= 1 and no extreme outliers.")
  } else {
    method<-"spearman"
    reason<-paste0("Spearman, because ",paste(c(cx$problems,cy$problems),collapse="; "),".")
  }
  list(method=method,reason=reason,checks=list(cx,cy),
       rule="Pearson if both variables have >= 11 distinct values, |skewness| <= 1 and no extreme outliers (3*IQR); otherwise Spearman")
}
