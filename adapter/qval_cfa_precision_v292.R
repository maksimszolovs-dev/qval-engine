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

# dev.292: shared CFA precision diagnostics. This file is loaded by Guided and Manual.
# The reliability bootstrap resamples complete participant records within each construct;
# full CFA retains its own missingness strategy and bootstrapLavaan refits that model.
# CI are never fabricated for fixed/undefined parameters or unsuccessful bootstrap.
qv292_numeric <- function(x) {
  if (is.null(x) || length(x) != 1L) return(NA_real_)
  v <- suppressWarnings(as.numeric(x))
  if(length(v)==1L && is.finite(v)) v else NA_real_
}
qv292_residuals <- function(fit, factor_map) {
  empty <- data.frame(Factor=character(), Item=character(), RV=numeric(), RV_Low=numeric(), RV_High=numeric(),
    Std_RV=numeric(), Std_RV_Low=numeric(), Std_RV_High=numeric(), R2=numeric(), RV_Status=character(), stringsAsFactors=FALSE)
  if(is.null(fit) || !requireNamespace('lavaan',quietly=TRUE)) return(empty)
  pe <- tryCatch(lavaan::parameterEstimates(fit,ci=TRUE),error=function(e)NULL)
  ss <- tryCatch(lavaan::standardizedSolution(fit,ci=TRUE,se=TRUE,type='std.all'),error=function(e)NULL)
  pt <- tryCatch(lavaan::parTable(fit),error=function(e)NULL)
  r2 <- tryCatch(lavaan::lavInspect(fit,'rsquare'),error=function(e)NULL)
  if(is.null(pe) || !is.data.frame(factor_map)) return(empty)
  out <- lapply(seq_len(nrow(factor_map)),function(i) {
    item<-as.character(factor_map$Item[i]); fac<-as.character(factor_map$Factor[i]);
    a<-pe[pe$lhs==item & pe$op=='~~' & pe$rhs==item,,drop=FALSE]
    b<-if(is.null(ss))NULL else ss[ss$lhs==item & ss$op=='~~' & ss$rhs==item,,drop=FALSE]
    c<-if(is.null(pt))NULL else pt[pt$lhs==item & pt$op=='~~' & pt$rhs==item,,drop=FALSE]
    free<-!is.null(c) && nrow(c)>0L && is.finite(c$free[1]) && c$free[1]>0
    get<-function(x,col) if(!is.null(x)&&nrow(x) && col%in%names(x))qv292_numeric(x[[col]][1]) else NA_real_
    rv<-get(a,'est'); std<-get(b,'est.std')
    # For categorical indicators certain response-scale residual variances are
    # identification constants, not freely estimated parameters.
    rs<-if(is.list(r2))unlist(r2,recursive=TRUE) else r2
    r2val<-if(!is.null(rs) && item %in% names(rs))qv292_numeric(rs[[item]]) else NA_real_
    data.frame(Factor=fac,Item=item,RV=rv,RV_Low=if(free)get(a,'ci.lower') else NA_real_,RV_High=if(free)get(a,'ci.upper') else NA_real_,
      Std_RV=std,Std_RV_Low=if(free)get(b,'ci.lower') else NA_real_,Std_RV_High=if(free)get(b,'ci.upper') else NA_real_,
      R2=r2val,RV_Status=if(!nrow(a))'Not estimable' else if(!free)'Fixed' else 'Estimated',stringsAsFactors=FALSE)
  })
  if(length(out))do.call(rbind,out) else empty
}
qv292_score_alpha <- function(x, standardized=FALSE) {
  x<-as.matrix(x); storage.mode(x)<-'double';k<-ncol(x)
  if(k<2L || nrow(x)<8L) return(NA_real_)
  if(standardized){
    r<-suppressWarnings(stats::cor(x,use='everything'))
    if(any(!is.finite(r)))return(NA_real_)
    mr<-mean(r[upper.tri(r)])
    return(qv292_numeric((k*mr)/(1+(k-1)*mr)))
  }
  v<-apply(x,2,stats::var);total<-stats::var(rowSums(x))
  if(!is.finite(total)||total<=0)return(NA_real_)
  qv292_numeric(k/(k-1)*(1-sum(v)/total))
}
qv292_percentile <- function(x, min_valid=0L) {
  x<-as.numeric(x);x<-x[is.finite(x)]
  if(length(x)<min_valid || length(x)<30L)return(c(NA_real_,NA_real_))
  unname(as.numeric(stats::quantile(x,c(.025,.975),names=FALSE,type=7)))
}
qv292_reliability_ci <- function(scored, factor_map, item_types=NULL, B=200L, seed=292L) {
  empty<-data.frame(Factor=character(),Alpha_Low=numeric(),Alpha_High=numeric(),Std_Alpha_Low=numeric(),Std_Alpha_High=numeric(),
    Ordinal_Alpha_Low=numeric(),Ordinal_Alpha_High=numeric(),Omega_Low=numeric(),Omega_High=numeric(),Valid_Replicates=integer(),stringsAsFactors=FALSE)
  if(!is.data.frame(scored)||!is.data.frame(factor_map)||!nrow(factor_map))return(empty)
  B<-as.integer(B); min_valid<-ceiling(.8*B);set.seed(seed)
  res<-list()
  for(f in unique(as.character(factor_map$Factor))){
    items<-unique(as.character(factor_map$Item[factor_map$Factor==f]));
    cols<-if(all(items%in%names(scored)))items else paste0(items,'__SCORED')
    if(!all(cols%in%names(scored))||length(items)<2L)next
    d<-as.data.frame(lapply(scored[,cols,drop=FALSE],function(x)suppressWarnings(as.numeric(as.character(x)))))
    names(d)<-items; d<-d[stats::complete.cases(d),,drop=FALSE]
    vals<-matrix(NA_real_,nrow=B,ncol=4L)
    if(nrow(d)>=20L){
      itypes<-if(!is.null(item_types))item_types[items] else NULL
      ordered_ok<-!is.null(itypes)&&length(itypes)==length(items)&&all(toupper(itypes)%in%c('BINARY','ORDINAL'))
      for(j in seq_len(B)){
        dx<-d[sample.int(nrow(d),nrow(d),replace=TRUE),,drop=FALSE]
        vals[j,1]<-if(exists('qv_cfa_shared_alpha',mode='function'))qv292_numeric(qv_cfa_shared_alpha(dx)) else qv292_score_alpha(dx)
        vals[j,2]<-if(exists('qv_cfa_shared_standardized_alpha',mode='function'))qv292_numeric(qv_cfa_shared_standardized_alpha(dx)) else qv292_score_alpha(dx,TRUE)
        if(exists('qv_cfa_shared_construct_reliability',mode='function')){
          more<-tryCatch(qv_cfa_shared_construct_reliability(dx,ordinal=ordered_ok,item_types=itypes),error=function(e)NULL)
          if(!is.null(more)){
            vals[j,3]<-qv292_numeric(more$ordinal_alpha)
            vals[j,4]<-qv292_numeric(more$omega)
          }
        }
      }
    }
    cis<-lapply(seq_len(4L),function(k)qv292_percentile(vals[,k],min_valid))
    res[[length(res)+1L]]<-data.frame(Factor=f,Alpha_Low=cis[[1]][1],Alpha_High=cis[[1]][2],Std_Alpha_Low=cis[[2]][1],Std_Alpha_High=cis[[2]][2],
      Ordinal_Alpha_Low=cis[[3]][1],Ordinal_Alpha_High=cis[[3]][2],Omega_Low=cis[[4]][1],Omega_High=cis[[4]][2],Valid_Replicates=sum(is.finite(vals[,1])),stringsAsFactors=FALSE)
  }
  if(length(res))do.call(rbind,res) else empty
}
# Model bootstrap for model-derived AVE/CR. Never replace an unavailable model
# bootstrap with an observed-score or Wald CI for a different estimand.
qv292_model_ave_cr_ci <- function(fit, factor_map, B=200L, seed=293L) {
  empty<-data.frame(Factor=character(),AVE_Low=numeric(),AVE_High=numeric(),CR_Low=numeric(),CR_High=numeric(),stringsAsFactors=FALSE)
  if(is.null(fit)||!is.data.frame(factor_map)||!nrow(factor_map)||!requireNamespace('lavaan',quietly=TRUE))return(empty)
  factors<-unique(as.character(factor_map$Factor)); B<-as.integer(B)
  metric<-function(obj){
    std<-tryCatch(lavaan::standardizedSolution(obj,type='std.all'),error=function(e)NULL)
    if(is.null(std))return(rep(NA_real_,2L*length(factors)))
    # Do not attribute simple-structure AVE/CR to a model with cross-loadings
    # or correlated residuals; the point estimate is not a simple-structure estimand.
    covres<-std[std$op=='~~' & std$lhs!=std$rhs & std$lhs%in%factor_map$Item & std$rhs%in%factor_map$Item,,drop=FALSE]
    if(nrow(covres))return(rep(NA_real_,2L*length(factors)))
    allL<-std[std$op=='=~',,drop=FALSE]
    if(any(duplicated(allL$rhs)))return(rep(NA_real_,2L*length(factors)))
    v<-numeric()
    for(f in factors){
      items<-unique(as.character(factor_map$Item[factor_map$Factor==f]));
      z<-allL[allL$lhs==f & allL$rhs%in%items,'est.std'];
      if(length(z)!=length(items)||any(!is.finite(z))){v<-c(v,NA_real_,NA_real_);next}
      theta<-pmax(0,1-z^2)
      v<-c(v,sum(z^2)/(sum(z^2)+sum(theta)),sum(z)^2/(sum(z)^2+sum(theta)))
    }
    v
  }
  set.seed(seed)
  b<-tryCatch(lavaan::bootstrapLavaan(fit,R=B,type='ordinary',FUN=metric),error=function(e)NULL)
  if(is.null(b)||is.null(dim(b))||ncol(b)!=2L*length(factors))return(data.frame(Factor=factors,AVE_Low=NA_real_,AVE_High=NA_real_,CR_Low=NA_real_,CR_High=NA_real_,stringsAsFactors=FALSE))
  z<-lapply(seq_along(factors),function(i){a<-qv292_percentile(b[,2*i-1],ceiling(.8*B));c<-qv292_percentile(b[,2*i],ceiling(.8*B));data.frame(Factor=factors[i],AVE_Low=a[1],AVE_High=a[2],CR_Low=c[1],CR_High=c[2],stringsAsFactors=FALSE)})
  do.call(rbind,z)
}

# dev.292 revision 1 — discriminant evidence intervals for Guided Original and Revised CFA.
# Latent r: delta-method confidence limits of the fitted standardized latent covariance.
# HTMT: nonparametric respondent bootstrap, re-estimating the same item correlation
# basis (Pearson/polychoric/mixed) and the same item membership on each resample.
# Unavailable CIs remain NA; never substitute Fisher-z observed correlations for latent r.
qv292_discriminant_ci <- function(fit, factor_map, scored, item_types=NULL, B=200L, seed=294L) {
  empty <- data.frame(Factor_1=character(), Factor_2=character(),
    r_CI_Low=numeric(), r_CI_High=numeric(), HTMT_CI_Low=numeric(),
    HTMT_CI_High=numeric(), HTMT_CI_Valid=integer(), HTMT_CI_Requested=integer(),
    stringsAsFactors=FALSE)
  if(is.null(fit)||!is.data.frame(factor_map)||!nrow(factor_map))return(empty)
  facs <- unique(as.character(factor_map$Factor))
  if(length(facs)<2L)return(empty)
  pairs <- utils::combn(facs,2L,simplify=FALSE)
  out <- do.call(rbind,lapply(pairs,function(pair)data.frame(
    Factor_1=pair[1],Factor_2=pair[2],r_CI_Low=NA_real_,r_CI_High=NA_real_,
    HTMT_CI_Low=NA_real_,HTMT_CI_High=NA_real_,HTMT_CI_Valid=0L,
    HTMT_CI_Requested=as.integer(B),stringsAsFactors=FALSE)))
  ss <- tryCatch(lavaan::standardizedSolution(fit,type='std.all',ci=TRUE,level=.95),error=function(e)NULL)
  if(!is.null(ss)&&nrow(ss))for(i in seq_len(nrow(out))){
    f1<-out$Factor_1[i];f2<-out$Factor_2[i]
    row<-ss[ss$op=='~~' & ((ss$lhs==f1 & ss$rhs==f2) | (ss$lhs==f2 & ss$rhs==f1)),,drop=FALSE]
    if(nrow(row)==1L && all(is.finite(c(row$ci.lower,row$ci.upper))) && row$ci.lower<=row$ci.upper){
      out$r_CI_Low[i]<-max(-1,as.numeric(row$ci.lower))
      out$r_CI_High[i]<-min(1,as.numeric(row$ci.upper))
    }
  }
  if(!is.data.frame(scored))return(out)
  items<-unique(as.character(factor_map$Item))
  cols<-if(all(items%in%names(scored)))items else paste0(items,'__SCORED')
  if(!all(cols%in%names(scored)))return(out)
  d<-as.data.frame(lapply(scored[,cols,drop=FALSE],function(x)suppressWarnings(as.numeric(as.character(x)))))
  names(d)<-items
  if(nrow(d)<20L)return(out)
  types<-if(!is.null(item_types))item_types[items] else NULL
  ordered <- !is.null(types)&&any(toupper(as.character(types)) %in% c('ORDINAL','BINARY'))
  membership<-lapply(facs,function(f)unique(as.character(factor_map$Item[factor_map$Factor==f])))
  names(membership)<-facs
  B<-as.integer(B)
  if(!is.finite(B)||B<200L||B>5000L)return(out)
  set.seed(as.integer(seed))
  boot<-matrix(NA_real_,nrow=B,ncol=nrow(out))
  for(b in seq_len(B)){
    z<-d[sample.int(nrow(d),nrow(d),replace=TRUE),,drop=FALSE]
    M<-tryCatch(qv_cfa_shared_htmt_matrix(z,ordinal=ordered,item_types=types),error=function(e)NULL)
    if(is.null(M)||any(!is.finite(M)))next
    for(j in seq_len(nrow(out))){
      a<-membership[[out$Factor_1[j]]];bb<-membership[[out$Factor_2[j]]]
      if(length(a)<2L||length(bb)<2L||length(intersect(a,bb)))next
      value<-tryCatch(qv_cfa_shared_htmt(M,a,bb),error=function(e)NA_real_)
      if(length(value)==1L&&is.finite(value))boot[b,j]<-value
    }
  }
  for(j in seq_len(nrow(out))){
    v<-boot[,j];v<-v[is.finite(v)];out$HTMT_CI_Valid[j]<-length(v)
    if(length(v)>=ceiling(.8*B)){
      ci<-unname(stats::quantile(v,c(.025,.975),names=FALSE))
      out$HTMT_CI_Low[j]<-ci[1];out$HTMT_CI_High[j]<-ci[2]
    }
  }
  out
}

qv292_attach_discriminant_ci <- function(discriminant,fit,factor_map,scored,item_types=NULL,B=200L,seed=294L){
  if(!is.data.frame(discriminant)||!nrow(discriminant))return(discriminant)
  ci<-tryCatch(qv292_discriminant_ci(fit,factor_map,scored,item_types,B,seed),error=function(e){
    message('QVAL292_DISCRIMINANT_CI_UNAVAILABLE: ',conditionMessage(e));NULL})
  fields<-c('r_CI_Low','r_CI_High','HTMT_CI_Low','HTMT_CI_High','HTMT_CI_Valid','HTMT_CI_Requested')
  for(nm in fields)discriminant[[nm]]<-NA_real_
  if(!is.null(ci)&&nrow(ci)){
    k<-paste(as.character(discriminant$Factor_1),as.character(discriminant$Factor_2),sep='|')
    kc<-paste(ci$Factor_1,ci$Factor_2,sep='|')
    kr<-paste(ci$Factor_2,ci$Factor_1,sep='|')
    m<-match(k,kc); miss<-is.na(m);m[miss]<-match(k[miss],kr)
    for(nm in fields)discriminant[[nm]]<-ci[[nm]][m]
  }
  discriminant
}
