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

# QVal dev.312 Advanced V1: model-conditional Monte Carlo planning for continuous/categorical/mixed EFA/CFA.
# Uses psych::fa(), psych::factor.congruence() and lavaan::cfa()/lavInspect().
# This is NOT analytical power analysis, and estimates are conditional on the model assumptions.
suppressPackageStartupMessages({library(jsonlite); library(psych); library(lavaan)})
args <- commandArgs(trailingOnly=TRUE)
arg <- function(prefix) { v <- grep(paste0('^--',prefix,'='),args,value=TRUE); if(!length(v)) stop('Missing --',prefix); sub(paste0('^--',prefix,'='),'',v[[1]]) }
request <- jsonlite::fromJSON(arg('request'),simplifyVector=TRUE)
result_file <- arg('result')
check_int <- function(x,lo,hi,name) { if(length(x)!=1||is.na(x)||!is.finite(x)||x!=floor(x)||x<lo||x>hi)stop('Invalid ',name); as.integer(x) }
check_num <- function(x,lo,hi,name) { if(length(x)!=1||is.na(x)||!is.finite(x)||x<lo||x>hi)stop('Invalid ',name); as.numeric(x) }
mode <- as.character(request$analysis)
if(length(mode)!=1||!mode %in% c('efa','cfa','both'))stop('Invalid analysis mode')
item_type <- as.character(request$item_type)
if(length(item_type)!=1||!item_type %in% c('continuous','ordinal','binary','mixed'))stop('Unsupported item type')
p <- check_int(request$items,6,60,'items')
f <- check_int(request$factors,1,10,'factors')
if(p<3*f)stop('The simplified design needs at least three items per factor.')
lambda <- check_num(request$loading,0.10,0.95,'loading')
rho <- if(f==1)0 else check_num(request$correlation,-0.80,0.80,'correlation')
if(f>1 && rho <= -1/(f-1)+1e-8)stop('The equicorrelation factor matrix must be positive definite.')
reps <- check_int(request$replications,200,2000,'replications')
if(!reps %in% c(200L,500L,1000L,2000L))stop('Unsupported replication count')
seed <- 2026L  # Reproducible deterministic simulation seed, version-specific.
set.seed(seed)
items_per_factor <- rep(p%/%f,f);if(p%%f>0)items_per_factor[seq_len(p%%f)]<-items_per_factor[seq_len(p%%f)]+1
assignment <- rep(seq_len(f),items_per_factor)
Lambda <- matrix(0,p,f); for(i in seq_len(p))Lambda[i,assignment[i]]<-lambda
Phi <- matrix(rho,f,f);diag(Phi)<-1
Psi <- diag(1-lambda^2,p)
Sig <- Lambda%*%Phi%*%t(Lambda)+Psi
if(any(eigen(Sig,symmetric=TRUE,only.values=TRUE)$values<=0))stop('Population covariance matrix not positive definite.')
root <- chol(Phi)
item_names <- paste0('I',seq_len(p)); factor_names <- paste0('F',seq_len(f))
model <- paste(vapply(seq_len(f),function(j) paste0('F',j,' =~ ',paste(item_names[assignment==j],collapse=' + ')),character(1)),collapse='\n')
# Explicit reproducible, limited search grid. No extrapolation beyond tested range.
ns <- c(80L,120L,180L,260L,380L,550L,800L,1200L)
# Categorical data use a unit-variance latent response threshold model.
# Explicit V1 assumptions: ordinal=5 equiprobable categories; binary=2 equiprobable
# categories; mixed cycles continuous, ordinal, binary (balanced counts).
item_kinds <- if(item_type=='mixed')rep(c('continuous','ordinal','binary'),length.out=p) else rep(item_type,p)
ord_names <- item_names[item_kinds=='ordinal']
bin_names <- item_names[item_kinds=='binary']
cont_names <- item_names[item_kinds=='continuous']
cat_names <- c(ord_names,bin_names)
ordinal_cuts <- qnorm((1:4)/5)
# Simulated Gaussian latent variables and Gaussian uniquenesses, unit variance latent indicators.
generate <- function(n) {
  Z <- matrix(rnorm(n*f),n,f)%*%root
  eps <- matrix(rnorm(n*p),n,p)*sqrt(1-lambda^2)
  X <- Z%*%t(Lambda)+eps
  colnames(X)<-item_names
  dat <- as.data.frame(X)
  if(length(ord_names)) for(nm in ord_names) dat[[nm]] <- as.integer(cut(dat[[nm]],breaks=c(-Inf,ordinal_cuts,Inf),labels=FALSE))
  if(length(bin_names)) for(nm in bin_names) dat[[nm]] <- as.integer(dat[[nm]]>0)
  dat
}
# Match EFA factors to population factors using max total absolute Tucker congruence.
# Exact assignment is bounded by f<=10 and implemented by DP, not factorial enumeration.
assignment_score <- function(C) {
  k <- nrow(C)
  # Recursion with memoization; rows=population factors and cols=estimated factors.
  memo <- new.env(parent=emptyenv())
  solve <- function(i,mask){
    if(i>k)return(0)
    key <- paste(i,mask,sep=':')
    if(exists(key,envir=memo,inherits=FALSE))return(get(key,envir=memo))
    best <- -Inf
    for(j in seq_len(k))if(bitwAnd(mask,bitwShiftL(1L,j-1L))==0L)
      best<-max(best,C[i,j]+solve(i+1L,bitwOr(mask,bitwShiftL(1L,j-1L))))
    assign(key,best,envir=memo);best
  }
  solve(1L,0L)/k
}
one_efa <- function(dat) {
  R <- if(item_type=='continuous')dat else {
    mixed <- tryCatch(suppressWarnings(psych::mixedCor(data=dat,
      c=if(length(cont_names))cont_names else NULL,
      p=if(length(ord_names))ord_names else NULL,
      d=if(length(bin_names))bin_names else NULL,
      smooth=FALSE,global=FALSE)),error=function(e)NULL)
    if(is.null(mixed)||is.null(mixed$rho))return(c(feasible=0,recovery=0,accuracy=0))
    rr <- as.matrix(mixed$rho)
    if(!is.null(rownames(rr))&&all(item_names %in% rownames(rr)) &&
       !is.null(colnames(rr))&&all(item_names %in% colnames(rr))) rr <- rr[item_names,item_names,drop=FALSE]
    if(!all(dim(rr)==c(p,p))||any(!is.finite(rr))||
       min(eigen((rr+t(rr))/2,symmetric=TRUE,only.values=TRUE)$values)<=1e-8)
      return(c(feasible=0,recovery=0,accuracy=0))
    rr
  }
  fit <- tryCatch(suppressWarnings(psych::fa(R,nfactors=f,n.obs=nrow(dat),fm='minres',rotate=if(f==1)'none' else 'oblimin')),error=function(e)NULL)
  if(is.null(fit)||is.null(fit$loadings))return(c(feasible=0,recovery=0,accuracy=0))
  L <- as.matrix(unclass(fit$loadings))
  if(nrow(L)!=p||ncol(L)!=f||any(!is.finite(L)))return(c(feasible=0,recovery=0,accuracy=0))
  uniq <- as.numeric(fit$uniquenesses)
  if(length(uniq)!=p||any(!is.finite(uniq))||any(uniq<=0))return(c(feasible=0,recovery=0,accuracy=0))
  if(f>1){phi <- as.matrix(fit$Phi);if(!all(dim(phi)==c(f,f))||any(!is.finite(phi))||min(eigen((phi+t(phi))/2,symmetric=TRUE,only.values=TRUE)$values)<=1e-8)return(c(feasible=0,recovery=0,accuracy=0))}
  congr <- tryCatch(as.matrix(psych::factor.congruence(Lambda,L)),error=function(e)NULL)
  if(is.null(congr)||!all(dim(congr)==c(f,f))||any(!is.finite(congr)))return(c(feasible=1,recovery=0,accuracy=0))
  score <- assignment_score(abs(congr))
  c(feasible=1,recovery=as.numeric(score>=0.95),accuracy=as.numeric(score>=0.95))
}
one_cfa <- function(dat) {
  fit <- tryCatch(suppressWarnings(lavaan::cfa(model,data=dat,
    estimator=if(length(cat_names))'WLSMV' else 'ML',
    ordered=if(length(cat_names))cat_names else NULL,
    std.lv=TRUE,auto.fix.first=FALSE)),error=function(e)NULL)
  if(is.null(fit))return(c(feasible=0,recovery=0,accuracy=0))
  converged <- tryCatch(isTRUE(lavaan::lavInspect(fit,'converged')),error=function(e)FALSE)
  if(!converged)return(c(feasible=0,recovery=0,accuracy=0))
  admissible <- tryCatch(isTRUE(suppressWarnings(lavaan::lavInspect(fit,'post.check'))),error=function(e)FALSE)
  if(!admissible)return(c(feasible=0,recovery=0,accuracy=0))
  pe <- tryCatch(lavaan::parameterEstimates(fit,standardized=TRUE),error=function(e)NULL)
  if(is.null(pe))return(c(feasible=0,recovery=0,accuracy=0))
  L <- pe[pe$op=='=~',c('lhs','rhs','std.all')]
  if(nrow(L)!=p||any(!is.finite(L$std.all)))return(c(feasible=0,recovery=0,accuracy=0))
  target <- vapply(seq_len(nrow(L)),function(i) if(L$lhs[i]==factor_names[assignment[match(L$rhs[i],item_names)]])lambda else NA_real_,numeric(1))
  if(any(!is.finite(target)))return(c(feasible=0,recovery=0,accuracy=0))
  err <- abs(L$std.all-target)
  # Joint, prespecified accuracy criterion for the whole model.
  accurate <- mean(err)<=0.10 && max(err)<=0.20
  c(feasible=1,recovery=as.numeric(accurate),accuracy=as.numeric(accurate))
}
# Conditional continuous-model planning thresholds: feasibility >=.90 (lower)
# and joint feasibility+accuracy >=.90 plus feasibility >=.95 (recommended).
# No claim of formal hypothesis-test power, identification guarantee or universal sufficiency.
run_stage <- function(stage){
  rows<-vector('list',length(ns))
  for(i in seq_along(ns)){
    n<-ns[i]
    # No errors silently treated as successes. Every replication counts in denominator.
    flags <- replicate(reps,{
      dat <- generate(n)
      tryCatch(if(stage=='EFA')one_efa(dat) else one_cfa(dat),error=function(e)c(feasible=0,recovery=0,accuracy=0))
    })
    feasible <- sum(flags['feasible',]==1)
    accurate <- sum(flags['accuracy',]==1 & flags['feasible',]==1)
    recovery <- sum(flags['recovery',]==1 & flags['feasible',]==1)
    rate <- feasible/reps; joint <- accurate/reps
    rows[[i]]<-list(n=as.integer(n),attempts=reps,feasible=as.integer(feasible),joint_success=as.integer(accurate),
      feasibility_rate=rate,joint_success_rate=joint,recovery_rate=recovery/reps,
      feasibility_mcse=sqrt(rate*(1-rate)/reps),joint_mcse=sqrt(joint*(1-joint)/reps))
  }
  mini <- which(vapply(rows,function(x)x$feasibility_rate>=0.90,logical(1)))
  rec <- which(vapply(rows,function(x)x$feasibility_rate>=0.95&&x$joint_success_rate>=0.90,logical(1)))
  list(stage=stage,minimum=if(length(mini))rows[[mini[1]]]$n else NULL,
       recommended=if(length(rec))rows[[rec[1]]]$n else NULL,
       results=rows)
}
stages <- if(mode=='efa')'EFA' else if(mode=='cfa')'CFA' else c('EFA','CFA')
outputs <- lapply(stages,run_stage)
complete_min <- all(vapply(outputs,function(x)!is.null(x$minimum),logical(1)))
complete_rec <- all(vapply(outputs,function(x)!is.null(x$recommended),logical(1)))
result <- list(schema='qval-advanced-sample-size-v1',method='Monte Carlo model-conditional sample-size planning',
  status='completed',analysis=mode,items=p,factors=f,items_per_factor=as.integer(items_per_factor),
  item_type=item_type,loading=lambda,factor_correlation=rho,replications=reps,seed=seed,
  tested_n=ns,stages=outputs,
  total_minimum=if(complete_min)sum(vapply(outputs,function(x)x$minimum,numeric(1))) else NULL,
  total_recommended=if(complete_rec)sum(vapply(outputs,function(x)x$recommended,numeric(1))) else NULL,
  assumptions=c('Gaussian latent response population with equal positive primary loadings and uncorrelated item errors',
    if(item_type=='continuous')'Continuous Gaussian observed responses; EFA Pearson correlations; CFA ML' else
    if(item_type=='ordinal')'Ordinal: five balanced categories; psych polychoric EFA; lavaan WLSMV CFA' else
    if(item_type=='binary')'Binary: two balanced categories; psych tetrachoric EFA; lavaan WLSMV CFA' else
      'Mixed: approximately equal continuous, ordinal (five-category) and binary items; psych mixedCor EFA; lavaan WLSMV CFA',
    'Equal correlations for all factor pairs; no cross-loadings or misspecification',
    'EFA: psych minres with oblimin (none for one factor); congruence >=0.95',
    'CFA: lavaan ML for continuous; WLSMV for categorical or mixed items; mean absolute standardized-loading error <=0.10 and maximum <=0.20',
    'Minimum: >=90% numerically feasible admissible solutions across all replications',
    'Recommended: >=95% feasible and >=90% joint feasible plus accurate solutions across all replications',
    'Finds first qualifying tested N; no extrapolation, no universal minimum, no formal power calculation',
    'Monte Carlo standard errors provided; no hard confidence-bound guarantee on success rates',
    'Balanced categorical probabilities are illustrative; strongly skewed or sparse categories not covered'),
  provenance=list(R=R.version.string,psych=as.character(packageVersion('psych')),
    lavaan=as.character(packageVersion('lavaan')),jsonlite=as.character(packageVersion('jsonlite'))))
writeLines(jsonlite::toJSON(result,auto_unbox=TRUE,pretty=TRUE,null='null',digits=8),result_file,useBytes=TRUE)
