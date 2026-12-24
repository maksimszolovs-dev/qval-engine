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


# QVal dev.343 Advanced sample size calculator: model-conditional Monte Carlo planning
# for continuous/categorical/mixed EFA/CFA (first version dev.312).
# Uses psych::fa(), psych::factor.congruence(), lavaan::lavCor() and lavaan::cfa()/lavInspect().
# This is NOT analytical power analysis; estimates are conditional on the model assumptions.
#
# dev.343 changes (Maksim, 2026-12-20):
#   * Speed: simulations run in parallel worker processes that exchange files (no
#     network port; the same pool as the CFA bootstraps, qval_cfa_precision_v292.R).
#     Every simulated dataset has its own seed (stage, N, replicate), so results do not
#     depend on the number of workers. Polychoric/mixed correlations for EFA via
#     lavaan::lavCor (about 5x faster than psych::mixedCor). CFA fits skip standard
#     errors and the test statistic (not used here).
#   * Early stop: at each N the run stops as soon as the pass/fail decision is certain
#     (curtailment; the decision is the same as with all simulations). Larger N are
#     not simulated once the recommended criterion is met.
#   * Precision: after the coarse grid, bisection between the last failing and the
#     first passing N down to a step of 10; then a logistic curve of each success
#     rate on log(N) is fitted to the points in that interval. The reported N is the
#     point where the curve reaches the criterion, rounded up to 10, with a 95% CI
#     from 1,000 parametric draws of the curve coefficients.
#   * Minimum criterion: >=90% feasible AND >=80% feasible + accurate (before: feasibility
#     only, which was met at N = 80 even when EFA recovered the structure in <20% of runs).
#   * Progress file and cancel file (paths from the request).
suppressPackageStartupMessages({library(jsonlite); library(psych); library(lavaan)})
args <- commandArgs(trailingOnly=TRUE)
arg <- function(prefix) { v <- grep(paste0('^--',prefix,'='),args,value=TRUE); if(!length(v)) stop('Missing --',prefix); sub(paste0('^--',prefix,'='),'',v[[1]]) }
self_path <- normalizePath(sub('^--file=','',grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)[1]))
source(file.path(dirname(self_path),'qval_cfa_precision_v292.R'),local=.GlobalEnv)
request <- jsonlite::fromJSON(arg('request'),simplifyVector=TRUE)
result_file <- arg('result')
progress_file <- if(is.character(request$progress_file)&&length(request$progress_file)==1L) request$progress_file else ''
cancel_file <- if(is.character(request$cancel_file)&&length(request$cancel_file)==1L) request$cancel_file else ''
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
seed <- 2026L  # base seed; each simulated dataset uses its own seed derived from (stage, N, replicate)
items_per_factor <- rep(p%/%f,f);if(p%%f>0)items_per_factor[seq_len(p%%f)]<-items_per_factor[seq_len(p%%f)]+1
assignment <- rep(seq_len(f),items_per_factor)
Lambda <- matrix(0,p,f); for(i in seq_len(p))Lambda[i,assignment[i]]<-lambda
Phi <- matrix(rho,f,f);diag(Phi)<-1
Sig <- Lambda%*%Phi%*%t(Lambda)+diag(1-lambda^2,p)
if(any(eigen(Sig,symmetric=TRUE,only.values=TRUE)$values<=0))stop('Population covariance matrix not positive definite.')
item_names <- paste0('I',seq_len(p)); factor_names <- paste0('F',seq_len(f))
item_kinds <- if(item_type=='mixed')rep(c('continuous','ordinal','binary'),length.out=p) else rep(item_type,p)

# Planning criteria (fixed by QVal; not universal standards)
CRIT <- list(minimum=c(feasible=0.90,joint=0.80), recommended=c(feasible=0.95,joint=0.90))
GRID <- c(80L,120L,180L,260L,380L,550L,800L,1200L,2000L)
STEP <- 10L

job_base <- list(item_type=item_type,p=p,f=f,lambda=lambda,Lambda=Lambda,root=chol(Phi),
  item_names=item_names,factor_names=factor_names,assignment=assignment,
  model=paste(vapply(seq_len(f),function(j) paste0('F',j,' =~ ',paste(item_names[assignment==j],collapse=' + ')),character(1)),collapse='\n'),
  ord_names=item_names[item_kinds=='ordinal'],bin_names=item_names[item_kinds=='binary'],
  cat_names=item_names[item_kinds %in% c('ordinal','binary')],ordinal_cuts=qnorm((1:4)/5),seed=seed)

# ---- functions run in the worker processes (prefix qv343_) -----------------
qv343_seed <- function(stage_id,n,b,base) as.integer((base*1000003 + stage_id*7919*1000 + n*104729 + b*15485863) %% 2147483647)
qv343_generate <- function(n,job) {
  p<-job$p; f<-job$f
  Z <- matrix(rnorm(n*f),n,f)%*%job$root
  X <- Z%*%t(job$Lambda)+matrix(rnorm(n*p),n,p)*sqrt(1-job$lambda^2)
  colnames(X)<-job$item_names
  dat <- as.data.frame(X)
  for(nm in job$ord_names) dat[[nm]] <- as.integer(cut(dat[[nm]],breaks=c(-Inf,job$ordinal_cuts,Inf),labels=FALSE))
  for(nm in job$bin_names) dat[[nm]] <- as.integer(dat[[nm]]>0)
  dat
}
# Exact factor matching (max total absolute Tucker congruence), DP over subsets (f <= 10).
qv343_assignment_score <- function(C) {
  k <- nrow(C); memo <- new.env(parent=emptyenv())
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
qv343_efa <- function(dat,job) {
  p<-job$p; f<-job$f; none <- c(feasible=0,correct=0)
  R <- if(job$item_type=='continuous') stats::cor(dat) else {
    rr <- tryCatch(suppressWarnings(lavaan::lavCor(dat,ordered=job$cat_names,output='cor')),error=function(e)NULL)
    if(is.null(rr))return(none)
    rr <- unclass(as.matrix(rr)); dimnames(rr) <- list(job$item_names,job$item_names); rr
  }
  if(!all(dim(R)==c(p,p))||any(!is.finite(R))||
     min(eigen((R+t(R))/2,symmetric=TRUE,only.values=TRUE)$values)<=1e-8) return(none)
  fit <- tryCatch(suppressWarnings(psych::fa(R,nfactors=f,n.obs=nrow(dat),fm='minres',rotate=if(f==1)'none' else 'oblimin')),error=function(e)NULL)
  if(is.null(fit)||is.null(fit$loadings))return(none)
  L <- as.matrix(unclass(fit$loadings))
  if(nrow(L)!=p||ncol(L)!=f||any(!is.finite(L)))return(none)
  uniq <- as.numeric(fit$uniquenesses)
  if(length(uniq)!=p||any(!is.finite(uniq))||any(uniq<=0))return(none)
  if(f>1){phi <- as.matrix(fit$Phi);if(!all(dim(phi)==c(f,f))||any(!is.finite(phi))||min(eigen((phi+t(phi))/2,symmetric=TRUE,only.values=TRUE)$values)<=1e-8)return(none)}
  congr <- tryCatch(as.matrix(psych::factor.congruence(job$Lambda,L)),error=function(e)NULL)
  if(is.null(congr)||!all(dim(congr)==c(f,f))||any(!is.finite(congr)))return(c(feasible=1,correct=0))
  c(feasible=1,correct=as.numeric(qv343_assignment_score(abs(congr))>=0.95))
}
qv343_cfa <- function(dat,job) {
  none <- c(feasible=0,correct=0); cat_names <- job$cat_names
  # se/test 'none': only point estimates and admissibility are used here.
  fit <- tryCatch(suppressWarnings(lavaan::cfa(job$model,data=dat,
    estimator=if(length(cat_names))'WLSMV' else 'ML',
    ordered=if(length(cat_names))cat_names else NULL,
    std.lv=TRUE,auto.fix.first=FALSE,se='none',test='none')),error=function(e)NULL)
  if(is.null(fit))return(none)
  if(!tryCatch(isTRUE(lavaan::lavInspect(fit,'converged')),error=function(e)FALSE))return(none)
  if(!tryCatch(isTRUE(suppressWarnings(lavaan::lavInspect(fit,'post.check'))),error=function(e)FALSE))return(none)
  std <- tryCatch(lavaan::lavInspect(fit,'std')$lambda,error=function(e)NULL)
  if(is.null(std))return(none)
  std <- as.matrix(std)[job$item_names,job$factor_names,drop=FALSE]
  est <- std[cbind(seq_len(job$p),job$assignment)]
  if(length(est)!=job$p||any(!is.finite(est)))return(none)
  err <- abs(est-job$lambda)
  c(feasible=1,correct=as.numeric(mean(err)<=0.10 && max(err)<=0.20))
}
qv343_rep <- function(b,job) {
  set.seed(qv343_seed(job$stage_id,job$n,b,job$seed))
  dat <- qv343_generate(job$n,job)
  tryCatch(if(job$stage=='EFA') qv343_efa(dat,job) else qv343_cfa(dat,job),
           error=function(e) c(feasible=0,correct=0))
}

# ---- main process ---------------------------------------------------------
write_progress <- function(msg) if(nzchar(progress_file))
  try(jsonlite::write_json(list(stage='simulation',message=msg),progress_file,auto_unbox=TRUE),silent=TRUE)
check_cancel <- function() if(nzchar(cancel_file) && file.exists(cancel_file)) {
  try(qv333_stop_pool(),silent=TRUE)
  writeLines(jsonlite::toJSON(list(schema='qval-advanced-sample-size-v2',status='cancelled'),auto_unbox=TRUE),result_file,useBytes=TRUE)
  quit(save='no',status=0)
}
need_count <- function(t) as.integer(ceiling(t*reps-1e-9))
# decision for one criterion: TRUE pass, FALSE fail, NA not yet certain
decide <- function(row,crit) {
  t <- CRIT[[crit]]; nf <- need_count(t['feasible']); nj <- need_count(t['joint']); rem <- reps-row$k
  if(row$F>=nf && row$J>=nj) return(TRUE)
  if(row$F+rem<nf || row$J+rem<nj) return(FALSE)
  NA
}
evaluate <- function(st, n, crits, origin) {
  key <- as.character(n)
  row <- st$rows[[key]]
  if(is.null(row)) row <- list(n=as.integer(n),k=0L,F=0L,J=0L,origin=origin)
  job <- c(job_base,list(stage=st$stage,stage_id=st$stage_id,n=as.integer(n)))
  block <- 50L  # fixed, so early stopping (and every number) is the same for any number of workers
  repeat {
    if(row$k>=reps || all(!is.na(vapply(crits,function(cr)decide(row,cr),logical(1))))) break
    check_cancel()
    idx <- seq.int(row$k+1L,min(reps,row$k+block))
    write_progress(paste0(st$stage,': N = ',format(n,big.mark=','),', simulation ',row$k,' of ',reps,
      if(st$step_label!='') paste0(' (',st$step_label,')') else '','.'))
    out <- qv332_boot_map(length(idx),'qv343_rep_offset',list(job=job,offset=row$k),'sample size')
    m <- do.call(rbind,out)
    row$F <- row$F+as.integer(sum(m[,'feasible']==1)); row$J <- row$J+as.integer(sum(m[,'feasible']==1 & m[,'correct']==1))
    row$k <- max(idx)
  }
  st$rows[[key]] <- row
  st
}
# the pool calls fun(b, job) with b = 1..length; shift to the replicate number
qv343_rep_offset <- function(b,job) qv343_rep(job$offset+b,job$job)
# keep the pool's own progress lines quiet (we write ours)
qv332_progress <- function(label,done,total) invisible(NULL)

passes <- function(row,crit) { d <- decide(row,crit); if(is.na(d)) NA else d }
bisect <- function(st, crit, lo, hi) {
  # lo: largest tested N that fails (or NA), hi: smallest tested N that passes
  if(is.na(lo)) return(list(st=st,lo=lo,hi=hi))
  steps <- 0L
  while(hi-lo>STEP) {
    mid <- as.integer(round((lo+(hi-lo)/2)/STEP)*STEP)
    if(mid<=lo) mid <- lo+STEP
    if(mid>=hi) mid <- hi-STEP
    steps <- steps+1L; st$step_label <- paste0('refining ',crit,' N, step ',steps)
    st <- evaluate(st,mid,crit,'refine')
    if(isTRUE(passes(st$rows[[as.character(mid)]],crit))) hi <- mid else lo <- mid
  }
  st$step_label <- ''
  list(st=st,lo=lo,hi=hi)
}
# logistic curve of a rate on log(N) over the rows in [L, H]; returns N where it reaches t, plus draws
curve_n <- function(rows, comp, t, L, H, ndraw=1000L) {
  d <- do.call(rbind,lapply(rows,function(r) data.frame(n=r$n,k=r$k,s=if(comp=='feasible') r$F else r$J)))
  d <- d[d$n>=L & d$n<=H & d$k>0,,drop=FALSE]
  if(nrow(d)<2) return(NULL)
  if(all(d$s/d$k>=t)) return(list(binding=FALSE))
  fit <- tryCatch(suppressWarnings(glm(cbind(s,k-s)~log(n),family=binomial,data=d)),error=function(e)NULL)
  if(is.null(fit)||!isTRUE(fit$converged)) return(NULL)
  b <- coef(fit); V <- vcov(fit)
  if(any(!is.finite(b))||any(!is.finite(V))||b[2]<=0) return(NULL)
  est <- exp((qlogis(t)-b[1])/b[2])
  U <- tryCatch(chol(V),error=function(e)NULL); if(is.null(U)) return(NULL)
  set.seed(seed+7L)
  B <- matrix(rnorm(2*ndraw),ndraw,2)%*%U; B[,1]<-B[,1]+b[1]; B[,2]<-B[,2]+b[2]
  draws <- ifelse(B[,2]>0, exp((qlogis(t)-B[,1])/B[,2]), H)
  list(binding=TRUE,est=unname(est),draws=pmin(pmax(draws,L),H))
}
round_up <- function(x) as.integer(ceiling(x/STEP-1e-9)*STEP)
summarise_crit <- function(st, crit, lo_coarse, hi_coarse, hi_bisect) {
  if(is.na(hi_coarse)) return(list(value=NULL,ci=NULL,basis='not_reached',first_tested=NULL,draws=NULL))
  if(is.na(lo_coarse)) return(list(value=hi_coarse,ci=NULL,basis='lowest_tested',first_tested=hi_coarse,draws=rep(hi_coarse,1000L)))
  t <- CRIT[[crit]]
  # curve window: from the last failing grid N to the next tested grid N above the first passing one
  # (so the CI is not cut at the first passing N)
  tested <- sort(as.integer(names(st$rows)))
  above <- tested[tested>hi_coarse & tested %in% GRID]
  H <- if(length(above)) above[1] else hi_coarse
  parts <- lapply(c('feasible','joint'),function(comp) curve_n(st$rows,comp,t[[comp]],lo_coarse,H))
  if(any(vapply(parts,is.null,logical(1))))
    return(list(value=hi_bisect,ci=NULL,basis='tested',first_tested=hi_bisect,draws=rep(hi_bisect,1000L)))
  bind <- Filter(function(x)isTRUE(x$binding),parts)
  if(!length(bind)) return(list(value=hi_bisect,ci=NULL,basis='tested',first_tested=hi_bisect,draws=rep(hi_bisect,1000L)))
  est <- max(vapply(bind,function(x)x$est,numeric(1)))
  draws <- do.call(pmax,lapply(bind,function(x)x$draws))
  est <- min(max(est,lo_coarse),H)
  ci <- stats::quantile(draws,c(.025,.975),names=FALSE)
  list(value=round_up(est),ci=c(as.integer(floor(ci[1]/STEP)*STEP),round_up(ci[2])),basis='smoothed',first_tested=hi_bisect,draws=draws)
}
run_stage <- function(stage, stage_id) {
  st <- new.env(); st$stage <- stage; st$stage_id <- stage_id; st$rows <- list(); st$step_label <- ''
  st <- as.list(st)
  first <- c(minimum=NA_integer_,recommended=NA_integer_); prev <- c(minimum=NA_integer_,recommended=NA_integer_)
  last_n <- NA_integer_
  for(n in GRID) {
    crits <- names(first)[is.na(first)]
    st <- evaluate(st,n,crits,'grid')
    for(cr in crits) {
      if(isTRUE(passes(st$rows[[as.character(n)]],cr))) first[cr] <- n else prev[cr] <- n
    }
    if(!is.na(first['recommended'])) break
  }
  if(!is.na(first['recommended']) && is.na(first['minimum'])) first['minimum'] <- first['recommended']
  out <- list()
  hi_b <- c(minimum=NA_integer_,recommended=NA_integer_)
  for(cr in c('minimum','recommended')) {
    if(is.na(first[cr])) next
    bs <- bisect(st,cr,prev[cr],first[cr]); st <- bs$st; hi_b[cr] <- bs$hi
  }
  for(cr in c('minimum','recommended')) out[[cr]] <- summarise_crit(st,cr,prev[cr],first[cr],hi_b[cr])
  # minimum can never be above recommended
  if(!is.null(out$minimum$value)&&!is.null(out$recommended$value)&&out$minimum$value>out$recommended$value) {
    out$minimum$value <- out$recommended$value
    if(!is.null(out$minimum$ci)) out$minimum$ci <- pmin(out$minimum$ci,out$recommended$ci)
  }
  ns <- sort(as.integer(names(st$rows)))
  rows <- lapply(ns,function(n){ r <- st$rows[[as.character(n)]]
    fr <- r$F/r$k; jr <- r$J/r$k
    list(n=r$n,attempts=r$k,planned=reps,stopped_early=r$k<reps,origin=r$origin,feasible=r$F,joint_success=r$J,
      feasibility_rate=fr,joint_success_rate=jr,feasibility_mcse=sqrt(fr*(1-fr)/r$k),joint_mcse=sqrt(jr*(1-jr)/r$k),
      meets_minimum=passes(r,'minimum'),meets_recommended=passes(r,'recommended'))})
  list(stage=stage,minimum=out$minimum$value,recommended=out$recommended$value,
    minimum_ci=out$minimum$ci,recommended_ci=out$recommended$ci,
    minimum_basis=out$minimum$basis,recommended_basis=out$recommended$basis,
    minimum_first_tested=out$minimum$first_tested,recommended_first_tested=out$recommended$first_tested,
    results=rows,.draws=list(minimum=out$minimum$draws,recommended=out$recommended$draws))
}
t0 <- Sys.time()
stages <- if(mode=='efa')'EFA' else if(mode=='cfa')'CFA' else c('EFA','CFA')
outputs <- lapply(seq_along(stages),function(i) run_stage(stages[i],i))
try(qv333_stop_pool(),silent=TRUE)
total <- function(crit) {
  vals <- lapply(outputs,function(x)x[[crit]])
  if(any(vapply(vals,is.null,logical(1)))) return(list(value=NULL,ci=NULL))
  v <- sum(unlist(vals))
  if(all(vapply(outputs,function(x)is.null(x[[paste0(crit,'_ci')]]),logical(1)))) return(list(value=v,ci=NULL))
  d <- Reduce(`+`,lapply(outputs,function(x)x$.draws[[crit]]))
  q <- stats::quantile(d,c(.025,.975),names=FALSE)
  list(value=as.integer(v),ci=c(as.integer(floor(q[1]/STEP)*STEP),round_up(q[2])))
}
tm <- total('minimum'); tr <- total('recommended')
outputs <- lapply(outputs,function(x){x$.draws<-NULL;x})
models <- sum(vapply(outputs,function(x)sum(vapply(x$results,function(r)r$attempts,numeric(1))),numeric(1)))
result <- list(schema='qval-advanced-sample-size-v2',method='Monte Carlo model-conditional sample-size planning',
  status='completed',analysis=mode,items=p,factors=f,items_per_factor=as.integer(items_per_factor),
  item_type=item_type,loading=lambda,factor_correlation=rho,replications=reps,seed=seed,
  tested_n=GRID,step=STEP,stages=outputs,
  total_minimum=tm$value,total_minimum_ci=tm$ci,total_recommended=tr$value,total_recommended_ci=tr$ci,
  models_fitted=as.integer(models),workers=qv332_worker_count(),
  elapsed_seconds=round(as.numeric(difftime(Sys.time(),t0,units='secs'))),
  assumptions=c('Gaussian latent response population with equal positive primary loadings and uncorrelated item errors',
    if(item_type=='continuous')'Continuous Gaussian observed responses; EFA Pearson correlations; CFA ML' else
    if(item_type=='ordinal')'Ordinal: five balanced categories; polychoric correlations (lavaan) for EFA; lavaan WLSMV CFA' else
    if(item_type=='binary')'Binary: two balanced categories; tetrachoric correlations (lavaan) for EFA; lavaan WLSMV CFA' else
      'Mixed: about equal numbers of continuous, ordinal (five-category) and binary items; mixed correlations (lavaan) for EFA; lavaan WLSMV CFA',
    'Equal correlations for all factor pairs; no cross-loadings or misspecification',
    'EFA: psych minres with oblimin (none for one factor); correct if Tucker congruence >= 0.95 after matching factors',
    'CFA: lavaan ML for continuous; WLSMV for categorical or mixed items; correct if mean absolute standardized-loading error <= 0.10 and maximum <= 0.20',
    'Minimum: >= 90% feasible (converged, admissible) and >= 80% feasible and correct solutions',
    'Recommended: >= 95% feasible and >= 90% feasible and correct solutions',
    'Sample sizes tested first: 80, 120, 180, 260, 380, 550, 800, 1,200 and 2,000; then halving the interval down to steps of 10',
    'Reported N: where a logistic curve of each success rate on log(N), fitted in that interval, reaches the criterion; rounded up to 10; 95% CI from 1,000 draws of the curve coefficients, limited to the tested interval',
    'At each N the simulations stop early once the pass/fail decision is certain',
    'No extrapolation outside the tested range; not a formal power calculation',
    'Balanced categorical probabilities are illustrative; strongly skewed or sparse categories not covered'),
  provenance=list(R=R.version.string,psych=as.character(packageVersion('psych')),
    lavaan=as.character(packageVersion('lavaan')),jsonlite=as.character(packageVersion('jsonlite'))))
writeLines(jsonlite::toJSON(result,auto_unbox=TRUE,pretty=TRUE,null='null',na='null',digits=8),result_file,useBytes=TRUE)
