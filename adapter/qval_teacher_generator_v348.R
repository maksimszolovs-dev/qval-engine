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

# QVal dev.348 Learning Lab "Make your own data" (Teacher mode): synthetic data generator.
#
# Model (latent response): x* = Lambda eta + e, Var(x*) = 1, Var(eta) = 1 with correlations Phi,
# e ~ N(0, Theta); theta_i = 1 - lambda_i' Phi lambda_i; chosen item pairs get a residual
# covariance (correlated errors). x* becomes the observed answer by thresholds (ordinal 5 or
# 7 levels, binary) or a 0-100 score (continuous).
#
# Correlated errors are set by a target modification index (MI): QVal finds the residual
# correlation whose expected MI (ML on the population covariance, N = n) equals the target x
# a margin, corrected for the information lost by categories. The generated file is then
# checked with the same methods as Guided (correlations from qv_efa_shared_cor, SMC-reduced
# parallel analysis from qv_efa_shared_parallel, EFA minres/oblimin, CFA WLSMV pairwise for
# categorical items or MLR FIML for continuous items via qv_cfa_shared_fit, on the whole
# file). If a planned feature is not visible and the seed was not fixed by the user, the next
# seeds are tried (at most 10) and the seed that shows the most planned features is kept.
#
# Operations: "plan" (fast checks that need R: correlated-error reachability, Theta positive
# definite) and "generate" (data + quality check + xlsx).
suppressPackageStartupMessages({library(jsonlite); library(psych); library(lavaan)})
args <- commandArgs(trailingOnly=TRUE)
arg <- function(prefix) { v <- grep(paste0('^--',prefix,'='),args,value=TRUE); if(!length(v)) stop('Missing --',prefix); sub(paste0('^--',prefix,'='),'',v[[1]]) }
self_path <- normalizePath(sub('^--file=','',grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)[1]))
shared <- file.path(dirname(self_path),'..','canonical','qval-program-v1.14.1','_SYSTEM_DO_NOT_EDIT','R')
for (f in c('00_efa_correlation_shared.R','00_efa_parallel_shared.R','00_cfa_shared.R')) source(file.path(shared,f),local=.GlobalEnv)
rq <- jsonlite::fromJSON(arg('request'),simplifyVector=FALSE)
result_file <- arg('result')
`%||%` <- function(a,b) if(is.null(a)) b else a
progress_file <- as.character(rq$progress_file %||% '')
cancel_file <- as.character(rq$cancel_file %||% '')
progress <- function(msg) if(nzchar(progress_file)) try(writeLines(jsonlite::toJSON(list(message=msg),auto_unbox=TRUE),progress_file),silent=TRUE)
cancelled <- function() nzchar(cancel_file) && file.exists(cancel_file)
num <- function(x,lo,hi,name){x<-suppressWarnings(as.numeric(x));if(length(x)!=1||!is.finite(x)||x<lo||x>hi)stop('Invalid ',name,call.=FALSE);x}
int <- function(x,lo,hi,name){x<-num(x,lo,hi,name);if(x!=floor(x))stop('Invalid ',name,call.=FALSE);as.integer(x)}

# ---------------------------------------------------------------- settings -> true model
TYPES <- c('ordinal5','ordinal7','binary','continuous')
EFF <- c(ordinal5=0.80, ordinal7=0.88, binary=0.55, continuous=1.00) # information kept vs continuous
MI_MARGIN <- 1.50
build_model <- function(rq) {
  fs <- rq$factors; m <- length(fs); if(m<1||m>6) stop('Choose 1 to 6 factors.',call.=FALSE)
  items <- list(); fid <- character()
  for(f in seq_len(m)) {
    k <- int(fs[[f]]$n_items,3,10,'items per factor')
    tp <- as.character(fs[[f]]$type %||% 'ordinal5'); if(!tp %in% TYPES) stop('Unknown answer type.',call.=FALSE)
    ds <- as.character(fs[[f]]$dist %||% 'symmetric'); if(!ds %in% c('symmetric','floor','ceiling')) stop('Unknown distribution.',call.=FALSE)
    if(tp=='continuous') ds <- 'symmetric'
    dk <- if(ds=='symmetric') 0L else int(fs[[f]]$dist_items %||% k,0,k,'skewed items')
    for(i in seq_len(k)) items[[length(items)+1]] <- list(id=sprintf('F%d_%d',f,i),f=f,i=i,type=tp,dist=if(i<=dk) ds else 'symmetric')
    fid <- c(fid,sprintf('F%d',f))
  }
  p <- length(items); ids <- vapply(items,`[[`,'',  'id')
  key <- function(f,i) { id <- sprintf('F%d_%d',int(f,1,m,'factor'),int(i,1,10,'item')); if(!id %in% ids) stop('Unknown item ',id,call.=FALSE); id }
  L <- matrix(0,p,m,dimnames=list(ids,fid)); base <- matrix(0,p,m,dimnames=list(ids,fid))
  for(f in seq_len(m)) { lam <- num(fs[[f]]$loading,0.30,0.95,'loading'); base[grep(sprintf('^F%d_',f),ids),f] <- lam }
  weak <- list(); for(w in rq$weak %||% list()) weak[[length(weak)+1]] <- list(id=key(w$factor,w$idx),loading=num(w$loading,0.05,0.40,'weak loading'))
  cross <- list(); for(cl in rq$cross %||% list()) { id <- key(cl$factor,cl$idx); to <- int(cl$to,1,m,'cross factor'); if(to==as.integer(cl$factor)) stop('A cross-loading must go to another factor.',call.=FALSE); cross[[length(cross)+1]] <- list(id=id,to=to,loading=num(cl$loading,0.15,0.60,'cross-loading')) }
  Phi <- diag(m); if(m>1){ r0 <- num(rq$phi_base %||% 0.30,-0.50,0.80,'factor correlation'); Phi[] <- r0; diag(Phi) <- 1 }
  dimnames(Phi) <- list(fid,fid)
  for(h in rq$phi_high %||% list()) { a <- int(h$a,1,m,'factor'); b <- int(h$b,1,m,'factor'); if(a==b) stop('Choose two different factors.',call.=FALSE); Phi[a,b] <- Phi[b,a] <- num(h$r,0.50,0.98,'high factor correlation') }
  resid <- list(); for(pr in rq$residual %||% list()) { a <- key(pr$a$factor,pr$a$idx); b <- key(pr$b$factor,pr$b$idx); if(a==b) stop('Choose two different items for a pair.',call.=FALSE); resid[[length(resid)+1]] <- list(a=a,b=b,mi=num(pr$mi,5,200,'MI target'),r=NA_real_) }
  rev <- unique(vapply(rq$reverse %||% list(),function(x) key(x$factor,x$idx),''))
  claimed <- setNames(sprintf('F%d',vapply(items,`[[`,0L,'f')),ids)
  mm <- rq$mismatch %||% list(kind='none'); kind <- as.character(mm$kind %||% 'none')
  if(kind=='misassign') for(x in mm$items %||% list()) claimed[key(x$factor,x$idx)] <- sprintf('F%d',int(x$claimed,1,m,'claimed factor'))
  if(kind=='split') { sf <- int(mm$factor,1,m,'split factor'); its <- grep(sprintf('^F%d_',sf),ids,value=TRUE); h <- ceiling(length(its)/2)
    claimed[its[seq_len(h)]] <- sprintf('F%da',sf); claimed[its[-seq_len(h)]] <- sprintf('F%db',sf) }
  n <- int(rq$n,100,2000,'sample size')
  ex <- parse_extras(rq$extras %||% list(),m,key)
  list(items=items,ids=ids,p=p,m=m,fid=fid,base=base,weak=weak,cross=cross,Phi=Phi,resid=resid,rev=rev,claimed=claimed,kind=kind,
       types=setNames(vapply(items,`[[`,'','type'),ids),n=n,ex=ex)
}
# Extra variables (step 12). Every effect is planned on the observed score of a factor
# (mean of its true items, reverse items scored back) and calibrated on a pilot sample.
parse_extras <- function(e,m,key) {
  on <- function(x) isTRUE(x$on)
  ex <- list(sex_age=isTRUE(e$sex_age %||% TRUE))
  if(on(e$dif)) { its <- unique(vapply(e$dif$items %||% list(),function(x) key(x$factor,x$idx),''))
    if(!length(its)||length(its)>3) stop('Choose 1 to 3 items with DIF.',call.=FALSE)
    ex$dif <- list(share=num(e$dif$share %||% 0.5,0.2,0.8,'group share'),items=its,size=num(e$dif$size %||% 0.03,0.02,0.10,'DIF size')) }
  if(on(e$known)) { g <- vapply(e$known$g %||% list(),function(x) num(x,-2.5,2.5,'group difference'),0)
    if(length(g)!=m) g <- c(g,rep(0,m))[seq_len(m)]
    if(all(g==0)) stop('Known groups: give a difference for at least one factor.',call.=FALSE)
    ex$known <- list(share=num(e$known$share %||% 0.5,0.2,0.8,'group share'),g=g) }
  if(on(e$criterion)) { kind <- as.character(e$criterion$kind %||% 'continuous'); if(!kind %in% c('continuous','diagnosis')) stop('Unknown criterion type.',call.=FALSE)
    ex$criterion <- list(kind=kind,factor=int(e$criterion$factor %||% 1,1,m,'criterion factor'),
      r=if(kind=='continuous') num(e$criterion$r %||% 0.5,-0.90,0.90,'criterion r') else NA_real_,
      auc=if(kind=='diagnosis') num(e$criterion$auc %||% 0.80,0.55,0.95,'AUC') else NA_real_,
      prevalence=num(e$criterion$prevalence %||% 0.3,0.1,0.5,'prevalence')) }
  if(on(e$construct)) ex$construct <- list(factor=int(e$construct$factor %||% 1,1,m,'construct factor'),r=num(e$construct$r %||% 0.5,-0.90,0.90,'construct r'))
  ex
}
# Loadings for one seed: main loading +-0.05 jitter (weak items +-0.02), then cross-loadings.
draw_lambda <- function(M) {
  L <- M$base; for(j in seq_len(M$p)) { f <- M$items[[j]]$f; L[j,f] <- min(0.95,max(0.30,L[j,f]+stats::runif(1,-0.05,0.05))) }
  for(w in M$weak) { f <- M$items[[match(w$id,M$ids)]]$f; L[w$id,f] <- max(0.02,w$loading+stats::runif(1,-0.02,0.02)) }
  for(cl in M$cross) L[cl$id,cl$to] <- cl$loading
  # jitter must not make an item impossible: keep at least 5% unique variance
  for(j in seq_len(M$p)) { f <- M$items[[j]]$f; for(it in 1:20) { if(common_var(L[j,,drop=FALSE],M$Phi)<=0.95) break; L[j,f] <- L[j,f]-0.01 } }
  L
}
base_lambda <- function(M) { L <- M$base; for(w in M$weak){f<-M$items[[match(w$id,M$ids)]]$f;L[w$id,f]<-w$loading}; for(cl in M$cross) L[cl$id,cl$to] <- cl$loading; L }
common_var <- function(L,Phi) diag(L %*% Phi %*% t(L))
# Expected MI (continuous ML) of a residual pair when the model omits it, for population covariance S and N = n.
lav_true_model <- function(M,L,claimed=NULL) {
  grp <- if(is.null(claimed)) lapply(seq_len(M$m),function(f) M$ids[L[,f]!=0]) else split(M$ids,claimed)
  nm <- if(is.null(claimed)) M$fid else names(grp)
  paste(sprintf('%s =~ %s',nm,vapply(grp,paste,'',collapse=' + ')),collapse='\n')
}
expected_mi <- function(M,L,Theta,a,b) {
  S <- L %*% M$Phi %*% t(L) + Theta; dimnames(S) <- list(M$ids,M$ids)
  fit <- tryCatch(suppressWarnings(lavaan::cfa(lav_true_model(M,L),sample.cov=S,sample.nobs=M$n,std.lv=TRUE,se='none',test='standard')),error=function(e) NULL)
  if(is.null(fit)) return(NA_real_)
  mi <- tryCatch(lavaan::modindices(fit,sort.=FALSE,standardized=FALSE),error=function(e) NULL); if(is.null(mi)) return(NA_real_)
  v <- mi$mi[mi$op=='~~' & ((mi$lhs==a & mi$rhs==b)|(mi$lhs==b & mi$rhs==a))]; if(length(v)) v[1] else NA_real_
}
theta_matrix <- function(M,L,rs) {
  th <- 1-common_var(L,M$Phi); Th <- diag(pmax(th,1e-6)); dimnames(Th) <- list(M$ids,M$ids)
  for(k in seq_along(M$resid)) { a <- M$resid[[k]]$a; b <- M$resid[[k]]$b; Th[a,b] <- Th[b,a] <- rs[k]*sqrt(max(th[a],0)*max(th[b],0)) }
  Th
}
# The analytic MI (continuous ML) overstates what WLSMV finds in categorized data. A pilot
# sample (N = 4000) with the analytic residual correlation measures the real MI; the residual
# correlation is then rescaled (MI grows about with r^2) and checked once more.
PILOT_N <- 4000L
pilot_mi <- function(M,L,rs,k) {
  Mp <- M; Mp$n <- PILOT_N; S <- simulate(Mp,L,rs,NULL,rate=0); D <- analysis_data(Mp,S)
  fit <- tryCatch(fit_cfa(M,lav_true_model(M,L),D),error=function(e) NULL); if(is.null(fit)) return(NA_real_)
  mi <- tryCatch(lavaan::modindices(fit,sort.=FALSE),error=function(e) NULL); if(is.null(mi)) return(NA_real_)
  pr <- M$resid[[k]]; v <- mi$mi[mi$op=='~~' & ((mi$lhs==pr$a&mi$rhs==pr$b)|(mi$lhs==pr$b&mi$rhs==pr$a))][1]
  max(0,v-1)*M$n/PILOT_N
}
calibrate_pairs <- function(M,L,pr) {
  rs <- pr$r
  for(k in seq_along(M$resid)) { if(!isTRUE(pr$info[[k]]$reachable) && rs[k]>=0.90) next
    need <- M$resid[[k]]$mi*MI_MARGIN
    for(it in 1:2) { z <- rs; z[-k] <- 0; v <- pilot_mi(M,L,z,k); if(!is.finite(v)||v<=0) break
      rs[k] <- min(0.90,rs[k]*sqrt(need/v)); if(abs(v-need)/need<0.15) break }
    pr$info[[k]]$residual_r <- round(rs[k],3); pr$info[[k]]$reachable <- rs[k]<0.90 }
  pr$r <- rs; pr
}
# Residual correlation for each pair (others at zero while it is searched), bisection on [0, 0.90].
solve_pairs <- function(M,L) {
  rs <- rep(0,length(M$resid)); info <- list()
  for(k in seq_along(M$resid)) {
    pr <- M$resid[[k]]; eff <- min(EFF[M$types[c(pr$a,pr$b)]]); need <- pr$mi*MI_MARGIN/eff
    f_at <- function(r){ z <- rep(0,length(rs)); z[k] <- r; expected_mi(M,L,theta_matrix(M,L,z),pr$a,pr$b) }
    top <- f_at(0.90); reach <- is.finite(top) && top>=need
    if(reach) { lo <- 0; hi <- 0.90; for(it in 1:14) { mid <- (lo+hi)/2; v <- f_at(mid); if(is.finite(v) && v>=need) hi <- mid else lo <- mid }; rs[k] <- hi }
    else rs[k] <- 0.90
    info[[k]] <- list(a=pr$a,b=pr$b,target=pr$mi,residual_r=round(rs[k],3),reachable=reach,
                      largest_mi=if(is.finite(top)) round(top*eff/MI_MARGIN,1) else NA)
  }
  list(r=rs,info=info)
}
structural_checks <- function(M,L,rs) {
  out <- list(); th <- 1-common_var(L,M$Phi)
  bad <- names(th)[th<=0.02]; if(length(bad)) out[[length(out)+1]] <- list(level='error',code='theta',items=as.list(bad))
  low <- names(th)[th>0.02 & th<0.10]; if(length(low)) out[[length(out)+1]] <- list(level='warning',code='theta_low',items=as.list(low))
  ev <- min(eigen(M$Phi,symmetric=TRUE,only.values=TRUE)$values); if(ev<=1e-6) out[[length(out)+1]] <- list(level='error',code='phi')
  if(!length(bad)) { ev2 <- min(eigen(theta_matrix(M,L,rs),symmetric=TRUE,only.values=TRUE)$values); if(ev2<=1e-6) out[[length(out)+1]] <- list(level='error',code='theta_pd') }
  out
}

# ---------------------------------------------------------------- data
PROPS <- list(ordinal5=list(symmetric=c(.10,.20,.40,.20,.10),floor=c(.40,.26,.17,.11,.06)),
              ordinal7=list(symmetric=c(.05,.10,.20,.30,.20,.10,.05),floor=c(.30,.22,.16,.12,.09,.07,.04)),
              binary=list(symmetric=c(.50,.50),floor=c(.78,.22)))
categorize <- function(z,type,dist) {
  if(type=='continuous') return(round(pmin(100,pmax(0,50+15*z)),1))
  pr <- PROPS[[type]][[if(dist=='ceiling') 'floor' else dist]]; if(dist=='ceiling') pr <- rev(pr)
  cuts <- stats::qnorm(cumsum(pr)[-length(pr)]); v <- findInterval(z,cuts)
  if(type=='binary') v else v+1L
}
scale_max <- function(type) switch(type,ordinal5=5,ordinal7=7,binary=1,continuous=100)
scale_min <- function(type) if(type %in% c('binary','continuous')) 0 else 1
simulate <- function(M,L,rs,seed,rate=NULL,X=NULL) {
  n <- M$n; ex <- M$ex; g_dif <- g_kg <- NULL
  if(!is.null(X) && !is.null(ex$dif)) g_dif <- as.integer(stats::runif(n)<ex$dif$share)
  if(!is.null(X) && !is.null(ex$known)) g_kg <- as.integer(stats::runif(n)<ex$known$share)
  eta <- matrix(stats::rnorm(n*M$m),n,M$m) %*% chol(M$Phi)
  if(!is.null(g_kg)) for(f in seq_len(M$m)) eta[,f] <- eta[,f]+X$kg_d[f]*(g_kg-ex$known$share)
  Th <- theta_matrix(M,L,rs)
  Z <- eta %*% t(L) + matrix(stats::rnorm(n*M$p),n,M$p) %*% chol(Th); colnames(Z) <- M$ids
  if(!is.null(g_dif)) for(id in ex$dif$items) Z[,id] <- Z[,id]+X$dif_delta[[id]]*g_dif
  D <- as.data.frame(lapply(seq_len(M$p),function(j) categorize(Z[,j],M$items[[j]]$type,M$items[[j]]$dist))); names(D) <- M$ids
  for(id in M$rev) { tp <- M$types[[id]]; D[[id]] <- scale_min(tp)+scale_max(tp)-D[[id]] }
  if(is.null(rate)) rate <- num(rq$missing$rate %||% 0,0,0.20,'missing rate'); miss <- matrix(FALSE,n,M$p)
  if(rate>0) { miss[] <- stats::runif(n*M$p)<rate; full <- rowSums(miss)==M$p; miss[full,1] <- FALSE }
  E <- NULL
  if(!is.null(X)) { E <- list()
    zf <- function(f) { v <- eta[,f]; (v-mean(v))/stats::sd(v) }
    if(!is.null(g_dif)) E$Sex <- ifelse(g_dif==1,'Male','Female') else if(isTRUE(ex$sex_age)) E$Sex <- ifelse(stats::runif(n)<0.5,'Male','Female')
    if(isTRUE(ex$sex_age)) E$Age <- as.integer(18+floor(stats::runif(n)*48))
    if(!is.null(g_kg)) E$Group <- ifelse(g_kg==1,'Group A','Group B')
    if(!is.null(ex$criterion)) { cr <- ex$criterion; rho <- X$crit_rho; lat <- rho*zf(cr$factor)+sqrt(1-rho^2)*stats::rnorm(n)
      if(cr$kind=='continuous') E$Criterion <- round(50+10*lat,1) else E$Diagnosis <- as.integer(lat>stats::qnorm(1-cr$prevalence)) }
    if(!is.null(ex$construct)) { rho <- X$cons_rho; E$Related_scale <- round(20+5*(rho*zf(ex$construct$factor)+sqrt(1-rho^2)*stats::rnorm(n)),1)
      E$Height_cm <- as.integer(round(170+9*stats::rnorm(n))) }
    E <- as.data.frame(E,stringsAsFactors=FALSE) }
  list(D=D,miss=miss,rate=rate,E=E)
}
# Data as a student would analyse them: missing as NA, reverse items scored back.
analysis_data <- function(M,S) { D <- S$D; D[S$miss] <- NA; for(id in M$rev){tp<-M$types[[id]];D[[id]]<-scale_min(tp)+scale_max(tp)-D[[id]]}; D }

# ---------------------------------------------------------------- quality check
lower_types <- function(M) { t <- M$types; ifelse(t=='continuous','continuous',ifelse(t=='binary','binary','ordinal')) }
std_tab <- function(fit) lavaan::standardizedSolution(fit,se=FALSE,zstat=FALSE,pvalue=FALSE,ci=FALSE)
fit_cfa <- function(M,model,D) {
  lt <- lower_types(M); cat_items <- M$ids[lt!='continuous']
  if(length(cat_items)) qv_cfa_shared_fit(model,D,'WLSMV','pairwise',ordered=cat_items)
  else qv_cfa_shared_fit(model,D,'MLR','fiml')
}
quality <- function(M,L,rs,D,S) {
  rows <- list(); add <- function(feature,method,target,found,ok,group) rows[[length(rows)+1]] <<- list(feature=feature,method=method,target=target,found=found,ok=isTRUE(ok),group=group)
  lt <- lower_types(M)
  method <- if(all(lt=='continuous')) 'pearson' else if(all(lt=='binary')) 'tetrachoric' else if(!any(lt=='continuous')) 'polychoric' else 'mixed'
  Rr <- tryCatch(qv_efa_shared_cor(D,unname(lt),method,'pairwise')$matrix,error=function(e) NULL)
  nf <- NA_integer_; P <- NULL
  if(!is.null(Rr)) {
    pa <- tryCatch(qv_efa_shared_parallel(Rr,M$n,niter=1000L,seed=2026L,correlation=method),error=function(e) NULL)
    if(!is.null(pa)) nf <- pa$suggested_factors
    fa <- tryCatch(suppressWarnings(psych::fa(Rr,nfactors=M$m,n.obs=M$n,fm='minres',rotate=if(M$m>1)'oblimin' else 'none')),error=function(e) NULL)
    if(!is.null(fa)) { P <- unclass(fa$loadings)[M$ids,,drop=FALSE]
      # match EFA columns to true factors by the items that load on them
      ord <- integer(); for(f in seq_len(M$m)) { its <- M$ids[M$base[,f]>0]; sc <- colSums(abs(P[its,,drop=FALSE])); sc[ord] <- -Inf; ord <- c(ord,which.max(sc)) }
      P <- P[,ord,drop=FALSE]; colnames(P) <- M$fid
      for(f in seq_len(M$m)) { its <- M$ids[M$base[,f]>0]; if(mean(P[its,f])<0) P[,f] <- -P[,f] } }
  }
  add('Number of factors','Parallel analysis',as.character(M$m),if(is.na(nf)) 'not available' else as.character(nf),identical(as.integer(nf),M$m),'structure')
  fit <- tryCatch(fit_cfa(M,lav_true_model(M,L),D),error=function(e) NULL)
  ss <- if(!is.null(fit)) tryCatch(std_tab(fit),error=function(e) NULL) else NULL
  lam <- function(f,id) { if(is.null(ss)) return(NA); v <- ss$est.std[ss$op=='=~' & ss$lhs==M$fid[f] & ss$rhs==id]; if(length(v)) v[1] else NA }
  weak_ids <- vapply(M$weak,`[[`,'','id')
  for(f in seq_len(M$m)) { its <- setdiff(M$ids[M$base[,f]>0],weak_ids); v <- mean(vapply(its,function(id) lam(f,id),0),na.rm=TRUE); tg <- M$base[its[1],f]
    add(sprintf('Mean loading, %s',M$fid[f]),'CFA',sprintf('%.2f',tg),sprintf('%.2f',v),is.finite(v)&&abs(v-tg)<=0.10,'loadings') }
  for(w in M$weak) { f <- M$items[[match(w$id,M$ids)]]$f; v <- lam(f,w$id)
    add(sprintf('Weak item %s',w$id),'CFA',sprintf('< %.2f',w$loading+0.05),sprintf('%.2f',v),is.finite(v)&&v<w$loading+0.05,'weak') }
  if(!is.null(fit) && length(M$resid)) { mi <- tryCatch(lavaan::modindices(fit,sort.=FALSE),error=function(e) NULL)
    for(pr in M$resid) { v <- if(is.null(mi)) NA else mi$mi[mi$op=='~~' & ((mi$lhs==pr$a&mi$rhs==pr$b)|(mi$lhs==pr$b&mi$rhs==pr$a))][1]
      add(sprintf('Correlated error %s and %s',pr$a,pr$b),'CFA, MI',sprintf('>= %g',pr$mi),if(is.na(v)) 'not available' else sprintf('%.1f',v),is.finite(v)&&v>=pr$mi,'covariance') } }
  for(cl in M$cross) { v <- if(is.null(P)) NA else P[cl$id,cl$to]
    add(sprintf('Cross-loading %s on %s',cl$id,M$fid[cl$to]),'EFA pattern','>= 0.30',sprintf('%.2f',v),is.finite(v)&&v>=0.30,'cross') }
  if(!is.null(ss) && M$m>1) for(a in 1:(M$m-1)) for(b in (a+1):M$m) if(M$Phi[a,b]>=0.50) {
    v <- ss$est.std[ss$op=='~~' & ((ss$lhs==M$fid[a]&ss$rhs==M$fid[b])|(ss$lhs==M$fid[b]&ss$rhs==M$fid[a]))][1]
    add(sprintf('Factor correlation %s and %s',M$fid[a],M$fid[b]),'CFA',sprintf('%.2f',M$Phi[a,b]),sprintf('%.2f',v),is.finite(v)&&abs(v-M$Phi[a,b])<=0.07,'phi') }
  if(M$kind!='none') { cf <- tryCatch(fit_cfa(M,lav_true_model(M,L,M$claimed),D),error=function(e) NULL); cs <- if(!is.null(cf)) tryCatch(std_tab(cf),error=function(e) NULL) else NULL
    if(M$kind=='misassign') for(id in M$ids[M$claimed!=sprintf('F%d',vapply(M$items,`[[`,0L,'f'))]) { v <- if(is.null(cs)) NA else cs$est.std[cs$op=='=~' & cs$rhs==id][1]
      add(sprintf('%s is in the wrong part of the codebook',id),'CFA of the codebook','loading < 0.30',sprintf('%.2f',v),is.finite(v)&&v<0.30,'mismatch') }
    if(M$kind=='split') { nm <- unique(M$claimed[grepl('[ab]$',M$claimed)]); v <- if(is.null(cs)) NA else cs$est.std[cs$op=='~~' & cs$lhs==nm[1] & cs$rhs==nm[2]][1]
      if(is.na(v) && !is.null(cs)) v <- cs$est.std[cs$op=='~~' & cs$lhs==nm[2] & cs$rhs==nm[1]][1]
      add(sprintf('Codebook splits %s into two parts',sub('[ab]$','',nm[1])),'CFA of the codebook','r >= 0.85',sprintf('%.2f',v),is.finite(v)&&v>=0.85,'mismatch') } }
  if(S$rate>0) { v <- mean(S$miss); add('Missing answers','Data',sprintf('%.0f%%',100*S$rate),sprintf('%.1f%%',100*v),abs(v-S$rate)<=0.01,'missing') }
  list(rows=rows,admissible=!is.null(fit))
}


# ---------------------------------------------------------------- extra variables: measure, calibrate, check
factor_score <- function(M,D,f) { its <- M$ids[M$base[,f]>0]; x <- as.matrix(D[,its,drop=FALSE]); ok <- rowSums(!is.na(x))>=ceiling(0.8*length(its))
  out <- rowMeans(x,na.rm=TRUE); out[!ok] <- NA; out }
hedges_g <- function(x,g) { a <- x[g=='Group A' & is.finite(x)]; b <- x[g=='Group B' & is.finite(x)]; n1 <- length(a); n2 <- length(b)
  sp <- sqrt(((n1-1)*stats::var(a)+(n2-1)*stats::var(b))/(n1+n2-2)); (mean(a)-mean(b))/sp*(1-3/(4*(n1+n2)-9)) }
auc_of <- function(x,y) { ok <- is.finite(x)&!is.na(y); x <- x[ok]; y <- y[ok]; r <- rank(x); n1 <- sum(y==1); n0 <- sum(y==0)
  (sum(r[y==1])-n1*(n1+1)/2)/(n1*n0) }
# Same DIF method as QVal (30_dif.R): ordinal logistic (continuous: linear) regression on the mean
# of the other items of the same codebook part, McFadden Delta R2, BH-FDR, one purification pass.
dif_one <- function(M,D,id,g,rest) {
  x <- as.matrix(D[,rest,drop=FALSE]); req <- max(1L,ceiling(length(rest)*0.80)); ms <- rowMeans(x,na.rm=TRUE); ms[rowSums(!is.na(x))<req] <- NA
  d <- data.frame(Y=D[[id]],Match=ms,G=factor(g)); d <- d[is.finite(d$Y)&is.finite(d$Match)&!is.na(d$G),,drop=FALSE]
  if(M$types[[id]]=='continuous') { f0 <- stats::lm(Y~Match,d); f1 <- stats::lm(Y~Match+G,d)
    return(c(p=stats::anova(f0,f1)$`Pr(>F)`[2],dr=max(0,summary(f1)$r.squared-summary(f0)$r.squared))) }
  d$Y <- ordered(d$Y)
  fit <- function(f) tryCatch(suppressWarnings(ordinal::clm(f,data=d,link='logit')),error=function(e) NULL)
  fn <- fit(Y~1); f0 <- fit(Y~Match); f1 <- fit(Y~Match+G)
  if(is.null(fn)||is.null(f0)||is.null(f1)) return(c(p=NA,dr=NA))
  ln <- as.numeric(stats::logLik(fn)); l0 <- as.numeric(stats::logLik(f0)); l1 <- as.numeric(stats::logLik(f1))
  c(p=stats::pchisq(2*(l1-l0),1,lower.tail=FALSE),dr=max(0,(l1-l0)/abs(ln)))
}
dif_all <- function(M,D,g,only=NULL) {
  parts <- split(M$ids,M$claimed); excl <- if(is.null(only)) character() else only; out <- NULL; ids <- if(is.null(only)) M$ids else only
  for(pass in if(is.null(only)) 1:2 else 2) {
    res <- t(vapply(ids,function(id) { rest <- setdiff(parts[[M$claimed[[id]]]],c(id,excl)); if(length(rest)<1) return(c(p=NA,dr=NA)); dif_one(M,D,id,g,rest) },c(p=0,dr=0)))
    fdr <- stats::p.adjust(res[,'p'],method='BH'); out <- data.frame(id=ids,p=res[,'p'],fdr=fdr,dr=res[,'dr'])
    if(pass==1) excl <- out$id[is.finite(out$fdr)&out$fdr<.05&is.finite(out$dr)&out$dr>=.01]
  }
  out$material <- is.finite(out$fdr)&out$fdr<.05&is.finite(out$dr)&out$dr>=.02; out
}
measure_extras <- function(M,S,calib=FALSE) {
  if(is.null(S$E)) return(list()); D <- analysis_data(M,S); ex <- M$ex; E <- S$E; o <- list()
  if(!is.null(ex$known)) o$g <- vapply(seq_len(M$m),function(f) hedges_g(factor_score(M,D,f),E$Group),0)
  if(!is.null(ex$criterion)) { sc <- factor_score(M,D,ex$criterion$factor)
    if(ex$criterion$kind=='continuous') o$crit <- stats::cor(sc,E$Criterion,use='complete.obs') else o$crit <- auc_of(sc,E$Diagnosis) }
  if(!is.null(ex$construct)) { sc <- factor_score(M,D,ex$construct$factor); o$cons <- stats::cor(sc,E$Related_scale,use='complete.obs'); o$unrel <- stats::cor(sc,E$Height_cm,use='complete.obs') }
  if(!is.null(ex$dif)) o$dif <- dif_all(M,D,E$Sex,if(calib) ex$dif$items else NULL)
  o
}
DIF_START <- 0.45
calibrate_extras <- function(M,L,rs) {
  ex <- M$ex; X <- list(kg_d=rep(0,M$m),crit_rho=0,cons_rho=0,dif_delta=list()); info <- list()
  if(!is.null(ex$known)) X$kg_d <- ex$known$g
  if(!is.null(ex$criterion)) X$crit_rho <- if(ex$criterion$kind=='continuous') ex$criterion$r else 0.5
  if(!is.null(ex$construct)) X$cons_rho <- ex$construct$r
  if(!is.null(ex$dif)) for(id in ex$dif$items) X$dif_delta[[id]] <- DIF_START*sqrt(ex$dif$size/0.03)
  if(is.null(ex$known)&&is.null(ex$criterion)&&is.null(ex$construct)&&is.null(ex$dif)) return(list(X=X,info=info))
  Mp <- M; Mp$n <- PILOT_N; Mp$ex$sex_age <- FALSE
  cap <- function(v) max(-0.99,min(0.99,v))
  for(it in 1:3) {
    set.seed(2L); S <- simulate(Mp,L,rs,NULL,rate=0,X=X); o <- measure_extras(Mp,S,calib=TRUE)
    if(!is.null(ex$known)) for(f in seq_len(M$m)) if(ex$known$g[f]!=0 && is.finite(o$g[f]) && abs(o$g[f])>0.01) X$kg_d[f] <- X$kg_d[f]*ex$known$g[f]/o$g[f]
    if(!is.null(ex$criterion)) { if(ex$criterion$kind=='continuous') { if(abs(o$crit)>0.01) X$crit_rho <- cap(X$crit_rho*ex$criterion$r/o$crit) }
      else { a <- min(0.995,max(0.505,o$crit)); X$crit_rho <- cap(X$crit_rho*stats::qnorm(ex$criterion$auc)/stats::qnorm(a)) } }
    if(!is.null(ex$construct) && abs(o$cons)>0.01) X$cons_rho <- cap(X$cons_rho*ex$construct$r/o$cons)
    if(!is.null(ex$dif)) for(id in ex$dif$items) { v <- o$dif$dr[o$dif$id==id]; if(is.finite(v)&&v>0.001) X$dif_delta[[id]] <- min(2.5,X$dif_delta[[id]]*sqrt(ex$dif$size/v)) }
  }
  mx <- function(target,rho) if(abs(rho)>0.001) round(min(0.95,0.98*abs(target)/abs(rho)),2) else NA
  if(!is.null(ex$criterion)) info$criterion <- list(rho=round(X$crit_rho,3),reachable=abs(X$crit_rho)<0.985,max=if(ex$criterion$kind=='continuous') mx(ex$criterion$r,X$crit_rho) else NA)
  if(!is.null(ex$construct)) info$construct <- list(rho=round(X$cons_rho,3),reachable=abs(X$cons_rho)<0.985,max=mx(ex$construct$r,X$cons_rho))
  list(X=X,info=info)
}
extras_rows <- function(M,S) {
  rows <- list(); add <- function(feature,method,target,found,ok) rows[[length(rows)+1]] <<- list(feature=feature,method=method,target=target,found=found,ok=isTRUE(ok),group='extra')
  ex <- M$ex; o <- measure_extras(M,S); if(!length(o)) return(rows)
  if(!is.null(ex$dif)) { d <- o$dif
    for(id in ex$dif$items) { v <- d$dr[d$id==id]; add(sprintf('DIF in %s (Sex)',id),'DIF (logistic regression)','Delta R2 >= 0.02',sprintf('%.3f',v),d$material[d$id==id]) }
    k <- sum(d$material[!d$id %in% ex$dif$items]); add('No DIF in the other items (Sex)','DIF (logistic regression)','0 items',sprintf('%d item%s',k,if(k==1)'' else 's'),k==0) }
  if(!is.null(ex$known)) for(f in seq_len(M$m)) if(ex$known$g[f]!=0) add(sprintf('Known groups, %s',M$fid[f]),'Hedges g, Group A vs B',sprintf('%.2f',ex$known$g[f]),sprintf('%.2f',o$g[f]),abs(o$g[f]-ex$known$g[f])<=0.15)
  if(!is.null(ex$criterion)) { cr <- ex$criterion
    if(cr$kind=='continuous') add(sprintf('Criterion and %s',M$fid[cr$factor]),'Pearson r',sprintf('%.2f',cr$r),sprintf('%.2f',o$crit),abs(o$crit-cr$r)<=0.07)
    else add(sprintf('Diagnosis and %s',M$fid[cr$factor]),'AUC',sprintf('%.2f',cr$auc),sprintf('%.2f',o$crit),abs(o$crit-cr$auc)<=0.05) }
  if(!is.null(ex$construct)) { cs <- ex$construct
    add(sprintf('Related scale and %s',M$fid[cs$factor]),'Pearson r',sprintf('%.2f',cs$r),sprintf('%.2f',o$cons),abs(o$cons-cs$r)<=0.07)
    add(sprintf('Height_cm and %s (no relation)',M$fid[cs$factor]),'Pearson r','|r| < 0.10',sprintf('%.2f',o$unrel),abs(o$unrel)<0.10) }
  rows
}

# ---------------------------------------------------------------- output
item_names <- function(M,seed,mix) { o <- if(isTRUE(mix)) { set.seed(seed+7919L); sample.int(M$p) } else seq_len(M$p)
  setNames(sprintf('Item%02d',seq_len(M$p)),M$ids[o]) }
answers_text <- function(tp) switch(tp,ordinal5='1 = Strongly disagree ... 5 = Strongly agree',ordinal7='1 = Strongly disagree ... 7 = Strongly agree',binary='0 = No, 1 = Yes',continuous='Score from 0 to 100')

extra_meaning <- function(M) { ex <- M$ex; part <- function(f) paste0('Part ',LETTERS[f])
  list(Sex=c('Sex of the participant','Female, Male'),Age=c('Age in years','Number'),
       Group=c('Study group. Group A is a group that should score differently from Group B','Group A, Group B'),
       Criterion=c(sprintf('Score on an established measure of the same construct as %s (criterion)',if(!is.null(ex$criterion)) part(ex$criterion$factor) else ''),'Number'),
       Diagnosis=c(sprintf('Diagnosis by a clinician, related to %s (criterion)',if(!is.null(ex$criterion)) part(ex$criterion$factor) else ''),'0 = No, 1 = Yes'),
       Related_scale=c(sprintf('Score on another questionnaire that should be related to %s',if(!is.null(ex$construct)) part(ex$construct$factor) else ''),'Number'),
       Height_cm=c('Body height in cm (should not be related to the questionnaire)','Number')) }

write_book <- function(M,S,nm,seed,path,code99) {
  hs <- openxlsx::createStyle(textDecoration='bold',fgFill='#E8EEF1')
  D <- S$D; D <- D[,names(nm)[order(nm)],drop=FALSE]; mi <- S$miss[,match(names(D),M$ids),drop=FALSE]; names(D) <- sort(unname(nm))
  D[mi] <- if(code99) 99 else NA
  E <- S$E; pre <- intersect(c('Sex','Age','Group'),names(E)); post <- intersect(c('Criterion','Diagnosis','Related_scale','Height_cm'),names(E))
  out <- data.frame(Participant_ID=sprintf('P%04d',seq_len(M$n)),check.names=FALSE)
  if(length(pre)) out <- cbind(out,E[,pre,drop=FALSE]); out <- cbind(out,D); if(length(post)) out <- cbind(out,E[,post,drop=FALSE])
  wb <- openxlsx::createWorkbook(); openxlsx::addWorksheet(wb,'Data'); openxlsx::writeData(wb,'Data',out,headerStyle=hs,keepNA=FALSE); openxlsx::freezePane(wb,'Data',firstRow=TRUE)
  lab <- function(cl) { f <- as.integer(sub('^F(\\d+).*$','\\1',cl)); paste0('Part ',LETTERS[f],chartr('ab','12',sub('^F\\d+','',cl))) }
  ids <- names(nm)[order(nm)]
  cb <- data.frame(Variable=c('Participant_ID',unname(nm[ids])),
    Statement=c('Participant code',sprintf('Synthetic item (%s)',vapply(ids,function(id) lab(M$claimed[[id]]),''))),
    Answers=c('Text',vapply(ids,function(id) answers_text(M$types[[id]]),'')),
    Reverse=c('',ifelse(ids %in% M$rev,'Yes','')),
    Part=c('Not an item',vapply(ids,function(id) lab(M$claimed[[id]]),'')),stringsAsFactors=FALSE)
  xm <- extra_meaning(M); xrow <- function(v) data.frame(Variable=v,Statement=xm[[v]][1],Answers=xm[[v]][2],Reverse='',Part='Not an item',stringsAsFactors=FALSE)
  if(length(pre)) cb <- rbind(cb[1,],do.call(rbind,lapply(pre,xrow)),cb[-1,])
  if(length(post)) cb <- rbind(cb,do.call(rbind,lapply(post,xrow)))
  names(cb) <- c('Variable','Statement / meaning','Answers','Reverse-worded','Part / subscale')
  if(code99) cb <- rbind(cb,data.frame(`Variable`='(all items)',`Statement / meaning`='99 = no answer (missing)',Answers='',`Reverse-worded`='',`Part / subscale`='',check.names=FALSE))
  openxlsx::addWorksheet(wb,'Codebook'); openxlsx::writeData(wb,'Codebook',cb,headerStyle=hs); openxlsx::setColWidths(wb,'Codebook',1:5,c(16,40,40,16,18))
  about <- data.frame(Field=c('Title','People','Items','Seed','Made with','Source'),
    Value=c('My practice data (QVal Learning Lab)',as.character(M$n),as.character(M$p),as.character(seed),paste('QVal',as.character(rq$desktop_version %||% '')),
            'Simulated teaching data. The data are not from real people.'),stringsAsFactors=FALSE)
  openxlsx::addWorksheet(wb,'About'); openxlsx::writeData(wb,'About',about,headerStyle=hs); openxlsx::setColWidths(wb,'About',1:2,c(12,80))
  openxlsx::saveWorkbook(wb,path,overwrite=TRUE)
  list(columns=names(out),extras=as.list(c(pre,post)),
       items=lapply(ids,function(id) list(name=unname(nm[[id]]),text=sprintf('Synthetic item (%s)',lab(M$claimed[[id]])),
         type=M$types[[id]],min=scale_min(M$types[[id]]),max=scale_max(M$types[[id]]))))
}
truth_tables <- function(M,L,rs,nm) {
  lab <- function(id) unname(nm[[id]])
  list(loadings=lapply(M$ids,function(id) { j <- match(id,M$ids); f <- M$items[[j]]$f
         list(item=lab(id),code=id,factor=M$fid[f],claimed=unname(M$claimed[[id]]),loading=round(L[id,f],2),
              cross=if(any(L[id,-f]!=0)) paste(sprintf('%s %.2f',M$fid[-f][L[id,-f]!=0],L[id,-f][L[id,-f]!=0]),collapse=', ') else '',
              type=M$types[[id]],reverse=id %in% M$rev,weak=id %in% vapply(M$weak,`[[`,'','id')) }),
       phi=lapply(seq_len(M$m),function(a) as.list(unname(round(M$Phi[a,],2)))),
       pairs=lapply(seq_along(M$resid),function(k) list(a=lab(M$resid[[k]]$a),b=lab(M$resid[[k]]$b),residual_r=round(rs[k],2),target_mi=M$resid[[k]]$mi)),
       extras=truth_extras(M,nm))
}
truth_extras <- function(M,nm) { ex <- M$ex; out <- list(); add <- function(v,plan) out[[length(out)+1]] <<- list(variable=v,planned=plan)
  fl <- function(f) sprintf('Factor %d',f)
  if(!is.null(ex$dif)) add('Sex',sprintf('DIF: %s answered higher by men at the same level of the trait (planned Delta R2 about %.2f). Group sizes about %.0f%% men.',paste(unname(nm[ex$dif$items]),collapse=', '),ex$dif$size,100*ex$dif$share))
  else if(isTRUE(ex$sex_age)) add('Sex','No effect (for realism only).')
  if(isTRUE(ex$sex_age)) add('Age','No effect (for realism only).')
  if(!is.null(ex$known)) add('Group',sprintf('Group A minus Group B, Hedges g: %s. About %.0f%% in Group A.',paste(sprintf('%s %.2f',fl(seq_len(M$m))[ex$known$g!=0],ex$known$g[ex$known$g!=0]),collapse=', '),100*ex$known$share))
  if(!is.null(ex$criterion)) { cr <- ex$criterion
    if(cr$kind=='continuous') add('Criterion',sprintf('Pearson r with the %s score = %.2f.',fl(cr$factor),cr$r))
    else add('Diagnosis',sprintf('AUC of the %s score = %.2f; about %.0f%% have the diagnosis.',fl(cr$factor),cr$auc,100*cr$prevalence)) }
  if(!is.null(ex$construct)) { add('Related_scale',sprintf('Pearson r with the %s score = %.2f.',fl(ex$construct$factor),ex$construct$r)); add('Height_cm','No relation (r = 0).') }
  out }


# ---------------------------------------------------------------- answer key (Word)
key_findings <- function(M,truth,rows) {
  it <- function(id) truth$loadings[[match(id,M$ids)]]$item; fl <- function(f) sprintf('Factor %d',f); out <- character()
  out <- c(out,sprintf('The data have %d factor%s.',M$m,if(M$m>1)'s' else ''))
  pa <- Filter(function(r) r$feature=='Number of factors',rows)
  if(length(pa) && !isTRUE(pa[[1]]$ok)) out <- c(out,sprintf('In this file parallel analysis suggests %s factors. Parallel analysis often suggests too many factors with binary items or large samples, so students should compare it with the EFA pattern matrix and the codebook.',pa[[1]]$found))
  for(w in M$weak) out <- c(out,sprintf('%s is a weak item (true loading %.2f). It should be flagged in EFA and CFA.',it(w$id),truth$loadings[[match(w$id,M$ids)]]$loading))
  for(pr in M$resid) out <- c(out,sprintf('%s and %s share extra error. In CFA the modification index for this pair should be large (planned MI above %g).',it(pr$a),it(pr$b),pr$mi))
  for(cl in M$cross) out <- c(out,sprintf('%s also measures %s (cross-loading %.2f). EFA should show it on two factors.',it(cl$id),fl(cl$to),cl$loading))
  if(M$m>1) for(a in 1:(M$m-1)) for(b in (a+1):M$m) if(M$Phi[a,b]>=0.50) out <- c(out,sprintf('%s and %s correlate %.2f. Students should ask whether they are really different factors.',fl(a),fl(b),M$Phi[a,b]))
  true_f <- sprintf('F%d',vapply(M$items,`[[`,0L,'f'))
  if(M$kind=='misassign') for(id in M$ids[M$claimed!=true_f]) out <- c(out,sprintf('%s is in the wrong part of the codebook. It really belongs to %s, so in the CFA of the codebook its loading is low.',it(id),fl(M$items[[match(id,M$ids)]]$f)))
  if(M$kind=='split') { f <- as.integer(sub('^F(\\d+)[ab]$','\\1',M$claimed[grepl('[ab]$',M$claimed)][1])); out <- c(out,sprintf('The codebook splits %s into two parts (Part %s1 and %s2). They correlate almost 1, so they are one factor.',fl(f),LETTERS[f],LETTERS[f])) }
  for(id in M$rev) out <- c(out,sprintf('%s is reverse-worded. If students do not mark Reverse, its loading is negative.',it(id)))
  sk <- M$ids[vapply(M$items,function(x) x$dist!='symmetric',TRUE)]
  if(length(sk)) out <- c(out,sprintf('%s have many answers at one end of the scale (floor or ceiling effect).',paste(sort(vapply(sk,it,'')),collapse=', ')))
  rate <- as.numeric(rq$missing$rate %||% 0); if(rate>0) out <- c(out,sprintf('About %.0f%% of item answers are missing%s.',100*rate,if(isTRUE(rq$missing$code99)) '. They are coded 99, so students must set 99 as the missing value' else ' (empty cells)'))
  for(x in truth$extras) if(!grepl('^No effect',x$planned)) out <- c(out,sprintf('%s: %s',x$variable,x$planned))
  bad <- vapply(rows,function(r) !isTRUE(r$ok),TRUE); if(any(bad)) out <- c(out,sprintf('Not clearly visible in this file: %s. See the table below.',paste(vapply(rows[bad],`[[`,'','feature'),collapse='; ')))
  out
}
write_key <- function(M,path,seed,rows,truth,book,tried) {
  # Same look as the Learning Lab case files (tools/learning_lab/mkdocx.R): A4, Times New Roman.
  F <- 'Times New Roman'
  tx <- function(s,size=11,bold=FALSE,italic=FALSE,color='black') officer::ftext(s,officer::fp_text(font.family=F,font.size=size,bold=bold,italic=italic,color=color))
  pp <- function(after=6,before=0,left=0) officer::fp_par(padding.bottom=after,padding.top=before,padding.left=left,line_spacing=1.1)
  par <- function(doc,...,after=6,left=0) officer::body_add_fpar(doc,do.call(officer::fpar,c(list(...),list(fp_p=pp(after,0,left)))))
  head2 <- function(doc,s) officer::body_add_fpar(doc,officer::fpar(tx(s,14,TRUE,color='#0F5C66'),fp_p=pp(4,10)))
  tbl <- function(doc,df,widths) {
    df <- as.data.frame(df,stringsAsFactors=FALSE,check.names=FALSE); df[] <- lapply(df,as.character)
    ft <- flextable::flextable(df); ft <- flextable::font(ft,fontname=F,part='all'); ft <- flextable::fontsize(ft,size=9.5,part='all')
    ft <- flextable::bold(ft,part='header'); ft <- flextable::bg(ft,bg='#E8EEF1',part='header'); ft <- flextable::valign(ft,valign='top',part='all')
    ft <- flextable::border_remove(ft); b <- officer::fp_border(color='#9AA9AE',width=0.75)
    ft <- flextable::hline_top(ft,border=b,part='header'); ft <- flextable::hline_bottom(ft,border=b,part='header'); ft <- flextable::hline_bottom(ft,border=b,part='body')
    ft <- flextable::hline(ft,border=officer::fp_border(color='#DDE4E6',width=0.5),part='body')
    ft <- flextable::width(ft,width=widths); ft <- flextable::padding(ft,padding=3,part='all')
    flextable::body_add_flextable(doc,ft,align='left')
  }
  dr <- function(x) gsub('Delta R2','\u0394R\u00b2',gsub('>= ','\u2265 ',x,fixed=TRUE),fixed=TRUE)
  sect <- officer::prop_section(page_size=officer::page_size(width=8.27,height=11.69,orient='portrait'),
    page_margins=officer::page_mar(top=0.8,bottom=0.8,left=0.8,right=0.8,header=0.4,footer=0.4),
    footer_default=officer::block_list(officer::fpar(tx('QVal Learning Lab \u00b7 answer key \u00b7 simulated teaching data, not from real people',8.5,italic=TRUE,color='#66767B'))))
  doc <- officer::read_docx()
  doc <- officer::body_add_fpar(doc,officer::fpar(tx('Learning Lab \u00b7 Make your own data',10,TRUE,color='#0F7C74'),fp_p=pp(2)))
  doc <- officer::body_add_fpar(doc,officer::fpar(tx(sprintf('Answer key: MyData_%d.xlsx',seed),18,TRUE),fp_p=pp(4)))
  doc <- par(doc,tx(sprintf('Seed %d \u00b7 %d people \u00b7 %d items \u00b7 QVal %s \u00b7 %s',seed,M$n,M$p,as.character(rq$desktop_version %||% ''),format(Sys.Date(),'%Y-%m-%d')),10,color='#4A5A60'),after=2)
  doc <- par(doc,tx('Keep this file for yourself. Give students only the Excel file.',10,italic=TRUE,color='#4A5A60'),after=8)
  doc <- head2(doc,'What students should find')
  for(t in key_findings(M,truth,rows)) doc <- par(doc,tx('\u2022  '),tx(dr(t)),after=2,left=12)
  doc <- head2(doc,'Planned vs found (QVal checked the file)')
  doc <- tbl(doc,list(Planned=vapply(rows,`[[`,'','feature'),`Checked with`=vapply(rows,`[[`,'','method'),Target=dr(vapply(rows,`[[`,'','target')),Found=vapply(rows,`[[`,'','found'),Visible=ifelse(vapply(rows,`[[`,TRUE,'ok'),'Yes','No')),c(2.3,1.6,1.0,0.9,0.87))
  doc <- head2(doc,'True loadings')
  L <- truth$loadings; L <- L[order(vapply(L,`[[`,'','item'))]
  doc <- tbl(doc,list(Item=vapply(L,`[[`,'','item'),`True factor`=sub('^F','Factor ',vapply(L,`[[`,'','factor')),Loading=sprintf('%.2f',vapply(L,`[[`,0,'loading')),
    `Cross-loading`=gsub('\\bF(\\d)','Factor \\1',vapply(L,`[[`,'','cross')),`Codebook part`=vapply(L,function(x) { f <- as.integer(sub('^F(\\d+).*$','\\1',x$claimed)); paste0('Part ',LETTERS[f],chartr('ab','12',sub('^F\\d+','',x$claimed))) },''),
    Notes=vapply(L,function(x) paste(c(if(x$weak)'weak',if(x$reverse)'reverse-worded',switch(x$type,ordinal5='5 levels',ordinal7='7 levels',binary='binary',continuous='continuous')),collapse=', '),'')),c(0.8,0.95,0.7,1.25,1.0,1.97))
  if(M$m>1) { doc <- head2(doc,'True factor correlations')
    P <- round(M$Phi,2); tab <- list(Factor=sprintf('Factor %d',seq_len(M$m)))
    for(b in seq_len(M$m)) tab[[sprintf('F%d',b)]] <- ifelse(seq_len(M$m)<b,'',ifelse(seq_len(M$m)==b,'1',sprintf('%.2f',P[,b])))
    doc <- tbl(doc,tab,c(0.9,rep(0.6,M$m))) }
  if(length(truth$pairs)) { doc <- head2(doc,'Correlated errors')
    for(x in truth$pairs) doc <- par(doc,tx('\u2022  '),tx(sprintf('%s and %s: error correlation %.2f (planned MI above %g).',x$a,x$b,x$residual_r,x$target_mi)),after=2,left=12) }
  if(length(truth$extras)) { doc <- head2(doc,'Extra variables')
    doc <- tbl(doc,list(Variable=vapply(truth$extras,`[[`,'','variable'),`What is in the data`=dr(vapply(truth$extras,`[[`,'','planned'))),c(1.3,5.37)) }
  doc <- par(doc,tx('Small differences from the targets are normal: a sample is never exactly the population.',10,italic=TRUE,color='#4A5A60'),after=2)
  doc <- officer::body_set_default_section(doc,sect)
  print(doc,target=path)
}

# ---------------------------------------------------------------- main
t0 <- Sys.time()
res <- tryCatch({
  op <- as.character(rq$operation %||% 'generate')
  M <- build_model(rq)
  if(op=='plan') {
    L <- base_lambda(M)
    chk <- structural_checks(M,L,rep(0,length(M$resid)))
    pairs <- if(!length(chk)||!any(vapply(chk,function(x) x$level=='error',TRUE))) solve_pairs(M,L) else list(r=rep(0,length(M$resid)),info=list())
    if(length(pairs$info)) chk <- c(chk,structural_checks(M,L,pairs$r)[vapply(structural_checks(M,L,pairs$r),function(x) x$code=='theta_pd',TRUE)])
    if(!any(vapply(chk,function(x) x$level=='error',TRUE)) && (!is.null(M$ex$criterion)||!is.null(M$ex$construct))) {
      Mq <- M; Mq$ex$dif <- NULL; xc <- calibrate_extras(Mq,L,pairs$r)
      for(nm0 in names(xc$info)) if(!isTRUE(xc$info[[nm0]]$reachable)) chk[[length(chk)+1]] <- list(level='error',code=paste0(nm0,'_reach'),max=xc$info[[nm0]]$max)
    }
    list(schema='qval-teacher-generator-v1',status='ok',operation='plan',checks=chk,pairs=pairs$info)
  } else {
    seed0 <- int(rq$seed,1,2147483000,'seed'); auto <- isTRUE(rq$auto_seed); tries <- if(auto) 10L else 1L
    out_path <- as.character(rq$output_xlsx); best <- NULL; tried <- integer()
    # correlated errors depend on the settings only (not on the seed), so a seed always gives the same file
    Lb <- base_lambda(M); set.seed(1L); cal <- solve_pairs(M,Lb)
    if(length(M$resid)) { progress('Finding the correlated errors that give your MI targets...'); cal <- calibrate_pairs(M,Lb,cal) }
    has_ex <- !is.null(M$ex$known)||!is.null(M$ex$criterion)||!is.null(M$ex$construct)||!is.null(M$ex$dif)
    if(has_ex) progress('Tuning the extra variables to your targets...')
    xc <- calibrate_extras(M,Lb,cal$r)
    for(nm0 in names(xc$info)) if(!isTRUE(xc$info[[nm0]]$reachable)) stop(sprintf('QVAL_IMPOSSIBLE: the %s cannot correlate this strongly with the questionnaire score. Lower the target.',if(nm0=='criterion') 'criterion' else 'related scale'))
    for(t in seq_len(tries)) {
      if(cancelled()) stop('QVAL_CANCELLED')
      seed <- seed0+t-1L; tried <- c(tried,seed); set.seed(seed)
      progress(sprintf('Seed %d (%d of %d): making the data...',seed,t,tries))
      L <- draw_lambda(M); pr <- cal
      chk <- structural_checks(M,L,pr$r); if(any(vapply(chk,function(x) x$level=='error',TRUE))) stop('QVAL_IMPOSSIBLE: these settings cannot exist together. Go back to Review and generate.')
      S <- simulate(M,L,pr$r,seed,X=xc$X); D <- analysis_data(M,S)
      progress(sprintf('Seed %d (%d of %d): checking with QVal analyses (parallel analysis, EFA, CFA)...',seed,t,tries))
      q <- quality(M,L,pr$r,D,S); if(has_ex) { progress(sprintf('Seed %d (%d of %d): checking the extra variables (DIF, groups, correlations)...',seed,t,tries)); q$rows <- c(q$rows,extras_rows(M,S)) }; score <- sum(vapply(q$rows,function(r) r$ok,TRUE))
      if(is.null(best) || score>best$score) best <- list(seed=seed,L=L,pr=pr,S=S,q=q,score=score)
      if(score==length(q$rows)) break
    }
    progress('Writing the Excel file...')
    nm <- item_names(M,best$seed,rq$mix_order %||% TRUE)
    book <- write_book(M,best$S,nm,best$seed,out_path,isTRUE(rq$missing$code99))
    key_ok <- FALSE; kp <- as.character(rq$output_docx %||% '')
    rename <- function(s) { for(id in names(nm)[order(-nchar(names(nm)))]) s <- gsub(paste0('\\b',id,'\\b'),nm[[id]],s); s }
    rows <- lapply(best$q$rows,function(r){r$feature<-gsub('\\bF(\\d)\\b','Factor \\1',rename(r$feature));r})
    truth <- truth_tables(M,best$L,best$pr$r,nm)
    if(nzchar(kp)) { progress('Writing the answer key (Word)...'); key_ok <- tryCatch({ write_key(M,kp,best$seed,rows,truth,book,tried); TRUE },error=function(e) { message('KEY: ',conditionMessage(e)); FALSE }) }
    list(schema='qval-teacher-generator-v1',status='ok',operation='generate',seed=best$seed,seeds_tried=as.list(tried),auto_seed=auto,
         n=M$n,items=M$p,rows=rows,visible=best$score,planned=length(rows),file_name=sprintf('MyData_%d.xlsx',best$seed),
         columns=as.list(book$columns),extras=book$extras,item_info=book$items,truth=truth,key_file_name=if(key_ok) sprintf('MyData_%d_KEY.docx',best$seed) else NULL,pairs=lapply(best$pr$info,function(x){x$a<-nm[[x$a]];x$b<-nm[[x$b]];x}),
         seconds=round(as.numeric(difftime(Sys.time(),t0,units='secs')),0))
  }
},error=function(e) {
  msg <- conditionMessage(e)
  if(grepl('QVAL_CANCELLED',msg)) list(schema='qval-teacher-generator-v1',status='cancelled')
  else list(schema='qval-teacher-generator-v1',status='error',message=sub('^QVAL_IMPOSSIBLE: ','',msg))
})
jsonlite::write_json(res,result_file,auto_unbox=TRUE,null='null',na='null',digits=NA,pretty=FALSE)
