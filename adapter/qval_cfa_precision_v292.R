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
# ---------------------------------------------------------------------------
# dev.332: bootstrap engine for the CFA precision diagnostics.
# Statistical definitions are unchanged (same estimands, same B, same seeds,
# same percentile rule). What changed:
#   * replicates run on several CPU cores (separate Rscript worker processes;
#     since dev.333 they exchange work through files, not network sockets, see
#     below); if workers cannot start, the same code runs serially;
#   * resample indices are drawn in the main R process with the documented
#     seed, so results do not depend on the number of cores;
#   * inside replicates, polychoric matrices for homogeneous ordinal/binary
#     item sets use lavaan::lavCor (agrees with psych::polychoric to ~1e-5 and
#     is ~6x faster; psych smoothing rule kept for ordinal alpha), and the
#     one-factor omega models skip standard errors and the model test, which
#     the point estimates do not use. Point estimates outside the bootstrap are
#     untouched.
#   * progress "bootstrap 95% CI: k/B" is written to the Desktop progress file.
# Worker count: QVAL_BOOT_WORKERS (1 = serial) or detectCores()-1, at most 8.
# ---------------------------------------------------------------------------
.qv332_state <- new.env(parent=emptyenv())

qv332_worker_count <- function() {
  env <- suppressWarnings(as.integer(Sys.getenv('QVAL_BOOT_WORKERS','')))
  if(length(env)==1L && is.finite(env) && env>=1L) return(as.integer(min(env,16L)))
  n <- suppressWarnings(tryCatch(parallel::detectCores(logical=TRUE),error=function(e)NA_integer_))
  if(length(n)!=1L || !is.finite(n)) return(1L)
  as.integer(max(1L,min(n-1L,8L)))
}

qv332_progress <- function(label, done, total) {
  # dev.340: per-scale counter for the reliability CIs ("scale 3 of 6, replicate 120 of 200").
  per <- getOption('qv340_progress_per', NULL)
  msg <- if (is.numeric(per) && length(per)==1L && per>0 && total>per) {
    S <- as.integer(ceiling(total/per)); k <- min(S, max(1L, as.integer(ceiling(done/per))))
    r <- as.integer(done - (k-1L)*per)
    paste0('Reliability CIs: scale ',k,' of ',S,', replicate ',r,' of ',per,'.')
  } else paste0('Bootstrap 95% confidence intervals (',label,'): replicate ',done,' of ',total,'.')
  if(exists('qv_desktop_progress',mode='function'))
    try(get('qv_desktop_progress',mode='function')('precision', msg),silent=TRUE)
  invisible(NULL)
}

# Functions the workers need. They are copied to each worker's global
# environment with environment(f) <- .GlobalEnv so no caller data is shipped.
qv332_worker_function_names <- function() {
  envs <- unique(list(environment(qv332_worker_function_names),.GlobalEnv))
  nm <- unique(unlist(lapply(envs,function(e)ls(e,all.names=FALSE))))
  nm[grepl('^(qv_cfa_shared_|qv315_|qv292_|qv332_|qv343_)',nm)]  # dev.343: qv343_ = sample size calculator
}

# ---------------------------------------------------------------------------
# dev.333: worker processes exchange work through files in the session's
# temporary folder instead of network sockets. dev.332 used PSOCK clusters,
# whose main process listens on a TCP port; Windows Firewall then asked the
# user to allow "R for Windows front-end". Here nothing listens on any port.
#   * Each worker is a separate Rscript process started hidden. It loads the
#     same functions as before and waits for task files.
#   * The main process writes the job once, then small task files (blocks of
#     replicate numbers). A worker claims a task by renaming its file (atomic),
#     computes, and writes the result file under a temporary name that is
#     renamed when complete.
#   * Resample indices and seeds are still made in the main process, so the
#     results do not depend on the number of workers or on which worker ran
#     which block (identical to dev.332).
#   * If workers cannot start or stop answering, the remaining blocks run in
#     the main process (same code, same results).
#   * Workers exit when the main process stops them, when the folder is
#     removed (the main R session ended) or after 5 minutes without a heartbeat.
# ---------------------------------------------------------------------------
.qv333_pool <- new.env(parent=emptyenv())

qv333_worker_script <- function() c(
  "args <- commandArgs(TRUE); dir <- args[1]; wid <- args[2]",
  "alive <- file.path(dir, paste0('alive_', wid, '.txt'))",
  "beat <- function() try(writeLines(format(Sys.time()), alive), silent=TRUE)",
  "beat()",
  "setup <- readRDS(file.path(dir, 'setup.rds'))",
  ".libPaths(setup$lib); options(mc.cores=1L)",
  "suppressPackageStartupMessages({requireNamespace('lavaan', quietly=TRUE); requireNamespace('psych', quietly=TRUE)})",
  "for (n in names(setup$fns)) assign(n, setup$fns[[n]], envir=.GlobalEnv)",
  "job_gen <- ''; job <- NULL; last <- 0",
  "repeat {",
  "  if (!dir.exists(dir) || file.exists(file.path(dir, 'stop'))) break",
  "  now <- as.numeric(Sys.time())",
  "  if (now - last >= 1) { beat(); last <- now }",
  "  tasks <- sort(list.files(dir, pattern='^task_[0-9]+_[0-9]+[.]rds$'))",
  "  if (!length(tasks)) {",
  "    hb <- file.info(file.path(dir, 'heartbeat.txt'))$mtime",
  "    if (is.na(hb) || now - as.numeric(hb) > setup$idle) break",
  "    Sys.sleep(0.1); next",
  "  }",
  "  t <- tasks[1]; claimed <- file.path(dir, paste0('claim_', wid, '_', t))",
  "  if (!isTRUE(suppressWarnings(file.rename(file.path(dir, t), claimed)))) next",
  "  p <- regmatches(t, regexec('^task_([0-9]+)_([0-9]+)[.]rds$', t))[[1]]",
  "  out <- tryCatch({",
  "    if (!identical(job_gen, p[2])) { job <- readRDS(file.path(dir, paste0('job_', p[2], '.rds'))); job_gen <- p[2] }",
  "    idx <- readRDS(claimed); f <- get(job$fun, envir=.GlobalEnv)",
  "    list(ok=TRUE, res=lapply(idx, function(b) f(b, job$job)))",
  "  }, error=function(e) list(ok=FALSE, error=conditionMessage(e)))",
  "  tmp <- file.path(dir, paste0('res_', p[2], '_', p[3], '.part'))",
  "  saveRDS(out, tmp, compress=FALSE)",
  "  file.rename(tmp, sub('[.]part$', '.rds', tmp)); unlink(claimed)",
  "}",
  "unlink(alive)"
)

qv333_touch <- function(path) try(writeLines(format(Sys.time()), path), silent=TRUE)

qv333_worker_alive <- function(dir, wid, within=15) {
  mt <- file.info(file.path(dir, paste0('alive_', wid, '.txt')))$mtime
  !is.na(mt) && as.numeric(Sys.time()) - as.numeric(mt) <= within
}

qv333_launch_worker <- function(dir) {
  .qv333_pool$next_id <- .qv333_pool$next_id + 1L
  wid <- as.character(.qv333_pool$next_id)
  exe <- file.path(R.home('bin'), if (.Platform$OS.type == 'windows') 'Rscript.exe' else 'Rscript')
  args <- c('--vanilla', shQuote(file.path(dir, 'worker.R')), shQuote(dir), wid)
  call <- list(exe, args, wait=FALSE, stdout=FALSE, stderr=FALSE)
  if (.Platform$OS.type == 'windows') call <- c(call, list(invisible=TRUE, minimized=TRUE))
  ok <- tryCatch({do.call(system2, call); TRUE}, error=function(e) {
    message('QVAL333_WORKER_START_FAILED: ', conditionMessage(e)); FALSE})
  if (ok) { .qv333_pool$workers <- c(.qv333_pool$workers, wid); .qv333_pool$started[[wid]] <- Sys.time() }
  ok
}

# Returns the work folder with the wanted number of live (or starting) workers,
# or NULL when work must run in the main process.
qv333_pool_ready <- function() {
  if (isTRUE(.qv333_pool$failed)) return(NULL)
  w <- qv332_worker_count(); if (w < 2L) return(NULL)
  dir <- .qv333_pool$dir
  if (is.null(dir) || !dir.exists(dir)) {
    dir <- tempfile('qval_boot_'); ok <- dir.create(dir, showWarnings=FALSE)
    if (!ok) { .qv333_pool$failed <- TRUE; return(NULL) }
    here <- environment(qv332_worker_function_names)
    nms <- qv332_worker_function_names()
    fns <- lapply(nms, function(n) {f <- get(n, envir=here, inherits=TRUE); if (is.function(f)) environment(f) <- .GlobalEnv; f})
    names(fns) <- nms
    ok <- tryCatch({
      saveRDS(list(lib=.libPaths(), fns=fns, idle=300), file.path(dir, 'setup.rds'))
      writeLines(qv333_worker_script(), file.path(dir, 'worker.R')); TRUE
    }, error=function(e) {message('QVAL333_SETUP_FAILED: ', conditionMessage(e)); FALSE})
    if (!ok) { .qv333_pool$failed <- TRUE; return(NULL) }
    .qv333_pool$dir <- dir; .qv333_pool$workers <- character(); .qv333_pool$started <- list()
    if (is.null(.qv333_pool$next_id)) .qv333_pool$next_id <- 0L
    .qv333_pool$gen <- 0L
    reg.finalizer(.qv333_pool, function(e) qv333_stop_pool(), onexit=TRUE)
  }
  qv333_touch(file.path(dir, 'heartbeat.txt'))
  # keep workers that are alive or still starting (up to 90 s to load packages)
  keep <- vapply(.qv333_pool$workers, function(wid) {
    qv333_worker_alive(dir, wid) ||
      (!file.exists(file.path(dir, paste0('alive_', wid, '.txt'))) &&
       as.numeric(Sys.time()) - as.numeric(.qv333_pool$started[[wid]]) < 90)
  }, logical(1))
  .qv333_pool$workers <- .qv333_pool$workers[keep]
  while (length(.qv333_pool$workers) < w) if (!qv333_launch_worker(dir)) break
  if (!length(.qv333_pool$workers)) { .qv333_pool$failed <- TRUE; return(NULL) }
  dir
}

qv333_stop_pool <- function() {
  dir <- .qv333_pool$dir
  if (!is.null(dir) && dir.exists(dir)) qv333_touch(file.path(dir, 'stop'))
  .qv333_pool$dir <- NULL; .qv333_pool$workers <- character()
  invisible(NULL)
}
# name kept for qval_bridge.R, which stops the workers at the end of a run
qv332_stop_cluster <- function() qv333_stop_pool()

# Runs worker function `fun_name`(b, job) for b = 1..n and returns the list of
# results in replicate order (same contract as dev.332).
qv332_boot_map <- function(n, fun_name, job, label) {
  out <- vector('list', n); if (n < 1L) return(out)
  f <- get(fun_name, mode='function')
  serial <- function(idx) lapply(idx, function(b) f(b, job))
  dir <- qv333_pool_ready()
  qv332_progress(label, 0L, n)
  if (is.null(dir)) {
    done <- 0L
    while (done < n) {
      idx <- seq.int(done + 1L, min(n, done + 10L))
      out[idx] <- serial(idx); done <- max(idx); qv332_progress(label, done, n)
    }
    return(out)
  }
  .qv333_pool$gen <- .qv333_pool$gen + 1L; gen <- as.character(.qv333_pool$gen)
  w <- max(1L, length(.qv333_pool$workers))
  size <- max(1L, min(5L, ceiling(n / (8L * w))))
  blocks <- split(seq_len(n), ceiling(seq_len(n) / size))
  jf <- file.path(dir, paste0('job_', gen, '.rds'))
  saveRDS(list(fun=fun_name, job=job), paste0(jf, '.part'), compress=FALSE)
  file.rename(paste0(jf, '.part'), jf)
  for (k in seq_along(blocks)) {
    tf <- file.path(dir, sprintf('task_%s_%d.rds', gen, k))
    saveRDS(blocks[[k]], paste0(tf, '.part'), compress=FALSE); file.rename(paste0(tf, '.part'), tf)
  }
  pending <- seq_along(blocks); done_n <- 0L; last_beat <- 0; t_start <- Sys.time(); seen_alive <- FALSE
  while (length(pending)) {
    now <- as.numeric(Sys.time())
    if (now - last_beat >= 2) { qv333_touch(file.path(dir, 'heartbeat.txt')); last_beat <- now }
    got <- FALSE
    for (k in pending) {
      rf <- file.path(dir, sprintf('res_%s_%d.rds', gen, k))
      if (!file.exists(rf)) next
      r <- tryCatch(readRDS(rf), error=function(e) NULL); unlink(rf)
      if (is.null(r) || !isTRUE(r$ok)) {
        if (!is.null(r$error)) message('QVAL333_WORKER_BLOCK_FAILED: ', r$error)
        r <- list(res=serial(blocks[[k]]))
      }
      out[blocks[[k]]] <- r$res; pending <- setdiff(pending, k); done_n <- done_n + length(blocks[[k]]); got <- TRUE
    }
    if (got) { qv332_progress(label, done_n, n); next }
    alive <- vapply(.qv333_pool$workers, function(wid) qv333_worker_alive(dir, wid), logical(1))
    if (any(alive)) seen_alive <- TRUE
    waited <- as.numeric(difftime(Sys.time(), t_start, units='secs'))
    if (!any(alive) && (seen_alive || waited > 90)) {
      # no worker answers: finish the remaining blocks here
      message('QVAL333_WORKERS_UNAVAILABLE: finishing serially')
      .qv333_pool$failed <- TRUE
      for (k in pending) {
        unlink(file.path(dir, sprintf('task_%s_%d.rds', gen, k)))
        out[blocks[[k]]] <- serial(blocks[[k]]); done_n <- done_n + length(blocks[[k]])
        qv332_progress(label, done_n, n)
      }
      pending <- integer()
      qv333_stop_pool()
      break
    }
    Sys.sleep(0.05)
  }
  unlink(jf)
  out
}

# psych::polychoric(correct=.5, global=TRUE) equivalent for complete or
# pairwise data of homogeneous ordered items, via lavaan::lavCor.
qv332_polychoric_fast <- function(x, smooth=FALSE) {
  x <- as.data.frame(x)
  R <- suppressWarnings(lavaan::lavCor(x,ordered=names(x),missing='pairwise',output='cor'))
  R <- unclass(as.matrix(R)); dimnames(R) <- list(names(x),names(x))
  if(isTRUE(smooth) && all(is.finite(R)) && requireNamespace('psych',quietly=TRUE)) R <- suppressWarnings(psych::cor.smooth(R))
  R
}

# Same coefficients as qv_cfa_shared_construct_reliability() (ordinal alpha and
# observed-score omega), computed for one bootstrap replicate.
qv332_reliability_replicate_values <- function(x, ordinal=FALSE, item_types=NULL) {
  x <- as.data.frame(lapply(as.data.frame(x),function(z)as.numeric(as.character(z))))
  x <- x[stats::complete.cases(x),,drop=FALSE]
  k <- ncol(x); out <- c(ordinal_alpha=NA_real_,omega=NA_real_)
  if(k<2L || nrow(x)<k+3L) return(out)
  ordered_cols <- if(!is.null(item_types)) qv_cfa_shared_ordered_items(item_types,names(x)) else if(isTRUE(ordinal)) names(x) else character()
  homogeneous_categorical <- length(ordered_cols)==ncol(x)
  if(homogeneous_categorical) {
    S <- tryCatch(qv332_polychoric_fast(x,smooth=TRUE),error=function(e)NULL)
    if(!is.null(S) && all(is.finite(S)) && sum(S)>0) out['ordinal_alpha'] <- k/(k-1)*(1-k/sum(S))
  }
  if(k<3L) return(out)
  items <- names(x); formula <- paste0('QVAL_OMEGA =~ ',paste(items,collapse=' + '))
  ft <- tryCatch(suppressWarnings(lavaan::cfa(model=formula,data=x,
    estimator=if(length(ordered_cols))'WLSMV' else 'MLR',
    ordered=if(length(ordered_cols))ordered_cols else NULL,missing='listwise',
    std.lv=TRUE,auto.fix.first=FALSE,parameterization='delta',se='none',test='none',warn=FALSE)),error=function(e)NULL)
  if(is.null(ft) || !isTRUE(tryCatch(lavaan::lavInspect(ft,'converged'),error=function(e)FALSE))) return(out)
  std <- tryCatch(lavaan::lavInspect(ft,'std'),error=function(e)NULL)
  est <- tryCatch(lavaan::lavInspect(ft,'est'),error=function(e)NULL)
  if(is.null(std) || is.null(est)) return(out)
  ls <- as.numeric(std$lambda[items,1])
  if(!length(ordered_cols)) {
    lam <- as.numeric(est$lambda[items,1]); th <- as.numeric(diag(est$theta)[items]); psi <- as.numeric(est$psi[1,1])
    if(all(is.finite(c(lam,th,psi))) && all(th>=0)) out['omega'] <- psi*sum(lam)^2/(psi*sum(lam)^2+sum(th))
  } else if(homogeneous_categorical && requireNamespace('pbivnorm',quietly=TRUE)) {
    tau <- est$tau
    thr <- lapply(items,function(v) as.numeric(tau[grep(paste0('^',v,'\\|t'),rownames(tau)),1]))
    out['omega'] <- tryCatch(qv315_green_yang_omega(ls,thr),error=function(e)NA_real_)
  }
  out
}

qv332_worker_reliability <- function(b, job) {
  # job$tasks: list of per-factor tasks; b indexes (task, replicate) pairs.
  t <- job$map[b,1L]; r <- job$map[b,2L]; task <- job$tasks[[t]]
  dx <- task$d[task$idx[[r]],,drop=FALSE]
  a1 <- if(exists('qv_cfa_shared_alpha',mode='function'))qv292_numeric(qv_cfa_shared_alpha(dx)) else qv292_score_alpha(dx)
  a2 <- if(exists('qv_cfa_shared_standardized_alpha',mode='function'))qv292_numeric(qv_cfa_shared_standardized_alpha(dx)) else qv292_score_alpha(dx,TRUE)
  more <- tryCatch(qv332_reliability_replicate_values(dx,ordinal=task$ordered_ok,item_types=task$itypes),error=function(e)c(NA_real_,NA_real_))
  c(a1,a2,qv292_numeric(more[1]),qv292_numeric(more[2]))
}

qv292_reliability_ci <- function(scored, factor_map, item_types=NULL, B=200L, seed=292L) {
  empty<-data.frame(Factor=character(),Alpha_Low=numeric(),Alpha_High=numeric(),Std_Alpha_Low=numeric(),Std_Alpha_High=numeric(),
    Ordinal_Alpha_Low=numeric(),Ordinal_Alpha_High=numeric(),Omega_Low=numeric(),Omega_High=numeric(),Valid_Replicates=integer(),stringsAsFactors=FALSE)
  if(!is.data.frame(scored)||!is.data.frame(factor_map)||!nrow(factor_map))return(empty)
  B<-as.integer(B); min_valid<-ceiling(.8*B); set.seed(seed)
  # Resample indices are drawn here, in the same order as in dev.292-331.
  tasks<-list(); facs<-character()
  for(f in unique(as.character(factor_map$Factor))){
    items<-unique(as.character(factor_map$Item[factor_map$Factor==f]));
    cols<-if(all(paste0(items,'__SCORED')%in%names(scored)))paste0(items,'__SCORED') else items  # dev.355: reverse-scored columns first (raw columns gave wrong CIs for reverse-keyed items)
    if(!all(cols%in%names(scored))||length(items)<2L)next
    d<-as.data.frame(lapply(scored[,cols,drop=FALSE],function(x)suppressWarnings(as.numeric(as.character(x)))))
    names(d)<-items; d<-d[stats::complete.cases(d),,drop=FALSE]
    itypes<-if(!is.null(item_types))item_types[items] else NULL
    ordered_ok<-!is.null(itypes)&&length(itypes)==length(items)&&all(toupper(itypes)%in%c('BINARY','ORDINAL'))
    idx<-if(nrow(d)>=20L) lapply(seq_len(B),function(j)sample.int(nrow(d),nrow(d),replace=TRUE)) else list()
    facs<-c(facs,f); tasks[[length(tasks)+1L]]<-list(d=d,idx=idx,itypes=itypes,ordered_ok=ordered_ok)
  }
  if(!length(tasks)) return(empty)
  map<-do.call(rbind,lapply(seq_along(tasks),function(t) if(length(tasks[[t]]$idx)) cbind(t,seq_along(tasks[[t]]$idx)) else NULL))
  vals_all<-lapply(seq_along(tasks),function(t)matrix(NA_real_,nrow=B,ncol=4L))
  if(!is.null(map) && nrow(map)) {
    old_per<-options(qv340_progress_per=B); on.exit(options(old_per),add=TRUE)
    res<-qv332_boot_map(nrow(map),'qv332_worker_reliability',list(tasks=tasks,map=map),paste0('reliability, ',length(tasks),if(length(tasks)==1L)' scale' else ' scales',' x ',B))
    options(old_per)
    for(i in seq_len(nrow(map))) { v<-res[[i]]; if(is.numeric(v)&&length(v)==4L) vals_all[[map[i,1]]][map[i,2],]<-v }
  }
  res<-lapply(seq_along(tasks),function(t){
    vals<-vals_all[[t]]
    cis<-lapply(seq_len(4L),function(k)qv292_percentile(vals[,k],min_valid))
    data.frame(Factor=facs[t],Alpha_Low=cis[[1]][1],Alpha_High=cis[[1]][2],Std_Alpha_Low=cis[[2]][1],Std_Alpha_High=cis[[2]][2],
      Ordinal_Alpha_Low=cis[[3]][1],Ordinal_Alpha_High=cis[[3]][2],Omega_Low=cis[[4]][1],Omega_High=cis[[4]][2],Valid_Replicates=sum(is.finite(vals[,1])),stringsAsFactors=FALSE)
  })
  do.call(rbind,res)
}

# Model bootstrap for model-derived AVE/CR. Never replace an unavailable model
# bootstrap with an observed-score or Wald CI for a different estimand.
qv332_ave_cr_metric <- function(obj, factors, factor_map) {
  std<-tryCatch(lavaan::standardizedSolution(obj,type='std.all',se=FALSE),error=function(e)NULL)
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

qv332_worker_ave_cr <- function(b, job) {
  # One lavaan bootstrap replicate (lavaan's own resampling and refit
  # machinery), with a per-replicate seed fixed in the main process.
  set.seed(job$seeds[b])
  bb<-tryCatch(suppressWarnings(lavaan::bootstrapLavaan(job$fit,R=1L,type='ordinary',
    FUN=function(o)qv332_ave_cr_metric(o,job$factors,job$factor_map))),error=function(e)NULL)
  k<-2L*length(job$factors)
  if(is.null(bb)||is.null(dim(bb))||nrow(bb)!=1L||ncol(bb)!=k) return(rep(NA_real_,k))
  as.numeric(bb[1,])
}

qv292_model_ave_cr_ci <- function(fit, factor_map, B=200L, seed=293L) {
  empty<-data.frame(Factor=character(),AVE_Low=numeric(),AVE_High=numeric(),CR_Low=numeric(),CR_High=numeric(),stringsAsFactors=FALSE)
  if(is.null(fit)||!is.data.frame(factor_map)||!nrow(factor_map)||!requireNamespace('lavaan',quietly=TRUE))return(empty)
  factors<-unique(as.character(factor_map$Factor)); B<-as.integer(B)
  set.seed(seed); seeds<-sample.int(.Machine$integer.max,B)
  fm<-data.frame(Factor=as.character(factor_map$Factor),Item=as.character(factor_map$Item),stringsAsFactors=FALSE)
  # dev.353: the replicate statistic needs only standardized point estimates,
  # so refits skip standard errors, robust test and baseline model. Same
  # resamples, same estimates; only the unused extras are not computed.
  fit_boot<-fit
  if(methods::is(fit_boot,'lavaan')) { fit_boot@Options$se<-'none'; fit_boot@Options$test<-'none'; fit_boot@Options$baseline<-FALSE }
  res<-tryCatch(qv332_boot_map(B,'qv332_worker_ave_cr',list(fit=fit_boot,factors=factors,factor_map=fm,seeds=seeds),'AVE and CR'),error=function(e)NULL)
  b<-if(is.null(res)) NULL else do.call(rbind,lapply(res,function(v) if(is.numeric(v)&&length(v)==2L*length(factors)) v else rep(NA_real_,2L*length(factors))))
  if(is.null(b)||is.null(dim(b))||ncol(b)!=2L*length(factors))return(data.frame(Factor=factors,AVE_Low=NA_real_,AVE_High=NA_real_,CR_Low=NA_real_,CR_High=NA_real_,stringsAsFactors=FALSE))
  z<-lapply(seq_along(factors),function(i){a<-qv292_percentile(b[,2*i-1],ceiling(.8*B));c<-qv292_percentile(b[,2*i],ceiling(.8*B));data.frame(Factor=factors[i],AVE_Low=a[1],AVE_High=a[2],CR_Low=c[1],CR_High=c[2],stringsAsFactors=FALSE)})
  do.call(rbind,z)
}

# dev.292 revision 1 — discriminant evidence intervals for Guided Original and Revised CFA.
# Latent r: delta-method confidence limits of the fitted standardized latent covariance.
# HTMT: nonparametric respondent bootstrap, re-estimating the same item correlation
# basis (Pearson/polychoric/mixed) and the same item membership on each resample.
# Unavailable CIs remain NA; never substitute Fisher-z observed correlations for latent r.
# dev.332: homogeneous ordinal/binary sets use lavaan::lavCor inside the bootstrap
# (same polychoric estimand as psych::polychoric(correct=.5, global=TRUE, smooth=FALSE)).
qv332_htmt_matrix_boot <- function(z, ordered, types) {
  ordered_cols <- if(!is.null(types)) qv_cfa_shared_ordered_items(types,names(z)) else if(isTRUE(ordered)) names(z) else character()
  if(length(ordered_cols) && length(ordered_cols)==ncol(z)) {
    observed <- lapply(z,function(v) sort(unique(v[is.finite(v)])))
    if(any(vapply(observed,length,integer(1))<2L)) stop('HTMT unavailable: an item has fewer than two observed categories')
    R <- qv332_polychoric_fast(z,smooth=FALSE)
    if(!identical(dim(R),c(ncol(z),ncol(z))) || any(!is.finite(R)) || max(abs(R-t(R)))>1e-7 || any(abs(R[upper.tri(R)])>1+1e-7))
      stop('HTMT item-correlation matrix is incomplete or invalid')
    return(R)
  }
  qv_cfa_shared_htmt_matrix(z,ordinal=ordered,item_types=types)
}

qv332_worker_htmt <- function(b, job) {
  z <- job$d[job$idx[[b]],,drop=FALSE]
  out <- rep(NA_real_,nrow(job$pairs))
  M <- tryCatch(qv332_htmt_matrix_boot(z,job$ordered,job$types),error=function(e)NULL)
  if(is.null(M)||any(!is.finite(M))) return(out)
  for(j in seq_len(nrow(job$pairs))){
    a<-job$membership[[job$pairs$Factor_1[j]]];bb<-job$membership[[job$pairs$Factor_2[j]]]
    if(length(a)<2L||length(bb)<2L||length(intersect(a,bb)))next
    value<-tryCatch(qv_cfa_shared_htmt(M,a,bb),error=function(e)NA_real_)
    if(length(value)==1L&&is.finite(value))out[j]<-value
  }
  out
}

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
  cols<-if(all(paste0(items,'__SCORED')%in%names(scored)))paste0(items,'__SCORED') else items  # dev.355: reverse-scored columns first (raw columns gave wrong CIs for reverse-keyed items)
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
  idx<-lapply(seq_len(B),function(b)sample.int(nrow(d),nrow(d),replace=TRUE))
  res<-qv332_boot_map(B,'qv332_worker_htmt',list(d=d,idx=idx,ordered=ordered,types=types,membership=membership,
    pairs=out[,c('Factor_1','Factor_2')]),'HTMT')
  boot<-do.call(rbind,lapply(res,function(v) if(is.numeric(v)&&length(v)==nrow(out)) v else rep(NA_real_,nrow(out))))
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
