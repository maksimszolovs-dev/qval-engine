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

# QVal Manual Block I — independent descriptive / item / alpha engine.
# Does not invoke or modify the guided scientific workflow.
suppressPackageStartupMessages({library(jsonlite); library(readxl)})
args <- commandArgs(trailingOnly=TRUE)
arg <- function(k) {i<-match(k,args); if(is.na(i)||i==length(args)) return(NULL); args[[i+1L]]}
result_path <- arg('--result')
# Load the SAME correlation implementation used by the canonical Guided EFA.
qv_manual_script_arg <- grep('^--file=',commandArgs(trailingOnly=FALSE),value=TRUE)
qv_manual_script_dir <- if(length(qv_manual_script_arg))
  dirname(normalizePath(sub('^--file=','',qv_manual_script_arg[[1]]),winslash='/',mustWork=TRUE)) else getwd()
qv_efa_shared_path <- file.path(qv_manual_script_dir,'..','canonical','qval-program-v1.14.1','_SYSTEM_DO_NOT_EDIT','R','00_efa_correlation_shared.R')
if (file.exists(qv_efa_shared_path)) source(qv_efa_shared_path,local=TRUE)
qv_efa_pa_shared_path <- file.path(dirname(qv_efa_shared_path),'00_efa_parallel_shared.R')
if (!file.exists(qv_efa_pa_shared_path)) stop('Shared EFA parallel-analysis module is missing.')
source(qv_efa_pa_shared_path,local=TRUE)
qv_cfa_shared_path <- file.path(dirname(qv_efa_shared_path),'00_cfa_shared.R')
if (!file.exists(qv_cfa_shared_path)) stop('Shared CFA engine missing')
source(qv_cfa_shared_path,local=TRUE)
source(file.path(qv_manual_script_dir,'qval_cfa_precision_v292.R'),local=TRUE)
source(file.path(qv_manual_script_dir,'qval_admissibility_v307.R'),local=TRUE)
source(file.path(qv_manual_script_dir,'qval_test_retest_shared_v293.R'),local=TRUE)
source(file.path(qv_manual_script_dir,'qval_longitudinal_shared_v294.R'),local=TRUE)
source(file.path(qv_manual_script_dir,'qval_score_core_v284.R'),local=TRUE)
source(file.path(qv_manual_script_dir,'qval_group_regression_v284.R'),local=TRUE)
source(file.path(qv_manual_script_dir,'qval_association_core_v284.R'),local=TRUE)
if (!exists('qv_efa_shared_parallel',mode='function')) stop('Shared EFA parallel-analysis function unavailable.')

# Temporary diagnostic instrumentation. Aggregate-only evidence; never copy raw
# participant rows to the diagnostic bundle. The host writes the bundle to Desktop.
.qv_diag <- new.env(parent=emptyenv())
.qv_diag$stage <- 'initialization'
.qv_diag$events <- list()
.qv_diag$warnings <- list()
.qv_diag$started <- Sys.time()
qv_stage <- function(stage, details=list()) {
  .qv_diag$stage <- stage
  .qv_diag$events[[length(.qv_diag$events)+1L]] <- list(
    stage=stage, elapsed_seconds=round(as.numeric(difftime(Sys.time(),.qv_diag$started,units='secs')),3), details=details)
}
qv_stage_base <- qv_stage
qv_stage <- function(stage, details=list()) {
  qv_stage_base(stage, details)
  msg <- tryCatch(qv360_stage_message(stage, details), error=function(e) NULL)
  if (!is.null(msg)) qv_desktop_progress(stage, msg)
  invisible(NULL)
}
# dev.360: live progress for the Manual waiting window. The Desktop host passes a
# file path in QVAL_PROGRESS_FILE and polls it; each qv_stage() with a plain-English
# message, and every bootstrap replicate counter (qv332_progress), is written there.
# Progress output never changes any result.
qv360_progress_file <- Sys.getenv('QVAL_PROGRESS_FILE', '')
qv_desktop_progress <- function(stage, message = '') {
  if (!nzchar(qv360_progress_file)) return(invisible(FALSE))
  try(jsonlite::write_json(list(stage = stage, message = message), qv360_progress_file, auto_unbox = TRUE), silent = TRUE)
  invisible(TRUE)
}
qv360_stage_message <- function(stage, details) {
  d <- function(k) { v <- details[[k]]; if (is.null(v) || !length(v)) '' else as.character(v[[1]]) }
  if (startsWith(stage, 'consistency.construct.')) return(paste0('Construct ', sub('^consistency\\.construct\\.', '', stage), ' finished.'))
  switch(stage,
    'input.read_config' = 'Reading the data file.',
    'input.item_validation_complete' = 'Data checked. Starting the analysis.',
    'descriptive.advanced.start' = 'Computing item statistics and correlations.',
    'efa.prepare' = 'Preparing the EFA.',
    'efa.polychoric_start' = 'Computing polychoric correlations.',
    'efa.correlation_matrix' = 'Correlation matrix ready.',
    'efa.retention_start' = 'Parallel analysis: comparing eigenvalues with simulated random data.',
    'efa.retention_results' = 'Number of factors suggested. Fitting the factor models.',
    'efa.factor_model_start' = paste0('Fitting the ', d('factors'), '-factor model.'),
    'cfa.prepare' = 'Preparing the CFA model.',
    'cfa.estimate' = 'Estimating the CFA model.',
    'cfa.fit_statistics' = 'Fit indices ready. Checking admissibility.',
    'cfa.supplementary_start' = 'Computing reliability, AVE/CR, HTMT and ESEM.',
    'cfa.htmt_polychoric_start' = 'HTMT: computing polychoric correlations.',
    'cfa.htmt_bootstrap' = 'HTMT confidence intervals finished.',
    'cfa.esem_fit_statistics' = 'ESEM finished.',
    'consistency.prepare' = 'Preparing the constructs.',
    'kg.prepare' = 'Checking the groups.',
    'kg.assumptions_complete' = paste0('Assumption checks finished: ', d('outcome'), '.'),
    'kg.outcome_complete' = paste0('Group comparison finished: ', d('outcome'), '.'),
    'criterion.pair_complete' = paste0('Finished: ', d('score'), ' with ', d('criterion'), '.'),
    'mi.start' = 'Preparing the groups.',
    'mi.fit_start' = 'Fitting the invariance models (configural, metric, scalar, strict).',
    'mi.dif_start' = 'Item DIF: testing each item.',
    'test_retest.complete' = 'Test-retest results ready.',
    'longitudinal.start' = 'Matching participants and computing change scores.',
    NULL)
}
qv_warn <- function(message) {
  .qv_diag$warnings[[length(.qv_diag$warnings)+1L]] <- list(
    stage=.qv_diag$stage, message=as.character(message))
}
qv_metric <- function(component, status, reason=NULL, details=list()) {
  qv_stage(paste0('metric.',component),c(list(status=status,reason=reason),details))
}
qv_packages <- function() {
  nm <- c('R','psych','lavaan','jsonlite','readxl')
  out <- lapply(nm,function(x) if(x=='R') as.character(getRversion()) else
    if(requireNamespace(x,quietly=TRUE)) as.character(utils::packageVersion(x)) else NULL)
  names(out) <- nm; out
}
qv_diagnostics <- function() list(schema='qval-manual-diagnostics-v1',
  last_stage=.qv_diag$stage,
  elapsed_seconds=round(as.numeric(difftime(Sys.time(),.qv_diag$started,units='secs')),3),
  packages=qv_packages(),events=.qv_diag$events,warnings=.qv_diag$warnings,
  privacy='Aggregate metadata only; no raw questionnaire responses or participant identifiers are included.')
qv_matrix_diag <- function(R) {
  E<-tryCatch(eigen(R,symmetric=TRUE,only.values=TRUE)$values,error=function(e)NULL)
  list(dimension=dim(R)[1],nonfinite=sum(!is.finite(R)),min_eigenvalue=if(length(E))min(E) else NULL,
       max_eigenvalue=if(length(E))max(E) else NULL,
       maximum_absolute_offdiagonal=if(ncol(R)>1L) max(abs(R[upper.tri(R)]),na.rm=TRUE) else NULL)
}
fail <- function(message) stop(message, call.=FALSE)
# 1.0.1: messages about unusable items always name the items. Returns the names of the
# items without any valid response (empty) and with only one observed value (constant).
qv368_item_problems <- function(x) {
  u <- vapply(seq_len(ncol(x)),function(j){v<-x[,j];length(unique(v[is.finite(v)]))},integer(1))
  list(empty=colnames(x)[u==0L],constant=colnames(x)[u==1L])
}
qv368_names <- function(z) paste(z,collapse=', ')
qv368_stop_unusable <- function(x, analysis, complete=FALSE) {
  p <- qv368_item_problems(x); m <- character()
  if(length(p$empty)) m <- c(m,paste0('No valid responses in: ',qv368_names(p$empty),'.'))
  if(length(p$constant)) m <- c(m,paste0(if(complete) 'Among participants who answered all selected items, everyone gave the same response to: ' else 'All responses are the same (zero variance) in: ',qv368_names(p$constant),'.'))
  if(length(m)) fail(paste0(analysis,' cannot run. ',paste(m,collapse=' '),' Check the data and the missing codes, or remove the item(s) from the analysis.'))
  invisible(NULL)
}
# 1.0.1: warnings about the data that do not stop the analysis (shown above the Manual results).
qv368_data_warnings <- function(x, module, df, id_column=NULL) {
  out <- character()
  if(length(id_column)==1L && !is.na(id_column) && nzchar(id_column) && id_column %in% names(df) && !module %in% c('test_retest','longitudinal')) {
    id <- trimws(as.character(df[[id_column]])); id <- id[!is.na(id)&nzchar(id)]
    tab <- table(id); rep_id <- names(tab)[tab>1L]
    if(length(rep_id)) out <- c(out,sprintf('Repeated participant ID in %s: %s%s. QVal treated every row as a different person. If a row was entered twice, delete the copy. If the file holds several time points, analyze one time point at a time.',
      id_column,paste(sprintf('%s (%d rows)',utils::head(rep_id,10L),as.integer(tab[utils::head(rep_id,10L)])),collapse=', '),
      if(length(rep_id)>10L) sprintf(' and %d more',length(rep_id)-10L) else ''))
  }
  if(module %in% c('efa','cfa','consistency') && ncol(x)>1L) {
    pairs <- character()
    for(j in seq_len(ncol(x)-1L)) for(k in seq.int(j+1L,ncol(x))) {
      ok <- is.finite(x[,j])&is.finite(x[,k])
      if(sum(ok)>=10L && length(unique(x[ok,j]))>1L && all(x[ok,j]==x[ok,k])) pairs <- c(pairs,paste(colnames(x)[j],'and',colnames(x)[k]))
    }
    if(length(pairs)) out <- c(out,paste0('Identical items: ',paste(pairs,collapse='; '),'. Everyone who answered both items gave the same response to them, so the second item adds no information and can create an artificial factor or raise reliability. Check whether a column was copied by mistake, and keep only one item of each pair.'))
  }
  out
}

# dev.315: honest stop for a non-positive-definite EFA matrix ------------------
# QVal does not smooth a non-positive-definite (NPD) matrix for EFA: with SMC-
# reduced parallel analysis, the suggested number of factors then depends on the
# arbitrary smoothing tolerance. Instead, EFA stops and names the likely causes
# so that the analyst can revise the item set. Defined identically in the
# factorability and EFA overlays and in Manual core (same body).
qv315_npd_diagnosis <- function(R, item_data = NULL) {
  R <- as.matrix(R); p <- ncol(R)
  items <- colnames(R); if (is.null(items)) items <- rownames(R)
  if (is.null(items)) items <- paste0("Item", seq_len(p))
  ev <- tryCatch(eigen((R + t(R)) / 2, symmetric = TRUE), error = function(e) NULL)
  min_eig <- if (!is.null(ev)) min(ev$values) else NA_real_
  nonpos <- if (!is.null(ev)) which(ev$values <= 1e-8) else integer()
  involved <- character()
  if (length(nonpos)) {
    share <- rowSums(ev$vectors[, nonpos, drop = FALSE]^2) / length(nonpos)
    ord <- order(share, decreasing = TRUE)
    involved <- items[ord][share[ord] >= 0.10]
  }
  pair_txt <- character()
  if (p >= 2L) for (i in 1:(p - 1L)) for (j in (i + 1L):p) {
    r <- R[i, j]
    if (is.finite(r) && abs(r) >= .90) pair_txt <- c(pair_txt, sprintf("%s-%s (r = %.2f)", items[i], items[j], r))
  }
  sparse <- character(); min_pair_n <- NA_integer_
  if (!is.null(item_data) && all(items %in% names(item_data))) {
    d <- item_data[, items, drop = FALSE]
    for (it in items) {
      x <- suppressWarnings(as.numeric(d[[it]])); x <- x[is.finite(x)]
      if (length(x) && length(unique(x)) <= 10L) {
        tab <- table(x)
        if (min(tab) < 5L || min(tab) / length(x) < .03) sparse <- c(sparse, it)
      }
    }
    ok <- !is.na(as.matrix(d)); pn <- crossprod(ok)
    min_pair_n <- as.integer(min(pn[upper.tri(pn)]))
  }
  msg <- paste0(
    "EFA stopped: the inter-item correlation matrix is not positive definite (minimum eigenvalue = ",
    formatC(min_eig, format = "f", digits = 4), "; ", length(nonpos), " non-positive eigenvalue(s)). ",
    "QVal does not smooth the matrix for EFA, because the number of factors suggested by parallel analysis ",
    "would then depend on an arbitrary smoothing threshold.",
    if (length(involved)) paste0(" Items most involved: ", paste(involved, collapse = ", "), ".") else "",
    if (length(pair_txt)) paste0(" Near-duplicate pairs (|r| >= .90): ", paste(pair_txt, collapse = "; "), ".") else "",
    if (length(sparse)) paste0(" Items with sparse response categories (< 5 responses or < 3%): ", paste(sparse, collapse = ", "), ".") else "",
    if (is.finite(min_pair_n)) paste0(" Smallest pairwise N = ", min_pair_n, ".") else "")
  action <- paste0(
    "Review the listed items: keep one item from each redundant pair (or justify keeping both), ",
    "consider merging sparse adjacent categories if this is substantively defensible, ",
    "check for pairwise missingness patterns, then rerun. A larger development sample also helps.")
  list(message = msg, action = action, min_eig = min_eig, n_nonpos = length(nonpos),
       involved = involved, near_duplicates = pair_txt, sparse = sparse, min_pair_n = min_pair_n)
}
read_data <- function(path, sheet=NULL) {
  if (!file.exists(path)) fail('Source data file does not exist.')
  ext<-tolower(tools::file_ext(path))
  if(ext=='csv') return(utils::read.csv(path, check.names=FALSE, stringsAsFactors=FALSE, na.strings=c('', 'NA')))
  if(!ext %in% c('xlsx','xls')) fail('Only CSV, XLS and XLSX are supported.')
  sheets<-readxl::excel_sheets(path)
  if (!length(sheets)) fail('No worksheets in input file.')
  if (!is.null(sheet) && nzchar(sheet)) {
    if (!sheet %in% sheets) fail('Selected worksheet was not found.')
    pick<-sheet
  } else {
    scores<-vapply(sheets, function(s) {
      x<-tryCatch(readxl::read_excel(path,sheet=s,n_max=50,.name_repair='minimal'),error=function(e) NULL)
      if(is.null(x)) -Inf else ncol(x)*1000+nrow(x)
    },numeric(1)); pick<-sheets[[which.max(scores)]]
  }
  out<-as.data.frame(readxl::read_excel(path,sheet=pick,.name_repair='minimal'),stringsAsFactors=FALSE)
  attr(out,'source_sheet')<-pick; out
}

# Ordinal lavCor route for Manual EFA and ordinal alpha. HTMT uses qv_cfa_shared_htmt_matrix.
# dev.338: ULSMV (unweighted least squares, mean- and variance-adjusted test) as
# an alternative to WLSMV for ordinal/mixed Manual CFA and ESEM. Both use the
# polychoric/polyserial matrix and the same scaled-shifted model test and robust
# fit indices; ULSMV weights all residual correlations equally, which can be more
# stable in small samples (Forero, Maydeu-Olivares & Gallardo-Pujol, 2009).
# The canonical shared fit accepts only ML/MLR/WLSMV, so ULSMV is fitted here
# with exactly the same lavaan options; everything else is shared.
qv338_categorical_estimator <- function(estimator) isTRUE(estimator %in% c('WLSMV','ULSMV'))
qv338_cfa_fit <- function(model, data, estimator, missing, ordered=NULL, scaling='marker', parameterization='delta') {
  if(!identical(estimator,'ULSMV'))
    return(qv_cfa_shared_fit(model=model,data=data,estimator=estimator,missing=missing,ordered=ordered,scaling=scaling,parameterization=parameterization))
  if(is.null(ordered)) stop('ULSMV requires ordered indicators')
  if(!missing %in% c('listwise','pairwise')) stop('ULSMV supports listwise or pairwise missingness')
  if(!scaling %in% c('marker','unit')) stop('Unsupported CFA scaling')
  if(!parameterization %in% c('delta','theta')) stop('Unsupported parameterization')
  lav_warnings <- character()
  fit <- withCallingHandlers(
    lavaan::cfa(model=model, data=data, estimator='ULSMV',
                ordered=ordered, missing=missing, std.lv=(scaling=='unit'),
                auto.fix.first=(scaling=='marker'),
                parameterization=parameterization, warn=TRUE),
    warning=function(w) {lav_warnings <<- c(lav_warnings, conditionMessage(w)); invokeRestart('muffleWarning')})
  attr(fit,'qv_cfa_warnings') <- unique(lav_warnings)
  attr(fit,'qv_cfa_recipe') <- list(estimator='ULSMV',missing=missing,ordered=as.character(ordered),
    scaling=scaling,parameterization=parameterization,model_syntax=model,
    lavaan_version=as.character(utils::packageVersion('lavaan')))
  fit
}
# Same test/fit selection as WLSMV (scaled-shifted test primary, robust indices).
qv338_cfa_fits <- function(fit, variant='auto', estimator=NULL) {
  m <- qv_cfa_shared_fits(fit, variant=variant, estimator=if(identical(estimator,'ULSMV'))'WLSMV' else estimator)
  if(identical(estimator,'ULSMV')) m$estimator <- 'ULSMV'
  m
}

# Two-stage lavaan estimator; no silent smoothing or Pearson substitution.
qv_ordinal_cor <- function(data, context='ordinal', missing='listwise', trace=TRUE) {
  if(!requireNamespace('lavaan',quietly=TRUE)) stop('lavaan is required for ordinal correlations.')
  d <- as.data.frame(data)
  if(ncol(d)<2L) stop('At least two ordinal items are required.')
  for(nm in names(d)) {
    v <- suppressWarnings(as.numeric(as.character(d[[nm]])))
    obs <- sort(unique(v[is.finite(v)]))
    if(length(obs)<2L) stop(paste(nm,'has fewer than two observed categories.'))
    if(length(obs)>10L) stop(paste(nm,'has more than ten categories; ordinal two-stage correlation is outside this release.'))
    d[[nm]] <- ordered(v, levels=obs)
  }
  if(trace) qv_stage(paste0(context,'.lavCor_start'),list(items=names(d),n=nrow(d),
    estimator='two.step',missing=missing,cor_smooth=FALSE))
  R <- tryCatch(lavaan::lavCor(d,ordered=names(d),missing=missing,
                    estimator='two.step',se='none',test='none',
                    cor.smooth=FALSE,output='cor'),error=function(e) {
       if(trace) qv_metric(paste0(context,'.lavCor'),'Unavailable',conditionMessage(e));stop(e)
     })
  R <- as.matrix(R)
  if(!identical(dim(R),c(ncol(d),ncol(d))) || any(!is.finite(R)))
    stop('lavCor returned missing, nonfinite, or incomplete ordinal correlations.')
  if(max(abs(R-t(R)))>1e-7 || max(abs(diag(R)-1))>1e-6 ||
     any(abs(R[upper.tri(R)])>1+1e-7))
    stop('lavCor returned a numerically invalid correlation matrix.')
  dimnames(R) <- list(names(d),names(d))
  if(trace) qv_stage(paste0(context,'.lavCor_finished'),qv_matrix_diag(R))
  R
}

# Velicer original MAP: residualize the correlation matrix on the first k
# principal components; average squared OFF-DIAGONAL partial correlations.
# Includes k=0, whose minimum is a legitimate zero-factor recommendation.
qv_velicer_map <- function(R) {
  p <- ncol(R)
  eig <- eigen(R, symmetric=TRUE)
  out <- rep(NA_real_, p)
  for (k in 0:(p-1L)) {
    residual <- R
    if (k > 0L) {
      vk <- eig$vectors[,seq_len(k),drop=FALSE]
      residual <- R - vk %*% diag(eig$values[seq_len(k)], nrow=k) %*% t(vk)
    }
    d <- diag(residual)
    if (any(!is.finite(d)) || any(d <= 1e-10)) next
    partial <- residual / outer(sqrt(d),sqrt(d))
    out[k+1L] <- mean(partial[lower.tri(partial)]^2)
  }
  if (all(!is.finite(out))) stop('MAP residual-correlation matrices are degenerate.')
  list(scores=out, suggested=which.min(replace(out,!is.finite(out),Inf))-1L)
}
# Version-independent common-factor parallel analysis. The 95th-percentile
# reference is calculated explicitly from simulated reduced correlation matrices,
# not psych::fa.parallel()$fa.sim (which is a mean in some psych releases).
# Reduced diagonals use squared multiple correlations (SMC). For polychoric R,
# this Gaussian-null reference is NOT category-preserving ordinal PA.
qv_parallel <- function(R, xx, fm, correlation, n_eff, niter, seed) {
  qv_efa_shared_parallel(R=R,n_obs=n_eff,niter=niter,seed=seed,
                         correlation=correlation)
}

# Numerical summaries use explicit NA when the requested estimator does not
# admit a result. Supplementary diagnostics must not invalidate an admissible CFA.
qv_cfa_supplementary <- function(fit,d,vars,ordinal,item_types=NULL,run_esem=FALSE,estimator="MLR",missing="listwise",esem_global_fit=TRUE,esem_diagnostics=TRUE,htmt_ci=list(enabled=FALSE),fit_variant="auto") {
  safe_num <- function(z) if(length(z)==1L && is.finite(z)) as.numeric(z) else NULL
  pe <- tryCatch(lavaan::parameterEstimates(fit,standardized=TRUE),error=function(e)NULL)
  main <- list(residual_candidates=list(),crossloadings=list(),
               discriminant=list(),consistency=list(),if_deleted=list(),
               availability=list(),esem_status='Not requested',esem_global_fit_requested=isTRUE(esem_global_fit),esem_diagnostics_requested=isTRUE(esem_diagnostics),esem_fit=NULL)
  # The list is assembled below to keep every diagnostic independent.
  main$esem_status <- 'Not requested'
  if(is.null(pe)) {qv_metric('cfa_parameters','Unavailable','parameterEstimates() did not return a table');return(main)}
  mi <- tryCatch(lavaan::modindices(fit),error=function(e)NULL)
  if(!is.null(mi) && nrow(mi)) {
    rmi <- mi[mi$op=='~~' & mi$lhs!=mi$rhs & mi$lhs %in% vars & mi$rhs %in% vars & is.finite(mi$mi),,drop=FALSE]
    rmi <- rmi[order(-rmi$mi),,drop=FALSE]
    main$residual_candidates <- lapply(seq_len(nrow(rmi)),function(j) {
      z<-rmi[j,,drop=FALSE]
      list(item1=as.character(z$lhs),item2=as.character(z$rhs),mi=safe_num(z$mi),
           epc=safe_num(z$epc),sepc=safe_num(z$sepc.all))
    })
  }
  load <- pe[pe$op=='=~' & is.finite(pe$std.all),,drop=FALSE]
  # In a cross-loading model the same item appears in several '=~' rows.
  # The primary membership is its FIRST declared factor in the fitted model
  # syntax (lavaan parameter order), never duplicated across construct scores.
  primary_load <- load[!duplicated(as.character(load$rhs)),,drop=FALSE]
  membership <- split(as.character(primary_load$rhs),as.character(primary_load$lhs))
  model_primary <- do.call(rbind,lapply(names(membership),function(n) data.frame(Factor=n,Item=unique(membership[[n]]),stringsAsFactors=FALSE)))
  model_metrics <- tryCatch(qv_cfa_shared_model_aware(fit,model_primary),error=function(e){ qv_metric('model_aware_reliability','Unavailable',conditionMessage(e));NULL })
  # Factorwise observed-score alpha, threshold-based ordinal alpha, and CFA-based
  # AVE/CR are conceptually distinct. Unsupported estimates are explicit NULL.
  for(fac in names(membership)) {
    it <- unique(intersect(membership[[fac]],vars)); k <- length(it)
    if(k<2L) next
    x <- as.data.frame(d[,it,drop=FALSE])
    x <- as.data.frame(lapply(x,function(v)as.numeric(as.character(v))))
    complete <- x[stats::complete.cases(x),,drop=FALSE]
    rel <- qv_cfa_shared_construct_reliability(x,ordinal=ordinal,item_types=if(!is.null(item_types))item_types[it] else NULL)
    rawalpha <- if(is.finite(rel$alpha)) rel$alpha else NULL
    standardizedalpha <- if(is.finite(rel$standardized_alpha)) rel$standardized_alpha else NULL
    ordinalalpha <- if(is.finite(rel$ordinal_alpha)) rel$ordinal_alpha else NULL
    if(length(if(!is.null(item_types))qv_cfa_shared_ordered_items(item_types,it) else if(ordinal)it else character())==length(it) && is.null(ordinalalpha)) qv_metric(paste0('ordinal_alpha.',fac),'Unavailable','Shared ordinal-alpha estimator did not return an admissible value')
    else if(ordinal) qv_metric(paste0('ordinal_alpha.',fac),'Available',details=list(value=ordinalalpha))
    own <- load[load$lhs==fac & load$rhs %in% it,,drop=FALSE]
    own <- own[match(it,own$rhs),,drop=FALSE]
    mr <- if(!is.null(model_metrics)) model_metrics[[fac]] else NULL
    mm <- function(nm) if(!is.null(mr) && length(mr[[nm]])==1L && is.finite(mr[[nm]])) as.numeric(mr[[nm]]) else NULL
    ave <- mm('traditional_ave'); cr <- mm('traditional_cr')
    omega <- if(is.finite(rel$omega)) rel$omega else NULL
    if(is.null(omega)) qv_metric(paste0('omega.',fac),'Unavailable','One-factor omega fit failed, did not converge or produced invalid standardized loadings')
    main$consistency[[length(main$consistency)+1L]] <-
      list(factor=fac,n_items=k,alpha=rawalpha,standardized_alpha=standardizedalpha,ordinal_alpha=ordinalalpha,
           omega=omega,omega_reason=if(is.null(omega))(if(identical(rel$omega_scale,'not defined for mixed indicator types'))'Observed-score omega is not defined for mixed continuous/categorical indicators; see latent-scale omega' else 'Separate one-factor omega fit was unavailable or inadmissible') else NULL,
           omega_latent=if(is.finite(rel$omega_latent))rel$omega_latent else NULL,omega_method=rel$omega_method,reliability_n=rel$n_complete,
           ave=ave,cr=cr,model_based_reliability=mm('model_based_reliability'),
           unique_target_reliability=mm('unique_target_reliability'),
           target_factor_variance_contribution=mm('target_variance_contribution'),
           has_item_crossloadings=if(is.null(mr))NULL else mr$has_item_crossloadings,
           model_aware_scope=if(is.null(mr))'N/A: model-aware estimation unavailable' else mr$scope)
    if(k>=3L && nrow(complete)>2L) {
      for(it_deleted in it) {
        xs <- complete[,setdiff(it,it_deleted),drop=FALSE]
        C <- stats::cov(xs);v <- sum(C);kk <- ncol(xs)
        al <- if(v>0) safe_num(kk/(kk-1)*(1-sum(diag(C))/v)) else NULL
        main$if_deleted[[length(main$if_deleted)+1L]] <- list(factor=fac,item=it_deleted,alpha=al)
      }
    }
  }
  # Empirical HTMT is item-group-based (not a CFA parameter). Work from a
  # single correlation basis and never hide an unavailable polychoric estimate.
  allitems <- unique(unlist(membership,use.names=FALSE))
  Rht <- NULL
  if(length(allitems)>1L) {
    raw <- as.data.frame(d[,allitems,drop=FALSE])
    raw <- as.data.frame(lapply(raw,function(v)as.numeric(as.character(v))))
    if(ordinal) {
      qv_stage('cfa.htmt_polychoric_start',list(items=allitems,complete_cases=sum(stats::complete.cases(raw))))
      Rht <- tryCatch(qv_cfa_shared_htmt_matrix(raw,ordinal=TRUE,item_types=if(!is.null(item_types))item_types[allitems] else NULL),
          error=function(e){qv_metric('htmt_correlation_matrix','Unavailable',conditionMessage(e));NULL})
    } else Rht <- tryCatch(qv_cfa_shared_htmt_matrix(raw,ordinal=FALSE,item_types=if(!is.null(item_types))item_types[allitems] else NULL),error=function(e)NULL)
    if(is.null(Rht)) qv_metric('htmt_correlation_matrix','Unavailable','Shared HTMT correlation matrix was not returned')
    if(!is.null(Rht)) {
      Rht <- as.matrix(Rht)
      if(any(!is.finite(Rht))) Rht <- NULL
      else dimnames(Rht) <- list(allitems,allitems)
    }
  }
  # Delta-method 95% CIs from lavaan standardizedSolution, not naive raw-covariance CIs.
  stdsol <- tryCatch(lavaan::standardizedSolution(fit,type='std.all',ci=TRUE,level=.95),error=function(e)NULL)
  phi <- tryCatch(lavaan::lavInspect(fit,'cor.lv'),error=function(e)NULL)
  if(is.matrix(phi)&&nrow(phi)>1L) {
    av <- setNames(lapply(main$consistency,function(z)z$ave),vapply(main$consistency,function(z)z$factor,''))
    for(i in seq_len(nrow(phi)-1L))for(j in (i+1L):ncol(phi)) {
      f1<-rownames(phi)[i];f2<-colnames(phi)[j]
      rt<-safe_num(phi[i,j]); a1<-av[[f1]];a2<-av[[f2]]
      latent_ci <- NULL
      if(!is.null(stdsol)) {
        zz <- stdsol[stdsol$op=='~~' & ((stdsol$lhs==f1 & stdsol$rhs==f2) | (stdsol$lhs==f2 & stdsol$rhs==f1)),,drop=FALSE]
        if(nrow(zz)==1L && all(is.finite(c(zz$ci.lower,zz$ci.upper))) && zz$ci.lower<=zz$ci.upper)
          latent_ci <- list(lower=max(-1,as.numeric(zz$ci.lower)),upper=min(1,as.numeric(zz$ci.upper)),method='lavaan standardizedSolution, delta-method 95% CI')
      }
      ht <- NULL
      ia <- membership[[f1]]; ib <- membership[[f2]]
      if(!is.null(Rht) && length(ia)>=2L && length(ib)>=2L && !length(intersect(ia,ib))) {
        ht <- safe_num(qv_cfa_shared_htmt(Rht,ia,ib))
      }
      if(is.null(ht)) qv_metric(paste0('htmt.',f1,'.',f2),'Unavailable',if(is.null(Rht))'Input item correlation matrix unavailable' else 'Within-factor or between-factor correlation denominators invalid')
      main$discriminant[[length(main$discriminant)+1L]] <- list(factor1=f1,factor2=f2,
               correlation=rt,latent_r_ci=latent_ci,sqrt_ave1=if(!is.null(a1))sqrt(a1) else NULL,
               sqrt_ave2=if(!is.null(a2))sqrt(a2) else NULL,
               htmt=ht,htmt_basis=if(!is.null(Rht))attr(Rht,'qv_htmt_basis') else NULL)
    }
  }
  # HTMT percentile participant-bootstrap CI. Optional, independent of CFA estimator
  # (the HTMT statistic is an empirical item-correlation ratio, not a lavaan parameter).
  if(length(main$discriminant) && isTRUE(htmt_ci$enabled)) {
    B <- as.integer(htmt_ci$replicates %||% 200L)
    seed_ci <- as.integer(htmt_ci$seed %||% 2026L)
    if(!is.finite(B)||B<200L||B>5000L||!is.finite(seed_ci)) stop('Invalid HTMT bootstrap settings.')
    set.seed(seed_ci)
    zboot <- as.data.frame(d[,allitems,drop=FALSE]); zboot[] <- lapply(zboot,function(z)as.numeric(as.character(z)))
    # All pairwise comparisons use the SAME respondent resample.
    # dev.353: same route as Guided (dev.332) — lavCor polychoric (same estimand as psych::polychoric,
    # global thresholds, correct=.5) and all CPU cores. Resamples and seed are unchanged.
    idx <- lapply(seq_len(B),function(b)sample.int(nrow(zboot),nrow(zboot),replace=TRUE))
    pairs_df <- data.frame(Factor_1=vapply(main$discriminant,function(r)as.character(r$factor1),''),
                           Factor_2=vapply(main$discriminant,function(r)as.character(r$factor2),''),stringsAsFactors=FALSE)
    res_boot <- qv332_boot_map(B,'qv332_worker_htmt',list(d=zboot,idx=idx,ordered=ordinal,
      types=if(!is.null(item_types))item_types[allitems] else NULL,membership=membership,pairs=pairs_df),'HTMT')
    samples <- do.call(rbind,lapply(res_boot,function(v) if(is.numeric(v)&&length(v)==nrow(pairs_df)) v else rep(NA_real_,nrow(pairs_df))))
    if(!is.matrix(samples)) samples <- matrix(samples,nrow=B)
    for(j in seq_along(main$discriminant)) {
      z<-samples[,j]; z<-z[is.finite(z)]; ok<-length(z)
      ci<-if(ok>=ceiling(.8*B))list(lower=unname(stats::quantile(z,.025)),upper=unname(stats::quantile(z,.975)),method='Participant bootstrap percentile 95% CI') else NULL
      main$discriminant[[j]]$htmt_ci<-ci
      main$discriminant[[j]]$htmt_bootstrap<-list(requested=B,successful=ok,failed=B-ok,seed=seed_ci,status=if(is.null(ci))'Unavailable' else 'Available',reason=if(is.null(ci))'Fewer than 80% valid replicates' else NULL)
    }
    qv_stage('cfa.htmt_bootstrap',list(replicates=B,pairs=length(main$discriminant),successful=as.list(colSums(is.finite(samples)))))
  }
  if(isTRUE(run_esem)) {
    main$esem_status <- 'Unavailable'
    # Target-rotated exploratory measurement block, independent of CFA.
    # Follow the same primary factor map, not an arbitrary rotated factor order.
    nfac <- length(membership)
    if(nfac>=2L && nfac < length(vars)) {
      facnames <- names(membership)
      enames <- paste0('E',seq_len(nfac))
      lhs <- paste(sprintf('efa("block1")*%s',enames),collapse=' + ')
      m <- paste0(lhs,' =~ ',paste(vars,collapse=' + '))
      target <- matrix(0,nrow=length(vars),ncol=nfac,
                       dimnames=list(vars,enames))
      for(j in seq_along(facnames)) target[intersect(membership[[facnames[[j]]]],vars),j] <- 1
      # Preserve user-specified observed residual covariance paths where present.
      pt <- tryCatch(lavaan::parTable(fit),error=function(e)NULL)
      resid <- if(is.null(pt)) data.frame() else pt[pt$op=='~~' & pt$lhs!=pt$rhs &
                     pt$lhs %in% vars & pt$rhs %in% vars & !is.na(pt$free) & pt$free>0,,drop=FALSE]
      if(nrow(resid)) m <- paste(c(m,paste(resid$lhs,'~~',resid$rhs)),collapse='\n')
      ef <- tryCatch(suppressWarnings(lavaan::sem(m,data=d,estimator=estimator,
           ordered=if(!is.null(item_types))qv_cfa_shared_ordered_items(item_types,vars) else if(ordinal)vars else NULL,
           missing=missing,rotation='target',rotation.args=list(target=target))),
           error=function(e)e)
      if(inherits(ef,'error')) {main$esem_reason<-conditionMessage(ef);qv_metric('esem','Unavailable',main$esem_reason)}
      else if(isTRUE(lavaan::lavInspect(ef,'converged'))) {
        main$esem_status <- 'Available'
        main$esem_model_admissibility <- qv307_lavaan_admissibility(ef)
        # Preserve the same estimator-specific test tuple for each separate
        # model; no cross-model mixing of chi-square and p values.
        esf <- function(key) tryCatch({v<-as.numeric(lavaan::fitMeasures(ef,key));if(length(v)==1L&&is.finite(v))v else NULL},error=function(e)NULL)
        # dev.314: ESEM uses exactly the same estimator-aware test/fit tuple as
        # the CFA it is compared with (shared qv_cfa_shared_fits, same view).
        # Previously ESEM always showed standard CFI/TLI/RMSEA, also for MLR/WLSMV.
        em <- qv338_cfa_fits(ef,variant=if(identical(fit_variant,'both'))'auto' else fit_variant,estimator=estimator)$primary
        etnum <- function(v) if(length(v)==1L&&is.numeric(v)&&is.finite(v))as.numeric(v) else NULL
        main$esem_fit <- list(chisq=etnum(em$chisq),df=etnum(em$df),p=etnum(em$p),
          test_type=em$test_type,fit_type=em$fit_type,
          cfi=etnum(em$cfi),tli=etnum(em$tli),rmsea=etnum(em$rmsea),
          rmsea_ci_lower=etnum(em$rmsea_ci_lower),rmsea_ci_upper=etnum(em$rmsea_ci_upper),srmr=etnum(em$srmr))
        if(qv338_categorical_estimator(estimator) && (is.null(main$esem_fit$chisq)||is.null(main$esem_fit$df)||is.null(main$esem_fit$p))) {
          main$esem_fit$chisq<-NULL;main$esem_fit$df<-NULL;main$esem_fit$p<-NULL
          qv_metric('esem.fit_test','Unavailable','Scaled-shifted ESEM chi-square, df and p must be jointly available')
        }
        qv_stage('cfa.esem_fit_statistics',list(fit=main$esem_fit,converged=TRUE))
        ep <- tryCatch(lavaan::parameterEstimates(ef,standardized=TRUE),error=function(e)NULL)
        if(!is.null(ep)) {
          el <- ep[ep$op=='=~' & ep$rhs %in% vars & is.finite(ep$std.all),,drop=FALSE]
          sec <- list()
          for(item in vars) {
            prim <- which(vapply(membership,function(x)item %in% x,logical(1)))
            if(length(prim)!=1L) next  # cross-loaded CFA items have no unique primary
            primary <- enames[[prim]]
            zp <- el[el$rhs==item & el$lhs==primary,,drop=FALSE]
            if(nrow(zp)!=1L) next
            zs <- el[el$rhs==item & el$lhs!=primary,,drop=FALSE]
            for(j in seq_len(nrow(zs))) sec[[length(sec)+1L]] <- list(
              item=item,primary_factor=facnames[[prim]],
              factor=facnames[[match(as.character(zs$lhs[j]),enames)]],
              primary_loading=safe_num(zp$std.all[1]),
              loading=safe_num(zs$std.all[j]))
          }
          if(length(sec)) sec<-sec[order(-vapply(sec,function(z)abs(z$loading),numeric(1)))]
          main$crossloadings <- if(isTRUE(esem_diagnostics))sec else list()
          main$esem_status <- 'Available'
          main$esem_basis <- 'Target-rotated ESEM with user-specified CFA primary factor map; exploratory secondary loadings.'
        }
      } else main$esem_reason <- 'ESEM did not converge.'
    } else main$esem_reason <- 'ESEM requires at least two factors and more items than factors.'
  }
  qv_stage('cfa.supplementary_metrics',list(factors=length(main$consistency),htmt_pairs=length(main$discriminant),esem_status=main$esem_status))
  main
}

`%||%` <- function(x,y) if(is.null(x)||length(x)==0L) y else x

# Independent Manual Test-Retest: long data, two explicit time labels.
# All inference is on complete paired scores; never depend on finalized Guided CFA.
qv_run_manual_test_retest <- function(cfg,df,x,vars,base) {
  tt <- cfg$test_retest
  if(is.null(tt))fail('Test-retest settings missing.')
  id_col<-as.character(tt$id_column %||% '')
  time_col<-as.character(tt$time_column %||% '')
  if(!id_col %in% names(df)||!time_col %in% names(df)||id_col==time_col||
     id_col %in% vars||time_col %in% vars)fail('Select distinct ID and time columns outside the items.')
  t1<-as.character(tt$t1 %||% '');t2<-as.character(tt$t2 %||% '')
  if(!nzchar(t1)||!nzchar(t2)||t1==t2)fail('Specify distinct T1/T2 labels.')
  ids<-trimws(as.character(df[[id_col]]));tm<-trimws(as.character(df[[time_col]]))
  if(any(is.na(ids)|!nzchar(ids)))fail('Participant IDs must be present in all rows.')
  if(any(is.na(tm)|!nzchar(tm)))fail('Time labels must be present in all rows.')
  keep<-which(tm %in% c(t1,t2))
  if(!length(keep))fail('No rows match the requested two time labels.')
  key<-paste(ids[keep],tm[keep],sep='\034')
  if(anyDuplicated(key))fail('Duplicate participant–occasion rows: resolve duplicates before analysis.')
  a<-keep[tm[keep]==t1];b<-keep[tm[keep]==t2]
  n_t1_raw<-length(a);n_t2_raw<-length(b)
  matched<-intersect(ids[a],ids[b]); if(length(matched)<3L)fail('At least three matched participants are required for matching; per-score ICC requires eight valid pairs.')
  a<-a[match(matched,ids[a])];b<-b[match(matched,ids[b])]
  map<-tt$factor_map
  fac<-unique(unlist(map,use.names=FALSE));fac<-fac[nzchar(fac)]
  if(!length(fac))fail('Assign selected items to factors.')
  score_choices<-unlist(tt$scores,use.names=FALSE)
  if(!length(score_choices))fail('Select at least one score.')
  minprop<-as.numeric(tt$min_proportion %||% 1)
  if(!is.finite(minprop)||minprop<=0||minprop>1)fail('Minimum valid proportion must be within (0, 1].')
  B<-as.integer(tt$bootstrap_replicates %||% 1000L)
  seed<-as.integer(tt$seed %||% 2026L)
  if(!is.finite(B)||B<200L||B>5000L||!is.finite(seed))fail('Invalid bootstrap parameters.')
  agreement<-as.character(tt$icc %||% 'absolute')
  if(!agreement %in% c('absolute','consistency'))fail('Invalid ICC definition.')
  method_score<-as.character(tt$aggregation %||% 'mean')
  if(!method_score %in% c('mean','sum','prorated_sum'))fail('Invalid score aggregation.')
  safe<-function(v)if(length(v)==1L&&is.finite(v))as.numeric(v) else NULL
  score_fun<-function(xx,it)qv_tr_score(xx[,it,drop=FALSE],method_score,minprop)

  # Two-way crossed ANOVA mean squares, complete paired records, k=2.
  # Absolute: [MS_subject - MS_error] / [MS_subject + (k-1)MS_error + k(MS_time-MS_error)/n]
  # Consistency: [MS_subject - MS_error]/[MS_subject + (k-1)MS_error].
  icc_fun<-function(u,v,type)qv_tr_icc(u,v,type)
  ci_boot<-function(u,v,fn,seed_offset=0L) {
    z<-qv_tr_boot_ci(u,v,B,seed+seed_offset,fn)
    list(ci=if(z$status=='Available')list(lower=z$lower,upper=z$upper)else NULL,
         requested=z$requested,successful=z$successful,failed=z$failed,seed=seed+seed_offset,status=z$status)
  }
  scores<-list(); plots<-list(); count<-0L
  for(nm in score_choices) {
    if(startsWith(nm,'RAW:')) {
      col<-substring(nm,5); if(!col %in% vars)fail(paste('Raw score must be among selected numeric columns:',col))
      u0<-x[a,col];v0<-x[b,col]
    } else {
      it<-if(nm=='TOTAL')vars else vars[vapply(vars,function(z)identical(as.character(map[[z]]),nm),logical(1))]
      if(!length(it))fail(paste('Score has no assigned items:',nm))
      u0<-score_fun(x[a,,drop=FALSE],it);v0<-score_fun(x[b,,drop=FALSE],it)
    }
    ok<-is.finite(u0)&is.finite(v0);u<-u0[ok];v<-v0[ok];nn<-length(u)
    if(nn<8L){scores[[length(scores)+1L]]<-list(score=nm,n_pairs=nn,status='Unavailable',reason='Fewer than eight complete paired scores');next}
    dif<-v-u;avg<-(u+v)/2;bias<-mean(dif);sdd<-stats::sd(dif); loa<-bias+c(-1,1)*1.96*sdd
    ctype<-icc_fun(u,v,agreement);alternate<-icc_fun(u,v,if(agreement=='absolute')'consistency' else 'absolute')
    icc_ci<-ci_boot(u,v,function(uu,vv)icc_fun(uu,vv,agreement),count+1L)
    # dev.316: primary ICC CI is the analytic F-based interval (McGraw & Wong,
    # 1996); the participant bootstrap is retained as a secondary check.
    fci<-qv_tr_icc_fci(u,v,agreement)
    # dev.316: SEM(agreement) from two-way ANOVA variance components, shared with
    # Guided; MDC95 = 1.96*sqrt(2)*SEM(agreement). SEM(consistency) is secondary.
    err<-qv_tr_sem(u,v);sem<-err$sem_agreement;sdc<-err$mdc95
    dt<-if(sdd>0)stats::t.test(dif) else NULL
    bci<-if(!is.null(dt))unname(dt$conf.int) else c(bias,bias)
    loa_est<-qv_tr_loa_ci(u,v)
    loaci<-list(list(lower=loa_est$lower_ci[1],upper=loa_est$lower_ci[2]),list(lower=loa_est$upper_ci[1],upper=loa_est$upper_ci[2]))
    prop<-if(stats::sd(avg)>0&&sdd>0)tryCatch(summary(stats::lm(dif~avg))$coefficients[2,4],error=function(e)NA_real_) else NA_real_
    # Heteroscedasticity: Spearman rank correlation |difference| with pair means.
    hetero<-unname(qv_tr_hetero(u,v)['p'])
    count<-count+1L
    scores[[length(scores)+1L]]<-list(score=nm,status='Available',n_pairs=nn,n_excluded=length(matched)-nn,
      t1_mean=mean(u),t2_mean=mean(v),t1_sd=stats::sd(u),t2_sd=stats::sd(v),
      icc=ctype,icc_type=if(agreement=='absolute')'ICC(A,1)' else 'ICC(C,1)',icc_alternative=alternate,icc_ci=if(all(is.finite(fci)))list(lower=unname(fci['lower']),upper=unname(fci['upper']))else NULL,
      icc_ci_method='F-based (McGraw & Wong, 1996)',icc_bootstrap=icc_ci,
      icc_label=qv_tr_icc_band(ctype),icc_ci_span=qv_tr_icc_ci_span(fci['lower'],fci['upper']),
      sem=sem,sdc95=sdc,sem_consistency=safe(err$sem_consistency),sdc95_consistency=safe(err$mdc95_consistency),
      var_occasion=safe(err$var_time),var_error=safe(err$var_error),sem_definition=err$definition,
      mean_change=bias,mean_change_ci=list(lower=bci[1],upper=bci[2]),paired_t_p=if(!is.null(dt))safe(dt$p.value) else NULL,
      wilcoxon_p=tryCatch(safe(suppressWarnings(stats::wilcox.test(v,u,paired=TRUE,exact=FALSE)$p.value)),error=function(e)NULL),
      loa_lower=loa[1],loa_upper=loa[2],loa_lower_ci=loaci[[1]],loa_upper_ci=loaci[[2]],
      proportional_bias_p=safe(prop),heteroscedasticity_p=safe(hetero))
    # Only aggregate pair-level coordinates for user-requested Bland-Altman plot.
    # No participant identifiers are included.
    plots[[nm]]<-lapply(seq_len(nn),function(i)list(mean=avg[i],difference=dif[i]))
  }
  # Binary and ordinal item agreement, calculated separately on matched response pairs.
  itemrows<-list()
  if(isTRUE(tt$item_agreement))for(it in vars) {
    u<-x[a,it];v<-x[b,it];good<-is.finite(u)&is.finite(v);u<-u[good];v<-v[good]; nn<-length(u)
    if(nn<8L)next
    typ<-as.character(cfg$item_metadata[[it]]$response_type)
    if(!typ %in% c('Binary','Ordinal'))next
    levels<-sort(unique(c(u,v))); k<-length(levels); if(k<2L)next
    tab<-table(factor(u,levels=levels),factor(v,levels=levels)); w<-if(typ=='Binary')diag(k) else 1-(outer(seq_len(k),seq_len(k),'-')/(k-1))^2
    po<-sum(w*tab)/nn;pu<-rowSums(tab)/nn;pv<-colSums(tab)/nn;pe<-sum(w*outer(pu,pv))
    kap<-if(pe<1) (po-pe)/(1-pe) else NA_real_
    p_mcn<-if(typ=='Binary'&&k==2L&&sum(tab[cbind(c(1,2),c(2,1))])>0)stats::binom.test(tab[1,2],tab[1,2]+tab[2,1],p=.5)$p.value else if(typ=='Binary'&&k==2L)1 else NULL
    kappaci<-if(is.finite(kap))ci_boot(u,v,function(a1,b1){t2<-table(factor(a1,levels=levels),factor(b1,levels=levels));p1<-sum(w*t2)/length(a1);e1<-sum(w*outer(rowSums(t2)/length(a1),colSums(t2)/length(a1)));if(e1>=1)return(NA_real_);(p1-e1)/(1-e1)},1000L+match(it,vars)) else NULL
    sm_p<-if(typ=='Ordinal'&&k>=2L){z<-qv_tr_stuart(u,v,as.character(levels));if(is.finite(z['p']))unname(z['p'])else NULL}else NULL
    pos<-neg<-NULL
    if(typ=='Binary'&&k==2L){pos<-if(2*tab[2,2]+tab[1,2]+tab[2,1]>0)200*tab[2,2]/(2*tab[2,2]+tab[1,2]+tab[2,1]) else NULL;neg<-if(2*tab[1,1]+tab[1,2]+tab[2,1]>0)200*tab[1,1]/(2*tab[1,1]+tab[1,2]+tab[2,1]) else NULL}
    itemrows[[length(itemrows)+1L]]<-list(item=it,type=typ,n_pairs=nn,kappa=safe(kap),kappa_ci=if(is.null(kappaci))NULL else kappaci$ci,kappa_bootstrap=kappaci,exact_agreement=100*mean(u==v),within_one_agreement=if(typ=='Ordinal')100*mean(abs(match(u,levels)-match(v,levels))<=1) else NULL,positive_agreement=pos,negative_agreement=neg,mcnemar_exact_p=p_mcn,stuart_maxwell_p=sm_p,levels=as.list(levels),paired_counts=lapply(seq_len(k),function(j)as.list(as.integer(tab[j,]))))
  }
  interval<-qv_tr_intervals(df,id_col,time_col,t1,t2,as.character(tt$assessment_date_column %||% ''))
  base$test_retest<-list(n_matched=length(matched),n_t1=n_t1_raw,n_t2=n_t2_raw,time_labels=list(t1=t1,t2=t2),scores=scores,item_agreement=itemrows,bland_altman_points=plots,interval=interval,
    method='Independent Manual paired T1/T2; ICC by two-way crossed ANOVA; F-based 95% CI (McGraw & Wong, 1996) with participant bootstrap percentile CI as secondary check; SEM(agreement) from ANOVA variance components; no Guided CFA dependency',
    note='ICC applies to observed individual scores; exact pairing by participant ID; SEM(agreement) = sqrt(occasion + error variance) includes systematic T1-T2 shift; SEM(consistency) = residual error only; BA LoA normality/constant-variance assumptions need researcher review.')
  qv_stage('test_retest.complete',list(matched=length(matched),scores=length(scores),items=length(itemrows)))
  base
}

# Independent Manual Known-Groups analysis (dev.251).
# Reuses the effect conventions in the guided scientific contract, without
# invoking guided workflow state or enforcing automatic test selection.
qv_kg_g <- function(a,b) {
  n1<-length(a);n2<-length(b)
  if(n1<2||n2<2)return(NA_real_)
  s<-sqrt(((n1-1)*stats::var(a)+(n2-1)*stats::var(b))/(n1+n2-2))
  if(!is.finite(s)||s<=0)return(NA_real_)
  ((mean(a)-mean(b))/s)*(1-3/(4*(n1+n2)-9))
}
qv_kg_rb <- function(a,b) {
  if(!length(a)||!length(b))return(NA_real_)
  n1<-length(a);n2<-length(b)
  pooled_ranks<-rank(c(a,b),ties.method='average')
  u<-sum(pooled_ranks[seq_len(n1)])-n1*(n1+1)/2
  2*u/(n1*n2)-1
}
qv_kg_eff_ci <- function(a,b,method,level,B,seed) {
  fun<-if(method=='hedges_g')qv_kg_g else qv_kg_rb
  if(length(a)<3||length(b)<3||B<100)return(list(lower=NULL,upper=NULL,success=0L,requested=B,reason='Insufficient observations or resamples'))
  set.seed(seed)
  vals<-replicate(B,tryCatch(fun(sample(a,length(a),TRUE),sample(b,length(b),TRUE)),error=function(e)NA_real_))
  good<-vals[is.finite(vals)]
  if(length(good)<ceiling(.8*B))return(list(lower=NULL,upper=NULL,success=length(good),requested=B,reason='Fewer than 80% valid bootstrap replicates'))
  z<-as.numeric(stats::quantile(good,c((1-level)/2,(1+level)/2),type=6,names=FALSE))
  list(lower=z[1],upper=z[2],success=length(good),requested=B,reason=NULL)
}
qv_kg_variance_test <- function(y,g,center) {
  centers<-tapply(y,g,if(center=='median')stats::median else mean)
  z<-abs(y-as.numeric(centers[as.character(g)]))
  a<-tryCatch(summary(stats::aov(z~g))[[1L]],error=function(e)NULL)
  if(is.null(a))return(list(status='Unavailable',method=center))
  F<-as.numeric(a[1,'F value']);P<-as.numeric(a[1,'Pr(>F)'])
  list(status=if(is.finite(F)&&is.finite(P))'Available' else 'Unavailable',method=if(center=='median')'Brown-Forsythe (median-centered Levene)' else 'Levene (mean-centered)',statistic=if(is.finite(F))F else NULL,df1=as.numeric(a[1,'Df']),df2=as.numeric(a[2,'Df']),p=if(is.finite(P))P else NULL)
}
qv_kg_omega2 <- function(y,g){
  groups<-split(y,g);k<-length(groups);N<-length(y)
  ssb<-sum(vapply(groups,function(v)length(v)*(mean(v)-mean(y))^2,numeric(1)))
  ssw<-sum(vapply(groups,function(v)sum((v-mean(v))^2),numeric(1)))
  mse<-ssw/(N-k);den<-ssb+ssw+mse
  if(!is.finite(den)||den<=0)return(NA_real_)
  (ssb-(k-1)*mse)/den # untruncated omega-squared; negative sampling estimates retained
}
qv_kg_kw_epsilon <- function(h,n,k)if(n>k) (h-k+1)/(n-k) else NA_real_
qv_kg_qq <- function(z) {
  if(length(z)<3||stats::sd(z)<=0)return(list())
  p<-stats::ppoints(length(z));x<-stats::qnorm(p);y<-sort(z)
  if(length(y)>120L){ii<-unique(round(seq(1,length(y),length.out=120)));x<-x[ii];y<-y[ii]}
  lapply(seq_along(x),function(i)list(theoretical=x[[i]],observed=y[[i]]))
}
# Manual criterion validity. Independent of guided hypothesis decision logic.
qv_manual_score <- function(x,vars,map,choice,mode) {
  if(!mode %in% c('mean','sum')) fail('Score calculation must be mean or sum.')
  keep<-if(identical(choice,'TOTAL')) vars else vars[vapply(vars,function(n)identical(as.character(map[[n]] %||% ''),choice),logical(1))]
  if(length(keep)<1)fail(paste('No assigned items for score',choice))
  z<-x[,keep,drop=FALSE]
  vals<-if(mode=='sum')rowSums(z,na.rm=FALSE) else rowMeans(z,na.rm=FALSE)
  list(values=vals,items=as.list(keep),name=paste0(choice,' ',mode))
}
qv_manual_auc <- function(z,y) {
  n1<-sum(y==1);n0<-sum(y==0)
  if(n1<2||n0<2)return(NA_real_)
  (sum(rank(z,ties.method='average')[y==1])-n1*(n1+1)/2)/(n1*n0)
}
qv_manual_roc <- function(z,y,direction) {
  oriented<-if(direction=='lower')-z else z
  v<-sort(unique(oriented))
  if(length(v)<2)return(list(points=list(),threshold=NULL))
  cuts<-c(Inf,rev(v),-Inf)
  points<-lapply(cuts,function(cut){pred<-oriented>=cut;tp<-sum(pred&y==1);fp<-sum(pred&y==0);tn<-sum(!pred&y==0);fn<-sum(!pred&y==1)
    se<-tp/(tp+fn);sp<-tn/(tn+fp)
    list(fpr=1-sp,tpr=se,cutoff=if(direction=='lower')-cut else cut,sensitivity=se,specificity=sp,j=se+sp-1)
  })
  points<-points[order(vapply(points,function(a)a$fpr,numeric(1)),vapply(points,function(a)a$tpr,numeric(1)))]
  js<-vapply(points,function(a)a$j,numeric(1))
  finite_cuts<-which(vapply(points,function(a)is.finite(a$cutoff),logical(1)))
  best<-if(length(finite_cuts))points[[finite_cuts[[which.max(js[finite_cuts])]]]] else NULL
  list(points=points,threshold=if(is.null(best))NULL else list(cutoff=best$cutoff,sensitivity=best$sensitivity,specificity=best$specificity,j=best$j))
}
qv_run_manual_criterion <- function(cfg,df,x,vars,base) {
  opt<-cfg$criterion_validity
  if(is.null(opt))fail('Criterion validity options are missing.')
  scores<-unlist(opt$scores,use.names=FALSE);criteria<-unlist(opt$criteria,use.names=FALSE)
  if(!length(scores)||!length(criteria)||anyDuplicated(scores)||anyDuplicated(criteria))fail('Select unique questionnaire scores and external criteria.')
  if(!all(criteria%in%names(df)))fail('External criterion column not in the source dataset.')
  if(any(criteria%in%vars))fail('External criteria must not be included among questionnaire items.')
  choices<-c('TOTAL',unique(unlist(opt$factor_map,use.names=FALSE)))
  parsed<-lapply(scores,function(s){
    if(startsWith(s,'RAW:')){
      nm<-substring(s,5L)
      if(!nzchar(nm)||!nm%in%names(df)||nm%in%vars||nm%in%criteria)fail(paste('Invalid precomputed score column:',nm))
      return(c('RAW',nm))
    }
    p<-strsplit(s,':',fixed=TRUE)[[1]]
    if(length(p)!=2||!p[[1]]%in%choices||!p[[2]]%in%c('mean','sum'))fail(paste('Invalid score:',s))
    p
  })
  scoredata<-setNames(lapply(seq_along(scores),function(i){
    if(parsed[[i]][1]=='RAW'){
      nm<-parsed[[i]][2];z<-df[[nm]]
      raw<-trimws(as.character(z));raw[is.na(z)]<-NA_character_
      if(any(!is.na(raw)&!grepl('^[-+]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?$',raw,perl=TRUE)))fail(paste('Precomputed score must be numeric:',nm))
      return(list(values=suppressWarnings(as.numeric(raw)),items=as.list(nm),name=nm))
    }
    qv_manual_score(x,vars,opt$factor_map,parsed[[i]][1],parsed[[i]][2])
  }),scores)
  pairs<-opt$pairs
  if(!length(pairs))fail('Select at least one score-criterion pair.')
  ids<-vapply(pairs,function(z)paste(z$score,z$criterion,sep='|||'),character(1))
  if(anyDuplicated(ids))fail('Repeated score–criterion pair.')
  if(any(!vapply(pairs,function(z)z$score%in%scores&&z$criterion%in%criteria,logical(1))))fail('Pair not in selected scores or criteria.')
  level<-as.numeric(opt$ci_level %||% .95);B<-as.integer(opt$bootstrap_replicates %||% 1000);seed<-as.integer(opt$seed %||% 2026)
  if(!is.finite(level)||level<=.5||level>=1||!is.finite(B)||B<200||B>5000||!is.finite(seed))fail('Invalid confidence interval/bootstrap configuration.')
  correction<-as.character(opt$p_adjustment %||% 'none')
  if(!correction%in%c('none','holm','BH','bonferroni'))fail('Unknown p-value correction.')
  rows<-list();warnings<-list()
  for(i in seq_along(pairs)) {
    pair<-pairs[[i]];sname<-as.character(pair$score);criterion<-as.character(pair$criterion)
    score<-scoredata[[sname]]$values
    method<-as.character(opt$methods[[criterion]] %||% 'spearman')
    if(!method%in%c('pearson','spearman','kendall','roc'))fail(paste('Unsupported criterion method for',criterion))
    original<-df[[criterion]];r<-list(score=sname,criterion=criterion,method=method)
    if(method=='roc'){
      all_labels<-trimws(as.character(original));all_labels[is.na(original)]<-NA_character_
      distinct_all<-unique(all_labels[!is.na(all_labels)&nzchar(all_labels)])
      if(length(distinct_all)!=2L){warnings[[length(warnings)+1L]]<-paste0(sname,' × ',criterion,': ROC/AUC requires an exactly binary criterion; ',length(distinct_all),' categories observed (',paste(head(distinct_all,12),collapse=', '),'). Choose a binary criterion or use a compatible association method.');next}
      positive<-as.character(opt$positive_classes[[criterion]] %||% '')
      direction<-as.character(opt$score_directions[[criterion]] %||% 'higher')
      if(!direction%in%c('higher','lower')||!nzchar(positive))fail('ROC needs explicit positive class and direction.')
      labels<-trimws(as.character(original));labels[is.na(original)]<-NA_character_
      ok<-is.finite(score)&!is.na(labels)&nzchar(labels)
      labels<-labels[ok];zz<-score[ok]
      distinct<-unique(labels)
      if(length(distinct)!=2L||!positive%in%distinct){warnings[[length(warnings)+1L]]<-paste(sname,'×',criterion,': criterion is not binary or positive class not present.');next}
      y<-as.integer(labels==positive)
      if(sum(y==1)<5||sum(y==0)<5||length(unique(zz))<2){warnings[[length(warnings)+1L]]<-paste(sname,'×',criterion,': insufficient class observations or constant scores for ROC.');next}
      oriented<-if(direction=='lower')-zz else zz
      auc_result<-qv284_assoc_roc(oriented,y,B,seed+i*137L,level);auc<-auc_result$estimate
      i1<-which(y==1);i0<-which(y==0)
      interval<-auc_result$ci
      pvalue<-auc_result$p
      bootstrap<-seq_len(auc_result$bootstrap_success)
      curve<-qv_manual_roc(zz,y,direction)
      r<-c(r,list(n=length(zz),mean=mean(zz),sd=stats::sd(zz),estimate=auc,ci=interval,p=pvalue,positive_class=positive,direction=direction,positive_n=sum(y==1),negative_n=sum(y==0),roc_points=curve$points,threshold=if(isTRUE(opt$thresholds))curve$threshold else NULL,bootstrap_success=length(bootstrap)))
    } else {
      raw<-trimws(as.character(original));raw[is.na(original)]<-NA_character_
      numeric_ok<-is.na(raw)|grepl('^[-+]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?$',raw,perl=TRUE)
      if(any(!numeric_ok)){warnings[[length(warnings)+1L]]<-paste(sname,'×',criterion,': nonnumeric criterion; choose an ordinal/numeric variable or ROC.');next}
      yy<-suppressWarnings(as.numeric(raw));ok<-is.finite(score)&is.finite(yy)
      xx<-score[ok];yy<-yy[ok];n<-length(xx)
      if(n<5||stats::sd(xx)==0||stats::sd(yy)==0){warnings[[length(warnings)+1L]]<-paste(sname,'×',criterion,': fewer than five complete pairs or no variance.');next}
      assoc<-tryCatch(qv284_assoc_cor(xx,yy,method,B,seed+i*137L,level),error=function(e)NULL)
      if(is.null(assoc)){warnings[[length(warnings)+1L]]<-paste(sname,'×',criterion,': correlation failed.');next}
      estimate<-assoc$estimate;interval<-assoc$ci
      bootstrap<-seq_len(assoc$bootstrap_success)
      r<-c(r,list(n=n,mean=mean(xx),sd=stats::sd(xx),estimate=estimate,ci=interval,p=assoc$p,bootstrap_success=length(bootstrap)))
    }
    rows[[length(rows)+1L]]<-r
    qv_stage('criterion.pair_complete',list(score=sname,criterion=criterion,method=method,n=r$n,bootstrap_success=r$bootstrap_success))
  }
  if(length(rows)){
    valid<-which(vapply(rows,function(z)!is.null(z$p)&&is.finite(z$p),logical(1)))
    if(length(valid)){
      pv<-vapply(rows[valid],function(z)z$p,numeric(1))
      adj<-if(correction=='none')pv else stats::p.adjust(pv,method=correction)
      for(j in seq_along(valid))rows[[valid[[j]]]]$p_adjusted<-adj[[j]]
    }
  }
  base$criterion_validity<-list(requested_pairs=length(pairs),results=rows,warnings=warnings,options=list(bootstrap=B,seed=seed,ci_level=level,p_adjustment=correction,thresholds=isTRUE(opt$thresholds)))
  if(!length(rows)||length(rows)<length(pairs))base$status<-'REVIEW_REQUIRED'
  base
}

qv_run_manual_known_groups <- function(cfg,df,x,vars,base) {
  cfgkg<-cfg$known_groups
  group_col<-as.character(cfgkg$group_column)
  if(length(group_col)!=1||!group_col%in%names(df))fail('Select an existing grouping variable.')
  mode<-as.character(cfgkg$score_mode %||% 'raw')
  if(!mode%in%c('raw','mean','sum','precomputed'))fail('Unknown score mode.')
  rawg<-trimws(as.character(df[[group_col]]));rawg[is.na(df[[group_col]])|!nzchar(rawg)]<-NA_character_
  levels_all<-unique(rawg[!is.na(rawg)])
  chosen<-unlist(cfgkg$groups,use.names=FALSE)
  if(!length(chosen))chosen<-levels_all
  chosen<-as.character(chosen)
  if(anyDuplicated(chosen)||length(chosen)<2||!all(chosen%in%levels_all))fail('Select at least two distinct observed groups.')
  if(length(chosen)>20L)fail('A maximum of 20 independent groups is supported.')
  if(group_col%in%vars)fail('Grouping variable must be separate from questionnaire items.')
  method<-as.character(cfgkg$test %||% 'welch')
  two<-c('student','welch','mann_whitney');many<-c('anova','welch_anova','kruskal')
  if(length(chosen)==2&&!method%in%two)fail('The selected statistical test is incompatible with two groups.')
  if(length(chosen)>2&&!method%in%many)fail('The selected statistical test requires exactly two groups.')
  alt<-as.character(cfgkg$alternative %||% 'two.sided')
  if(!alt%in%c('two.sided','greater','less'))fail('Invalid alternative hypothesis.')
  if(length(chosen)>2&&alt!='two.sided')fail('Omnibus group tests are non-directional.')
  level<-as.numeric(cfgkg$ci_level %||% .95)
  if(!is.finite(level)||level<=.5||level>=1)fail('Confidence level must be strictly between 0.5 and 1.')
  B<-as.integer(cfgkg$bootstrap_replicates %||% 200)
  seed<-as.integer(cfgkg$seed %||% 2026)
  if(!is.finite(B)||B<100||B>5000||!is.finite(seed))fail('Use 100–5000 bootstrap replicates and integer random seed.')
  do_ci<-isTRUE(cfgkg$effect_ci) # dev284: enable bootstrap effect-size intervals
  assumptions<-cfgkg$assumptions %||% list(qq=TRUE,shapiro=TRUE,levene=TRUE,brown_forsythe=TRUE)
  posthoc<-isTRUE(cfgkg$posthoc)&&length(chosen)>2
  correction<-as.character(cfgkg$correction %||% 'holm')
  if(!correction%in%c('none','holm','bonferroni','BH'))fail('Unknown multiplicity adjustment.')
  qv_stage('kg.prepare',list(group_column=group_col,groups=as.list(chosen),test=method,score_mode=mode,posthoc=posthoc))
  if(mode=='precomputed') {
    src<-as.character(cfgkg$precomputed_column %||% '')
    if(!nzchar(src)||!src%in%names(df)||src==group_col)fail('Select a valid precomputed score column separate from grouping.')
    z<-qv284_score(df,list(name=src,source_column=src))
    outcomes<-list(list(name=src,values=z$values))
  } else if(mode=='raw') {
    outcomes<-lapply(seq_along(vars),function(i)list(name=vars[[i]],values=x[,i]))
  } else {
    chosen_score<-as.character(cfgkg$score_choice %||% 'TOTAL')
    constructed<-qv_manual_score(x,vars,cfgkg$factor_map,chosen_score,mode)
    outcomes<-list(list(name=constructed$name,values=constructed$values))
  }
  desc<-list();shapiro<-list();qq<-list();variance<-list();omnibus<-list();pairs<-list();warnings<-list();regression_models<-list()
  for(i in seq_along(outcomes)){
    outcome<-outcomes[[i]]
    if(isTRUE(cfgkg$regression_enabled)&&!isTRUE(cfgkg$diagnostics_only)){
      reg<-tryCatch(qv284_group_regression(df,outcome$values,group_col,chosen,
              cfgkg$covariates %||% list(),cfgkg$second_group %||% '',
              isTRUE(cfgkg$interaction),isTRUE(cfgkg$hc3),level,correction,
              covariate_types=cfgkg$covariate_types %||% list()),error=function(e)list(status='NOT_ESTIMABLE',reason=conditionMessage(e)))
      regression_models[[length(regression_models)+1L]]<-list(outcome=outcome$name,model=reg)
    }
    ok<-is.finite(outcome$values)&!is.na(rawg)&rawg%in%chosen
    y<-outcome$values[ok];gg<-factor(rawg[ok],levels=chosen)
    counts<-table(gg)
    if(any(counts<2L)){warnings[[length(warnings)+1L]]<-paste(outcome$name,': each group requires at least two evaluable observations.');next}
    if(!is.finite(stats::sd(y))||stats::sd(y)==0){warnings[[length(warnings)+1L]]<-paste(outcome$name,': zero outcome variance.');next}
    if(method%in%c('student','welch','welch_anova') && any(vapply(split(y,gg),function(z)stats::var(z)<=0,logical(1)))){
      warnings[[length(warnings)+1L]]<-paste(outcome$name,': a selected group has zero within-group variance; selected parametric test not estimated.');next
    }
    groupdat<-split(y,gg,drop=TRUE);k<-length(groupdat)
    for(j in seq_along(groupdat)){
      nm<-names(groupdat)[[j]];v<-groupdat[[j]]
      desc[[length(desc)+1L]]<-list(outcome=outcome$name,group=nm,n=length(v),mean=mean(v),sd=stats::sd(v),median=stats::median(v),q1=unname(stats::quantile(v,.25)),q3=unname(stats::quantile(v,.75)))
      if(isTRUE(assumptions$qq)) qq[[length(qq)+1L]]<-list(outcome=outcome$name,group=nm,points=qv_kg_qq(v))
      if(isTRUE(assumptions$shapiro)) {
        s<-if(length(v)>=3&&length(v)<=5000&&stats::sd(v)>0)tryCatch(stats::shapiro.test(v),error=function(e)NULL) else NULL
        shapiro[[length(shapiro)+1L]]<-list(outcome=outcome$name,group=nm,n=length(v),w=if(is.null(s))NULL else unname(s$statistic),p=if(is.null(s))NULL else s$p.value,reason=if(is.null(s))'Shapiro-Wilk requires 3–5000 nonconstant observations.' else NULL)
      }
    }
    for(center in c('mean','median'))if((center=='mean'&&isTRUE(assumptions$levene))||(center=='median'&&isTRUE(assumptions$brown_forsythe))) {
      v<-qv_kg_variance_test(y,gg,center);variance[[length(variance)+1L]]<-c(list(outcome=outcome$name),v)
    }
    if(isTRUE(cfgkg$diagnostics_only)){
      qv_stage('kg.assumptions_complete',list(outcome=outcome$name,analyzed_n=length(y),groups=k))
      next
    }
    stat<-NA_real_;df1<-NA_real_;df2<-NA_real_;p<-NA_real_;effect<-NA_real_;effect_type<-NULL;estimate<-NULL;mean_ci<-NULL
    if(k==2){
      a<-groupdat[[1]];b<-groupdat[[2]]
      if(method%in%c('student','welch')){
        tt<-tryCatch(stats::t.test(a,b,var.equal=method=='student',alternative=alt,conf.level=level),error=function(e)NULL)
        if(is.null(tt)){warnings[[length(warnings)+1L]]<-paste(outcome$name,': selected t-test could not be estimated.');next}
        stat<-unname(tt$statistic);df1<-unname(tt$parameter);p<-tt$p.value
        estimate<-mean(a)-mean(b);mean_ci<-as.numeric(tt$conf.int)
        effect<-qv_kg_g(a,b);effect_type<-'Hedges g (pooled SD; small-sample corrected)'
      } else {
        wt<-suppressWarnings(stats::wilcox.test(a,b,alternative=alt,exact=FALSE,correct=TRUE,conf.int=FALSE))
        stat<-unname(wt$statistic);p<-wt$p.value
        effect<-qv_kg_rb(a,b);effect_type<-'Rank-biserial r (Group 1 minus Group 2)'
      }
      effci<-if(do_ci)qv_kg_eff_ci(a,b,if(method=='mann_whitney')'rank_biserial' else 'hedges_g',level,B,seed+i*97L) else NULL
    } else {
      if(method=='anova') {
        fm<-summary(stats::aov(y~gg))[[1]]
        stat<-as.numeric(fm[1,'F value']);df1<-as.numeric(fm[1,'Df']);df2<-as.numeric(fm[2,'Df']);p<-as.numeric(fm[1,'Pr(>F)'])
        effect<-qv_kg_omega2(y,gg);effect_type<-'Omega-squared (untruncated)'
      } else if(method=='welch_anova') {
        fm<-tryCatch(stats::oneway.test(y~gg,var.equal=FALSE),error=function(e)NULL)
        if(is.null(fm)){warnings[[length(warnings)+1L]]<-paste(outcome$name,': Welch ANOVA could not be estimated.');next}
        stat<-unname(fm$statistic);df1<-as.numeric(fm$parameter[[1]]);df2<-as.numeric(fm$parameter[[2]]);p<-fm$p.value
        effect<-NULL;effect_type<-'Unavailable: no validated Welch omnibus effect size in the guided contract'
      } else {
        fm<-stats::kruskal.test(y~gg)
        stat<-unname(fm$statistic);df1<-unname(fm$parameter);p<-fm$p.value
        effect<-qv_kg_kw_epsilon(stat,length(y),k);effect_type<-'Kruskal-Wallis eta-squared H, (H - k + 1)/(n - k) (untruncated)'
      }
      effci<-NULL
    }
    if(!is.finite(stat)||!is.finite(p)){
      warnings[[length(warnings)+1L]]<-paste(outcome$name,': selected test returned a nonfinite statistic or p-value.');next
    }
    omnibus[[length(omnibus)+1L]]<-list(outcome=outcome$name,test=method,groups=k,n=length(y),statistic=stat,df1=df1,df2=df2,p=p,effect=effect,effect_type=effect_type,effect_ci=effci,contrast=if(k==2)paste(chosen[1],'-',chosen[2]) else NULL,difference=estimate,difference_ci=mean_ci)
    if(posthoc){
      comb<-utils::combn(chosen,2,simplify=FALSE)
      if(method=='anova'){
        tuk<-stats::TukeyHSD(stats::aov(y~gg),conf.level=level)[['gg']]
      }
      if(method=='kruskal') {
        ranks<-rank(y,ties.method='average');tie<-table(y);C<-1-sum(as.numeric(tie)^3-as.numeric(tie))/(length(y)^3-length(y))
        rankmean<-tapply(ranks,gg,mean)
      }
      dunn_raw<-numeric()
      for(j in seq_along(comb)){
        left<-comb[[j]][[1]];right<-comb[[j]][[2]];a<-groupdat[[left]];b<-groupdat[[right]]
        dif<-mean(a)-mean(b);lo<-NA_real_;hi<-NA_real_;st<-NA_real_;pv<-NA_real_
        if(method=='anova'){
          key<-paste(right,left,sep='-');revkey<-paste(left,right,sep='-')
          v<-if(key%in%rownames(tuk))tuk[key,] else if(revkey%in%rownames(tuk))tuk[revkey,] else NULL
          if(!is.null(v)){sgn<-if(key%in%rownames(tuk))-1 else 1;lo<-if(sgn<0)-v[['upr']] else v[['lwr']];hi<-if(sgn<0)-v[['lwr']] else v[['upr']];pv<-v[['p adj']]}
        } else if(method=='welch_anova'){
          va<-stats::var(a)/length(a);vb<-stats::var(b)/length(b);se<-sqrt(va+vb)
          dfw<-(va+vb)^2/(va^2/(length(a)-1)+vb^2/(length(b)-1))
          if(is.finite(se)&&se>0&&is.finite(dfw)&&dfw>0){st<-dif/se;pv<-stats::ptukey(abs(st)*sqrt(2),nmeans=k,df=dfw,lower.tail=FALSE);half<-stats::qtukey(level,nmeans=k,df=dfw)*se/sqrt(2);lo<-dif-half;hi<-dif+half}
        } else {
          n1<-length(a);n2<-length(b)
          se<-sqrt(length(y)*(length(y)+1)/12 * C*(1/n1+1/n2))
          st<-(rankmean[[left]]-rankmean[[right]])/se
          pv<-2*stats::pnorm(-abs(st));dunn_raw<-c(dunn_raw,pv)
        }
        effect_method<-if(method=='kruskal')'rank_biserial' else 'hedges_g'
        eff<-if(method=='kruskal')qv_kg_rb(a,b) else qv_kg_g(a,b)
        pair_ci<-if(do_ci)qv_kg_eff_ci(a,b,effect_method,level,B,seed+i*1009L+j*37L) else NULL
        pairs[[length(pairs)+1L]]<-list(outcome=outcome$name,group1=left,group2=right,n1=length(a),n2=length(b),difference=if(method=='kruskal')NULL else dif,difference_ci=if(method=='kruskal')NULL else c(lo,hi),statistic=if(is.finite(st))st else NULL,p_raw=if(method=='kruskal')pv else NULL,p_adjusted=pv,adjustment=if(method=='anova')'Tukey HSD' else if(method=='welch_anova')'Games-Howell' else paste('Dunn',correction),effect=eff,effect_type=if(method=='kruskal')'Rank-biserial r' else 'Hedges g (pooled SD)',effect_ci=pair_ci)
      }
      if(method=='kruskal') {
        adjusted<-if(correction=='none')dunn_raw else stats::p.adjust(dunn_raw,method=correction)
        start<-length(pairs)-length(comb)
        for(j in seq_along(comb))pairs[[start+j]]$p_adjusted<-adjusted[[j]]
      }
    }
    qv_stage('kg.outcome_complete',list(outcome=outcome$name,analyzed_n=length(y),groups=k,test=method,posthoc_pairs=if(posthoc)choose(k,2) else 0))
  }
  if(length(omnibus)) {
    raw_p<-vapply(omnibus,function(z)z$p,numeric(1))
    adj_p<-if(correction=='none')raw_p else stats::p.adjust(raw_p,method=correction)
    for(j in seq_along(omnibus))omnibus[[j]]$p_adjusted<-adj_p[[j]]
  }
  base$known_groups<-list(group_column=group_col,selected_groups=as.list(chosen),score_mode=mode,method=method,assumptions_only=isTRUE(cfgkg$diagnostics_only),description=desc,shapiro=shapiro,qq_plots=qq,variance_tests=variance,comparisons=omnibus,pairwise=pairs,adjusted_regression=regression_models,warnings=warnings,options=list(ci_level=level,effect_ci=do_ci,bootstrap_replicates=B,seed=seed,alternative=alt,posthoc=posthoc,correction=correction,assumptions=assumptions))
  if(!length(desc)||(!length(omnibus) && !isTRUE(cfgkg$diagnostics_only)))base$status<-'REVIEW_REQUIRED'
  base
}

# Independent Manual MI entrypoint; uses a copy of the frozen core with explicitly configured
# continuation, maximum stage and fit-change thresholds, keeping Guided unchanged.
.qv_manual_adapter_dir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=",commandArgs(FALSE),value=TRUE)[1]),mustWork=TRUE))
source(file.path(.qv_manual_adapter_dir,"qval_manual_measurement_invariance.R"),local=.GlobalEnv)
source(file.path(.qv_manual_adapter_dir,"qval_manual_longitudinal.R"),local=.GlobalEnv)

# dev.351 helpers -----------------------------------------------------------
qv351_skew <- function(v) {
  v<-v[is.finite(v)]; n<-length(v)
  if(n<3L) return(NULL); s<-stats::sd(v); if(!is.finite(s)||s<=0) return(NULL)
  m2<-mean((v-mean(v))^2); m3<-mean((v-mean(v))^3); g1<-m3/m2^1.5
  as.numeric(g1*sqrt(n*(n-1))/(n-2))
}
qv351_kurt <- function(v) {
  v<-v[is.finite(v)]; n<-length(v)
  if(n<4L) return(NULL); s<-stats::sd(v); if(!is.finite(s)||s<=0) return(NULL)
  m2<-mean((v-mean(v))^2); m4<-mean((v-mean(v))^4); g2<-m4/m2^2-3
  as.numeric(((n+1)*g2+6)*(n-1)/((n-2)*(n-3)))
}
# Odd-even split half with Spearman-Brown step-up on complete cases (item order as selected).
qv351_split_half <- function(z) {
  z<-as.matrix(z); k<-ncol(z)
  if(k<2L||nrow(z)<3L) return(NULL)
  odd<-seq(1L,k,by=2L); even<-seq(2L,k,by=2L)
  a<-rowSums(z[,odd,drop=FALSE]); b<-rowSums(z[,even,drop=FALSE])
  if(stats::sd(a)<=0||stats::sd(b)<=0) return(NULL)
  r<-stats::cor(a,b); if(!is.finite(r)) return(NULL)
  list(r_halves=as.numeric(r),spearman_brown=as.numeric(2*r/(1+r)),half_1=as.list(colnames(z)[odd]),half_2=as.list(colnames(z)[even]),n=nrow(z))
}

# dev.353: one consistency bootstrap replicate, run on the shared worker pool (all CPU cores).
# Same coefficients as the serial dev.351 code: alpha (observed covariance), ordinal alpha
# (lavCor two-step polychoric, listwise) and the shared observed-total-score omega.
qv332_worker_consistency353 <- function(b, job) {
  zz <- job$z[job$idx[[b]],,drop=FALSE]
  out <- c(alpha=NA_real_,ordinal_alpha=NA_real_,omega=NA_real_)
  k <- ncol(zz)
  S <- tryCatch(stats::cov(as.matrix(zz)),error=function(e)NULL)
  if(k>=2L && nrow(zz)>=3L && !is.null(S) && all(is.finite(S)) && sum(S)>0) out['alpha'] <- k/(k-1)*(1-sum(diag(S))/sum(S))
  if(isTRUE(job$ordinal_ok) && k>=2L && nrow(zz)>k+1L) {
    R <- tryCatch({
      d <- as.data.frame(zz)
      for(nm in names(d)) { v <- suppressWarnings(as.numeric(as.character(d[[nm]]))); obs <- sort(unique(v[is.finite(v)]))
        if(length(obs)<2L||length(obs)>10L) stop('categories'); d[[nm]] <- ordered(v,levels=obs) }
      M <- as.matrix(lavaan::lavCor(d,ordered=names(d),missing='listwise',estimator='two.step',se='none',test='none',cor.smooth=FALSE,output='cor'))
      if(!identical(dim(M),c(k,k))||any(!is.finite(M))) stop('invalid'); M
    },error=function(e)NULL)
    if(!is.null(R) && sum(R)>0) out['ordinal_alpha'] <- k/(k-1)*(1-k/sum(R))
  }
  r <- tryCatch(qv_cfa_shared_construct_reliability(as.data.frame(zz),item_types=job$types),error=function(e)NULL)
  if(!is.null(r) && length(r$omega)==1L && is.finite(r$omega)) out['omega'] <- as.numeric(r$omega)
  out
}

run <- function() {
  qv_stage('input.read_config')
  cfg<-jsonlite::fromJSON(arg('--config'),simplifyVector=FALSE)
  path<-cfg$source_file
  df<-read_data(path, cfg$source_sheet)
  qv_stage('input.dataset_loaded',list(rows=nrow(df),columns=ncol(df),source_sheet=attr(df,'source_sheet')))
  if(anyDuplicated(names(df))||any(!nzchar(trimws(names(df))))) fail('Variable names must be unique and non-empty.')
  module<-cfg$module
  if(!module %in% c('data_quality','item_analysis','reliability','efa','cfa','consistency','known_groups','criterion_validity','measurement_invariance','test_retest','longitudinal')) fail('Unsupported Manual Block I module.')
  vars<-unlist(cfg$items,use.names=FALSE)
  # A supplied precomputed score is valid without selecting questionnaire items:
  # no silent re-scoring, reverse coding or item-bounds validation is applied.
  kg_precomputed <- identical(module,'known_groups') &&
    identical(as.character(cfg$known_groups$score_mode %||% ''),'precomputed')
  crit_scores <- if(identical(module,'criterion_validity'))
    as.character(unlist(cfg$criterion_validity$scores %||% list(),use.names=FALSE)) else character()
  crit_only_precomputed <- length(crit_scores)>0L && all(startsWith(crit_scores,'RAW:'))
  if(!length(vars) && (kg_precomputed || crit_only_precomputed)) {
    base<-list(status='SUPPORTED',module=module,source_sheet=attr(df,'source_sheet'),
               n_total=nrow(df),variables=list(),item_statistics=list(),
               score_source='PRECOMPUTED_COLUMN',
               method='External supplied numeric score; no item coding or transformation')
    if(kg_precomputed)return(qv_run_manual_known_groups(cfg,df,
          matrix(numeric(),nrow=nrow(df),ncol=0L),character(),base))
    return(qv_run_manual_criterion(cfg,df,matrix(numeric(),nrow=nrow(df),ncol=0L),character(),base))
  }
  if (!length(vars)) fail('Select at least one item.')
  if (anyDuplicated(vars)) fail('Selected item names are duplicated.')
  if(!all(vars %in% names(df))) fail(paste('Unknown columns:',paste(setdiff(vars,names(df)),collapse=', ')))
  if(!is.null(cfg$id_column) && nzchar(cfg$id_column)) {
    if(!cfg$id_column %in% names(df)) fail('ID column not found.')
  }
  meta<-cfg$item_metadata
  x<-matrix(NA_real_, nrow=nrow(df), ncol=length(vars),dimnames=list(NULL,vars))
  item_checks<-list()
  # Validate ALL selected items before any statistics. Do not silently coerce
  # malformed responses to NA, and do not stop at the first invalid cell.
  validation_issues<-list()
  add_issue<-function(row, nm, value, kind, explanation) {
    id_value<-if(!is.null(cfg$id_column) && nzchar(cfg$id_column) && cfg$id_column %in% names(df)) {
      as.character(df[[cfg$id_column]][[row]])
    } else NULL
    validation_issues[[length(validation_issues)+1L]] <<- list(
      excel_row=as.integer(row+1L),data_row=as.integer(row),
      participant_id=if(length(id_value)&&!is.na(id_value)) id_value else NULL,
      variable=nm,value=if(is.na(value)) NULL else as.character(value),
      issue_type=kind,explanation=explanation)
  }
  if(isTRUE(cfg$validation_only)&&!is.null(cfg$id_column)&&nzchar(cfg$id_column)) {
    ids<-trimws(as.character(df[[cfg$id_column]])); ids[is.na(df[[cfg$id_column]])]<-''
    if(any(!nzchar(ids))) for(i in which(!nzchar(ids))) add_issue(i,cfg$id_column,NA_character_,
      'MISSING_ID','Participant ID is blank; assign an ID or correct the source record.')
    # Duplicate IDs may be intentional in long-format T1/T2 datasets.
    # Do not flag as blocking until a Time variable has been specified.
  }
  # dev.357: QVal names factors F1, F2, ... (Factor_1, ...). An item with such a name collides with a factor
  # name inside the lavaan model ("latent variable names collide") and the CFA cannot be estimated.
  if(isTRUE(cfg$validation_only)) for(nm in vars) if(grepl('^(F|Factor_)[0-9]+$',nm,ignore.case=TRUE)) {
    validation_issues[[length(validation_issues)+1L]]<-list(
      excel_row=NULL,data_row=NULL,participant_id=NULL,variable=nm,value=NULL,issue_type='INVALID_SETUP',
      explanation=sprintf('The item name %s is also a factor name in QVal (factors are called F1, F2, ...). The CFA cannot run with this name. Rename the column in your file (for example, %s_item or Q_%s) and import it again.',nm,nm,nm))
  }
  for(j in seq_along(vars)) {
    nm<-vars[[j]]; m<-meta[[nm]]
    z<-df[[nm]]
    raw<-trimws(as.character(z)); raw[is.na(z)]<-NA_character_
    codes<-unlist(m$missing_codes,use.names=FALSE)
    if(length(codes)) raw[!is.na(raw)&raw %in% as.character(codes)]<-NA_character_
    invalid<-!is.na(raw)&!grepl('^[-+]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?$',raw,perl=TRUE)
    if(any(invalid)) for(i in which(invalid)) add_issue(i,nm,raw[[i]],'NONNUMERIC',
      'A numeric response is required. Check the source value or explicitly declare a missing code.')
    znum<-suppressWarnings(as.numeric(raw))
    minv<-suppressWarnings(as.numeric(m$min_value));maxv<-suppressWarnings(as.numeric(m$max_value))
    minv<-if(length(minv)==1L && is.finite(minv))minv else NA_real_
    maxv<-if(length(maxv)==1L && is.finite(maxv))maxv else NA_real_
    bounded<-is.finite(minv)&&is.finite(maxv)&&minv<maxv
    if((!identical(m$response_type,'Continuous') || isTRUE(m$reverse))&&!bounded) {
      validation_issues[[length(validation_issues)+1L]]<-list(
        excel_row=NULL,data_row=NULL,participant_id=NULL,variable=nm,value=NULL,
        issue_type='INVALID_SETUP',explanation='Valid allowed minimum and maximum are required for this item.')
      next
    }
    if(identical(m$response_type,'Continuous') && !isTRUE(m$reverse) && !bounded) {
      bad<-which(!is.na(znum)&((is.finite(minv)&znum<minv)|(is.finite(maxv)&znum>maxv)))
      for(i in bad) add_issue(i,nm,raw[[i]],'OUT_OF_RANGE',
        'Response is outside the specified continuous measurement bounds.')
    }
    if(bounded) {
      bad<-which(!is.na(znum)&(znum<minv|znum>maxv))
      for(i in bad) add_issue(i,nm,raw[[i]],'OUT_OF_RANGE',
        sprintf('Response is outside the declared range [%s, %s].',minv,maxv))
    }
    if(identical(m$response_type,'Binary') && bounded) {
      bad<-which(!is.na(znum)&znum>=minv&znum<=maxv & !(znum %in% c(minv,maxv)))
      for(i in bad) add_issue(i,nm,raw[[i]],'INVALID_BINARY',
        sprintf('Binary response must equal either %s or %s.',minv,maxv))
    }
    if(identical(m$response_type,'Ordinal')) {
      bad<-which(!is.na(znum)&abs(znum-round(znum))>1e-8 &
        (!bounded | (znum>=minv&znum<=maxv)))
      for(i in bad) add_issue(i,nm,raw[[i]],'NONINTEGER_ORDINAL',
        'Ordinal responses must be whole numbers.')
    }
    if(isTRUE(m$reverse) && bounded) znum<-ifelse(is.na(znum),NA_real_,minv+maxv-znum)
    x[,j]<-znum
    item_checks[[nm]]<-list(type=m$response_type,reverse=isTRUE(m$reverse),min=minv,max=maxv,missing_codes=as.list(codes))
  }
  # Home preflight: informative questionnaire-item diagnostics only.
  # These are not model-specific CFA/EFA admissibility tests and never block entry.
  home_warnings<-list()
  if(isTRUE(cfg$validation_only)) {
    add_warning<-function(variable, level, finding, details, recommendation) {
      home_warnings[[length(home_warnings)+1L]] <<- list(
        level=level,variable=variable,finding=finding,details=details,
        recommendation=recommendation)
    }
    for(j in seq_along(vars)) {
      nm<-vars[[j]]; v<-x[,j]; m<-meta[[nm]]
      lo<-suppressWarnings(as.numeric(m$min_value)); hi<-suppressWarnings(as.numeric(m$max_value))
      lo<-if(length(lo)==1L&&is.finite(lo))lo else NA_real_
      hi<-if(length(hi)==1L&&is.finite(hi))hi else NA_real_
      valid<-is.finite(v)
      if(is.finite(lo))valid<-valid&v>=lo
      if(is.finite(hi))valid<-valid&v<=hi
      good<-v[valid]; ng<-length(good); total<-length(v)
      rawv<-trimws(as.character(df[[nm]])); rawv[is.na(df[[nm]])]<-''
      declared_codes<-as.character(unlist(m$missing_codes,use.names=FALSE))
      miss<-sum(rawv=='' | rawv %in% declared_codes)
      if(total>0L&&miss>0L) add_warning(nm,'Review','Missing responses',
        sprintf('%d of %d responses (%.1f%%) are missing or declared missing.',miss,total,100*miss/total),
        'Check missing-value coding and consider how missing data will be handled in analysis.')
      if(ng==0L) {
        add_warning(nm,'Elevated','No valid responses',
          'No valid numeric responses remain after applying Item settings.',
          'Inspect the data, missing codes and allowed range; this Item cannot contribute to most analyses.')
        next
      }
      if(length(unique(good))==1L) add_warning(nm,'Elevated','No observed variation',
        sprintf('All %d observed responses have the same value.',ng),
        'Inspect the Item distribution. Many correlation-based analyses cannot use a constant Item.')
      if(ng>=10L&&length(unique(good))>1L&&is.finite(stats::sd(good))&&
         stats::sd(good)<1e-8) add_warning(nm,'Review','Near-zero variation',
         'Responses show almost no numerical variation.',
         'Inspect the response distribution before correlation-based analysis.')
      if(ng>=20L&&is.finite(lo)&&is.finite(hi)&&lo<hi) {
        floor_pct<-100*mean(good==lo); ceiling_pct<-100*mean(good==hi)
        if(floor_pct>=75) add_warning(nm,'Review','Possible floor effect',
          sprintf('%.1f%% of observed responses equal the declared minimum (%s).',floor_pct,format(lo)),
          'Check whether the Item can discriminate among participants at the lower end.')
        if(ceiling_pct>=75) add_warning(nm,'Review','Possible ceiling effect',
          sprintf('%.1f%% of observed responses equal the declared maximum (%s).',ceiling_pct,format(hi)),
          'Check whether the Item can discriminate among participants at the upper end.')
      }
      if(m$response_type %in% c('Ordinal','Binary')&&ng>=20L) {
        counts<-table(good); tiny<-counts[counts<=max(3L,ceiling(0.01*ng))]
        if(length(tiny)>0L) add_warning(nm,'Review','Rare response categories',
          paste(paste0(names(tiny),' (n=',as.integer(tiny),')'),collapse=', '),
          'Examine category frequencies. Sparse categories can destabilize ordinal estimation; no category is changed automatically.')
      }
    }
    if(ncol(x)>1L&&nrow(x)>=10L) {
      for(j in seq_len(ncol(x)-1L)) for(k in seq.int(j+1L,ncol(x))) {
        a<-x[,j]; b<-x[,k]; keep<-is.finite(a)&is.finite(b)
        if(sum(keep)<20L||length(unique(a[keep]))<2L||length(unique(b[keep]))<2L)next
        rho<-suppressWarnings(stats::cor(a[keep],b[keep],method='spearman'))
        if(is.finite(rho)&&abs(rho)>=0.95) add_warning(
          paste(vars[c(j,k)],collapse=' / '),'Review','Very high inter-item association',
          sprintf('Spearman rho = %.3f among %d complete item pairs.',rho,sum(keep)),
          'Review possible content overlap; this is not an automatic recommendation to delete an Item.')
      }
    }
  }
  # dev.347: name repeated participant IDs on Home (Guided later stops on them with a general message).
  if(isTRUE(cfg$validation_only) && length(cfg$id_column)==1L && !is.na(cfg$id_column) && nzchar(cfg$id_column) && cfg$id_column %in% names(df)) {
    idv<-trimws(as.character(df[[cfg$id_column]])); idv<-idv[!is.na(idv)&nzchar(idv)]
    tab<-table(idv); rep_ids<-tab[tab>1L]
    if(length(rep_ids)) {
      shown<-head(names(rep_ids),10L)
      home_warnings<-c(list(list(level='Elevated',variable=cfg$id_column,finding='Repeated participant ID',
        details=sprintf('%d ID value(s) appear more than once: %s%s.',length(rep_ids),
          paste(sprintf('%s (%d times)',shown,as.integer(rep_ids[shown])),collapse=', '),if(length(rep_ids)>10L)', ...' else ''),
        recommendation='Guided needs one row per participant. If a row was entered twice, delete the copy in Data view. Repeated IDs are expected only in long-format files with several time points.')),home_warnings)
    }
  }
  home_warning_summary<-list(count=length(home_warnings),checked_items=length(vars),
    checked_participants=nrow(df),method='Exploratory item-level preflight; not a model-specific CFA/EFA diagnostic.')
  if(length(validation_issues)) {
    qv_stage('input.validation_failed',list(issue_count=length(validation_issues),
      affected_variables=length(unique(vapply(validation_issues,function(v)v$variable,character(1))))))
    return(list(status='DATA_VALIDATION_ERROR',module=module,
      message=sprintf('%d input issue(s) found in %d variable(s). No statistical analysis was performed.',
        length(validation_issues),length(unique(vapply(validation_issues,function(v)v$variable,character(1))))),
      validation_issues=validation_issues,validation_warnings=home_warnings,warning_summary=home_warning_summary,validation_summary=list(
        issue_count=length(validation_issues),checked_items=length(vars),checked_participants=nrow(df)),
      source_sheet=attr(df,'source_sheet')))
  }
  # Reuse the exact Manual item validation in Guided before sample planning.
  # Exit before ANY descriptive/EFA calculation when invoked in validation-only mode.
  if(isTRUE(cfg$validation_only)) {
    return(list(status='VALIDATED',module='input_validation',message='All selected item responses meet their declared coding rules.',
      validation_issues=list(),validation_warnings=home_warnings,warning_summary=home_warning_summary,validation_summary=list(issue_count=0L,
      checked_items=length(vars),checked_participants=nrow(df)),
      source_sheet=attr(df,'source_sheet')))
  }
  n<-nrow(x)
  if(n<2) fail('At least two observations are required.')
  qv_stage('input.item_validation_complete',list(selected_items=length(vars),complete_cases=sum(stats::complete.cases(x)),item_category_counts=as.list(stats::setNames(vapply(seq_len(ncol(x)),function(j)length(unique(x[is.finite(x[,j]),j])),integer(1)),vars)),missing_per_item=as.list(stats::setNames(as.integer(colSums(is.na(x))),vars))))
  item_stats<-lapply(seq_along(vars),function(j) {
    v<-x[,j]; good<-v[is.finite(v)]; m<-meta[[vars[[j]]]]
    lo<-if(length(m$min_value))as.numeric(m$min_value) else NA_real_;hi<-if(length(m$max_value))as.numeric(m$max_value) else NA_real_
    list(item=vars[[j]],n=length(good),missing=n-length(good),missing_pct=100*(n-length(good))/n,
         mean=if(length(good)) mean(good) else NULL,
         sd=if(length(good)>1) stats::sd(good) else NULL,
         median=if(length(good)) stats::median(good) else NULL,
         q1=if(length(good)) unname(stats::quantile(good,0.25,type=7)) else NULL,
         q3=if(length(good)) unname(stats::quantile(good,0.75,type=7)) else NULL,
         min=if(length(good)) min(good) else NULL,max=if(length(good)) max(good) else NULL,
         floor_pct=if(length(good)&&is.finite(lo)) 100*mean(good==lo) else NULL,
         ceiling_pct=if(length(good)&&is.finite(hi)) 100*mean(good==hi) else NULL,
         unique_n=length(unique(good)),
         # dev.351: sample-adjusted skewness G1 and excess kurtosis G2 (SPSS/SAS definitions).
         skewness=qv351_skew(good),kurtosis=qv351_kurt(good))
  })
  base<-list(status='SUPPORTED',module=module,source_sheet=attr(df,'source_sheet'),n_total=n,variables=as.list(vars),
             item_statistics=item_stats,item_metadata=item_checks,method='Complete raw responses; declared missing codes and reverse-scoring applied.')
  base$data_warnings<-as.list(qv368_data_warnings(x,module,df,cfg$id_column))
  if(module=='test_retest') return(qv_run_manual_test_retest(cfg,df,x,vars,base))
  if(module=='longitudinal') return(qv_run_manual_longitudinal(cfg,df,x,vars,base))
  if(module=='known_groups') return(qv_run_manual_known_groups(cfg,df,x,vars,base))
  if(module=='criterion_validity') return(qv_run_manual_criterion(cfg,df,x,vars,base))
  if(module=='measurement_invariance') return(qv_run_manual_measurement_invariance(cfg,df,x,vars,base))
  if(module=='data_quality') {
    adv<-cfg$descriptive_advanced
    requested<-if(is.null(adv$metrics)) character() else unlist(adv$metrics,use.names=FALSE)
    allowed<-c('item_rest','inter_item','mean_inter_item','redundancy','discrimination','categories','item_review')
    if(length(setdiff(requested,allowed))) fail('Unsupported descriptive advanced metric.')
    if(length(requested)) {
      mode<-if(identical(adv$correlation,'spearman'))'spearman' else if(identical(adv$correlation,'polychoric'))'polychoric' else 'pearson'
      # dev.351: polychoric inter-item matrix (psych, pairwise, same engine as EFA). Item-rest r stays Pearson.
      poly_R<-NULL
      if(mode=='polychoric') {
        if(!all(vapply(vars,function(v)as.character(meta[[v]]$response_type)%in%c('Ordinal','Binary'),logical(1)))) fail('Polychoric correlations need every selected item declared Ordinal or Binary.')
        if(length(vars)<2L) fail('Polychoric correlations need at least two items.')
        poly_R<-tryCatch(qv_efa_shared_cor(x,vapply(vars,function(v)tolower(as.character(meta[[v]]$response_type)),character(1)),method='polychoric',missing='pairwise')$matrix,
          error=function(e) fail(paste('Polychoric correlations could not be estimated:',conditionMessage(e))))
        dimnames(poly_R)<-list(vars,vars)
      }
      redundancy_limit<-suppressWarnings(as.numeric(adv$redundancy_threshold))
      if(length(redundancy_limit)!=1L||!is.finite(redundancy_limit)||redundancy_limit<=0||redundancy_limit>1) redundancy_limit<-0.85
      rest_limit<-suppressWarnings(as.numeric(adv$item_rest_threshold))
      if(length(rest_limit)!=1L||!is.finite(rest_limit)||rest_limit< -1||rest_limit>1) rest_limit<-0.30
      qv_stage('descriptive.advanced.start',list(metrics=as.list(requested),correlation=mode))
      adv_out<-list(correlation=mode,item_rest_method=if(mode=='spearman')'spearman' else 'pearson',requested=as.list(requested),warnings=list(),
                    thresholds=list(redundancy=redundancy_limit,item_rest=rest_limit))
      safely<-function(expr)tryCatch(expr,error=function(e){adv_out$warnings[[length(adv_out$warnings)+1L]]<<-conditionMessage(e);NULL})
      make_r<-function(a,b) {
        pair<-is.finite(a)&is.finite(b)
        if(sum(pair)<3L||stats::sd(a[pair])==0||stats::sd(b[pair])==0)return(NULL)
        v<-suppressWarnings(stats::cor(a[pair],b[pair],method=if(mode=='polychoric')'pearson' else mode))
        if(is.finite(v))as.numeric(v) else NULL
      }
      want_corr<-any(c('inter_item','mean_inter_item','redundancy','item_review') %in% requested)
      if(want_corr) {
        pairs<-list()
        if(length(vars)>1L)for(i in seq_len(length(vars)-1L))for(j in (i+1L):length(vars)) {
          v<-if(!is.null(poly_R)){pv<-poly_R[i,j];if(is.finite(pv))as.numeric(pv) else NULL} else make_r(x[,i],x[,j]); np<-sum(is.finite(x[,i])&is.finite(x[,j]))
          pairs[[length(pairs)+1L]]<-list(item_1=vars[[i]],item_2=vars[[j]],r=v,n=np)
        }
        usable<-vapply(pairs,function(z)if(is.null(z$r))NA_real_ else z$r,numeric(1))
        adv_out$inter_item<-pairs
        adv_out$mean_inter_item<-if(any(is.finite(usable)))mean(usable[is.finite(usable)]) else NULL
        adv_out$mean_absolute_inter_item<-if(any(is.finite(usable)))mean(abs(usable[is.finite(usable)])) else NULL
        adv_out$redundancy<-Filter(function(z)!is.null(z$r)&&abs(z$r)>=redundancy_limit,pairs)
      }
      if(any(c('item_rest','discrimination','item_review')%in%requested)) {
        item_rows<-lapply(seq_along(vars),function(j){
          oth<-setdiff(seq_along(vars),j)
          if(!length(oth))return(list(item=vars[[j]],item_rest_r=NULL,complete_n=0L,discrimination=NULL))
          # Complete-case item and item-rest score (no missing-value prorating).
          xx<-x[,c(j,oth),drop=FALSE]; ok<-stats::complete.cases(xx)
          a<-x[ok,j]; rest<-rowSums(x[ok,oth,drop=FALSE]); ri<-make_r(a,rest)
          discrimination<-NULL;nlo<-0L;nhi<-0L
          if(length(a)>=8L&&length(unique(rest))>=2L) {
            # 27% extreme groups by independently computed rest score.
            ngrp<-max(2L,floor(length(a)*0.27))
            ord<-order(rest,seq_along(rest));lo<-ord[seq_len(ngrp)];hi<-tail(ord,ngrp)
            if(max(rest[lo])<min(rest[hi])) {
              discrimination<-as.numeric(mean(a[hi])-mean(a[lo]));nlo<-length(lo);nhi<-length(hi)
            }
          }
          list(item=vars[[j]],item_rest_r=ri,complete_n=length(a),discrimination=discrimination,
               lower_group_n=nlo,upper_group_n=nhi)
        })
        adv_out$item_diagnostics<-item_rows
      }
      if(any(c('categories','item_review')%in%requested)) {
        adv_out$categories<-lapply(seq_along(vars),function(j){
          z<-x[is.finite(x[,j]),j]
          m<-meta[[vars[[j]]]]
          observed<-sort(unique(z))
          permitted<-if(m$response_type%in%c('Binary','Ordinal') &&
              is.finite(as.numeric(m$max_value)-as.numeric(m$min_value)) &&
              as.numeric(m$max_value)-as.numeric(m$min_value)<=50 &&
              all(c(as.numeric(m$min_value),as.numeric(m$max_value))==round(c(as.numeric(m$min_value),as.numeric(m$max_value)))))
            seq(as.numeric(m$min_value),as.numeric(m$max_value)) else observed
          tb<-table(factor(z,levels=permitted))
          list(item=vars[[j]],n=length(z),frequencies=lapply(seq_along(tb),function(i)
            list(category=names(tb)[[i]],n=as.integer(tb[[i]]),pct=if(length(z))as.numeric(100*tb[[i]]/length(z)) else NULL)))
        })
      }
      if('item_review'%in%requested) {
        rows<-adv_out$item_diagnostics
        adv_out$review<-lapply(rows,function(z){
          st<-item_stats[[match(z$item,vars)]]; flagged<-character()
          if(!is.null(z$item_rest_r)&&z$item_rest_r<rest_limit)flagged<-c(flagged,'Low corrected item-rest association')
          if(!is.null(st$unique_n)&&st$unique_n<2L)flagged<-c(flagged,'No observed variability')
          if(!is.null(st$missing_pct)&&st$missing_pct>=20)flagged<-c(flagged,'At least 20% missing responses')
          if(!is.null(st$floor_pct)&&st$floor_pct>=80)flagged<-c(flagged,'At least 80% at minimum category')
          if(!is.null(st$ceiling_pct)&&st$ceiling_pct>=80)flagged<-c(flagged,'At least 80% at maximum category')
          if(length(adv_out$redundancy)&&any(vapply(adv_out$redundancy,function(p)z$item%in%c(p$item_1,p$item_2),logical(1))))flagged<-c(flagged,'High absolute inter-item association')
          list(item=z$item,flags=as.list(flagged),n_flags=length(flagged))
        })
      }
      base$advanced_item_diagnostics<-adv_out
      qv_stage('descriptive.advanced.complete',list(metrics=as.list(requested)))
    }
    if(!is.null(cfg$id_column) && nzchar(cfg$id_column)) {
      ids<-as.character(df[[cfg$id_column]]); valid<-!is.na(ids)&nzchar(trimws(ids))
      base$id_missing<-sum(!valid)
      base$id_duplicates<-sum(duplicated(ids[valid]))
    }
    base$complete_cases<-sum(stats::complete.cases(x))
    base$rows_with_any_missing<-sum(rowSums(is.na(x))>0)
    base$missing_cells<-sum(is.na(x))
    base$missing_pct<-100*mean(is.na(x))
    return(base)
  }
  if(module=='consistency') {
    uncertainty<-cfg$consistency$confidence_intervals
    ci_enabled<-isTRUE(uncertainty$enabled)
    ci_level<-if(is.null(uncertainty$level))0.95 else as.numeric(uncertainty$level)
    ci_B<-if(is.null(uncertainty$replicates))200L else as.integer(uncertainty$replicates)
    ci_seed<-if(is.null(uncertainty$seed))2026L else as.integer(uncertainty$seed)
    # build 366: the CI for alpha is always computed (percentile bootstrap, at least 1000 resamples, fast);
    # the CIs for ordinal alpha and omega stay optional because every resample refits a model.
    if(length(ci_level)!=1L||!is.finite(ci_level)||ci_level<=0.5||ci_level>=1||length(ci_seed)!=1L||is.na(ci_seed)||
      (ci_enabled && (length(ci_B)!=1L||is.na(ci_B)||ci_B<200L||ci_B>5000L)))fail('Invalid bootstrap CI configuration: level (0.5,1), replicates 200–5000 and a finite integer seed required.')
    qv_stage('consistency.prepare')
    factor_map <- cfg$consistency$factor_map
    if(is.null(factor_map) || length(factor_map)!=length(vars)) fail('Assign each selected item to a construct.')
    group_names <- vapply(vars,function(item) {
      v<-factor_map[[item]]
      if(is.null(v)||length(v)!=1L)fail(paste('Missing construct for item',item))
      as.character(v)
    },character(1))
    if(any(!grepl('^[A-Za-z][A-Za-z0-9_.]*$',group_names)))fail('Construct identifiers must be valid factor names.')
    groups<-split(vars,group_names)
    if(any(lengths(groups)<2L))fail('Each construct requires two or more items.')
    safe_num<-function(x)if(length(x)==1L&&is.numeric(x)&&is.finite(x))as.numeric(x) else NULL
    alpha_for<-function(z) {
      z<-as.matrix(z);k<-ncol(z)
      if(k<2L||nrow(z)<3L)return(NULL)
      S<-tryCatch(stats::cov(z),error=function(e)NULL)
      if(is.null(S)||any(!is.finite(S))||sum(S)<=0)return(NULL)
      safe_num(k/(k-1)*(1-sum(diag(S))/sum(S)))
    }
    # dev.315: the same shared reliability definition as CFA and Guided module 7
    # (observed-total-score omega: McDonald for continuous, Green & Yang for ordinal).
    rel_types<-function(z) setNames(toupper(vapply(names(z),function(v)as.character(meta[[v]]$response_type),character(1))),names(z))
    rel_for<-function(z) tryCatch(qv_cfa_shared_construct_reliability(as.data.frame(z),item_types=rel_types(as.data.frame(z))),error=function(e)NULL)
    omega_for<-function(z) {
      r<-rel_for(z); if(is.null(r)) NULL else safe_num(r$omega)
    }
    ordinal_for<-function(z,fac) {
      k<-ncol(z)
      if(k<2L||nrow(z)<=k+1L)return(NULL)
      R<-tryCatch(qv_ordinal_cor(z,paste0('consistency.ordinal.',fac),trace=FALSE),error=function(e)NULL)
      if(is.null(R)||sum(R)<=0)return(NULL)
      safe_num(k/(k-1)*(1-k/sum(R)))
    }
    ci_eval<-function(z,fac,ordinal_ok) {
      # Preserve global RNG state and deterministic construct-local streams.
      had_seed<-exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
      if(had_seed) old_seed<-get('.Random.seed',envir=.GlobalEnv)
      on.exit({if(had_seed)assign('.Random.seed',old_seed,envir=.GlobalEnv) else if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))rm('.Random.seed',envir=.GlobalEnv)},add=TRUE)
      set.seed(ci_seed+match(fac,names(groups))-1L)
      n_alpha<-if(ci_enabled) max(1000L,ci_B) else 1000L
      reps<-list()
      # dev.353: same resamples as before (same seed and order), computed on all CPU cores.
      idx<-lapply(seq_len(n_alpha),function(b)sample.int(nrow(z),nrow(z),replace=TRUE))
      zm<-as.matrix(z)
      reps$alpha<-vapply(idx,function(i){a<-alpha_for(zm[i,,drop=FALSE]);if(is.null(a))NA_real_ else a},numeric(1))
      if(ci_enabled) {
      boot<-qv332_boot_map(ci_B,'qv332_worker_consistency353',list(z=as.data.frame(z),idx=idx[seq_len(ci_B)],ordinal_ok=ordinal_ok,types=rel_types(as.data.frame(z))),paste('Bootstrap',fac))
      bm<-t(vapply(boot,function(v) if(is.numeric(v)&&length(v)==3L) as.numeric(v) else rep(NA_real_,3L),numeric(3)))
      if(ordinal_ok) reps$ordinal_alpha<-bm[,2L]
      reps$omega<-bm[,3L]
      }
      result<-list(); tails<-c((1-ci_level)/2,1-(1-ci_level)/2)
      for(key in names(reps)) {
        good<-reps[[key]][is.finite(reps[[key]])]; n_req<-length(reps[[key]])
        success<-length(good)
        result[[key]]<-list(method='Percentile nonparametric bootstrap',level=ci_level,
          requested=n_req,successful=success,failed=n_req-success,seed=ci_seed+match(fac,names(groups))-1L,
          lower=if(success>=ceiling(n_req*0.80))as.numeric(stats::quantile(good,tails[[1]],names=FALSE)) else NULL,
          upper=if(success>=ceiling(n_req*0.80))as.numeric(stats::quantile(good,tails[[2]],names=FALSE)) else NULL,
          status=if(success>=ceiling(n_req*0.80))'Available' else 'Insufficient successful bootstrap replicates')
      }
      result
    }
    constr<-list();deleted<-list()
    for(fac in names(groups)) {
      it<-groups[[fac]];k<-length(it)
      xx<-as.data.frame(x[,it,drop=FALSE]);xx<-xx[stats::complete.cases(xx),,drop=FALSE]
      n_eff<-nrow(xx); warnings<-character()
      bad<-qv368_item_problems(x[,it,drop=FALSE])
      if(length(bad$empty)) warnings<-c(warnings,paste0('No valid responses in: ',qv368_names(bad$empty),'. The coefficients cannot be calculated until this item is removed or corrected.'))
      if(length(bad$constant)) warnings<-c(warnings,paste0('All responses are the same in: ',qv368_names(bad$constant),'. This item adds no information to the scale.'))
      a<-alpha_for(xx)
      ordinal_ok<-all(vapply(it,function(itm)meta[[itm]]$response_type %in% c('Ordinal','Binary'),logical(1)))
      ao<-NULL
      if(ordinal_ok && n_eff>k+1L) {
        oR<-tryCatch(qv_ordinal_cor(xx,paste0('consistency.ordinal_alpha.',fac)),error=function(e){warnings<<-c(warnings,paste('Ordinal alpha:',conditionMessage(e)));NULL})
        if(!is.null(oR) && sum(oR)>0)ao<-safe_num(k/(k-1)*(1-k/sum(oR)))
      } else if(!ordinal_ok) warnings<-c(warnings,'Ordinal alpha requires all items declared Ordinal or Binary.')
      # Unidimensional MINRES omega: refit the entire factor model for every bootstrap sample.
      rel_main<-rel_for(xx)
      omega<-if(is.null(rel_main)) NULL else safe_num(rel_main$omega)
      omega_latent<-if(is.null(rel_main)) NULL else safe_num(rel_main$omega_latent)
      if(!is.null(rel_main) && identical(rel_main$omega_scale,'not defined for mixed indicator types')) warnings<-c(warnings,'Observed-score omega is not defined for mixed continuous/categorical items; latent-scale omega is reported instead.')
      if(k<3L) warnings<-c(warnings,'Omega requires at least three indicators in this implementation.')
      ci<-if(n_eff>=8L)ci_eval(xx,fac,ordinal_ok) else NULL
      if(is.null(ci))warnings<-c(warnings,'Bootstrap CI requires at least eight complete responses.')
      if(!is.null(ci))for(key in names(ci))if(ci[[key]]$status!='Available')
        warnings<-c(warnings,paste(key,'CI unavailable:',ci[[key]]$status))
      # dev.351: odd-even split half, SEM of the sum score.
      total_sd<-if(n_eff>=3L) stats::sd(rowSums(xx)) else NA_real_
      sem_of<-function(rel) if(!is.null(rel)&&is.finite(rel)&&rel<=1&&is.finite(total_sd)) as.numeric(total_sd*sqrt(max(0,1-rel))) else NULL
      precision<-list(split_half=qv351_split_half(xx),
        sum_mean=if(n_eff>=1L)mean(rowSums(xx)) else NULL,sum_sd=if(is.finite(total_sd))total_sd else NULL,
        sem_alpha=sem_of(a),sem_omega=sem_of(omega))
      constr[[length(constr)+1L]]<-list(factor=fac,n_items=k,n=n_eff,alpha=a,ordinal_alpha=ao,omega=omega,omega_latent=omega_latent,omega_method=if(is.null(rel_main))NULL else rel_main$omega_method,confidence_intervals=ci,precision=precision,
        warning=if(length(warnings))paste(unique(warnings),collapse='; ') else NULL)
      for(item in it) {
        reduced<-xx[,setdiff(it,item),drop=FALSE]
        deleted[[length(deleted)+1L]]<-list(factor=fac,item=item,n=nrow(reduced),alpha=alpha_for(reduced))
      }
      qv_stage(paste0('consistency.construct.',fac),list(items=it,n=n_eff,alpha=a,ordinal_alpha=ao,omega=omega,warnings=as.list(warnings)))
    }
    result<-base;result$consistency<-list(constructs=constr,if_deleted=deleted)
    result$method<-'Constructwise observed-score alpha; polychoric ordinal alpha (latent-response scale); omega of the observed total score from a one-factor CFA (McDonald omega total for continuous items, categorical omega of Green & Yang 2009 for ordinal/binary items), plus standardized latent-scale omega; complete cases; percentile bootstrap CI for alpha; optional percentile bootstrap CIs for ordinal alpha and omega with full re-estimation.'
    return(result)
  }
  if(module=='cfa') {
    qv_stage('cfa.prepare')
    if(!requireNamespace('lavaan',quietly=TRUE)) fail('Manual CFA requires the validated lavaan R package.')
    cfa <- cfg$cfa
    if(is.null(cfa)) fail('CFA settings are required.')
    model <- as.character(cfa$model_syntax)
    additional <- cfa$additional_paths
    if(!is.null(additional) && length(additional)) {
      pathlines <- unlist(additional,use.names=FALSE)
      if(any(!grepl('^[A-Za-z][A-Za-z0-9_.]*\\s*(=~|~~)\\s*[A-Za-z][A-Za-z0-9_.]*$',pathlines,perl=TRUE)))
        fail('Additional CFA paths must be a simple covariance or factor loading between selected model variables.')
      model <- paste(c(model,pathlines),collapse='\n')
    }
    if(length(model)!=1L || !nzchar(trimws(model)) || nchar(model)>25000L) fail('Specify a supported CFA model syntax.')
    # Allow measurement paths, covariances, and lavaan parameter modifiers;
    # NEVER evaluate model syntax as arbitrary R code.
    lines <- strsplit(model,'\n',fixed=FALSE)[[1]]
    lines <- trimws(sub('#.*$','',lines))
    lines <- lines[nzchar(lines)]
    if(!length(lines) || any(!grepl('^[A-Za-z][A-Za-z0-9_.]*\\s*(=~|~~)\\s*[A-Za-z0-9_.+* -]+$',lines,perl=TRUE)))
      fail('CFA syntax must contain only supported measurement (=~) and covariance (~~) statements. No free R expressions are permitted.')
    estimator<-as.character(cfa$estimator)
    if(!estimator %in% c('ML','MLR','WLSMV','ULSMV')) fail('Unsupported CFA estimator.')
    treat<-as.character(cfa$indicator_treatment)
    if(!treat %in% c('continuous','ordinal','mixed')) fail('Invalid CFA indicator treatment.')
    miss<-as.character(cfa$missing)
    if(treat=='continuous' && qv338_categorical_estimator(estimator)) fail('WLSMV and ULSMV are reserved for ordinal-indicator CFA.')
    if(treat!='continuous' && !qv338_categorical_estimator(estimator)) fail('Categorical threshold CFA requires WLSMV or ULSMV; use continuous treatment explicitly for ML/MLR.')
    if(treat!='continuous' && miss!='pairwise' && miss!='listwise') fail('Ordinal CFA supports listwise or pairwise missingness.')
    if(treat=='continuous' && !miss %in% c('fiml','listwise')) fail('Continuous ML-family CFA supports FIML or listwise missingness.')
    scale <- as.character(cfa$scaling)
    if(!scale %in% c('marker','unit')) fail('Invalid factor scaling option.')
    parameter <- as.character(cfa$parameterization)
    if(treat!='continuous' && !parameter %in% c('delta','theta')) fail('Invalid ordinal parameterization.')
    if(length(vars)<3L) fail('CFA requires at least three selected indicators in this release.')
    item_types <- setNames(vapply(vars,function(v) as.character(meta[[v]]$response_type),character(1)),vars)
    categorical_items <- qv_cfa_shared_ordered_items(item_types,vars)
    if(treat=='mixed') {
      if(!length(categorical_items) || length(categorical_items)==length(vars))
        fail('Mixed CFA requires at least one continuous and one ordinal/binary indicator.')
    }
    if(treat=='ordinal' && length(categorical_items)!=length(vars)) fail('Categorical CFA requires all selected indicators declared Ordinal or Binary.')

    effective_types <- if(treat=='continuous')setNames(rep('CONTINUOUS',length(vars)),vars) else item_types
    qv368_stop_unusable(x,'CFA')
    complete <- if(miss=='listwise')x[stats::complete.cases(x),,drop=FALSE] else x
    if(miss=='listwise' && nrow(complete)>=20L) qv368_stop_unusable(complete,'CFA',complete=TRUE)
    n_eff <- nrow(complete)
    if(n_eff < 20L) fail('At least 20 analytical observations are required for Manual CFA estimation; larger samples may be necessary for valid inference.')
    d <- as.data.frame(complete)
    if(treat!='continuous') {
      for(j in which(names(d) %in% categorical_items)) {
        if(any(abs(d[[j]][is.finite(d[[j]])]-round(d[[j]][is.finite(d[[j]])]))>1e-8)) fail(paste(vars[[j]],'contains noninteger ordinal responses.'))
        if(length(unique(d[[j]][is.finite(d[[j]])]))<2L) fail(paste(vars[[j]],'has fewer than two observed categories.'))
        d[[j]] <- ordered(d[[j]],levels=sort(unique(d[[j]][is.finite(d[[j]])])))
      }
    }
    qv_stage('cfa.estimate',list(estimator=estimator,indicator_treatment=treat,missing=miss,n=n_eff,items=length(vars),model_syntax=model))
    fit <- tryCatch(qv338_cfa_fit(model=model,data=d,estimator=estimator,
                    ordered=if(treat!='continuous')categorical_items else NULL,
                    missing=miss,scaling=scale,parameterization=if(treat!='continuous')parameter else 'delta'),
                    error=function(e) fail(paste('CFA estimation failed:',conditionMessage(e))))
    variant <- if(is.null(cfa$fit_variant)) 'auto' else as.character(cfa$fit_variant)
    if(!variant %in% c('auto','standard','robust','both')) fail('CFA fit variant must be auto, standard, robust or both.')
    # WLSMV's adjusted test remains primary even in the standard display.
    measures <- qv338_cfa_fits(fit, variant=if(variant=='both')'auto' else variant,estimator=estimator)
    converged <- isTRUE(lavaan::lavInspect(fit,'converged'))
    qv_stage('cfa.fit_finished',list(converged=converged))
    lav_tests <- tryCatch(lavaan::lavInspect(fit,'test'),error=function(e)list(error=conditionMessage(e)))
    as_nullable <- function(z) if(length(z)==1L && is.numeric(z) && is.finite(z)) as.numeric(z) else NULL
    z <- measures$primary
    fm <- list(chisq=as_nullable(z$chisq),df=as_nullable(z$df),p=as_nullable(z$p),
               test_type=z$test_type,fit_type=z$fit_type,
               cfi=as_nullable(z$cfi),tli=as_nullable(z$tli),rmsea=as_nullable(z$rmsea),
               rmsea_ci_lower=as_nullable(z$rmsea_ci_lower),rmsea_ci_upper=as_nullable(z$rmsea_ci_upper),
               srmr=as_nullable(z$srmr),
               cfi_robust=as_nullable(measures$robust$cfi),rmsea_robust=as_nullable(measures$robust$rmsea),
               fit_variant=variant,all_variants=measures[c('standard','scaled','robust')])
    safe_fit <- function(nm) { z <- tryCatch(lavaan::fitMeasures(fit,nm),error=function(e)NA_real_);as_nullable(as.numeric(z)) }
    qv_stage('cfa.fit_statistics',list(chi_square=fm$chisq,df=fm$df,p_value=fm$p,p_available=!is.null(fm$p),
      test_type=fm$test_type,standard_chisq=safe_fit('chisq'),
      p_reason=if(is.null(fm$p))'Selected model test statistic or p-value unavailable' else NULL,
      test_names=names(lav_tests),test_details=lav_tests,
      robust_cfi=fm$cfi_robust,robust_rmsea=fm$rmsea_robust))
    param <- tryCatch(lavaan::parameterEstimates(fit,standardized=TRUE,ci=TRUE),error=function(e)NULL)
    rows<-list()
    if(!is.null(param)) {
      use<-param$op %in% c('=~','~~')
      rows<-lapply(which(use),function(i) {
        row<-param[i,,drop=FALSE]
        fields<-c('lhs','op','rhs','est','se','z','pvalue','ci.lower','ci.upper','std.all')
        vals<-lapply(fields,function(f){v<-row[[f]][[1]];if(is.numeric(v)&&!is.finite(v))NULL else v})
        names(vals)<-fields;vals
      })
    }
    warnings<-as.character(attr(fit,'qv_cfa_warnings'))
    if(!converged) warnings<-c(warnings,'Model did not converge; fit and estimates must not be treated as admissible.')
    vc<-tryCatch(lavaan::lavInspect(fit,'vcov'),error=function(e)NULL)
    if(is.null(vc)||any(!is.finite(vc))) warnings<-c(warnings,'Parameter covariance matrix unavailable or contains invalid values.')
    if(!is.null(param)) {
      neg_res <- param$op=='~~' & param$lhs==param$rhs &
                 is.finite(param$est) & param$est < -1e-8
      if(any(neg_res,na.rm=TRUE)) warnings<-c(warnings,paste('Negative residual or latent variance:',paste(unique(param$lhs[neg_res]),collapse=', ')))
    }
    psi<-tryCatch(lavaan::lavInspect(fit,'cov.lv'),error=function(e)NULL)
    if(is.matrix(psi) && ncol(psi)>1L) {
      ev<-tryCatch(eigen(psi,symmetric=TRUE,only.values=TRUE)$values,error=function(e)NULL)
      if(is.null(ev)||any(!is.finite(ev))||min(ev) < -1e-8) warnings<-c(warnings,'Latent covariance matrix is not positive semidefinite.')
    }
    qv_stage('cfa.admissibility',list(warnings=as.list(warnings),latent_covariance_eigenvalues=if(is.matrix(psi))as.list(as.numeric(eigen(psi,symmetric=TRUE,only.values=TRUE)$values)) else NULL))
    qv_stage('cfa.supplementary_start')
    supplementary <- tryCatch(qv_cfa_supplementary(fit,d,vars,treat=='ordinal',effective_types,isTRUE(cfa$run_esem),estimator,if(miss=='fiml')'fiml' else if(miss=='pairwise')'pairwise' else 'listwise',isTRUE(cfa$esem_global_fit),isTRUE(cfa$esem_diagnostics),cfa$htmt_ci %||% list(enabled=FALSE),variant),
      error=function(e) {qv_metric('cfa_supplementary','Unavailable',conditionMessage(e));list(status='Unavailable',reason=conditionMessage(e),residual_candidates=list(),crossloadings=list(),discriminant=list(),consistency=list(),if_deleted=list(),esem_status='Unavailable',esem_reason=conditionMessage(e),esem_global_fit_requested=isTRUE(cfa$esem_global_fit),esem_diagnostics_requested=isTRUE(cfa$esem_diagnostics))})
    precision_map <- do.call(rbind,lapply(strsplit(model,'\n',fixed=TRUE)[[1]],function(line){
      if(!grepl('=~',line,fixed=TRUE))return(NULL)
      part<-strsplit(line,'=~',fixed=TRUE)[[1]];fac<-trimws(part[1]);raw<-trimws(strsplit(part[2],'+',fixed=TRUE)[[1]])
      its<-trimws(sub('^.*\\*','',raw));its<-its[its%in%vars]
      if(!length(its))return(NULL)
      data.frame(Factor=fac,Item=its,stringsAsFactors=FALSE)
    }))
    # dev.351: AIC/BIC (likelihood-based estimators only), loading MIs, residual correlations.
    info <- if(estimator %in% c('ML','MLR')) list(aic=safe_fit('aic'),bic=safe_fit('bic'),sabic=safe_fit('bic2'),loglik=safe_fit('logl'),npar=safe_fit('npar')) else
      list(aic=NULL,bic=NULL,sabic=NULL,loglik=NULL,npar=safe_fit('npar'),reason=paste(paste0('AIC and BIC need a likelihood; they are not defined for ',estimator,'.')))
    load_mi <- list()
    mi_all <- tryCatch(lavaan::modindices(fit),error=function(e)NULL)
    if(!is.null(mi_all) && nrow(mi_all)) {
      lv_names <- tryCatch(lavaan::lavNames(fit,'lv'),error=function(e)character())
      lm <- mi_all[mi_all$op=='=~' & mi_all$lhs %in% lv_names & mi_all$rhs %in% vars & is.finite(mi_all$mi),,drop=FALSE]
      lm <- lm[order(-lm$mi),,drop=FALSE]
      load_mi <- lapply(seq_len(nrow(lm)),function(j){z<-lm[j,,drop=FALSE];list(factor=as.character(z$lhs),item=as.character(z$rhs),mi=as_nullable(z$mi),epc=as_nullable(z$epc),sepc=as_nullable(z$sepc.all))})
    }
    resid_cor <- NULL
    if(converged) {
      rr <- tryCatch(lavaan::lavResiduals(fit,type='cor',summary=FALSE),error=function(e)NULL)
      rm <- if(is.list(rr)) rr$cov else NULL
      if(is.matrix(rm) && all(rownames(rm) %in% vars)) {
        ord <- intersect(vars,rownames(rm)); rm <- rm[ord,ord,drop=FALSE]
        resid_cor <- list(items=as.list(ord),matrix=lapply(seq_len(ncol(rm)),function(j) as.list(as.numeric(rm[,j]))),
          type='Correlation residuals (observed minus model-implied correlations; lavaan::lavResiduals type = "cor")')
      }
    }
    precision <- list(residuals=list(),reliability_ci=list(),ave_cr_ci=list())
    if(converged && is.data.frame(precision_map) && nrow(precision_map)){
      precision$residuals <- qv292_residuals(fit,precision_map)
      precision$reliability_ci <- qv292_reliability_ci(d,precision_map,effective_types)
      precision$ave_cr_ci <- qv292_model_ave_cr_ci(fit,precision_map)
    }
    result<-base
    result$status<-if(!converged) 'Failed' else if(length(warnings)) 'Inadmissible' else 'SUPPORTED'
    result$cfa<-list(converged=converged,admissible=converged&&length(warnings)==0L,
                     model_admissibility=qv307_lavaan_admissibility(fit),
                     estimator=estimator,indicator_treatment=treat,missing=miss,
                     parameterization=if(treat!='continuous')parameter else NULL,
                     scaling=scale,n_analyzed=n_eff,model_syntax=model,
                     indicator_types=as.list(item_types),effective_indicator_types=as.list(effective_types),
                     ordered_indicators=as.list(if(treat=='continuous')character() else categorical_items),
                     applied_recipe=attr(fit,'qv_cfa_recipe'),
                     fit=fm,parameters=rows,warnings=as.list(warnings),supplementary=supplementary,precision=precision,
                     information_criteria=info,loading_modification_indices=load_mi,residual_correlations=resid_cor)
    result$method<-paste('Independent Manual CFA via lavaan::cfa;',estimator,treat,miss)
    return(result)
  }
  if(module=='efa') {
    qv_stage('efa.prepare')
    if(!requireNamespace('psych',quietly=TRUE)) fail('Manual EFA requires the validated psych R package.')
    cfg_efa <- cfg$efa
    if(is.null(cfg_efa)) fail('EFA settings are required.')
    correlation<-as.character(cfg_efa$correlation)
    extraction<-as.character(cfg_efa$extraction)
    rotation<-as.character(cfg_efa$rotation)
    missing<-as.character(cfg_efa$missing)
    retention<-as.character(cfg_efa$retention)
    counts<-as.integer(unlist(cfg_efa$factor_counts,use.names=FALSE))
    if(!correlation %in% c('auto','mixed','pearson','spearman','polychoric','tetrachoric')) fail('Unsupported EFA correlation matrix.')
    requested_correlation <- correlation
    declared_types <- vapply(vars,function(v) tolower(as.character(meta[[v]]$response_type)),character(1))
    if(correlation=='auto') {
      correlation <- if(any(declared_types=='continuous') && any(declared_types!='continuous')) 'mixed' else
        if(all(declared_types=='continuous')) 'pearson' else
        if(all(declared_types=='binary')) 'tetrachoric' else 'polychoric'
    }
    if(correlation=='mixed' && !(any(declared_types=='continuous') && any(declared_types!='continuous')))
      fail('Mixed correlations require a combination of continuous and categorical items. Auto selects polychoric or tetrachoric for all-categorical items.')
    if(!extraction %in% c('minres','pa','ml','uls')) fail('Unsupported EFA extraction.')
    # dev.351: geomin (oblique, GPArotation geominQ) and quartimin added.
    if(!rotation %in% c('none','oblimin','promax','varimax','geominQ','quartimin')) fail('Unsupported EFA rotation.')
    if(rotation %in% c('geominQ','quartimin') && !requireNamespace('GPArotation',quietly=TRUE)) fail('Geomin and quartimin rotation need the GPArotation R package.')
    if(!missing %in% c('listwise','pairwise')) fail('Unsupported missing-data strategy.')
    if(!retention %in% c('fixed','parallel','map','eigenvalue')) fail('Unsupported factor retention method.')
    if(correlation %in% c('polychoric','tetrachoric') && any(vapply(vars,function(v) identical(meta[[v]]$response_type,'Continuous'),logical(1)))) fail('Polychoric/tetrachoric EFA requires exclusively ordinal/binary indicators.')
    if(correlation=='tetrachoric' && any(!vapply(vars,function(v) identical(meta[[v]]$response_type,'Binary'),logical(1)))) fail('Tetrachoric EFA requires every selected indicator to be declared Binary.')
    if(length(vars)<3) fail('EFA requires at least three items.')
    # dev.351: up to three fixed factor counts can be fitted side by side for comparison.
    if(retention=='fixed') counts<-unique(counts)
    if(retention=='fixed' && (length(counts)<1L || length(counts)>3L || anyNA(counts) || any(counts<1L|counts>=length(vars)))) fail('Invalid fixed EFA factor count: give one to three numbers between 1 and items - 1.')
    niter<-as.integer(cfg_efa$iterations)
    seed<-as.integer(cfg_efa$seed)
    if(length(niter)!=1L||is.na(niter)||niter<100L||niter>5000L) fail('Parallel analysis iterations must be between 100 and 5000.')
    if(length(seed)!=1L||is.na(seed)) fail('A valid integer seed is required.')
    qv368_stop_unusable(x,'EFA')
    if(missing=='listwise') {
      xx<-x[stats::complete.cases(x),,drop=FALSE]
      n_eff<-nrow(xx)
      if(n_eff<=ncol(xx)+1) fail('Insufficient complete cases for the selected number of items.')
      qv368_stop_unusable(xx,'EFA',complete=TRUE)
      if(correlation %in% c('pearson','spearman')) {
        r<-stats::cor(xx,method=correlation)
      } else if(correlation=='mixed') {
        if(!exists('qv_efa_shared_cor',mode='function')) fail('Shared EFA correlation engine is missing.')
        shared <- tryCatch(qv_efa_shared_cor(xx,declared_types,method='mixed',missing='listwise'),error=function(e)
          fail(paste('Shared mixed EFA correlations unavailable:',conditionMessage(e))))
        r <- shared$matrix
      } else {
        ord <- as.data.frame(xx)
        categories <- vapply(ord,function(v)length(unique(v)),integer(1))
        if(any(categories<2L)) fail(paste('Polychoric EFA: items with fewer than two observed categories:',paste(names(categories)[categories<2L],collapse=', ')))
        if(any(categories>10L)) fail(paste('Polychoric EFA: more than ten observed categories in:',paste(names(categories)[categories>10L],collapse=', '),'. Use Pearson or recode only with scientific justification.'))
        # Use consecutive ordered category ranks per item; preserves order and
        # supports heterogeneous 1–6, 1–7 response scales without global thresholds.
        for(j in seq_along(ord)) ord[[j]]<-match(ord[[j]],sort(unique(ord[[j]])))
        pairs <- unlist(lapply(seq_len(ncol(ord)-1L),function(i) {
          vapply((i+1L):ncol(ord),function(j) sum(table(ord[[i]],ord[[j]])==0L),integer(1))
        }))
        pairnames <- unlist(lapply(seq_len(ncol(ord)-1L),function(i) {
          paste(names(ord)[i],names(ord)[(i+1L):ncol(ord)],sep=' / ')
        }))
        names(pairs) <- pairnames
        qv_stage('efa.polychoric_start',list(n=n_eff,category_counts=as.list(categories),
          min_category_frequency=as.list(vapply(ord,function(v)as.integer(min(table(v))),integer(1))),
          zero_cells_per_pair=as.list(pairs),pairs_with_empty_cells=as.list(names(pairs)[pairs>0L])))
        if(!exists('qv_efa_shared_cor',mode='function')) fail('Shared EFA correlation engine is missing; check package integrity.')
        shared <- tryCatch(qv_efa_shared_cor(ord,rep(if(correlation=='tetrachoric') 'binary' else 'ordinal',ncol(ord)),
                                method=correlation,missing='listwise'),error=function(e)
                           fail(paste('Ordinal correlations could not be estimated using the shared psych engine:',conditionMessage(e))))
        r <- shared$matrix
        if(!is.matrix(r)||!identical(dim(r),c(length(vars),length(vars)))) fail('Polychoric estimation did not return the complete item correlation matrix.')
        qv_stage('efa.polychoric_finished',qv_matrix_diag(r))
      }
    } else {
      xx<-x;n_eff<-nrow(xx)
      few<-colnames(xx)[colSums(is.finite(xx))<3]
      if(length(few)) fail(paste0('EFA cannot run. Fewer than three valid responses in: ',qv368_names(few),'.'))
      if(correlation %in% c('polychoric','tetrachoric','mixed')) {
        if(!exists('qv_efa_shared_cor',mode='function')) fail('Shared EFA correlation engine is missing.')
        shared <- tryCatch(qv_efa_shared_cor(xx,
           vapply(vars,function(v) tolower(as.character(meta[[v]]$response_type)),character(1)),
           method=correlation,missing='pairwise'),error=function(e)
           fail(paste('Shared categorical correlations unavailable:',conditionMessage(e))))
        r <- shared$matrix
      } else r<-stats::cor(xx,use='pairwise.complete.obs',method=correlation)
    }
    qv_stage('efa.correlation_matrix',qv_matrix_diag(r))
    if(any(!is.finite(r))) fail('The selected correlation matrix contains undefined values. Review missingness and constant items.')
    if(max(abs(r-t(r)))>1e-7) fail('Correlation matrix is not symmetric.')
    eigenvalues<-eigen(r,symmetric=TRUE,only.values=TRUE)$values
    if(min(eigenvalues)<=1e-7) {
      npd_data <- tryCatch({z <- as.data.frame(xx); if(is.null(colnames(r))) NULL else {names(z) <- colnames(r); z}}, error=function(e) NULL)
      npd <- qv315_npd_diagnosis(r, npd_data)
      fail(paste(npd$message, npd$action))
    }
    # 1.0.1: two (almost) identical items can pass a polychoric matrix; name them instead of staying silent.
    near<-which(abs(r)>=0.95 & upper.tri(r),arr.ind=TRUE)
    # exactly identical items are already named by qv368_data_warnings()
    if(nrow(near)) near<-near[!apply(near,1L,function(p){ok<-is.finite(x[,p[1]])&is.finite(x[,p[2]]);all(x[ok,p[1]]==x[ok,p[2]])}),,drop=FALSE]
    if(nrow(near)) {
      txt<-sprintf('%s and %s (r = %.2f)',vars[near[,1]],vars[near[,2]],r[near])
      base$data_warnings<-c(base$data_warnings,list(paste0('Almost the same item twice: ',paste(txt,collapse='; '),'. A correlation of 0.95 or higher in absolute value means that the two items measure practically the same thing. They can form a factor of their own and distort the loadings. Compare the wording and consider keeping only one item of each pair.')))
    }
    if(missing %in% c('listwise','pairwise')) {
      kmo<-tryCatch(psych::KMO(r),error=function(e) NULL)
      if(!is.null(kmo)) base$factorability_kmo<-list(overall=unname(kmo$MSA),per_item=as.list(stats::setNames(as.numeric(kmo$MSAi),vars)))
      bartlett<-tryCatch(psych::cortest.bartlett(r,n=n_eff),error=function(e) NULL)
      if(!is.null(bartlett)) base$factorability_bartlett<-list(chisq=unname(bartlett$chisq),df=unname(bartlett$df),p=unname(bartlett$p.value),approximate=missing=='pairwise')
    }
    base$correlation_requested<-requested_correlation
    base$correlation_basis<-correlation
    base$correlation_engine<-if(correlation=='mixed') 'psych::mixedCor' else if(correlation %in% c('polychoric','tetrachoric')) 'psych::polychoric' else 'stats::cor'
    base$missing_strategy<-missing
    base$estimation_detail<-if(correlation=='mixed') {
      paste0(if(requested_correlation=='auto') 'Auto-recommended mixed correlations' else 'Researcher-selected mixed correlations',
             '; psych::mixedCor; Pearson continuous-continuous, polyserial continuous-ordinal, biserial continuous-binary, polychoric ordinal-ordinal and ordinal-binary, tetrachoric binary-binary; continuity correction 0.5; ',
             missing,' available cases; no smoothing or silent fallback; reference N=',n_eff,'.')
    } else if(correlation %in% c('polychoric','tetrachoric')) {
      paste0(if(correlation=='tetrachoric') 'Tetrachoric-equivalent (binary thresholds)' else 'Polychoric (ordinal thresholds)',
             '; psych::polychoric, continuity correction 0.5, ',missing,' available cases, no smoothing, no fallback; reference N=',n_eff,'.')
    } else {
      paste0(if(correlation=='spearman') 'Spearman rank correlations' else 'Pearson product-moment correlations',
             '; stats::cor; ',if(missing=='pairwise') 'pairwise available observations; different item pairs can have different N' else 'listwise complete cases',
             '; N reference=',n_eff,'.')
    }
    base$matrix_conditioning<-'Not applied; an inadmissible or non-positive-definite matrix stops Manual EFA.'
    base$selection_note<-if(requested_correlation=='auto') paste0('Auto (Guided selection policy): selected ',correlation,' because declared response types were ',paste(unique(declared_types),collapse=', '),'. Missing-data handling remains the researcher-selected ',missing,' strategy.') else paste0('Researcher-selected correlation method: ',correlation,'.')
    base$n_analyzed<-n_eff
    base$correlation_eigenvalues<-as.list(as.numeric(eigenvalues))
    base$correlation_matrix<-lapply(seq_len(ncol(r)),function(j) as.list(as.numeric(r[,j])))
    base$retention_method<-retention
    base$selected_factors<-NULL
    base$retention_evidence<-list(method=retention,observed_eigenvalues=as.list(as.numeric(eigenvalues)))
    if(missing=='pairwise') {
      pairn<-crossprod(!is.na(xx))
      base$pairwise_n_range<-as.list(as.integer(range(pairn)))
      base$note<-'Pairwise correlations use different sample sizes, including categorical item pairs. KMO is computed from this pairwise matrix; Bartlett test and model-fit statistics are approximate, using the total respondent count as a reference N. Parallel analysis uses a Gaussian-null simulation at that same N, rather than reproducing each pairwise sample size. Interpret comparisons against complete-case analysis cautiously.'
    }
    if(correlation %in% c('polychoric','tetrachoric') && extraction=='ml') base$note<-'ML extraction of a polychoric matrix is not full ordinal maximum likelihood on raw responses.'
    # Always provide all three retention diagnostics; ONLY the selected
    # method determines the number of factors for the single fitted model.
    diagnostics <- list()
    qv_stage('efa.retention_start',list(correlation=correlation,extraction=extraction,iterations=niter,seed=seed,retention=retention))
    pa <- tryCatch(qv_parallel(r,xx,extraction,correlation,n_eff,niter,seed),
                   error=function(e) list(error=conditionMessage(e)))
    if(!is.null(pa$error)) {
      diagnostics$parallel <- list(status='Unavailable',reason=pa$error)
    } else {
      diagnostics$parallel <- c(list(status='Available'),pa)
    }
    map <- tryCatch(qv_velicer_map(r),error=function(e)list(error=conditionMessage(e)))
    if(!is.null(map$error)) {
      diagnostics$map <- list(status='Unavailable',reason=map$error)
    } else {
      diagnostics$map <- list(status='Available',suggested_factors=as.integer(map$suggested),
                              map_scores=as.list(as.numeric(map$scores)),
                              basis='Velicer original MAP; minimum mean squared off-diagonal partial correlations; includes zero factors')
    }
    diagnostics$eigenvalue <- list(status='Available',suggested_factors=as.integer(sum(eigenvalues>1)),
                                   basis='Eigenvalues > 1 of the input correlation matrix (Kaiser criterion)')
    base$retention_diagnostics <- diagnostics
    qv_stage('efa.retention_results',list(pa_status=diagnostics$parallel$status,pa_factors=diagnostics$parallel$suggested_factors,map_status=diagnostics$map$status,map_factors=diagnostics$map$suggested_factors,kaiser_factors=diagnostics$eigenvalue$suggested_factors,pa_basis=diagnostics$parallel$basis))
    base$retention_evidence <- c(list(method=retention),if(!is.null(pa$error))
                 list(pa_unavailable_reason=pa$error) else pa)
    if(retention=='parallel') {
      if(!is.null(pa$error)) fail(paste('The selected parallel-analysis criterion is unavailable:',pa$error))
      counts <- pa$suggested_factors
    } else if(retention=='map') {
      if(!is.null(map$error)) fail(paste('The selected MAP criterion is unavailable:',map$error))
      counts <- as.integer(map$suggested)
    } else if(retention=='eigenvalue') {
      counts <- diagnostics$eigenvalue$suggested_factors
    }
    if(length(counts)<1L || (retention!='fixed' && length(counts)!=1L) || anyNA(counts) || any(counts<1L) || any(counts>=length(vars))) {
      base$status<-'REVIEW_REQUIRED'
      base$models<-list()
      base$retention_evidence$warning<-paste('Retention selected',paste(counts,collapse=', '),'factors. No EFA model was fitted because the selected factor count is outside 1 to items - 1. Choose Fixed factors for an alternative.')
      return(base)
    }
    base$selected_factors<-as.integer(counts[[1]])
    base$fitted_factor_counts<-as.list(as.integer(counts))
    base$models<-lapply(counts,function(k) {
      tryCatch({
        qv_stage('efa.factor_model_start',list(factors=k,extraction=extraction,rotation=rotation))
        fit<-qv366_fa(r=r,nfactors=k,fm=extraction,rotate=if(k==1L) 'none' else rotation,n.obs=n_eff,scores='none',warnings=TRUE)
        if(is.null(fit$loadings)) stop('Factor loadings not returned.')
        l<-as.matrix(unclass(fit$loadings))
        colnames(l)<-paste0('F',seq_len(ncol(l)))
        h<-as.numeric(fit$communality); u<-as.numeric(fit$uniquenesses)
        rows<-lapply(seq_along(vars),function(j) {
          primary<-which.max(abs(l[j,]))
          c(list(item=vars[[j]],primary_factor=colnames(l)[[primary]]),
            as.list(stats::setNames(as.numeric(l[j,]),colnames(l))),list(h2=h[[j]],u2=u[[j]]))
        })
        residual<-if(is.matrix(fit$residual)) fit$residual else (r - l %*% (if(is.matrix(fit$Phi)) fit$Phi else diag(ncol(l))) %*% t(l) - diag(u))
        lower<-residual[lower.tri(residual)]
        # SRMR here is the RMS of standardized off-diagonal correlation residuals;
        # do not substitute psych::fa's df-adjusted rms for an SEM-based SRMR.
        srmr<-if(length(lower)&&all(is.finite(lower))) sqrt(mean(lower^2)) else NULL
        rm<-as.numeric(fit$RMSEA)
        finite_scalar<-function(v) if(length(v)==1L&&is.finite(v)) as.numeric(v) else NULL
        qv_stage('efa.factor_model_finished',list(factors=k,converged=fit$qval_convergence$converged,rmsr=fit$rms))
        list(status='SUPPORTED',factors=k,factor_names=as.list(colnames(l)),loadings=rows,
             # build 366: varimax and unrotated solutions have uncorrelated factors by definition.
             model_admissibility=qv307_efa_admissibility(fit,factor_cor=if(k>1L&&!is.matrix(fit$Phi)&&rotation%in%c('none','varimax')) diag(k) else NULL),
             converged=fit$qval_convergence$converged,
             convergence_detail=fit$qval_convergence$detail,extraction=extraction,
             cfi=finite_scalar(fit$CFI),
             tli=finite_scalar(fit$TLI),
             rmsea=if(length(rm)>=1L) finite_scalar(rm[[1]]) else NULL,
             rmsea_ci_lower=if(length(rm)>=2L) finite_scalar(rm[[2]]) else NULL,
             rmsea_ci_upper=if(length(rm)>=3L) finite_scalar(rm[[3]]) else NULL,
             rmsea_ci_level=90L,
             srmr=srmr,
             rmsr=finite_scalar(fit$rms),
             factor_correlations=if(is.matrix(fit$Phi)) lapply(seq_len(ncol(fit$Phi)),function(j) as.list(as.numeric(fit$Phi[,j]))) else NULL,
             # dev.351: structure matrix S = Lambda Phi (equals the pattern matrix for orthogonal/no rotation).
             structure={ph<-if(is.matrix(fit$Phi)&&all(dim(fit$Phi)==ncol(l))) fit$Phi else diag(ncol(l)); S<-l%*%ph; colnames(S)<-colnames(l)
               lapply(seq_along(vars),function(j) c(list(item=vars[[j]]),as.list(stats::setNames(as.numeric(S[j,]),colnames(S)))))},
             oblique=is.matrix(fit$Phi)&&ncol(l)>1L,
             rotation_used=if(k==1L)'none' else rotation,
             chisq=finite_scalar(fit$STATISTIC),df=finite_scalar(fit$dof),p=finite_scalar(fit$PVAL),bic=finite_scalar(fit$BIC),
             # dev.322: SS loadings and proportion of total item variance per rotated factor
             # (psych::fa definition: diag(Phi %*% t(L) %*% L); colSums(L^2) when orthogonal).
             variance_explained={ph<-if(is.matrix(fit$Phi)&&all(dim(fit$Phi)==ncol(l))) fit$Phi else diag(ncol(l)); ss<-as.numeric(diag(ph%*%t(l)%*%l)); pv<-ss/nrow(l)
               lapply(seq_along(ss),function(j) list(factor=colnames(l)[[j]],ss_loadings=ss[[j]],proportion_variance=pv[[j]],cumulative_variance=sum(pv[seq_len(j)]),proportion_common_variance=ss[[j]]/sum(ss)))},
             residual_matrix=if(is.matrix(residual)) lapply(seq_len(ncol(residual)),function(j) as.list(as.numeric(residual[,j]))) else NULL,
             numerical_notice='CFI is only displayed if returned by the estimator; no proxy is substituted. SRMR is computed from off-diagonal standardized correlation residuals; fit indices are method-dependent.')
      },error=function(e) list(status='Failed',factors=k,message=conditionMessage(e)))
    })
    if(!any(vapply(base$models,function(v)identical(v$status,'SUPPORTED'),logical(1)))) base$status<-'REVIEW_REQUIRED'
    base$method<-paste('Shared QVal EFA correlation engine and psych::fa; extraction',extraction,'rotation',rotation,'correlation',correlation,'requested',requested_correlation,'missing',missing)
    return(base)
  }
  if(length(vars)<2) fail('Item Analysis requires at least two selected items.')
  if(module=='item_analysis') {
    base$corrected_item_rest<-lapply(seq_along(vars),function(j) {
      others<-x[,-j,drop=FALSE]; scores<-rowMeans(others,na.rm=FALSE)
      good<-is.finite(x[,j])&is.finite(scores); r<-NULL
      if(sum(good)>=3 && stats::sd(x[good,j])>0 && stats::sd(scores[good])>0) r<-unname(stats::cor(x[good,j],scores[good],method='pearson'))
      list(item=vars[[j]],r=r,n_pairs=sum(good),basis='Pearson correlation with mean of all other selected items; complete cases for that comparison')
    })
    return(base)
  }
  # Raw Cronbach alpha on item scores; listwise complete cases, no implicit imputation.
  if(length(vars)<2) fail('Alpha requires at least two items.')
  qv368_stop_unusable(x,'Alpha')
  z<-x[stats::complete.cases(x),,drop=FALSE]
  if(nrow(z)<3) fail('At least three complete records required for raw alpha.')
  qv368_stop_unusable(z,'Alpha',complete=TRUE)
  total<-rowSums(z)
  total_var<-stats::var(total)
  if(!is.finite(total_var)||total_var<=0) fail('The total score variance is non-positive; raw alpha cannot be estimated.')
  k<-ncol(z)
  base$coefficient<-'Cronbach raw alpha'
  base$alpha<-(k/(k-1))*(1-sum(apply(z,2,stats::var))/total_var)
  base$n_complete<-nrow(z)
  base$ci<-NULL
  base$ci_reason<-'Confidence intervals are not implemented/validated in this first independent Manual core.'
  base$assumption_notice<-'Alpha alone does not establish unidimensionality or structural validity. No factor model was assumed or fitted.'
  base$alpha_if_deleted<-if(k>=3) lapply(seq_len(k),function(j) {
    zz<-z[,-j,drop=FALSE]; kk<-ncol(zz); tt<-rowSums(zz); den<-stats::var(tt)
    a<-if(is.finite(den)&&den>0) kk/(kk-1)*(1-sum(apply(zz,2,stats::var))/den) else NULL
    list(item=vars[[j]],alpha=a)
  }) else list()
  base
}
out<-tryCatch(withCallingHandlers(run(), warning=function(w){qv_warn(conditionMessage(w));invokeRestart('muffleWarning')}),error=function(e) {stage <- .qv_diag$stage;qv_stage('run.failed',list(failed_at=stage,message=conditionMessage(e)));list(status=if(startsWith(conditionMessage(e),'EFA stopped: the inter-item correlation matrix is not positive definite')) 'CANNOT_ANALYSE' else 'TECHNICAL_ERROR',message=conditionMessage(e),failed_stage=stage)})
out$diagnostics <- qv_diagnostics()
writeLines(jsonlite::toJSON(out,auto_unbox=TRUE,null='null',digits=16,pretty=TRUE),result_path,useBytes=TRUE)
