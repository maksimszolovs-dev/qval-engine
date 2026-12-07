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

# QVal dev.275: shared CFA estimation/fit reporting. Do not infer missing metrics.
qv_cfa_shared_fit <- function(model, data, estimator, missing, ordered=NULL,
                              scaling='marker', parameterization='delta') {
  if (!requireNamespace('lavaan', quietly=TRUE)) stop('lavaan is required for CFA')
  if (!estimator %in% c('ML','MLR','WLSMV')) stop('Unsupported CFA estimator')
  if (!missing %in% c('fiml','listwise','pairwise')) stop('Unsupported missing strategy')
  if (!scaling %in% c('marker','unit')) stop('Unsupported CFA scaling')
  if (!parameterization %in% c('delta','theta')) stop('Unsupported parameterization')
  if (is.null(ordered) && estimator=='WLSMV') stop('WLSMV requires ordered indicators')
  if (!is.null(ordered) && estimator!='WLSMV') stop('Categorical CFA requires WLSMV')
  if (!is.null(ordered) && missing=='fiml') stop('Categorical FIML is unsupported')
  lav_warnings <- character()
  fit <- withCallingHandlers(
    lavaan::cfa(model=model, data=data, estimator=estimator,
                ordered=ordered, missing=missing, std.lv=(scaling=='unit'),
                auto.fix.first=(scaling=='marker'),
                parameterization=parameterization, warn=TRUE),
    warning=function(w) {lav_warnings <<- c(lav_warnings, conditionMessage(w));
                          invokeRestart('muffleWarning')})
  attr(fit,'qv_cfa_warnings') <- unique(lav_warnings)
  attr(fit,'qv_cfa_recipe') <- list(estimator=estimator,missing=missing,
    ordered=if(is.null(ordered)) character() else as.character(ordered),
    scaling=scaling,parameterization=parameterization,model_syntax=model,
    lavaan_version=as.character(utils::packageVersion('lavaan')))
  fit
}
qv_cfa_shared_fits <- function(fit, variant='auto', estimator=NULL) {
  if (!variant %in% c('auto','standard','robust','both')) stop('Unknown CFA fit reporting variant')
  if (is.null(estimator)) estimator <- tryCatch(as.character(lavaan::lavInspect(fit,'options')$estimator),error=function(e) NA_character_)
  allmeasures <- tryCatch(lavaan::fitMeasures(fit),error=function(e) numeric())
  get <- function(nm) {
    x <- suppressWarnings(as.numeric(allmeasures[nm]));
    if(length(x)==1L && is.finite(x)) x else NA_real_
  }
  tests <- tryCatch(lavaan::lavInspect(fit,'test'),error=function(e)list())
  test_row <- function(kind) {
    a <- tests[[kind]]
    if(is.null(a)) return(list(chisq=NA_real_,df=NA_real_,p=NA_real_))
    num <- function(y) if(length(y)==1L && is.numeric(y) && is.finite(y)) as.numeric(y) else NA_real_
    list(chisq=num(a$stat),df=num(a$df),p=num(a$pvalue))
  }
  raw <- test_row('standard')
  scaledkind <- if(!is.null(tests[['scaled.shifted']])) 'scaled.shifted' else if(!is.null(tests[['yuan.bentler.mplus']])) 'yuan.bentler.mplus' else if(!is.null(tests[['yuan.bentler']])) 'yuan.bentler' else if(!is.null(tests[['satorra.bentler']])) 'satorra.bentler' else NA_character_
  adj <- if(is.na(scaledkind)) list(chisq=NA_real_,df=NA_real_,p=NA_real_) else test_row(scaledkind)
  mk <- function(tag) list(cfi=get(paste0('cfi',tag)),tli=get(paste0('tli',tag)),
                         rmsea=get(paste0('rmsea',tag)),
                         rmsea_ci_lower=get(paste0('rmsea.ci.lower',tag)),
                         rmsea_ci_upper=get(paste0('rmsea.ci.upper',tag)))
  standard <- mk(''); scaled <- mk('.scaled'); robust <- mk('.robust')
  categorical <- identical(estimator,'WLSMV')
  # dev.314: robust estimators (MLR, WLSMV) report their scaled test and
  # robust fit indices as the primary ('auto') result. Reporting the naive ML
  # chi-square/CFI/TLI/RMSEA after requesting MLR is inconsistent with the
  # chosen estimator (Brosseau-Liard & Savalei, 2014; Savalei, 2018).
  # 'standard' remains an explicit opt-in view for ML-family estimators.
  robust_estimator <- isTRUE(estimator %in% c('MLR','WLSMV'))
  use_adjusted <- is.finite(adj$chisq) && (categorical || variant=='robust' ||
                                           (robust_estimator && variant=='auto'))
  # Categorical WLSMV retains the properly adjusted model test, irrespective of view.
  active_test <- if(use_adjusted) adj else raw
  active_test_name <- if(use_adjusted) scaledkind else 'standard'
  # WLSMV must not label an unadjusted test as corrected.
  active_fit <- standard; active_fit_name <- 'standard'
  if(variant=='robust' || (robust_estimator && variant=='auto')) {
    if(all(is.finite(unlist(robust[c('cfi','tli','rmsea')])))) {
      active_fit <- robust; active_fit_name <- 'robust'
    } else if(all(is.finite(unlist(scaled[c('cfi','tli','rmsea')])))) {
      active_fit <- scaled; active_fit_name <- 'scaled'
    } else if(variant=='robust') {
      active_fit <- lapply(standard,function(x)NA_real_); active_fit_name <- 'unavailable_robust'
    }
  }
  list(primary=c(active_test,active_fit,list(srmr=get('srmr'),test_type=active_test_name,fit_type=active_fit_name)),
       standard=c(raw,standard,list(srmr=get('srmr'))),
       scaled=c(adj,scaled,list(test_type=scaledkind)),robust=robust,
       selected_variant=variant,estimator=estimator,
       warnings=attr(fit,'qv_cfa_warnings'), recipe=attr(fit,'qv_cfa_recipe'))
}
# Standardized alpha: Cronbach alpha on the Pearson correlation matrix of
# complete factor observations, invariant to different measurement units.
# Do not confuse with ordinal/latent-response alpha.
qv_cfa_shared_standardized_alpha <- function(dat) {
  x <- as.data.frame(lapply(as.data.frame(dat),function(z) suppressWarnings(as.numeric(as.character(z)))))
  x <- x[stats::complete.cases(x),,drop=FALSE]
  if(nrow(x)<3L || ncol(x)<2L) return(NA_real_)
  R <- suppressWarnings(stats::cor(x))
  if(any(!is.finite(R))) return(NA_real_)
  k <- ncol(R); total <- sum(R)
  if(!is.finite(total) || total<=0) return(NA_real_)
  as.numeric(k/(k-1)*(1-k/total))
}

qv_cfa_shared_alpha <- function(dat) {
  x <- as.data.frame(lapply(as.data.frame(dat),function(z)as.numeric(as.character(z))))
  x <- x[stats::complete.cases(x),,drop=FALSE]
  if(nrow(x)<3L || ncol(x)<2L) return(NA_real_)
  s <- stats::cov(x); k <- ncol(s); total <- sum(s)
  if(!is.finite(total) || total<=0) return(NA_real_)
  k/(k-1)*(1-sum(diag(s))/total)
}

# dev.277: explicit per-indicator categorical status; no global coercion.
qv_cfa_shared_ordered_items <- function(item_types, items) {
  if(is.null(item_types) || is.null(names(item_types))) stop('Mixed CFA needs named per-item response types')
  types <- toupper(as.character(item_types[items]))
  if(anyNA(types) || any(!types %in% c('CONTINUOUS','ORDINAL','BINARY')))
    stop('Every CFA indicator must have a declared Continuous, Ordinal or Binary type')
  items[types %in% c('ORDINAL','BINARY')]
}

# dev.315: ONE definition of scale reliability for Guided CFA, Guided final
# scoring (module 7) and Manual (CFA and internal consistency).
#   alpha            Cronbach's alpha of the observed item scores (covariance).
#   ordinal_alpha    alpha of the polychoric matrix: LATENT-RESPONSE scale, not
#                    the reliability of the observed sum score (Zumbo et al., 2007).
#   omega            PRIMARY. Omega of the observed unit-weighted total score:
#                    continuous indicators -> McDonald's omega total from a
#                    one-factor MLR CFA, (sum lambda)^2 / ((sum lambda)^2 + sum theta);
#                    ordinal/binary indicators -> categorical omega (Green & Yang,
#                    2009) from a one-factor WLSMV CFA, model-implied denominator
#                    (identical to semTools::compRelSEM(obs.var = FALSE)).
#   omega_latent     omega from standardized loadings of the same model; for
#                    ordinal indicators this is on the LATENT-RESPONSE scale.
# Mixed continuous/categorical sets: omega_latent only (standardized scale),
# observed-score omega is not defined here and is returned as NA.
# Itemwise complete cases are used for every coefficient (one common N).
qv315_green_yang_omega <- function(lambda, thresholds) {
  k <- length(lambda); num <- 0; den <- 0
  for (i in seq_len(k)) for (j in seq_len(k)) {
    ti <- thresholds[[i]]; tj <- thresholds[[j]]
    if (!length(ti) || !length(tj)) return(NA_real_)
    g <- expand.grid(a = ti, b = tj)
    pa <- stats::pnorm(-g$a); pb <- stats::pnorm(-g$b)
    r_common <- lambda[i] * lambda[j]
    num <- num + sum(pbivnorm::pbivnorm(-g$a, -g$b, rep(r_common, nrow(g))) - pa * pb)
    joint <- if (i == j) stats::pnorm(-pmax(g$a, g$b))
             else pbivnorm::pbivnorm(-g$a, -g$b, rep(r_common, nrow(g)))
    den <- den + sum(joint - pa * pb)
  }
  if (!is.finite(num) || !is.finite(den) || den <= 0) NA_real_ else num / den
}

qv_cfa_shared_construct_reliability <- function(dat, ordinal=FALSE, item_types=NULL) {
  x <- as.data.frame(lapply(as.data.frame(dat),function(z)as.numeric(as.character(z))))
  x <- x[stats::complete.cases(x),,drop=FALSE]
  k <- ncol(x)
  out <- list(alpha=qv_cfa_shared_alpha(x),standardized_alpha=qv_cfa_shared_standardized_alpha(x),
              ordinal_alpha=NA_real_,omega=NA_real_,omega_latent=NA_real_,
              n_complete=nrow(x),alpha_method='Cronbach alpha, observed-score covariance, complete cases',
              omega_scale=NA_character_,omega_method='not estimated',
              ordinal_alpha_scale='latent-response (polychoric) scale; not the reliability of the observed sum score')
  if(k<2L || nrow(x)<k+3L) return(out)
  ordered_cols <- if(!is.null(item_types)) qv_cfa_shared_ordered_items(item_types,names(x)) else if(isTRUE(ordinal)) names(x) else character()
  homogeneous_categorical <- length(ordered_cols)==ncol(x)
  mixed <- length(ordered_cols)>0L && !homogeneous_categorical
  if(homogeneous_categorical && requireNamespace('psych',quietly=TRUE)) {
    pc <- tryCatch(suppressWarnings(psych::polychoric(x,correct=.5)),error=function(e)NULL)
    if(!is.null(pc) && is.matrix(pc$rho) && all(is.finite(pc$rho))) {
      S <- pc$rho
      if(sum(S)>0) out$ordinal_alpha <- k/(k-1)*(1-k/sum(S))
    }
  }
  if(k<3L) return(out)
  items <- names(x); formula <- paste0('QVAL_OMEGA =~ ',paste(items,collapse=' + '))
  ft <- tryCatch(qv_cfa_shared_fit(model=formula,data=x,
    estimator=if(length(ordered_cols))'WLSMV' else 'MLR',
    ordered=if(length(ordered_cols))ordered_cols else NULL,missing='listwise',
    scaling='unit',parameterization='delta'),error=function(e)NULL)
  if(is.null(ft) || !isTRUE(tryCatch(lavaan::lavInspect(ft,'converged'),error=function(e)FALSE))) return(out)
  std <- tryCatch(lavaan::lavInspect(ft,'std'),error=function(e)NULL)
  est <- tryCatch(lavaan::lavInspect(ft,'est'),error=function(e)NULL)
  if(is.null(std) || is.null(est)) return(out)
  ls <- as.numeric(std$lambda[items,1])
  if(length(ls)==k && all(is.finite(ls)) && all(abs(ls)<=1))
    out$omega_latent <- sum(ls)^2/(sum(ls)^2+sum(pmax(0,1-ls^2)))
  if(!length(ordered_cols)) {
    lam <- as.numeric(est$lambda[items,1]); th <- as.numeric(diag(est$theta)[items]); psi <- as.numeric(est$psi[1,1])
    if(all(is.finite(c(lam,th,psi))) && all(th>=0)) {
      out$omega <- psi*sum(lam)^2/(psi*sum(lam)^2+sum(th))
      out$omega_scale <- 'observed total score'
      out$omega_method <- 'McDonald omega total, one-factor MLR CFA, complete cases'
    }
  } else if(homogeneous_categorical && requireNamespace('pbivnorm',quietly=TRUE)) {
    tau <- est$tau
    thr <- lapply(items,function(v) as.numeric(tau[grep(paste0('^',v,'\\|t'),rownames(tau)),1]))
    out$omega <- tryCatch(qv315_green_yang_omega(ls,thr),error=function(e)NA_real_)
    out$omega_scale <- 'observed total score'
    out$omega_method <- 'Categorical omega (Green & Yang, 2009), one-factor WLSMV CFA, model-implied denominator, complete cases'
  } else if(mixed) {
    out$omega_scale <- 'not defined for mixed indicator types'
    out$omega_method <- 'Observed-score omega not estimated for mixed continuous/categorical indicators; see omega_latent'
  }
  out
}

# Complete-case diagnostics aligned with the alpha reported by the CFA summary.
qv_cfa_shared_item_diagnostics <- function(dat) {
  x <- as.data.frame(lapply(as.data.frame(dat),function(z)as.numeric(as.character(z))))
  x <- x[stats::complete.cases(x),,drop=FALSE]
  k <- ncol(x)
  if(nrow(x)<3L || k<2L) return(data.frame(Item=names(x),
    Corrected_Item_Rest=rep(NA_real_,k),Alpha_if_Deleted=rep(NA_real_,k)))
  data.frame(Item=names(x),
    Corrected_Item_Rest=vapply(seq_len(k),function(j) {
      v <- suppressWarnings(stats::cor(x[[j]],rowSums(x[-j])))
      if(length(v)==1L&&is.finite(v)) v else NA_real_
    },numeric(1)),
    Alpha_if_Deleted=vapply(seq_len(k),function(j) qv_cfa_shared_alpha(x[-j]),numeric(1)),
    stringsAsFactors=FALSE)
}


# dev.278: ONE HTMT implementation for Manual and Guided CFA.
# HTMT is an item-correlation diagnostic, not a fitted lavaan parameter.
# The policy is pairwise available responses, Pearson for continuous indicators,
# and psych::polychoric (global thresholds, continuity correction .5,
# no smoothing) for homogeneous categorical indicators. No silent fallback.
# Deterministic two-step polyserial correlation for one continuous and one ordered item.
# Empirical normal thresholds are held fixed, and the correlation is estimated
# from the conditional ordinal-category likelihood using optimize(). No Pearson
# fallback is permitted. Handles binary and multi-category ordered indicators.
qv_cfa_shared_polyserial_pair <- function(x, y) {
  good <- is.finite(x) & is.finite(y); x <- as.numeric(x[good]); y <- as.numeric(y[good])
  if(length(x)<15L || stats::sd(x)<=0) stop('Polyserial correlation: insufficient pairs or zero continuous variance')
  yy <- sort(unique(y)); if(length(yy)<2L) stop('Polyserial correlation: fewer than two observed categories')
  counts <- tabulate(match(y,yy),nbins=length(yy))
  cuts <- c(-Inf,stats::qnorm(cumsum(counts)[-length(counts)]/sum(counts)),Inf)
  codes <- match(y,yy)
  z <- (x-mean(x))/sqrt(mean((x-mean(x))^2))
  loss <- function(rho) {
    denom <- sqrt(1-rho^2)
    prob <- stats::pnorm((cuts[codes+1L]-rho*z)/denom) -
            stats::pnorm((cuts[codes]-rho*z)/denom)
    if(any(!is.finite(prob))) return(Inf)
    -sum(log(pmax(prob,.Machine$double.xmin)))
  }
  opt <- stats::optimize(loss,c(-.985,.985),tol=1e-7)
  if(!is.finite(opt$minimum)||!is.finite(opt$objective)) stop('Polyserial optimization failed')
  as.numeric(opt$minimum)
}

qv_cfa_shared_htmt_matrix <- function(data, ordinal=FALSE, item_types=NULL) {
  d <- as.data.frame(data,check.names=FALSE)
  if(ncol(d)<2L || anyDuplicated(names(d))) stop('HTMT requires uniquely named indicators')
  d[] <- lapply(d,function(x) suppressWarnings(as.numeric(as.character(x))))
  ordered_cols <- if(!is.null(item_types)) qv_cfa_shared_ordered_items(item_types,names(d)) else if(isTRUE(ordinal)) names(d) else character()
  if(length(ordered_cols)>0L && length(ordered_cols)<ncol(d)) {
    # Mixed HTMT uses individually estimated bivariate correlations.
    # Keep the homogeneous dev.276 paths unchanged to protect prior results.
    if(!requireNamespace('lavaan',quietly=TRUE)) stop('lavaan is required for mixed HTMT')
    for(nm in ordered_cols) {
      z <- d[[nm]]; v <- sort(unique(z[is.finite(z)]))
      if(length(v)<2L || any(abs(v-round(v))>1e-8)) stop(paste('Invalid categorical indicator:',nm))
    }
    # Estimate bivariate correlations separately. A full mixed lavCor call
    # may fail because its joint threshold/correlation system is singular even
    # when all relevant bivariate combinations are estimable. The HTMT estimand
    # is a ratio of pairwise item correlations, so pairwise estimation is apt.
    # Never substitute Pearson for an unsuccessful polyserial/polychoric pair.
    R <- diag(ncol(d)); dimnames(R) <- list(names(d),names(d))
    for(i in seq_len(ncol(d)-1L)) for(j in (i+1L):ncol(d)) {
      nm <- names(d)[c(i,j)]
      zz <- d[,nm,drop=FALSE]
      zz <- zz[stats::complete.cases(zz),,drop=FALSE]
      ord <- intersect(ordered_cols,nm)
      if(nrow(zz)<10L) stop(paste('Mixed HTMT:',paste(nm,collapse=' / '),'has fewer than 10 complete pairs'))
      if(!length(ord)) {
        rr <- suppressWarnings(stats::cor(zz[[1L]],zz[[2L]]))
      } else if(length(ord)==2L) {
        if(!requireNamespace('psych',quietly=TRUE)) stop('psych is required for categorical HTMT pairs')
        pr <- tryCatch(suppressWarnings(psych::polychoric(zz,correct=.5,global=TRUE,smooth=FALSE,progress=FALSE)),error=function(e)e)
        if(inherits(pr,'error')) stop(paste('Mixed HTMT polychoric',paste(nm,collapse=' / '),conditionMessage(pr)))
        rr <- as.numeric(pr$rho[1L,2L])
      } else {
        ccol <- setdiff(nm,ord)[1L]
        rr <- tryCatch(qv_cfa_shared_polyserial_pair(zz[[ccol]],zz[[ord[1L]]]),error=function(e)e)
        if(inherits(rr,'error')) stop(paste('Mixed HTMT polyserial',paste(nm,collapse=' / '),conditionMessage(rr)))
      }
      if(length(rr)!=1L || !is.finite(rr) || abs(rr)>1+1e-7)
        stop(paste('Mixed HTMT invalid correlation:',paste(nm,collapse=' / ')))
      R[i,j] <- R[j,i] <- rr
    }
    basis <- 'Mixed pairwise Pearson/polyserial/polychoric (Pearson, conditional-normal polyserial MLE, psych::polychoric; complete pairs)'
  } else if(length(ordered_cols)==ncol(d)) {
    if(!requireNamespace('psych',quietly=TRUE)) stop('psych is required for ordinal HTMT')
    observed <- lapply(d,function(z) sort(unique(z[is.finite(z)])))
    if(any(vapply(observed,length,integer(1))<2L)) stop('HTMT unavailable: an item has fewer than two observed categories')
    R <- psych::polychoric(d,correct=.5,global=TRUE,smooth=FALSE,progress=FALSE)$rho
    basis <- 'polychoric (psych; correct=0.5; global=TRUE; smooth=FALSE; pairwise available responses)'
  } else {
    R <- stats::cor(d,use='pairwise.complete.obs')
    basis <- 'Pearson (pairwise complete observations)'
  }
  R <- as.matrix(R)
  if(!identical(dim(R),c(ncol(d),ncol(d))) || any(!is.finite(R)) ||
     max(abs(R-t(R)))>1e-7 || any(abs(R[upper.tri(R)])>1+1e-7))
    stop('HTMT item-correlation matrix is incomplete or invalid')
  dimnames(R) <- list(names(d),names(d))
  attr(R,'qv_htmt_basis') <- basis
  R
}

qv_cfa_shared_htmt <- function(R, items_a, items_b) {
  aa <- as.character(items_a); bb <- as.character(items_b)
  if(length(aa)<2L || length(bb)<2L || length(intersect(aa,bb)) ||
     !all(c(aa,bb) %in% rownames(R))) return(NA_real_)
  hetero <- abs(R[aa,bb,drop=FALSE])
  A <- abs(R[aa,aa,drop=FALSE]); B <- abs(R[bb,bb,drop=FALSE])
  within_a <- A[upper.tri(A)]; within_b <- B[upper.tri(B)]
  if(!all(is.finite(c(hetero,within_a,within_b))) ||
     mean(within_a)<=0 || mean(within_b)<=0) return(NA_real_)
  as.numeric(mean(hetero)/sqrt(mean(within_a)*mean(within_b)))
}


# dev.282 — one model-aware coefficient engine for Manual and Guided Post-hoc.
# All composite coefficients below use unit weights on the *model-implied
# standardized indicator / latent-response scale*. This avoids letting a
# continuous 0–100 item dominate ordinal or binary indicators by its units.
# No Pearson substitution is used for underlying categorical responses.
# Model-based total reliability measures all common-factor variance; it is
# NOT evidence that the target construct alone determines the composite.
# Unique target reliability and contribution condition the target factor on
# the other (possibly correlated) latent factors, preventing double-counting
# shared-factor covariance. These are descriptive model-defined statistics,
# NOT traditional Fornell–Larcker AVE or its 0.50 decision rule.
qv_cfa_shared_model_aware <- function(fit, primary_map) {
  if(!requireNamespace('lavaan',quietly=TRUE)) stop('lavaan is required')
  if(!is.data.frame(primary_map) || !all(c('Factor','Item') %in% names(primary_map)))
    stop('primary_map must contain Factor and Item')
  primary_map <- unique(primary_map[,c('Factor','Item'),drop=FALSE]);
  primary_map$Factor <- as.character(primary_map$Factor)
  primary_map$Item <- as.character(primary_map$Item)
  if(anyDuplicated(primary_map$Item)) stop('One primary factor per item is required')
  params <- tryCatch(lavaan::lavInspect(fit,'est'),error=function(e)NULL)
  if(is.null(params) || !is.list(params) || !all(c('lambda','psi','theta') %in% names(params)))
    stop('Model-aware CFA requires a single-group lavaan fit with lambda, psi and theta matrices')
  L <- as.matrix(params$lambda); P <- as.matrix(params$psi); T <- as.matrix(params$theta)
  if(is.null(rownames(L)) || is.null(colnames(L))) stop('Lavaan lambda needs indicator and factor names')
  items <- rownames(L); facs <- colnames(L)
  if(!all(dim(P)==c(length(facs),length(facs))) || !all(dim(T)==c(length(items),length(items))))
    stop('Incompatible CFA matrix dimensions')
  if(!all(is.finite(c(L,P,T)))) stop('Nonfinite estimated CFA matrix')
  # lavInspect() matrices have model-defined row/column order; align explicitly.
  if(!is.null(rownames(P)) && !is.null(colnames(P))) P <- P[facs,facs,drop=FALSE]
  if(!is.null(rownames(T)) && !is.null(colnames(T))) T <- T[items,items,drop=FALSE]
  P<-(P+t(P))/2; T<-(T+t(T))/2
  S<-L%*%P%*%t(L)+T
  S<-(S+t(S))/2
  eig <- function(M) min(eigen(M,symmetric=TRUE,only.values=TRUE)$values)
  valid <- isTRUE(tryCatch(lavaan::lavInspect(fit,'converged'),error=function(e)FALSE)) &&
    all(diag(S)>0) && eig(P)>-1e-7 && eig(T)>-1e-7 && eig(S)>1e-9
  if(!valid) stop('Converged admissible CFA with positive model-implied indicator variances required')
  # Effective model-free parameters count for a specific item's secondary paths.
  tol <- 1e-8
  out <- vector('list',length(unique(primary_map$Factor)))
  for(k in seq_along(out)) {
    fac <- unique(primary_map$Factor)[k]
    it <- primary_map$Item[primary_map$Factor==fac]
    if(!fac %in% facs || !all(it %in% items) || length(it)<2L) {
      out[[k]] <- list(factor=fac,items=it,traditional_ave=NA_real_,traditional_cr=NA_real_,
        model_based_reliability=NA_real_,unique_target_reliability=NA_real_,target_variance_contribution=NA_real_,
        sqrt_ave=NA_real_,has_item_crossloadings=NA,scope='N/A: primary model map incompatible with fitted model')
      next
    }
    # Standardize each indicator to variance 1 on the model-implied scale.
    sd <- sqrt(diag(S)[match(it,items)]); w <- 1/sd
    A <- sweep(L[it,,drop=FALSE],1,sd,'/')
    si <- diag(1/sd,nrow=length(sd)) %*% S[it,it,drop=FALSE] %*% diag(1/sd,nrow=length(sd))
    ti <- diag(1/sd,nrow=length(sd)) %*% T[it,it,drop=FALSE] %*% diag(1/sd,nrow=length(sd))
    c <- colSums(A)
    denom <- as.numeric(sum(si))
    common <- as.numeric(t(c)%*%P%*%c)
    if(!is.finite(denom) || denom<=1e-10 || common < -1e-8) stop('Invalid composite model variance')
    model_rho <- common/denom
    j <- match(fac,facs); others <- setdiff(seq_along(facs),j)
    unique_factor_var <- as.numeric(P[j,j])
    if(length(others)) {
      Po <- P[others,others,drop=FALSE]
      if(min(eigen(Po,symmetric=TRUE,only.values=TRUE)$values)<1e-9)
        unique_factor_var <- NA_real_
      else unique_factor_var <- as.numeric(P[j,j]-P[j,others,drop=FALSE]%*%
                    solve(Po,P[others,j,drop=FALSE]))
    }
    if(is.finite(unique_factor_var) && unique_factor_var<0 && unique_factor_var > -1e-8) unique_factor_var<-0
    if(!is.finite(unique_factor_var) || unique_factor_var<0) unique_factor_var<-NA_real_
    unique_target <- if(is.finite(unique_factor_var)) as.numeric(c[j]^2*unique_factor_var/denom) else NA_real_
    target_contrib <- if(is.finite(unique_factor_var)) mean(A[,j]^2)*unique_factor_var else NA_real_
    has_cross <- any(abs(A[,others,drop=FALSE]) > tol)
    # Traditional AVE and CR are conditional on simple structure for THESE items,
    # not a blanket exclusion if a cross-loading exists elsewhere in the model.
    ave <- if(!has_cross) mean(A[,j]^2*P[j,j]) else NA_real_
    cr <- if(!has_cross) model_rho else NA_real_
    # A traditional AVE is a proportion of each standardized item variance.
    # Other correlated indicator residuals are included in CR through T.
    out[[k]] <- list(factor=fac,items=it,traditional_ave=ave,traditional_cr=cr,
      model_based_reliability=model_rho,unique_target_reliability=unique_target,
      target_variance_contribution=target_contrib,
      sqrt_ave=if(is.finite(ave)&&ave>=0)sqrt(ave) else NA_real_,
      has_item_crossloadings=has_cross,
      scope=if(has_cross) 'Cross-loadings on selected items: traditional AVE/CR and Fornell-Larcker N/A; descriptive model-based estimates shown' else
        'Simple structure for selected items; CR includes all residual covariances on model-implied standardized indicator scale',
      scale='model-implied standardized indicator / latent-response',
      target_definition='conditional target variance given other latent factors',
      composite_definition='unit-weight sum of standardized selected indicators')
  }
  names(out)<-unique(primary_map$Factor)
  out
}
