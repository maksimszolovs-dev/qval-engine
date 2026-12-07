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

# Unified QVal EFA common-factor parallel analysis — dev.273.
# This exact implementation is shared by Manual and Guided. It compares
# eigenvalues of SMC-reduced matrices against Monte Carlo 95th percentiles.
# IMPORTANT: Gaussian null is not a category-preserving ordinal null; record
# this limitation for polychoric/tetrachoric/mixed EFA. Do not silently smooth.
qv_efa_shared_parallel <- function(R, n_obs, niter=1000L, seed=2026L,
                                   correlation='pearson') {
  R <- as.matrix(R)
  p <- ncol(R)
  n_obs <- as.integer(n_obs); niter <- as.integer(niter); seed <- as.integer(seed)
  if(length(dim(R))!=2L || nrow(R)!=p || p<2L || any(!is.finite(R)))
    stop('PA requires a finite square correlation matrix with at least two items.')
  if(!is.finite(n_obs) || n_obs<=p+1L || !is.finite(niter) || niter<1L ||
     !is.finite(seed)) stop('Invalid PA sample size, iteration count or seed.')
  if(max(abs(R-t(R)))>1e-7 || max(abs(diag(R)-1))>1e-6)
    stop('PA input is not a symmetric unit-diagonal correlation matrix.')
  if(min(eigen(R,symmetric=TRUE,only.values=TRUE)$values)<=1e-8)
    stop('PA input correlation matrix is not positive definite; no silent smoothing.')
  reduced_eigen <- function(M) {
    inverse <- tryCatch(solve(M),error=function(e) NULL)
    if(is.null(inverse)) stop('PA simulation produced a singular correlation matrix.')
    smc <- pmax(0,pmin(1,1-1/diag(inverse)))
    if(any(!is.finite(smc))) stop('Non-finite squared multiple correlation in PA.')
    diag(M) <- smc
    eigen(M,symmetric=TRUE,only.values=TRUE)$values
  }
  observed <- as.numeric(reduced_eigen(R))
  # Do not consume / change the random stream used elsewhere in an analysis.
  had_rng <- exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
  if(had_rng) old_rng <- get('.Random.seed',envir=.GlobalEnv)
  on.exit({if(had_rng) assign('.Random.seed',old_rng,envir=.GlobalEnv)
           else if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE))
             rm('.Random.seed',envir=.GlobalEnv)},add=TRUE)
  set.seed(seed)
  simulation <- matrix(NA_real_, nrow=niter, ncol=p)
  for(j in seq_len(niter)) {
    null <- matrix(stats::rnorm(n_obs*p),nrow=n_obs,ncol=p)
    simulation[j,] <- reduced_eigen(stats::cor(null))
  }
  reference <- as.numeric(apply(simulation,2L,stats::quantile,probs=.95,
                                names=FALSE))
  exceeds <- is.finite(observed) & is.finite(reference) & observed > 0 & observed > reference
  # Retain only contiguous leading factors (no isolated tail crossings).
  nf <- as.integer(sum(cumprod(as.integer(exceeds))==1L))
  categorical <- correlation %in% c('polychoric','tetrachoric','mixed')
  basis <- paste0('SMC-reduced common-factor parallel analysis; ',
     niter,' independent Gaussian-null simulations with N=',n_obs,
     '; simulated 95th percentile; seed=',seed,
     '; contiguous leading positive-eigenvalue retention rule. ',
     if(categorical) paste0('Caution: Gaussian-null simulation does not preserve categorical ',
                           'marginal distributions or pairwise missingness.')
     else 'Gaussian-null simulation does not reproduce pairwise missingness.')
  list(suggested_factors=nf, observed_eigenvalues=as.list(observed),
       reference_eigenvalues=as.list(reference), iterations=niter,
       percentile=95L, seed=seed,basis=basis,
       disconnected_tail_crossings=as.integer(sum(exceeds)-nf),
       retention_rule='Contiguous leading positive common-factor eigenvalues above simulated 95th percentile',
       table=data.frame(Factor=seq_len(p),
          Observed_Factor_Eigenvalue=round(observed,4),
          Simulated_95th_Percentile=round(reference,4),
          Observed_Exceeds_Simulated=as.logical(exceeds)))
}
