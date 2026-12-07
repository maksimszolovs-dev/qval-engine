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

# QVal EFA shared correlation estimator — dev.268
# Used by BOTH Guided and Manual EFA; categorical correlations are based
# on psych with an explicit continuity correction and no silent smoothing.
# Scientific policy: no silent estimator substitution. Callers must report
# matrix conditioning separately. Same input, types, and missingness yields
# the same R matrix from this function in both application modes.
qv_efa_shared_cor <- function(data, types, method, missing='pairwise',
                              correction=0.5) {
  if (!requireNamespace('psych',quietly=TRUE)) stop('The psych package is required for EFA correlations.')
  d <- as.data.frame(data)
  if(length(types)!=ncol(d)) stop('EFA type metadata does not match the selected items.')
  types <- tolower(as.character(types))
  if (!all(types %in% c('continuous','ordinal','binary'))) stop('Unknown EFA response type.')
  if (!missing %in% c('pairwise','listwise')) stop('Invalid EFA missingness method.')
  if (missing=='listwise') d <- d[stats::complete.cases(d),,drop=FALSE]
  if(nrow(d)<=ncol(d)+1L) stop('Insufficient participants for the selected EFA items.')
  if(any(vapply(d,function(z) length(unique(z[is.finite(z)]))<2L,logical(1))))
    stop('At least one EFA item has fewer than two observed response categories/values.')
  if(any(types!='continuous' & vapply(d,function(z) length(unique(z[is.finite(z)]))>10L,logical(1))))
    stop('A categorical item has more than 10 categories; review response type.')
  use <- if(missing=='listwise') 'complete.obs' else 'pairwise.complete.obs'
  if(method %in% c('pearson','spearman')) {
    R <- stats::cor(d,use=use,method=method)
    engine <- 'stats::cor'
  } else if(method %in% c('polychoric','tetrachoric')) {
    if(any(types=='continuous')) stop('Polychoric/tetrachoric requires categorical indicators only.')
    if(method=='tetrachoric' && any(types!='binary')) stop('Tetrachoric requires exclusively binary indicators.')
    # Binary variables are handled as two-category polychoric/tetrachoric pairs.
    z <- tryCatch(suppressWarnings(suppressMessages(psych::polychoric(
      d,correct=correction,smooth=FALSE,global=TRUE)$rho)),
      error=function(e) stop(paste0('psych::polychoric failed: ',conditionMessage(e)),call.=FALSE))
    R <- as.matrix(z)
    engine <- 'psych::polychoric'
  } else if(method=='mixed') {
    if(!any(types=='continuous') || !any(types!='continuous'))
      stop('Mixed correlations require continuous and categorical indicators.')
    z <- suppressWarnings(suppressMessages(psych::mixedCor(
      data=d,c=names(d)[types=='continuous'],p=names(d)[types=='ordinal'],
      d=names(d)[types=='binary'],smooth=FALSE,correct=correction,
      use=if(missing=='listwise') 'complete.obs' else 'pairwise',method='pearson')))
    R <- as.matrix(z$rho)
    engine <- 'psych::mixedCor'
  } else stop('Unsupported EFA correlation method.')
  if(!identical(dim(R),c(ncol(d),ncol(d)))) stop('EFA returned an incomplete correlation matrix.')
  # psych may return an unnamed rho matrix on some versions. Its documented
  # column order is then the input order; label by position before indexing.
  if(is.null(rownames(R)) && is.null(colnames(R))) {
    dimnames(R) <- list(names(d),names(d))
  } else if(is.null(rownames(R)) || is.null(colnames(R))) {
    stop('EFA correlation matrix has incomplete item labels.',call.=FALSE)
  }
  if(!setequal(rownames(R),names(d)) || !setequal(colnames(R),names(d)))
    stop(paste0('EFA correlation matrix item labels mismatch. Expected: ',
      paste(names(d),collapse=', '),'; received rows: ',paste(rownames(R),collapse=', '),
      '; columns: ',paste(colnames(R),collapse=', ')),call.=FALSE)
  R <- R[names(d),names(d),drop=FALSE]
  if(any(!is.finite(R)) || max(abs(R-t(R)))>1e-7)
    stop('EFA correlation matrix contains missing or asymmetric values.')
  if(any(abs(diag(R)-1)>1e-6)) stop('EFA correlation matrix has an invalid diagonal.')
  eigen_min <- min(eigen(R,symmetric=TRUE,only.values=TRUE)$values)
  list(matrix=R,method=method,engine=engine,missing=missing,
       participant_n=nrow(d),complete_n=sum(stats::complete.cases(d)),
       pair_n_range=range(crossprod(!is.na(as.matrix(d)))),
       min_eigenvalue=eigen_min,positive_definite=is.finite(eigen_min)&&eigen_min>1e-7,
       smooth=FALSE,correction=if(method %in% c('polychoric','tetrachoric','mixed')) correction else NULL,
       note=paste0(engine,'; ',method,' correlations; ',missing,' available cases; no automatic smoothing or method substitution.'))
}
