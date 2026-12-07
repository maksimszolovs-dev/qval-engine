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

# dev.307: model-specific diagnostic reporting ONLY. Does not alter estimation.
# Four-valued public contract: YES / NO / NOT ASSESSED / UNKNOWN.
qv307_diagnostic <- function(status, reason, checks=list(), scope="", details=list()) {
  c(list(status=status, reason=reason, scope=scope, checks=checks, schema="qval-admissibility-v1"), details)
}
qv307_lavaan_admissibility <- function(fit) {
  if (!inherits(fit,"lavaan")) return(qv307_diagnostic("NOT ASSESSED","No fitted lavaan model was available.",scope="lavaan CFA/SEM"))
  conv <- tryCatch(lavaan::lavInspect(fit,"converged"),error=function(e) NA)
  if (length(conv)!=1L || is.na(conv)) return(qv307_diagnostic("UNKNOWN","Numerical convergence status was not available.",scope="lavaan CFA/SEM"))
  if (!isTRUE(conv)) return(qv307_diagnostic("NOT ASSESSED","The model did not converge; post-estimation admissibility was not assessed.",scope="lavaan CFA/SEM"))
  checks <- list(); failures <- character(); unknown <- character()
  record <- function(id, label, pass, detail) {
    state <- if (is.na(pass)) "UNKNOWN" else if (isTRUE(pass)) "PASS" else "FAIL"
    checks[[length(checks)+1L]] <<- list(id=id,label=label,status=state,detail=detail)
    if (state=="FAIL") failures <<- c(failures,paste(label,detail,sep=": "))
    if (state=="UNKNOWN") unknown <<- c(unknown,label)
  }
  post <- tryCatch(lavaan::lavInspect(fit,"post.check"),error=function(e) NA)
  record("LAVAAN_POST_CHECK","lavaan post-estimation check",if(length(post)==1L && !is.na(post))isTRUE(post) else NA,
         if(length(post)==1L && !is.na(post))paste("post.check =",post) else "No post.check result returned")
  pt <- tryCatch(lavaan::parTable(fit),error=function(e)NULL)
  if(is.data.frame(pt) && all(c("op","lhs","rhs","free","est") %in% names(pt))) {
    v <- pt[pt$op=="~~" & pt$lhs==pt$rhs & is.finite(pt$free) & pt$free>0,,drop=FALSE]
    bad <- v[!is.finite(v$est) | v$est < -1e-8,,drop=FALSE]
    detail <- if(nrow(bad)) paste(paste0(bad$lhs," = ",format(bad$est,digits=5)),collapse="; ") else paste(nrow(v),"freely estimated variance(s) checked")
    record("FREE_VARIANCES","Freely estimated variances",nrow(bad)==0L,detail)
  } else record("FREE_VARIANCES","Freely estimated variances",NA,"Parameter table unavailable")
  inspect_mats <- function(key,label,check_id,semidefinite=FALSE) {
    value<-tryCatch(lavaan::lavInspect(fit,key),error=function(e)NULL)
    if(is.matrix(value))value<-list(value)
    if(!is.list(value)||!length(value)) {record(check_id,label,NA,"Matrix not available");return(invisible(NULL))}
    ok<-TRUE; detail<-character()
    for(i in seq_along(value)) {
      a<-as.matrix(value[[i]])
      if(!is.numeric(a)||!nrow(a)||nrow(a)!=ncol(a)||any(!is.finite(a))) {ok<-FALSE;detail<-c(detail,paste("group",i,"missing/nonfinite matrix"));next}
      eig<-tryCatch(eigen((a+t(a))/2,symmetric=TRUE,only.values=TRUE)$values,error=function(e)NA_real_)
      mn<-if(all(is.finite(eig)))min(eig) else NA_real_
      if(!is.finite(mn)||mn < (if(semidefinite) -1e-8 else 1e-8))ok<-FALSE
      detail<-c(detail,paste0("group ",i,": minimum eigenvalue = ",format(mn,digits=5)))
    }
    record(check_id,label,ok,paste(detail,collapse="; "))
  }
  inspect_mats("cov.lv","Latent covariance matrix","LATENT_COV_PD")
  inspect_mats("theta","Residual covariance matrix","RESIDUAL_COV_PSD",semidefinite=TRUE)
  status<-if(length(failures))"NO" else if(length(unknown))"UNKNOWN" else "YES"
  reason<-if(length(failures))paste(failures,collapse=" | ") else if(length(unknown))paste("Incomplete checks:",paste(unknown,collapse=", ")) else "All available required numerical admissibility checks passed; this does not imply good model fit."
  qv307_diagnostic(status,reason,checks,scope="lavaan CFA/SEM")
}
qv307_efa_admissibility <- function(fit, loading_matrix=NULL, communality=NULL, factor_cor=NULL) {
  if(inherits(fit,"error")||is.null(fit))return(qv307_diagnostic("NOT ASSESSED","The EFA candidate could not be fitted.",scope="MINRES EFA"))
  L<-tryCatch(if(is.null(loading_matrix))as.matrix(unclass(fit$loadings)) else as.matrix(loading_matrix),error=function(e)NULL)
  h<-if(is.null(communality))tryCatch(as.numeric(fit$communality),error=function(e)NULL) else as.numeric(communality)
  phi<-if(is.null(factor_cor))tryCatch(as.matrix(fit$Phi),error=function(e)NULL) else as.matrix(factor_cor)
  if(is.null(L)||!length(L)||any(!is.finite(L))||is.null(h)||length(h)!=nrow(L)||any(!is.finite(h)))
    return(qv307_diagnostic("UNKNOWN","Loadings or communalities were incomplete; EFA admissibility cannot be established.",scope="MINRES EFA"))
  flags<-character(); checks<-list()
  checks[[length(checks)+1L]]<-list(id="EFA_LOADINGS_FINITE",label="Factor loadings finite",status="PASS",detail=paste(nrow(L),"items ×",ncol(L),"factors"))
  badh<-which(h < -1e-8)
  checks[[length(checks)+1L]]<-list(id="EFA_COMMUNALITY",label="Communality ≥ 0",status=if(length(badh))"FAIL" else "PASS",detail=if(length(badh))paste("Item indices:",paste(badh,collapse=", ")) else "No negative communalities")
  if(length(badh))flags<-c(flags,paste("Negative communality at item index:",paste(badh,collapse=", ")))
  badu<-which(h > 1+1e-8)
  checks[[length(checks)+1L]]<-list(id="EFA_UNIQUENESS",label="Uniqueness ≥ 0",status=if(length(badu))"FAIL" else "PASS",detail=if(length(badu))paste("Item indices:",paste(badu,collapse=", ")) else "No negative uniqueness")
  if(length(badu))flags<-c(flags,paste("Negative uniqueness (h² > 1) at item index:",paste(badu,collapse=", ")))
  if(ncol(L)>1L) {
    if(is.null(phi)||nrow(phi)!=ncol(L)||ncol(phi)!=ncol(L)||any(!is.finite(phi)))return(qv307_diagnostic("UNKNOWN","EFA factor-correlation matrix was unavailable.",checks,scope="MINRES EFA"))
    eig<-tryCatch(eigen((phi+t(phi))/2,symmetric=TRUE,only.values=TRUE)$values,error=function(e)NA_real_)
    badphi<-any(!is.finite(eig))||min(eig)<=1e-8
    checks[[length(checks)+1L]]<-list(id="EFA_PHI_PD",label="Factor-correlation matrix positive definite",status=if(badphi)"FAIL" else "PASS",detail=paste("Minimum eigenvalue:",if(all(is.finite(eig)))format(min(eig),digits=5) else "unavailable"))
    if(badphi)flags<-c(flags,"EFA factor-correlation matrix is not positive definite")
    maxphi<-max(abs(phi[upper.tri(phi)]))
    checks[[length(checks)+1L]]<-list(id="EFA_PHI_BOUNDS",label="Absolute factor correlations < 1",status=if(maxphi>=1)"FAIL" else "PASS",detail=paste("Maximum absolute correlation:",format(maxphi,digits=5)))
    if(maxphi>=1)flags<-c(flags,"Absolute factor correlation reaches or exceeds 1")
  }
  qv307_diagnostic(if(length(flags))"NO" else "YES",
    if(length(flags))paste(flags,collapse=" | ") else "EFA loadings, communalities, uniqueness and factor correlation checks passed; factor quality still requires review.",
    checks,scope="MINRES EFA")
}
