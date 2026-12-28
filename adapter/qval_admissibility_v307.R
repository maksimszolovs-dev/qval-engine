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
  record("LAVAAN_POST_CHECK","lavaan overall check",if(length(post)==1L && !is.na(post))isTRUE(post) else NA,
         if(length(post)==1L && !is.na(post))paste("post.check =",post) else "No post.check result returned")
  pt <- tryCatch(lavaan::parTable(fit),error=function(e)NULL)
  if(is.data.frame(pt) && all(c("op","lhs","rhs","free","est") %in% names(pt))) {
    v <- pt[pt$op=="~~" & pt$lhs==pt$rhs & is.finite(pt$free) & pt$free>0,,drop=FALSE]
    bad <- v[!is.finite(v$est) | v$est < -1e-8,,drop=FALSE]
    detail <- if(nrow(bad)) paste(paste0(bad$lhs," = ",format(bad$est,digits=5)),collapse="; ") else paste(nrow(v),"freely estimated variance(s) checked")
    record("FREE_VARIANCES","Variances are not negative",nrow(bad)==0L,detail)
  } else record("FREE_VARIANCES","Variances are not negative",NA,"Parameter table unavailable")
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
  inspect_mats("cov.lv","Factor correlations are possible (latent covariance matrix)","LATENT_COV_PD")
  inspect_mats("theta","Item error variances and correlations are possible (residual covariance matrix)","RESIDUAL_COV_PSD",semidefinite=TRUE)
  status<-if(length(failures))"NO" else if(length(unknown))"UNKNOWN" else "YES"
  # dev.344: name WHERE the problem is (factors, items, groups) in plain words.
  findings<-if(status=="NO") tryCatch(qv344_lavaan_findings(fit),error=function(e)list()) else list()
  if(length(findings)) for(k in seq_along(checks)) if(identical(checks[[k]]$id,"LATENT_COV_PD") && identical(checks[[k]]$status,"FAIL")) {
    a<-Filter(function(f) f$type=="A",findings)
    if(length(a)) checks[[k]]$detail<-paste0(paste(vapply(a,function(f) paste0(if(nzchar(f$group))paste0(f$group,": ") else "",f$factors[[1]],"-",f$factors[[2]]," = ",qv344_fmt(f$value)),character(1)),collapse="; "),"; ",checks[[k]]$detail)
  }
  reason<-if(length(failures) && length(findings)) qv344_findings_reason(findings) else if(length(failures))paste(failures,collapse=" | ") else if(length(unknown))paste("Incomplete checks:",paste(unknown,collapse=", ")) else "All available required numerical admissibility checks passed; this does not imply good model fit."
  qv307_diagnostic(status,reason,checks,scope="lavaan CFA/SEM",details=list(findings=findings))
}

# ---------------------------------------------------------------------------
# dev.344: plain-language findings for an inadmissible lavaan solution.
# Each finding: type (A factor r > 1, B impossible combination of factors,
# C item Heywood case, D negative factor variance, E residual r > 1,
# G other), group label (multi-group only), factors, items, value, pairs
# (item pairs from modification indices, type A only) and factor_items.
# Reporting only: estimation is never changed.
qv344_fmt <- function(x) formatC(as.numeric(x), format="f", digits=2)
qv344_as_list <- function(x) if (is.null(x)) list() else if (is.matrix(x)) list(x) else x
qv344_lavaan_findings <- function(fit) {
  std <- qv344_as_list(tryCatch(lavaan::lavInspect(fit,"std"),error=function(e)NULL))
  est <- qv344_as_list(tryCatch(lavaan::lavInspect(fit,"est"),error=function(e)NULL))
  if (length(std) && !is.null(std$lambda)) std <- list(std)
  if (length(est) && !is.null(est$lambda)) est <- list(est)
  glabels <- tryCatch(as.character(lavaan::lavInspect(fit,"group.label")),error=function(e)character())
  ng <- max(length(std),length(est))
  out <- list()
  add <- function(f) out[[length(out)+1L]] <<- f
  mi <- NULL
  for (g in seq_len(ng)) {
    gl <- if (ng > 1L && length(glabels) >= g) glabels[[g]] else ""
    S <- if (length(std) >= g) std[[g]] else NULL
    E <- if (length(est) >= g) est[[g]] else NULL
    lam <- if (is.matrix(S$lambda) && all(is.finite(S$lambda))) S$lambda else E$lambda
    fac_items <- list()
    if (is.matrix(lam) && ncol(lam)) {
      prim <- apply(abs(lam),1,function(r) if (all(!is.finite(r))) NA_integer_ else which.max(replace(r,!is.finite(r),-Inf)))
      for (k in seq_len(ncol(lam))) fac_items[[colnames(lam)[k]]] <- rownames(lam)[which(prim==k)]
    }
    psi_e <- E$psi; psi_s <- S$psi
    negfac <- character()
    if (is.matrix(psi_e) && nrow(psi_e)) {
      dv <- diag(psi_e)
      for (k in which(is.finite(dv) & dv < -1e-8)) {
        f <- rownames(psi_e)[k]; negfac <- c(negfac,f)
        add(list(type="D",group=gl,factors=list(f),items=as.list(fac_items[[f]] %||% character()),value=unname(dv[k]),pairs=list()))
      }
    }
    r1 <- FALSE
    if (is.matrix(psi_e) && nrow(psi_e) > 1L) {
      R <- if (is.matrix(psi_s) && all(dim(psi_s)==dim(psi_e))) psi_s else suppressWarnings(stats::cov2cor(psi_e))
      fn <- rownames(psi_e)
      for (i in seq_len(nrow(R)-1L)) for (j in (i+1L):nrow(R)) {
        if (fn[i] %in% negfac || fn[j] %in% negfac) next
        r <- R[i,j]
        if (is.finite(r) && abs(r) > 1 + 1e-6) {
          r1 <- TRUE
          a <- fac_items[[fn[i]]] %||% character(); b <- fac_items[[fn[j]]] %||% character()
          if (is.null(mi)) mi <- tryCatch(lavaan::modindices(fit,sort.=TRUE),error=function(e)data.frame())
          pairs <- list()
          if (is.data.frame(mi) && nrow(mi)) {
            m <- mi[mi$op=="~~" & ((mi$lhs %in% a & mi$rhs %in% b) | (mi$lhs %in% b & mi$rhs %in% a)),,drop=FALSE]
            if (ng > 1L && "group" %in% names(m)) m <- m[m$group==g,,drop=FALSE]
            m <- m[is.finite(m$mi) & m$mi >= 3.84,,drop=FALSE]
            m <- m[order(-m$mi),,drop=FALSE]
            for (q in seq_len(min(4L,nrow(m)))) {
              p <- c(m$lhs[q],m$rhs[q]); if (p[1] %in% b) p <- rev(p)
              pairs[[length(pairs)+1L]] <- list(p[1],p[2])
            }
          }
          fi <- list(); fi[[fn[i]]] <- as.list(a); fi[[fn[j]]] <- as.list(b)
          add(list(type="A",group=gl,factors=list(fn[i],fn[j]),items=list(),value=unname(r),pairs=pairs,factor_items=fi))
        }
      }
      if (!r1 && !length(negfac)) {
        ev <- tryCatch(eigen((R+t(R))/2,symmetric=TRUE),error=function(e)NULL)
        if (!is.null(ev) && all(is.finite(ev$values)) && min(ev$values) < 1e-8) {
          v <- ev$vectors[,which.min(ev$values)]
          ord <- order(-abs(v)); keep <- ord[abs(v[ord]) >= 0.30]
          if (length(keep) < 2L) keep <- ord[1:min(3L,length(ord))]
          keep <- sort(keep[1:min(4L,length(keep))])
          sub <- R[keep,keep,drop=FALSE]; diag(sub) <- NA
          add(list(type="B",group=gl,factors=as.list(fn[keep]),items=list(),value=max(abs(sub),na.rm=TRUE),pairs=list()))
        }
      }
    }
    th_s <- S$theta
    if (is.matrix(th_s) && nrow(th_s)) {
      dv <- diag(th_s); on <- rownames(th_s)
      lamS <- S$lambda
      for (k in which(is.finite(dv) & dv < -1e-8)) {
        it <- on[k]; ld <- NA_real_; fac <- ""
        if (is.matrix(lamS) && it %in% rownames(lamS)) { row <- lamS[it,]; fac <- colnames(lamS)[which.max(abs(row))]; ld <- row[[fac]] }
        if (fac %in% negfac) next
        add(list(type="C",group=gl,factors=if(nzchar(fac))list(fac) else list(),items=list(it),value=unname(ld),residual=unname(dv[k]),pairs=list()))
      }
      if (nrow(th_s) > 1L) for (i in seq_len(nrow(th_s)-1L)) for (j in (i+1L):nrow(th_s)) {
        x <- th_s[i,j]
        if (!is.finite(x) || abs(x) < 1e-12 || dv[i] <= 0 || dv[j] <= 0) next
        rc <- x/sqrt(dv[i]*dv[j])
        if (is.finite(rc) && abs(rc) > 1 + 1e-6) add(list(type="E",group=gl,factors=list(),items=list(on[i],on[j]),value=unname(rc),pairs=list()))
      }
    }
  }
  if (!length(out)) out[[1L]] <- list(type="G",group="",factors=list(),items=list(),value=NA_real_,pairs=list())
  rank <- c(A=1,B=2,D=3,C=4,E=5,G=6)
  out[order(vapply(out,function(f) rank[[f$type]],numeric(1)))]
}
`%||%` <- function(a,b) if (is.null(a)) b else a
qv344_finding_text <- function(f) {
  g <- if (nzchar(f$group %||% "")) paste0(" (group ",f$group,")") else ""
  fs <- unlist(f$factors); it <- unlist(f$items)
  switch(f$type,
    A = paste0("Factor correlation ",fs[1],"-",fs[2]," = ",qv344_fmt(f$value)," (above 1)",g),
    B = paste0("Correlations of factors ",paste(fs,collapse=", ")," are impossible together",g),
    C = if (isTRUE(f$efa)) paste0("Item ",it[1]," has a communality of ",qv344_fmt(f$h2)," (above 1)",g) else paste0("Item ",it[1]," has a standardized loading of ",qv344_fmt(f$value)," (above 1; negative error variance)",g),
    D = paste0("Factor ",fs[1]," has a negative variance",g),
    E = paste0("Error correlation ",it[1],"-",it[2]," = ",qv344_fmt(f$value)," (above 1)",g),
    if (length(it)) paste0("Item ",it[1]," has a negative communality (below 0)",g) else paste0("Some estimates are impossible values",g))
}
qv344_findings_reason <- function(findings) {
  txt <- vapply(findings,qv344_finding_text,character(1))
  paste0(paste(txt,collapse="; "),".")
}
# build 366: psych::fa() does not return whether the estimation converged (it stores no optimiser
# code), so a convergence statement could not be based on evidence. qv366_fa() runs the unmodified
# psych::fa()/fac() code and records what the numerical routines report:
#  - MINRES, ULS, ML: the convergence code of stats::optim (0 = converged);
#  - principal axis: whether the last change of the communality sum is within psych's criterion;
#  - oblimin, quartimin, geomin: the convergence flag returned by GPArotation.
# fit$qval_convergence$converged is TRUE, FALSE or NULL (NULL = no evidence; never shown as "Yes").
# varimax and promax are computed without a convergence flag; this is stated in the detail text.
qv366_fa <- function(r, nfactors, fm="minres", rotate="oblimin", ...) {
  rec<-new.env(parent=emptyenv()); rec$optim<-NULL; rec$rotation<-NULL
  env<-new.env(parent=asNamespace("psych"))
  env$optim<-function(...) { o<-stats::optim(...)
    # A line-search stop (codes 51/52) or the iteration limit (1): continue from the reached point.
    # The solution returned to psych is replaced only when the restart confirms convergence.
    if(!identical(as.integer(o$convergence),0L)) {
      a<-list(...); a[[1L]]<-o$par; a$par<-NULL; a$control$maxit<-1000
      o2<-tryCatch(do.call(stats::optim,a),error=function(e)NULL)
      if(!is.null(o2)&&identical(as.integer(o2$convergence),0L)&&is.finite(o2$value)&&o2$value<=o$value+1e-12) o<-o2
    }
    rec$optim<-list(code=as.integer(o$convergence),message=as.character(o$message)); o }
  env$getFromNamespace<-function(x,ns,...) { f<-utils::getFromNamespace(x,ns,...)
    if(!identical(ns,"GPArotation")) return(f)
    function(...) { ob<-suppressWarnings(f(...)); rec$rotation<-list(name=x,converged=isTRUE(ob$convergence)); ob } }
  # psych 2.6 rotates from several random starts in faRotations(); its last call is the chosen solution.
  env$faRotations<-psych::faRotations; environment(env$faRotations)<-env
  env$fac<-psych::fac; environment(env$fac)<-env
  fa<-psych::fa; environment(fa)<-env
  # Same random starts for the same data and settings, so a repeated run gives the same solution.
  had_seed<-exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE); if(had_seed) old_seed<-get(".Random.seed",envir=.GlobalEnv)
  on.exit(if(had_seed) assign(".Random.seed",old_seed,envir=.GlobalEnv) else if(exists(".Random.seed",envir=.GlobalEnv,inherits=FALSE)) rm(".Random.seed",envir=.GlobalEnv),add=TRUE)
  set.seed(2026)
  max_iter<-if(identical(fm,"pa")) 1000L else 50L; min_err<-0.001
  fit<-fa(r=r,nfactors=nfactors,fm=fm,rotate=rotate,max.iter=max_iter,min.err=min_err,...)
  label<-switch(fm,minres="MINRES",uls="ULS",ml="Maximum likelihood",pa="Principal axis",fm)
  ext<-NULL; detail<-character()
  if(fm %in% c("minres","uls","ml")) {
    if(!is.null(rec$optim)&&length(rec$optim$code)==1L&&!is.na(rec$optim$code)) {
      ext<-rec$optim$code==0L
      detail<-if(ext) paste0(label," extraction met its stopping criterion") else paste0(label," extraction did not converge (optimiser code ",rec$optim$code,")")
    }
  } else if(identical(fm,"pa")) {
    it<-as.numeric(fit$communality.iterations)
    if(length(it)>=1L&&all(is.finite(it))) {
      last<-if(length(it)>=2L) abs(it[length(it)]-it[length(it)-1L]) else NA_real_
      ext<-length(it)<max_iter||(is.finite(last)&&last<=min_err)
      detail<-if(ext) paste0(label," extraction converged after ",length(it)," iterations") else paste0(label," extraction did not converge in ",max_iter," iterations")
    }
  }
  if(is.null(ext)) detail<-paste0(label," extraction: the convergence status was not available")
  rot<-NULL
  if(nfactors>1L&&!identical(rotate,"none")) {
    if(!is.null(rec$rotation)) { rot<-rec$rotation$converged
      detail<-c(detail,if(rot) paste0(rotate," rotation converged") else paste0(rotate," rotation did not converge"))
    } else if(rotate %in% c("varimax","promax")) detail<-c(detail,paste0(rotate," rotation has no convergence report"))
    else { rot<-NA; detail<-c(detail,paste0(rotate," rotation: the convergence status was not available")) }
  }
  conv<-if(identical(ext,FALSE)||identical(rot,FALSE)) FALSE else if(is.null(ext)||(length(rot)==1L&&is.na(rot))) NULL else TRUE
  fit$qval_convergence<-list(converged=conv,extraction=ext,rotation=if(length(rot)==1L&&is.na(rot))NULL else rot,detail=paste0(paste(detail,collapse="; "),"."))
  fit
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
  checks[[length(checks)+1L]]<-list(id="EFA_COMMUNALITY",label="Communality (h²) is not negative",status=if(length(badh))"FAIL" else "PASS",detail=if(length(badh))paste("Items:",paste(if(!is.null(rownames(L)))rownames(L)[badh] else badh,collapse=", ")) else "No negative communalities")
  if(length(badh))flags<-c(flags,paste("Negative communality at item index:",paste(badh,collapse=", ")))
  badu<-which(h > 1+1e-8)
  checks[[length(checks)+1L]]<-list(id="EFA_UNIQUENESS",label="Item error variance is not negative (h² ≤ 1)",status=if(length(badu))"FAIL" else "PASS",detail=if(length(badu))paste("Items:",paste(if(!is.null(rownames(L)))rownames(L)[badu] else badu,collapse=", ")) else "No negative uniqueness")
  if(length(badu))flags<-c(flags,paste("Negative uniqueness (h² > 1) at item index:",paste(badu,collapse=", ")))
  if(ncol(L)>1L) {
    if(is.null(phi)||nrow(phi)!=ncol(L)||ncol(phi)!=ncol(L)||any(!is.finite(phi)))return(qv307_diagnostic("UNKNOWN","EFA factor-correlation matrix was unavailable.",checks,scope="MINRES EFA"))
    eig<-tryCatch(eigen((phi+t(phi))/2,symmetric=TRUE,only.values=TRUE)$values,error=function(e)NA_real_)
    badphi<-any(!is.finite(eig))||min(eig)<=1e-8
    checks[[length(checks)+1L]]<-list(id="EFA_PHI_PD",label="Factor correlations are possible together (positive definite)",status=if(badphi)"FAIL" else "PASS",detail=paste("Minimum eigenvalue:",if(all(is.finite(eig)))format(min(eig),digits=5) else "unavailable"))
    if(badphi)flags<-c(flags,"EFA factor-correlation matrix is not positive definite")
    maxphi<-max(abs(phi[upper.tri(phi)]))
    checks[[length(checks)+1L]]<-list(id="EFA_PHI_BOUNDS",label="Factor correlations are below 1",status=if(maxphi>=1)"FAIL" else "PASS",detail=paste("Maximum absolute correlation:",format(maxphi,digits=5)))
    if(maxphi>=1)flags<-c(flags,"Absolute factor correlation reaches or exceeds 1")
  }
  # dev.344: name items and factors instead of indices.
  findings<-list()
  if(length(flags)) {
    inames<-if(!is.null(rownames(L))) rownames(L) else paste0("item ",seq_len(nrow(L)))
    fnames<-if(!is.null(colnames(L))) colnames(L) else paste0("F",seq_len(ncol(L)))
    prim<-function(i) fnames[[which.max(abs(L[i,]))]]
    if(ncol(L)>1L && !is.null(phi)) {
      dimnames(phi)<-list(fnames,fnames); any1<-FALSE
      for(i in seq_len(ncol(L)-1L)) for(j in (i+1L):ncol(L)) if(is.finite(phi[i,j]) && abs(phi[i,j])>=1) {
        any1<-TRUE
        fi<-list(); fi[[fnames[i]]]<-as.list(inames[apply(abs(L),1,which.max)==i]); fi[[fnames[j]]]<-as.list(inames[apply(abs(L),1,which.max)==j])
        findings[[length(findings)+1L]]<-list(type="A",group="",factors=list(fnames[i],fnames[j]),items=list(),value=phi[i,j],pairs=list(),factor_items=fi)
      }
      if(!any1 && badphi) {
        ev<-eigen((phi+t(phi))/2,symmetric=TRUE); v<-ev$vectors[,which.min(ev$values)]
        ord<-order(-abs(v)); keep<-ord[abs(v[ord])>=0.30]; if(length(keep)<2L) keep<-ord[1:min(3L,length(ord))]
        sub<-phi[keep,keep,drop=FALSE]; diag(sub)<-NA
        findings[[length(findings)+1L]]<-list(type="B",group="",factors=as.list(fnames[keep[1:min(4L,length(keep))]]),items=list(),value=max(abs(sub),na.rm=TRUE),pairs=list())
      }
    }
    for(i in badu) findings[[length(findings)+1L]]<-list(type="C",group="",factors=list(prim(i)),items=list(inames[i]),value=max(abs(L[i,])),residual=1-h[i],pairs=list(),efa=TRUE,h2=h[i])
    for(i in badh) findings[[length(findings)+1L]]<-list(type="G",group="",factors=list(),items=list(inames[i]),value=h[i],pairs=list())
    flags<-vapply(findings,qv344_finding_text,character(1))
  }
  qv307_diagnostic(if(length(flags))"NO" else "YES",
    if(length(flags))paste0(paste(flags,collapse="; "),".") else "EFA loadings, communalities, uniqueness and factor correlation checks passed; factor quality still requires review.",
    checks,scope="MINRES EFA",details=list(findings=findings))
}

# 1.0.1: good fit indices never make an inadmissible solution "supported".
qv368_inadmissible <- function(fit) !is.null(fit) && inherits(fit,"lavaan") &&
  identical(tryCatch(qv307_lavaan_admissibility(fit)$status,error=function(e) "UNKNOWN"),"NO")
QV368_INADMISSIBLE_DECISION <- "NOT INTERPRETABLE: THE MODEL IS INADMISSIBLE"
