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

# dev.289: shared diagnostic extraction for both Guided and Manual MI.
# Results are evidence only, not a partial invariance procedure.
qv_mi_as_fit <- function(z){
  if(inherits(z,'lavaan'))return(z)
  if(is.list(z)&&inherits(z$fit,'lavaan'))return(z$fit)
  NULL
}
qv_mi_collect_diagnostics <- function(store){
  rows<-list();if(is.null(store)||!length(store))return(data.frame())
  for(gv in names(store))for(stage in names(store[[gv]])){
    fit<-qv_mi_as_fit(store[[gv]][[stage]])
    if(is.null(fit))next
    c_ok<-isTRUE(tryCatch(lavaan::lavInspect(fit,'converged'),error=function(e)FALSE))
    pe<-tryCatch(lavaan::parameterEstimates(fit),error=function(e)NULL)
    variance_bad<-if(is.data.frame(pe))sum(pe$op=='~~' & pe$lhs==pe$rhs & is.finite(pe$est) & pe$est < -1e-7) else NA_integer_
    lv<-tryCatch(lavaan::lavInspect(fit,'cov.lv'),error=function(e)NULL)
    if(is.matrix(lv))lv<-list(lv)
    nonpd<-if(is.list(lv)&&length(lv))any(vapply(lv,function(a){v<-tryCatch(eigen(a,symmetric=TRUE,only.values=TRUE)$values,error=function(e)NA_real_);any(is.finite(v)&v<=0)},logical(1))) else NA
    adm307 <- if(exists("qv307_lavaan_admissibility",mode="function")) qv307_lavaan_admissibility(fit) else list(status="UNKNOWN",reason="Diagnostic helper unavailable")
    admissible <- c_ok && identical(variance_bad,0L) && !isTRUE(nonpd)
    rows[[length(rows)+1L]]<-data.frame(Group_Variable=gv,Model=stage,Converged=c_ok,
      Negative_Variances=variance_bad,Nonpositive_Latent_Covariance=isTRUE(nonpd),Admissible=admissible,
      Admissibility_Status=as.character(adm307$status),Admissibility_Reason=as.character(adm307$reason),
      Admissibility_Checks_JSON=as.character(jsonlite::toJSON(adm307$checks,auto_unbox=TRUE)),
      Admissibility_Findings_JSON=as.character(jsonlite::toJSON(if(is.null(adm307$findings)) list() else adm307$findings,auto_unbox=TRUE,digits=NA,null="null",na="null")),
      Warning=if(!c_ok)'NOT CONVERGED' else if(!admissible)'INADMISSIBLE — REVIEW VARIANCE/COVARIANCE' else 'NO DETECTED ADMISSIBILITY WARNING',stringsAsFactors=FALSE)
  }
  if(length(rows))do.call(rbind,rows)else data.frame()
}
# lavaan::parameterEstimates() can expose different optional diagnostics across
# estimators, groupings, or stages. Base rbind() requires identical columns and
# must not turn a successful MI estimation into a failed application response.
# Preserve every reported field, using typed NA for fields absent in a stage.
qv_mi_bind_parameter_rows <- function(rows){
  rows <- Filter(function(x) is.data.frame(x) && nrow(x) > 0L, rows)
  if (!length(rows)) return(data.frame())
  columns <- unique(unlist(lapply(rows, names), use.names=FALSE))
  prototype <- list()
  for (col in columns) {
    ix <- which(vapply(rows, function(x) col %in% names(x), logical(1)))[1L]
    prototype[[col]] <- rows[[ix]][[col]][NA_integer_]
  }
  aligned <- lapply(rows, function(x) {
    for (col in setdiff(columns, names(x))) {
      # Default to a type-compatible missing value for each absent field.
      source <- prototype[[col]]
      x[[col]] <- rep(source, nrow(x))
    }
    x[, columns, drop=FALSE]
  })
  out <- do.call(rbind, aligned)
  rownames(out) <- NULL
  out
}
qv_mi_collect_parameters <- function(store){
  rows<-list();if(is.null(store)||!length(store))return(data.frame())
  for(gv in names(store))for(stage in names(store[[gv]])){
    fit<-qv_mi_as_fit(store[[gv]][[stage]])
    if(is.null(fit)||!isTRUE(tryCatch(lavaan::lavInspect(fit,'converged'),error=function(e)FALSE)))next
    pe<-tryCatch(lavaan::parameterEstimates(fit,standardized=TRUE),error=function(e)NULL)
    if(is.null(pe))next
    pe<-pe[pe$op %in% c('=~','|','~1','~~') & (pe$op!='~~' | pe$lhs==pe$rhs),,drop=FALSE]
    if(!nrow(pe))next
    labels<-tryCatch(as.character(lavaan::lavInspect(fit,'group.label')),error=function(e)character())
    pe$Group_Label<-if(length(labels))labels[pmin(pmax(as.integer(pe$group),1L),length(labels))]else as.character(pe$group)
    pe$Group_Variable<-gv;pe$Model<-stage
    rows[[length(rows)+1L]]<-pe
  }
  qv_mi_bind_parameter_rows(rows)
}
