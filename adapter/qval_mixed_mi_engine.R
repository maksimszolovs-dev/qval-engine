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

# dev.288 / dev.289 — common type-aware mixed-indicator MI route.
# Not a replacement for pure-continuous or pure-ordinal validated branches.
# Requires lavaan and semTools. Never silently discretize continuous indicators.
# Until numerical comparison is complete, estimates are research-candidate evidence.

qv_mixed_type_plan <- function(items, types) {
  if (is.null(names(types)) || any(!items %in% names(types))) stop('Mixed MI requires a declared type for every final indicator.',call.=FALSE)
  z <- toupper(trimws(as.character(types[items])))
  z[z=='BINOMIAL'] <- 'BINARY'
  if(any(!z %in% c('CONTINUOUS','ORDINAL','BINARY')))stop('Mixed MI contains an unrecognized item response type.',call.=FALSE)
  if(length(unique(z))<2L)stop('Mixed MI requires at least two distinct declared indicator types.',call.=FALSE)
  list(ordered=items[z!='CONTINUOUS'],continuous=items[z=='CONTINUOUS'],binary=items[z=='BINARY'],ordinal=items[z=='ORDINAL'],types=setNames(z,items))
}

qv_mixed_item_audit <- function(dat, group_var, plan) {
  groups <- sort(unique(as.character(dat[[group_var]][!is.na(dat[[group_var]])])))
  entries <- list()
  for (it in names(plan$types)) for(g in groups){
    raw <- dat[as.character(dat[[group_var]])==g,it]; x <- raw[is.finite(raw)]
    tab <- table(x); ncat<-length(tab)
    item_type<-unname(plan$types[[it]])
    level_display <- if(item_type=='CONTINUOUS') {
      if(length(x)) paste0('[',format(min(x),digits=5),', ',format(max(x),digits=5),'] (range)') else 'NO OBSERVATIONS'
    } else paste(names(tab),collapse=', ')
    status <- if (!length(x) || ncat<2L) 'NO VARIATION' else if (item_type=='BINARY' && ncat!=2L) 'BINARY CATEGORY COUNT INVALID' else if(item_type=='ORDINAL' && ncat<3L) 'ORDINAL CATEGORY COUNT INVALID' else 'ELIGIBLE'
    entries[[length(entries)+1L]] <- data.frame(Group_Variable=group_var,Group=g,Item=it,Indicator_Type=item_type,
      N_Valid=length(x),N_Missing=sum(!is.finite(raw)),Observed_Categories=ncat,Observed_Levels=level_display,
      Minimum_Category_n=if(item_type=='CONTINUOUS')NA_integer_ else if(length(tab))min(tab) else 0L,Minimum_Category_Percent=if(item_type=='CONTINUOUS')NA_real_ else if(length(x)&&length(tab))round(100*min(tab)/length(x),2) else NA_real_,Support_Status=status,
      Identification_Note=if(item_type=='CONTINUOUS')'Continuous item remains numeric; no thresholds' else if(item_type=='BINARY')'Binary threshold identification requires joint restrictions' else 'Ordered thresholds with Wu–Estabrook identification',stringsAsFactors=FALSE)
  }
  out <- if(length(entries))do.call(rbind,entries) else data.frame()
  if(nrow(out))for(it in unique(out$Item)){
    ii<-which(out$Item==it); sets<-out$Observed_Levels[ii]
    if(unname(plan$types[[it]])!='CONTINUOUS' && length(unique(sets))>1L && all(out$Support_Status[ii]=='ELIGIBLE')) out$Support_Status[ii] <- 'SUPPORT DIFFERENCE — REVIEW'
  }
  out
}

qv_mixed_fit <- function(dat, model, gv, plan, equal=character()) {
  # semTools generates correctly identified categorical invariance constraints
  # using Wu–Estabrook identification; continuous columns remain unordered.
  args<-list(configural.model=model,data=dat,ordered=plan$ordered,
    group=gv,parameterization='theta',ID.fac='std.lv',ID.cat='Wu.Estabrook.2016')
  if(length(equal))args$group.equal<-equal
  syn<-tryCatch(suppressWarnings(do.call(semTools::measEq.syntax,args)),error=function(e)e)
  if(inherits(syn,'error'))return(list(fit=syn,syntax='SYNTAX FAILED',error=conditionMessage(syn)))
  txt<-tryCatch(as.character(syn),error=function(e)e)
  if(inherits(txt,'error'))return(list(fit=txt,syntax='SYNTAX FAILED',error=conditionMessage(txt)))
  fit<-tryCatch(suppressWarnings(lavaan::cfa(model=txt,data=dat,group=gv,
    ordered=plan$ordered,estimator='WLSMV',parameterization='theta',missing='pairwise')),
    error=function(e)e)
  list(fit=fit,syntax=txt,error=if(inherits(fit,'error'))conditionMessage(fit)else '')
}

qv_mixed_admissibility <- function(fit) {
  if (!inherits(fit,'lavaan')) return(list(ok=FALSE,detail='Fit object unavailable'))
  if (!isTRUE(tryCatch(lavaan::lavInspect(fit,'converged'),error=function(e)FALSE))) return(list(ok=FALSE,detail='Optimizer did not converge'))
  pe<-tryCatch(lavaan::parameterEstimates(fit),error=function(e)NULL)
  if(is.null(pe)||!nrow(pe))return(list(ok=FALSE,detail='Parameter estimates unavailable'))
  neg<-pe[pe$op=='~~' & pe$lhs==pe$rhs & is.finite(pe$est) & pe$est < -1e-7,,drop=FALSE]
  if(nrow(neg))return(list(ok=FALSE,detail=paste0('Negative estimated variance(s): ',paste(unique(neg$lhs),collapse=', '))))
  lv<-tryCatch(lavaan::lavInspect(fit,'cov.lv'),error=function(e)NULL)
  if(is.list(lv) && length(lv)) {
    ev<-unlist(lapply(lv,function(a)tryCatch(eigen(a,symmetric=TRUE,only.values=TRUE)$values,error=function(e)NA_real_)))
    if(any(is.finite(ev)&ev <= 0))return(list(ok=FALSE,detail='Non-positive-definite latent covariance matrix'))
  }
  list(ok=TRUE,detail='Converged; no detected negative variances or non-positive-definite latent covariance')
}

qv_run_mixed_measurement_invariance <- function(dat,gvars,items,model,types) {
  plan <- qv_mixed_type_plan(items,types)
  if(!length(plan$ordered))stop('Mixed route requires categorical indicators.',call.=FALSE)
  if(!requireNamespace('lavaan',quietly=TRUE)||!requireNamespace('semTools',quietly=TRUE))stop('Mixed MI needs lavaan and semTools.',call.=FALSE)
  QV$mi_binary_mode<-length(plan$binary)>0L
  QV$mi_continuous_mode<-length(plan$continuous)>0L
  binary_present <- length(plan$binary)>0L
  target <- get0('.qv_mi_max_level',ifnotfound='strong')
  if(binary_present){
    # With dichotomous indicators, separate threshold and intercept restrictions
    # can be identification-linked; use one joint strong-equivalent comparison.
    stages<-list(
      list(name='MX0 Configural',equal=character(),label='Same factor pattern; mixed item-response parameters free across groups'),
      list(name='MX1 Mixed Strong (Joint)',equal=c('thresholds','loadings','intercepts'),label='Joint thresholds, loadings and intercepts; no separate metric/threshold claims'))
    if(target=='configural')stages<-stages[1L]
    else if(!target %in% c('strong','scalar'))stop('Binary-containing mixed MI supports configural or joint strong only.',call.=FALSE)
  } else {
    # Continuous + ordinal (no dichotomous items): independent categorical
    # threshold and loading restrictions may be tested, subject to Δdf audit.
    stages<-list(
      list(name='MO0 Configural',equal=character(),label='Mixed continuous/ordinal factor pattern'),
      list(name='MO1 Threshold',equal=c('thresholds'),label='Ordinal thresholds equal; continuous intercepts free'),
      list(name='MO2 Metric',equal=c('thresholds','loadings'),label='Ordinal thresholds and all factor loadings equal'),
      list(name='MO3 Scalar',equal=c('thresholds','loadings','intercepts'),label='Thresholds, loadings and continuous intercepts equal'),
      list(name='MO4 Strict',equal=c('thresholds','loadings','intercepts','residuals'),label='Additional residual-variance equality; review identification'))
    max_index<-switch(target,configural=1L,threshold=2L,metric=3L,scalar=4L,strong=4L,strict=5L,NA_integer_)
    if(!is.finite(max_index))stop('Invalid maximum stage for Continuous + Ordinal MI.',call.=FALSE)
    stages<-stages[seq_len(max_index)]
  }
  fit_rows<-list(); comp_rows<-list(); summary_rows<-list(); audit_rows<-list(); syntax_rows<-list(); fits_store<-list(); constraint_rows<-list(); parameters<-list()
  for(gv in gvars){
    d<-qv_mi_model_data(dat,items,gv)
    if(is.null(d)||!nrow(d))next
    groups<-sort(unique(d[[gv]])); groups<-groups[!is.na(groups)&nzchar(groups)]
    n_groups<-length(groups); sizes<-table(d[[gv]])
    audit<-qv_mixed_item_audit(d,gv,plan); audit_rows[[gv]]<-audit
    fail<-audit$Support_Status %in% c('NO VARIATION','BINARY CATEGORY COUNT INVALID','ORDINAL CATEGORY COUNT INVALID')
    # Mismatched support is an explicit review flag, not automatic recoding.
    # semTools/lavaan may still refuse to fit; that error is retained verbatim.
    if(any(fail)){
      summary_rows[[gv]]<-data.frame(Group_Variable=gv,Groups=n_groups,Group_Sizes=paste(names(sizes),sizes,sep='=',collapse='; '),Category_Audit='CANNOT FIT — INVALID GROUPWISE CATEGORY SUPPORT',Parameterization='theta',Identification='Wu.Estabrook.2016 / std.lv',Configural_Status='NOT ESTIMATED',Highest_Supported_Level='NONE',Overall_Decision='NOT ESTABLISHED',Reason=paste0('Invalid groupwise variance/category support: ',paste(unique(audit$Item[fail]),collapse=', ')),stringsAsFactors=FALSE)
      next
    }
    runs<-list(); rows<-list(); contrasts<-list(); ss<-list()
    stop_reason<-''; highest<-'NONE'
    for(i in seq_along(stages)){
      stage<-stages[[i]]
      attempt<-qv_mixed_fit(d,model,gv,plan,stage$equal)
      runs[[stage$name]]<-attempt$fit
      r<-qv_mi_fit_row(attempt$fit,gv,stage$name,stage$label,length(items),n_groups)
      r$Parameterization<-'theta; mixed continuous/categorical'
      r$Identification<-'Wu.Estabrook.2016 / std.lv; ordered subset only'
      adm<-qv_mixed_admissibility(attempt$fit)
      r$Admissible<-adm$ok
      r$Admissibility_Message<-adm$detail
      if(!adm$ok){r$Converged<-FALSE;r$Technical_Message<-paste(trimws(as.character(r$Technical_Message)),adm$detail)}
      rows[[length(rows)+1L]]<-r
      ss[[length(ss)+1L]]<-data.frame(Group_Variable=gv,Model=stage$name,Syntax=paste(attempt$syntax,collapse='\n'),stringsAsFactors=FALSE)
      if(!isTRUE(r$Converged[1])){stop_reason<-paste0(stage$name,': ',as.character(r$Technical_Message[1]));break}
      if(i==1L) highest<-stage$name
      if(i>1L){
        prev<-rows[[i-1L]]; delta_df<-as.numeric(r$df[1]-prev$df[1])
        dcfi<-qv314_delta_cfi(r,prev); drm<-as.numeric(r$RMSEA[1]-prev$RMSEA[1]); dsr<-as.numeric(r$SRMR[1]-prev$SRMR[1])
        dec<-qv_mi_stage_decision(stage$name,dcfi,drm,dsr,delta_df,isTRUE(r$Converged[1]))
        lrt<-qv_mi_lrt(runs[[stages[[i-1L]]$name]],runs[[stage$name]])
        cr<-data.frame(Group_Variable=gv,Comparison=paste(stages[[i-1L]]$name,'→',stage$name),Stage=stage$name,
          Previous_df=prev$df[1],Current_df=r$df[1],Delta_df=delta_df,Actually_Tested=is.finite(delta_df)&&delta_df>0,
          Delta_CFI=round(dcfi,4),Delta_RMSEA=round(drm,4),Delta_SRMR=round(dsr,4),
          Robust_Delta_ChiSquare=round(lrt[1],3),Robust_LRT_Delta_df=lrt[2],Robust_LRT_p=lrt[3],
          Practical_Fit_Decision=dec,Constraint_Audit_Message=if(is.finite(delta_df)&&delta_df>0)'Additional joint restrictions estimable' else 'No independently estimable increase in restrictions',stringsAsFactors=FALSE)
        contrasts[[length(contrasts)+1L]]<-cr
        if(identical(dec,'SUPPORTED')) highest<-stage$name else {stop_reason<-paste0('Strong stage: ',dec);break}
      }
    }
    fit_rows[[gv]]<-do.call(rbind,rows)
    if(length(contrasts)){comp_rows[[gv]]<-do.call(rbind,contrasts);constraint_rows[[gv]]<-comp_rows[[gv]][,c('Group_Variable','Comparison','Previous_df','Current_df','Delta_df','Actually_Tested','Constraint_Audit_Message','Practical_Fit_Decision'),drop=FALSE]}
    syntax_rows[[gv]]<-do.call(rbind,ss)
    fits_store[[gv]]<-runs
    overall<-if(identical(highest,'MX1 Mixed Strong (Joint)'))'MIXED JOINT STRONG — REVIEW' else if(identical(highest,'MO4 Strict'))'MIXED CONTINUOUS/ORDINAL STRICT — REVIEW' else if(identical(highest,'MO3 Scalar'))'MIXED CONTINUOUS/ORDINAL SCALAR — REVIEW' else if(highest %in% c('MX0 Configural','MO0 Configural','MO1 Threshold','MO2 Metric')) 'CONFIGURAL / PARTIAL LEVEL ONLY — REVIEW' else 'CANNOT ANALYSE'
    status<-if(any(audit$Support_Status=='SUPPORT DIFFERENCE — REVIEW'))'CATEGORY SUPPORT REVIEW' else 'CATEGORY SUPPORT AUDITED'
    summary_rows[[gv]]<-data.frame(Group_Variable=gv,Groups=n_groups,Group_Sizes=paste(names(sizes),sizes,sep='=',collapse='; '),Category_Audit=status,Parameterization='theta; mixed continuous/categorical',Identification='Wu.Estabrook.2016 / std.lv',Configural_Status=if(highest!='NONE')'CONVERGED' else 'FAILED',Highest_Supported_Level=highest,Overall_Decision=overall,Reason=if(nzchar(stop_reason))stop_reason else 'Configural → joint strong mixed-indicator constraints; separate levels are not claimed.',stringsAsFactors=FALSE)
  }
  bind<-function(x)if(length(x))do.call(rbind,x)else data.frame()
  QV$mi_fit_sequence<-bind(fit_rows);QV$mi_fit_changes<-bind(comp_rows);QV$mi_summary<-bind(summary_rows)
  QV$mi_category_audit<-bind(audit_rows);QV$mi_constraint_audit<-bind(constraint_rows)
  QV$mi_syntax<-bind(syntax_rows);QV$mi_fits<-fits_store
  QV$mi_separate_group_fit<-data.frame(); QV$mi_localization<-data.frame()
  QV$mi_decision<-if(nrow(QV$mi_summary)&&all(QV$mi_summary$Highest_Supported_Level %in% c('MX1 Mixed Strong (Joint)','MO3 Scalar','MO4 Strict')))'MIXED SCALAR/STRONG-EQUIVALENT — REVIEW' else 'MIXED MEASUREMENT INVARIANCE REVIEW / NOT ESTABLISHED'
  qv_set_module('Measurement invariance','REVIEW',paste0('Type-aware mixed-indicator models estimated for ',length(gvars),' grouping variable(s); review fit and DIF evidence. ',QV$mi_decision),paste(gvars,collapse=', '))
  TRUE
}
