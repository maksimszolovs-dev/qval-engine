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

# Manual-only MI bridge. Fit routines are based on the frozen QVal canonical engine.
qv_run_manual_measurement_invariance <- function(cfg,df,x,vars,base) {
  opt <- cfg$measurement_invariance
  if(is.null(opt)) fail('Measurement invariance setup is missing.')
  gvars <- unique(as.character(unlist(opt$group_variables,use.names=FALSE)))
  if(!length(gvars) || any(!gvars %in% names(df))) fail('Select valid grouping variables.')
  if(any(gvars %in% vars)) fail('Grouping variables cannot be measurement indicators.')
  if(length(vars)<4L) fail('Measurement invariance requires at least four indicators.')
  if(any(!grepl('^[A-Za-z][A-Za-z0-9_.]*$',vars))) fail('Measurement invariance requires lavaan-safe indicator names (letters, digits, underscores or periods; starting with a letter). Rename input columns explicitly.')
  mp <- opt$factor_map
  if(any(vapply(vars,function(v){z<-mp[[v]];is.null(z)||length(z)!=1L||is.na(z[[1]])||!nzchar(as.character(z[[1]]))},logical(1)))) fail('Every MI indicator must be explicitly assigned to a factor.')
  factors <- unique(as.character(unlist(mp,use.names=FALSE)))
  if(!length(factors) || any(!nzchar(factors))) fail('Assign every indicator to a factor.')
  if(any(!vars %in% names(mp))) fail('Every indicator must have a factor assignment.')
  factors <- unique(vapply(vars,function(v)as.character(mp[[v]][[1]]),character(1)))
  if(any(!grepl('^[A-Za-z][A-Za-z0-9_]*$',factors))) fail('Factor names must be safe lavaan identifiers.')
  items_by_factor <- setNames(lapply(factors,function(f)vars[vapply(vars,function(v)identical(as.character(mp[[v]][[1]]),f),logical(1))]),factors)
  if(any(lengths(items_by_factor)<2L)) fail('Each factor requires at least two indicators. Check model identification independently.')
  treatment <- as.character(opt$indicator_treatment %||% 'ordinal')
  if(!treatment %in% c('continuous','ordinal','binary','mixed')) fail('Unknown indicator treatment.')
  declared <- vapply(vars,function(v)as.character(cfg$item_metadata[[v]]$response_type[[1]]),character(1))
  if(treatment=='continuous' && any(declared!='Continuous')) fail('Continuous MI requires indicators declared Continuous. Change metadata explicitly.')
  if(treatment=='binary' && any(declared!='Binary')) fail('Binary MI requires every indicator declared Binary.')
  if(treatment=='ordinal' && any(declared!='Ordinal')) fail('Ordinal MI requires all indicators declared Ordinal; choose Mixed categorical for ordinal + binary.')
  if(treatment=='mixed' && length(unique(declared))<2L) fail('Mixed MI requires at least two distinct response types (Continuous, Ordinal, Binary).')
  # Explicitly validate categorical support before dispatch. Theoretical bounds may
  # contain unused extreme categories, but an observed Binary item must remain
  # dichotomous and an observed Ordinal item must have >=3 ordered levels.
  if(treatment=='mixed') for(v in vars) {
    if(declared[[v]]=='Continuous') next
    observed <- sort(unique(x[is.finite(x[,match(v,vars)]),match(v,vars)]))
    if(declared[[v]]=='Binary' && length(observed)!=2L) fail(paste0('Mixed MI: binary indicator ',v,' must have exactly two observed categories; found ',length(observed),'.'))
    if(declared[[v]]=='Ordinal' && length(observed)<3L) fail(paste0('Mixed MI: ordinal indicator ',v,' must have at least three observed categories; found ',length(observed),'.'))
  }
  allowed <- if(treatment=='continuous') c('configural','metric','scalar','strict') else if(treatment=='mixed' && !any(declared=='Binary')) c('configural','threshold','metric','scalar','strict','strong') else if(treatment %in% c('binary','mixed')) c('configural','strong') else c('configural','threshold','metric','scalar','strict')
  target <- as.character(opt$max_level %||% tail(allowed,1L))
  if(!target %in% allowed) fail('Maximum invariance level is incompatible with indicator treatment.')
  t <- opt$thresholds
  .qv_mi_limits <<- list(cfi=as.numeric(t$cfi %||% 0.010),rmsea=as.numeric(t$rmsea %||% 0.015),srmr_metric=as.numeric(t$srmr_metric %||% 0.030),srmr_other=as.numeric(t$srmr_other %||% 0.010))
  if(any(!is.finite(unlist(.qv_mi_limits))) || any(unlist(.qv_mi_limits)<0) || any(unlist(.qv_mi_limits)>0.5)) fail('Fit-change thresholds must be finite between 0 and 0.5.')
  .qv_mi_indicator_treatment <<- treatment
  .qv_mi_max_level <<- target
  .qv_mi_continue <<- identical(opt$continuation,'continue')
  if(!requireNamespace('semTools',quietly=TRUE)||!requireNamespace('lavaan',quietly=TRUE)) fail('Measurement invariance requires semTools and lavaan.')
  core <- normalizePath(file.path(.qv_manual_adapter_dir,'../canonical/qval-program-v1.14.1/_SYSTEM_DO_NOT_EDIT/R'),mustWork=TRUE)
  source(file.path(core,'01_utils.R'),local=.GlobalEnv)
  source(file.path(core,'02_import.R'),local=.GlobalEnv)
  source(file.path(.qv_manual_adapter_dir,'qval_manual_mi_engine.R'),local=.GlobalEnv)
  source(file.path(.qv_manual_adapter_dir,'qval_mixed_mi_engine.R'),local=.GlobalEnv)
  source(file.path(.qv_manual_adapter_dir,'qval_admissibility_v307.R'),local=.GlobalEnv)
  source(file.path(.qv_manual_adapter_dir,'qval_mi_diagnostics.R'),local=.GlobalEnv)
  source(file.path(core,'30_dif.R'),local=.GlobalEnv)
  source(file.path(.qv_manual_adapter_dir,'qval_mixed_dif_adapter.R'),local=.GlobalEnv)
  qv_reset_state()
  id_col <- as.character(cfg$id_column %||% '')
  if(!nzchar(id_col)) {
    id_col <- '.QVAL_INTERNAL_MI_ROW_ID'
    if(id_col %in% names(df)) fail('The reserved internal MI row identifier conflicts with an input column.')
    ids <- as.character(seq_len(nrow(df)))
    qv_stage('mi.internal_row_ids',list(n=nrow(df),reason='Same-dataset row-aligned grouping variables; no external record linkage required.'))
  } else {
    if(!id_col %in% names(df)) fail('Selected participant ID is not present in the data.')
    ids <- as.character(df[[id_col]])
    if(anyNA(ids) || any(!nzchar(trimws(ids))) || anyDuplicated(ids)) fail('Measurement invariance needs unique nonmissing participant IDs. Alternatively use the no-ID same-dataset mode.')
  }
  m <- do.call(rbind,lapply(vars,function(v){a<-cfg$item_metadata[[v]];data.frame(Item=v,Include='YES',Response_Type=toupper(as.character(a$response_type[[1]])),Min_Value=if(length(a$min_value))as.numeric(a$min_value) else NA_real_,Max_Value=if(length(a$max_value))as.numeric(a$max_value) else NA_real_,Reverse='NO',Eligibility_Variable='',Eligible_Value='',stringsAsFactors=FALSE)}))
  QV$items <- m
  QV$setup <- list(Validation_Scenario='NEW',ID_Variable=id_col)
  QV$setup_table <- data.frame(Setting=c('Validation_Scenario','ID_Variable'),Value=c('NEW',id_col),stringsAsFactors=FALSE)
  scored <- data.frame(ids,check.names=FALSE);names(scored)<-id_col
  for(v in vars) scored[[paste0(v,'__SCORED')]] <- x[,match(v,vars)]
  QV$main_scored <- scored
  QV$final_items <- vars
  QV$final_score_map <- do.call(rbind,lapply(names(items_by_factor),function(f)data.frame(Domain=f,Factor=f,Items=paste(items_by_factor[[f]],collapse=', '),stringsAsFactors=FALSE)))
  QV$final_cfa_model <- list(model=paste(vapply(names(items_by_factor),function(f)paste0(f,' =~ ',paste(items_by_factor[[f]],collapse=' + ')),character(1)),collapse='\n'))
  ge <- data.frame(ID=ids,stringsAsFactors=FALSE)
  blocked <- list(); keep <- character()
  for(v in gvars){
    z <- trimws(as.character(df[[v]]));z[is.na(df[[v]]) | !nzchar(z)] <- NA_character_
    groups <- table(z,useNA='no'); nmin <- if(length(groups))min(groups)else 0L
    why <- if(length(groups)<2L)'At least two observed groups are required.' else if(length(groups)>10L)'More than ten groups are not supported.' else if(nmin<30L)'At least 30 observations in every group are required.' else ''
    if(nzchar(why)) blocked[[length(blocked)+1L]] <- list(group=v,reason=why,group_sizes=as.list(groups)) else keep <- c(keep,v)
    ge[[v]] <- z
  }
  QV$input_v22 <- list(group_equivalence_data=ge,group_equivalence_plan=data.frame(Grouping_Variable=keep,Measurement_Invariance=rep('YES',length(keep)),DIF=rep('YES',length(keep)),stringsAsFactors=FALSE))
  qv_stage('mi.start',list(item_response_types=as.list(setNames(declared,vars)),variables=as.list(gvars),feasible=as.list(keep),indicator_treatment=treatment,max_level=target,continuation=.qv_mi_continue,thresholds=.qv_mi_limits,model_syntax=QV$final_cfa_model$model,group_sizes=lapply(gvars,function(v)as.list(table(ge[[v]],useNA='no')))))
  sparsity_warnings <- character()
  if(treatment != 'continuous')for(gv in keep)for(g in unique(na.omit(ge[[gv]]))) {
    idx <- which(!is.na(ge[[gv]]) & ge[[gv]]==g)
    pair_counts <- integer()
    categorical_idx <- which(declared!='Continuous')
    # Never construct high-cardinality contingency tables for continuous items.
    if(length(idx)>0L && length(categorical_idx)>1L)for(j0 in 1:(length(categorical_idx)-1L))for(k0 in (j0+1L):length(categorical_idx)) {
      j<-categorical_idx[j0];k<-categorical_idx[k0]
      a<-x[idx,j];b<-x[idx,k]; okpair<-is.finite(a)&is.finite(b)
      if(any(okpair)) {
        a_levels<-sort(unique(x[is.finite(x[,j]),j]));b_levels<-sort(unique(x[is.finite(x[,k]),k]))
        tab<-table(factor(a[okpair],levels=a_levels),factor(b[okpair],levels=b_levels))
        pair_counts<-c(pair_counts,as.integer(any(tab==0L)))
      }
    }
    n_sparse<-sum(pair_counts);n_pairs<-length(pair_counts)
    qv_stage('mi.bivariate_sparsity',list(grouping_variable=gv,group=as.character(g),n=length(idx),pairs_with_empty_cells=n_sparse,total_item_pairs=n_pairs))
    if(n_pairs && n_sparse/n_pairs > 0.5) sparsity_warnings<-c(sparsity_warnings,paste0(gv,' / ',g,': ',n_sparse,' of ',n_pairs,' categorical item-pair contingency tables contain empty cells. Ordinal WLSMV may be numerically unstable; this is a diagnostic warning, not a proof of the cause of nonconvergence.'))
  }

  qv_stage('mi.fit_start',list(variables=as.list(keep)))
  ok <- if(length(keep)) tryCatch(if(treatment=='mixed') qv_run_mixed_measurement_invariance(qv_group_equivalence_join(QV$main_scored),keep,vars,QV$final_cfa_model$model,setNames(toupper(declared),vars)) else qv_run_measurement_invariance(),error=function(e){qv_warn(conditionMessage(e));FALSE}) else FALSE
  # DIF is independent item-level evidence: run even if MI did not converge.
  # Canonical DIF routing uses linear regression for Continuous and ordinal
  # logistic regression for Ordinal/Binary items, with one purification pass.
  dif_ok <- FALSE
  if(length(keep)) {
    if(treatment=='mixed') qv_install_mixed_dif_category_audit(setNames(toupper(declared),vars))
    qv_stage('mi.dif_start',list(variables=as.list(keep)))
    dif_ok <- tryCatch(isTRUE(qv_run_dif()),error=function(e){qv_warn(paste0('DIF estimation failed: ',conditionMessage(e)));FALSE})
    if(treatment=='mixed') qv_label_mixed_dif_results(setNames(toupper(declared),vars))
  }
  record <- function(z){if(is.null(z)||!is.data.frame(z)||!nrow(z))return(list());jsonlite::fromJSON(jsonlite::toJSON(z,dataframe='rows',na='null',auto_unbox=TRUE,digits=15),simplifyVector=FALSE)}
  # Group-specific parameter estimates are only reported for identified, converged fits.
  params <- list()
  if(!is.null(QV$mi_fits))for(gv in names(QV$mi_fits))for(stage in names(QV$mi_fits[[gv]])){
    obj <- QV$mi_fits[[gv]][[stage]]
    fit <- if(inherits(obj,'lavaan'))obj else if(is.list(obj)&&inherits(obj$fit,'lavaan'))obj$fit else NULL
    if(is.null(fit)||!isTRUE(tryCatch(lavaan::lavInspect(fit,'converged'),error=function(e)FALSE)))next
    pe <- tryCatch(lavaan::parameterEstimates(fit,standardized=TRUE),error=function(e)NULL)
    if(is.null(pe))next
    pe <- pe[pe$op %in% c('=~','|','~1','~~') & (pe$op!='~~'|pe$lhs==pe$rhs), ,drop=FALSE]
    if(nrow(pe)){
      actual_groups <- tryCatch(as.character(lavaan::lavInspect(fit,'group.label')),error=function(e)character())
      pe$Group_Label <- if(length(actual_groups)) actual_groups[pmin(pmax(pe$group,1L),length(actual_groups))] else as.character(pe$group)
      pe$Group_Variable <- gv;pe$Model <- stage
      params <- c(params,record(pe))
    }
  }
  if(is.data.frame(QV$mi_fit_sequence)&&nrow(QV$mi_fit_sequence))for(i in seq_len(nrow(QV$mi_fit_sequence))){
    r<-QV$mi_fit_sequence[i,,drop=FALSE]
    qv_stage('mi.model_result',list(grouping_variable=as.character(r$Group_Variable[1]),model=as.character(r$Model[1]),converged=isTRUE(r$Converged[1]),technical_message=as.character(r$Technical_Message[1]),chi_square=as.numeric(r$Chi_Square[1]),df=as.numeric(r$df[1])))
  }
  if(is.data.frame(QV$mi_category_audit)&&nrow(QV$mi_category_audit)&&all(c('Support_Status','Item') %in% names(QV$mi_category_audit))) {
    bad_audit<-QV$mi_category_audit[QV$mi_category_audit$Support_Status!='COMMON SUPPORT' & !is.na(QV$mi_category_audit$Support_Status),,drop=FALSE]
    qv_stage('mi.category_review',list(flagged_rows=nrow(bad_audit),flagged_items=as.list(unique(as.character(bad_audit$Item)))))
  }
  # dev.289: the research user must review inadmissibility even when an
  # optimizer reports convergence. Do not upgrade it to automatic support.
  qv_diag <- qv_mi_collect_diagnostics(QV$mi_fits)
  if(nrow(qv_diag) && any(!qv_diag$Admissible)) qv_stage('mi.admissibility_review',list(models=as.list(paste(qv_diag$Group_Variable[!qv_diag$Admissible],qv_diag$Model[!qv_diag$Admissible],sep=' / '))))
  base$measurement_invariance <- list(fit_diagnostics=record(qv_mi_collect_diagnostics(QV$mi_fits)),syntax=record(QV$mi_syntax),constraint_audit=record(QV$mi_constraint_audit),summary=record(QV$mi_summary),global_fit=record(QV$mi_fit_sequence),comparisons=record(QV$mi_fit_changes),category_audit=record(QV$mi_category_audit),messages=record(QV$issues),parameters=params,blocked=blocked,model_syntax=QV$final_cfa_model$model,options=list(mixed_candidate_unvalidated=(treatment=='mixed'),max_level=target,continuation=as.character(opt$continuation),thresholds=.qv_mi_limits,indicator_treatment=treatment,estimator=if(treatment=='continuous')'MLR' else 'WLSMV',group_variables=as.list(gvars)),completed=isTRUE(ok))
  base$dif <- list(completed=isTRUE(dif_ok),summary=record(QV$dif_summary),final_results=record(QV$dif_final),anchor_exclusions=record(QV$dif_anchor_exclusions),category_audit=record(QV$dif_category_audit),decision=as.character(QV$dif_decision %||% 'NOT ESTABLISHED'),fdr_method='Benjamini-Hochberg',delta_r2_review=0.01,delta_r2_material=0.02,anchor_purification_passes=1)
  if(!isTRUE(dif_ok)) base$status <- 'REVIEW_REQUIRED'
  status_rows <- base$measurement_invariance$summary
  if(treatment=='mixed' || (nrow(qv_diag)&&any(!qv_diag$Admissible)))base$status <- 'REVIEW_REQUIRED'
  if(!isTRUE(ok)||length(blocked)||any(vapply(status_rows,function(z){d<-as.character(z$Overall_Decision %||% '');grepl('CANNOT|REVIEW|NOT ESTABLISHED|NOT TESTED',d)},logical(1))))base$status <- 'REVIEW_REQUIRED'
  base$measurement_invariance$warnings <- as.list(c(sparsity_warnings,if(!isTRUE(ok)) 'One or more invariance models could not be estimated. Review the technical message and full diagnostic log.' else character()))
  qv_stage('mi.complete',list(global_fit_rows=length(base$measurement_invariance$global_fit),comparison_rows=length(base$measurement_invariance$comparisons),parameter_rows=length(params)))
  base
}
