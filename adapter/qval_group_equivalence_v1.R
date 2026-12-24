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

args <- commandArgs(trailingOnly=TRUE)
get_arg <- function(prefix, default=NULL){ hit <- args[startsWith(args,prefix)]; if(!length(hit)) return(default); sub(prefix,"",hit[[1]],fixed=TRUE) }
request_path <- get_arg("--request=")
result_path <- get_arg("--result=")
if (is.null(request_path) || is.null(result_path)) stop("--request and --result are required", call.=FALSE)
if (!requireNamespace("jsonlite", quietly=TRUE)) stop("jsonlite is required", call.=FALSE)
req <- jsonlite::fromJSON(request_path, simplifyVector=FALSE)
`%||%` <- function(x,y) if(is.null(x)||length(x)==0) y else x
scalar <- function(x,d=""){ if(is.null(x)||!length(x)) return(d); as.character(x[[1]]) }
num <- function(x,d=NA_real_){ z<-suppressWarnings(as.numeric(x)); if(!length(z)||!is.finite(z[1])) d else z[1] }
read_source <- function(path){
  ext <- tolower(tools::file_ext(path))
  if(ext=="csv") return(utils::read.csv(path,check.names=FALSE,stringsAsFactors=FALSE))
  if(ext %in% c("xlsx","xls")){
    if(!requireNamespace("readxl",quietly=TRUE)) stop("readxl is required for Excel input",call.=FALSE)
    sheets <- readxl::excel_sheets(path)
    if(!length(sheets)) stop("The Excel file contains no worksheets.",call.=FALSE)
    sheet_scores <- vapply(seq_along(sheets),function(i){
      probe <- tryCatch(readxl::read_excel(path,sheet=sheets[[i]],n_max=50,.name_repair="minimal"),error=function(e)NULL)
      if(is.null(probe)) -Inf else ncol(probe)*1000+nrow(probe)
    },numeric(1))
    pick <- which.max(sheet_scores)
    return(as.data.frame(readxl::read_excel(path,sheet=sheets[[pick]],.name_repair="minimal"),check.names=FALSE,stringsAsFactors=FALSE))
  }
  stop("Measurement invariance & item fairness supports CSV/XLSX/XLS source files.",call.=FALSE)
}
script_arg <- commandArgs(trailingOnly=FALSE)
file_arg <- grep("^--file=", script_arg, value=TRUE)
script_path <- if(length(file_arg)) sub("^--file=","",file_arg[[1]]) else ""
adapter_dir <- normalizePath(dirname(script_path), winslash="/", mustWork=TRUE)
canonical_r <- normalizePath(file.path(adapter_dir,"../canonical/qval-program-v1.14.1/_SYSTEM_DO_NOT_EDIT/R"),winslash="/",mustWork=TRUE)
for(pkg in c("lavaan","semTools","ordinal")) if(!requireNamespace(pkg,quietly=TRUE)) stop(paste(pkg,"is required"),call.=FALSE)
source(file.path(canonical_r,"01_utils.R"),local=.GlobalEnv)
source(file.path(canonical_r,"02_import.R"),local=.GlobalEnv)
source(file.path(canonical_r,"28_measurement_invariance.R"),local=.GlobalEnv)
source(file.path(adapter_dir,"qval_mixed_mi_engine.R"),local=.GlobalEnv)
source(file.path(adapter_dir,"qval_admissibility_v307.R"),local=.GlobalEnv)
source(file.path(adapter_dir,"qval_mi_diagnostics.R"),local=.GlobalEnv)
source(file.path(adapter_dir,"qval_mixed_dif_adapter.R"),local=.GlobalEnv)
source(file.path(canonical_r,"30_dif.R"),local=.GlobalEnv)
source(file.path(adapter_dir,"qval_mi_safety_contract.R"),local=.GlobalEnv)
qv_reset_state()

source_file <- scalar(req$source_file)
id_col <- scalar(req$id_column)
if(!nzchar(source_file)||!file.exists(source_file)) stop("Source dataset was not found.",call.=FALSE)
df <- read_source(source_file)
if(!id_col %in% names(df)) stop("Selected participant ID column was not found.",call.=FALSE)

item_defs <- req$items %||% list()
structure <- req$structure %||% list()
group_vars <- unique(as.character(unlist(req$group_variables %||% list(),use.names=FALSE)))
group_vars <- group_vars[nzchar(group_vars)]
if(!length(item_defs) || !length(structure)) stop("Frozen structural basis was not supplied.",call.=FALSE)
if(!length(group_vars)) stop("No grouping variable was selected.",call.=FALSE)
missing_groups <- setdiff(group_vars,names(df)); if(length(missing_groups)) stop(paste0("Grouping variable(s) not found: ",paste(missing_groups,collapse=", ")),call.=FALSE)

# Frozen final item set / factor map.
structure_rows <- lapply(structure,function(z){
  factor <- scalar(z$factor); its <- as.character(unlist(z$items %||% list(),use.names=FALSE));
  list(factor=factor,items=unique(its[nzchar(its)]))
})
structure_rows <- structure_rows[vapply(structure_rows,function(z)nzchar(z$factor)&&length(z$items)>0,logical(1))]
final_items <- unique(unlist(lapply(structure_rows,`[[`,"items"),use.names=FALSE))
if(length(final_items)<4) stop("The frozen structural basis has fewer than four items.",call.=FALSE)
miss_items <- setdiff(final_items,names(df)); if(length(miss_items)) stop(paste0("Frozen structure refers to missing item columns: ",paste(miss_items,collapse=", ")),call.=FALSE)

# Minimal canonical metadata required by MI/DIF.
meta_map <- setNames(item_defs,vapply(item_defs,function(z)scalar(z$name),character(1)))
meta <- do.call(rbind,lapply(final_items,function(it){
  z <- meta_map[[it]]; if(is.null(z)) z <- list(name=it,response_type="Ordinal",min_value=NA,max_value=NA,reverse=FALSE)
  data.frame(Item=it,Include="YES",Response_Type=if(toupper(scalar(z$response_type,"Ordinal"))=="BINOMIAL") "BINARY" else toupper(scalar(z$response_type,"Ordinal")),Min_Value=num(z$min_value),Max_Value=num(z$max_value),
             Reverse=if(isTRUE(z$reverse))"YES" else "NO",Eligibility_Variable="",Eligible_Value="",stringsAsFactors=FALSE,check.names=FALSE)
}))
QV$items <- meta
QV$setup <- list(Validation_Scenario="NEW",ID_Variable=id_col)
QV$setup_table <- data.frame(Setting=c("Validation_Scenario","ID_Variable"),Value=c("NEW",id_col),stringsAsFactors=FALSE)

# Build scored item data deterministically from frozen metadata.
scored <- data.frame(df[[id_col]],stringsAsFactors=FALSE,check.names=FALSE); names(scored)[1] <- id_col
for(it in final_items){
  original <- trimws(as.character(df[[it]]))
  declared_codes <- unlist(meta_map[[it]]$missing_codes %||% list(),use.names=FALSE)
  declared_codes <- trimws(as.character(declared_codes))
  declared_codes <- declared_codes[!is.na(declared_codes) & nzchar(declared_codes)]
  # Mask declared missing sentinels on the original data BEFORE numeric parsing/reversal.
  # Numeric equivalence catches Excel codes such as 99 versus 99.0 without touching other responses.
  absent <- is.na(original) | !nzchar(original)
  for(code in declared_codes) {
    absent <- absent | (!is.na(original) & original == code)
    numeric_code <- suppressWarnings(as.numeric(code))
    if(is.finite(numeric_code)) absent <- absent | (!is.na(original) & is.finite(suppressWarnings(as.numeric(original))) & suppressWarnings(as.numeric(original)) == numeric_code)
  }
  raw <- suppressWarnings(as.numeric(original))
  raw[absent] <- NA_real_
  m <- meta[meta$Item==it,,drop=FALSE]
  if(nrow(m) && toupper(m$Reverse[1])=="YES" && is.finite(m$Min_Value[1]) && is.finite(m$Max_Value[1])) raw <- m$Min_Value[1] + m$Max_Value[1] - raw
  scored[[paste0(it,"__SCORED")]] <- raw
}
QV$main_scored <- scored
QV$final_items <- final_items
QV$final_score_map <- do.call(rbind,lapply(structure_rows,function(z)data.frame(Domain=z$factor,Factor=z$factor,Items=paste(z$items,collapse=", "),stringsAsFactors=FALSE)))
# Recreate the frozen model using the same lavaan syntax convention as the canonical CFA engine.
# Do not add Desktop-specific quoting/backticks: semTools::measEq.syntax() must receive the
# same factor/item identifiers that were actually confirmed by CFA.
model_lines <- vapply(structure_rows,function(z)paste0(z$factor," =~ ",paste(z$items,collapse=" + ")),character(1))
QV$final_cfa_model <- list(model=paste(model_lines,collapse="\n"))

# Full, frozen post-hoc model transfer: use the EXACT recorded model syntax,
# including researcher-confirmed cross-loadings/residual covariances. Never
# reconstruct it from a one-factor-per-item display map. Only whitelisted
# measurement parameters are permitted; a failed contract blocks estimation.
model_transfer_blocked <- FALSE
model_transfer_reason <- ''
model_transfer_verified <- FALSE
model_transfer_policy <- 'Original factor/item structure reconstructed (not a full syntax equivalence audit)'
if (identical(scalar(req$structural_basis,'ORIGINAL_CFA'),'POSTHOC_REVISED')) {
  original_syntax <- scalar(req$frozen_model_syntax)
  validation <- tryCatch({
    if(!nzchar(trimws(original_syntax))) stop('Revised CFA model_syntax was not preserved in the request.')
    parsed <- lavaan::lavaanify(original_syntax,auto=FALSE)
    explicit <- parsed[parsed$op %in% c('=~','~~','~1','|'),,drop=FALSE]
    if(!nrow(explicit) || !any(explicit$op=='=~')) stop('No measurement model was found in the frozen syntax.')
    unsupported <- parsed[!parsed$op %in% c('=~','~~','~1','|'),,drop=FALSE]
    if(nrow(unsupported)) stop(paste('Unsupported structural parameters in revised MI transfer:',paste(unique(unsupported$op),collapse=', ')))
    factors <- vapply(structure_rows,`[[`,character(1),'factor')
    loadings <- explicit[explicit$op=='=~',,drop=FALSE]
    if(!setequal(unique(as.character(loadings$lhs)),factors)) stop('Frozen model factor names differ from confirmed revised CFA factor map.')
    if(!setequal(unique(as.character(loadings$rhs)),final_items)) stop('Frozen model indicators differ from confirmed revised CFA item set.')
    # All primary factor assignments must occur in the frozen syntax. Extra
    # cross-loadings are retained rather than stripped.
    for(z in structure_rows) if(!all(z$items %in% as.character(loadings$rhs[loadings$lhs==z$factor])))
      stop(paste('Primary revised CFA loadings missing for factor',z$factor))
    cov <- explicit[explicit$op=='~~',,drop=FALSE]
    permitted <- c(factors,final_items)
    if(nrow(cov) && (!all(cov$lhs %in% permitted) || !all(cov$rhs %in% permitted)))
      stop('Frozen model contains covariance terms outside the final factor/indicator set.')
    ints <- explicit[explicit$op %in% c('~1','|'),,drop=FALSE]
    if(nrow(ints) && !all(ints$lhs %in% permitted)) stop('Frozen model contains intercepts/thresholds for unknown variables.')
    TRUE
  },error=function(e){model_transfer_reason <<- conditionMessage(e);FALSE})
  if(isTRUE(validation)) {
    QV$final_cfa_model$model <- original_syntax
    model_transfer_verified <- TRUE
    model_transfer_policy <- 'Exact frozen revised CFA lavaan syntax transferred, including cross-loadings and residual covariances; check model-specific identification and fit diagnostics.'
  } else {
    model_transfer_blocked <- TRUE
    model_transfer_reason <- paste('The complete revised CFA structure cannot be transferred:',model_transfer_reason)
  }
}

# Determine per-item measurement types, without silently mapping a mixed design
# to the ordinal-only sequence.
response_types <- toupper(trimws(as.character(meta$Response_Type)))
response_types[response_types == "BINOMIAL"] <- "BINARY"
unknown_types <- setdiff(unique(response_types),c("CONTINUOUS","ORDINAL","BINARY"))
if(length(unknown_types)) stop(paste0("Unsupported declared MI response type(s): ",paste(unknown_types,collapse=", ")),call.=FALSE)
all_continuous <- all(response_types=="CONTINUOUS")
all_ordinal <- all(response_types=="ORDINAL")
all_binary <- all(response_types=="BINARY")
# Existing Guided engine supports only homogeneous continuous, ordinal, binary.
# Mixed data must await the validated common mixed engine (dev.288).
mixed_type_blocked <- FALSE
mixed_type_present <- !(all_continuous || all_ordinal || all_binary)
mixed_type_reason <- paste0("The selected items combine response types: ",paste(sort(unique(response_types)),collapse=" + "),". Mixed indicators use their type-aware constraints; the ordinal-only invariance ladder is not interchangeable.")

# Generic group-equivalence sheets in canonical state.
ge_data <- data.frame(ID=df[[id_col]],stringsAsFactors=FALSE,check.names=FALSE)
for(gv in group_vars) ge_data[[gv]] <- df[[gv]]
plan <- data.frame(Grouping_Variable=group_vars,Measurement_Invariance="YES",DIF="YES",stringsAsFactors=FALSE,check.names=FALSE)
QV$input_v22 <- list(group_equivalence_data=ge_data,group_equivalence_plan=plan)

# Feasibility: per selected grouping variable. n<30 blocks that variable entirely;
# 30-49 strong caution; 50-99 caution; 100+ no size caution. 6-10 groups are allowed with caution; >10 blocked.
feas <- list(); keep_vars <- character(); blocked_vars <- character()
for(gv in group_vars){
  z <- trimws(as.character(df[[gv]])); z <- z[!is.na(z)&nzchar(z)]; tab <- table(z); k <- length(tab); min_n <- if(length(tab)) min(tab) else 0
  status <- "ELIGIBLE"; caution <- ""
  if(k<2){ status <- "BLOCKED"; caution <- "Fewer than two observed groups." }
  else if(k>10){ status <- "BLOCKED"; caution <- "More than 10 observed groups; Guided v1 does not estimate this design." }
  else if(min_n<30){ status <- "BLOCKED"; caution <- "At least one group has fewer than 30 participants." }
  else if(min_n<50){ status <- "STRONG CAUTION"; caution <- "At least one group has 30-49 participants; multi-group estimates may be unstable." }
  else if(min_n<100){ status <- "CAUTION"; caution <- "At least one group has 50-99 participants; interpret complex multi-group models cautiously." }
  if(k>5 && status!="BLOCKED") caution <- paste(c(caution,"Six or more groups increase model complexity; no pairwise MI is run in v1."),collapse=" ")
  feas[[length(feas)+1]] <- data.frame(Grouping_Variable=gv,Groups=k,Group_Sizes=paste(names(tab),as.integer(tab),sep="=",collapse="; "),Minimum_Group_n=min_n,Feasibility=status,Message=trimws(caution),stringsAsFactors=FALSE)
  if(status=="BLOCKED") blocked_vars <- c(blocked_vars,gv) else keep_vars <- c(keep_vars,gv)
}
feas_df <- do.call(rbind,feas)

# Filter plan to feasible grouping variables; blocked vars are reported but not estimated.
QV$input_v22$group_equivalence_plan <- plan[plan$Grouping_Variable %in% keep_vars,,drop=FALSE]
mi_ok <- FALSE; dif_ok <- FALSE
if(length(keep_vars)){
  if (model_transfer_blocked || mixed_type_blocked) {
    msg <- if(model_transfer_blocked) model_transfer_reason else mixed_type_reason
    qv_log("CANNOT ANALYSE","Measurement invariance","Unsupported/unverified model",msg,"Keep the current structure unchanged; review the validation requirements.")
  } else {
    mi_ok <- tryCatch(if(mixed_type_present) {
      source(file.path(adapter_dir,"qval_manual_mi_engine.R"),local=.GlobalEnv)
      .qv_mi_limits <<- list(cfi=0.010,rmsea=0.015,srmr_metric=0.030,srmr_other=0.010)
      .qv_mi_max_level <<- 'strong'
      qv_run_mixed_measurement_invariance(qv_group_equivalence_join(QV$main_scored),keep_vars,final_items,QV$final_cfa_model$model,setNames(response_types,final_items))
    } else qv_run_measurement_invariance(),error=function(e){ qv_log("CANNOT ANALYSE","Measurement invariance","Technical error",conditionMessage(e),"Review the technical diagnostic."); FALSE })
  }
  # DIF is a separate evidence layer; it does NOT repair missing MI evidence.
  # Mixed DIF uses the canonical per-item continuous/ordinal regression routing,
  # but category-support auditing is restricted to genuinely categorical items.
  if(mixed_type_present)qv_install_mixed_dif_category_audit(setNames(response_types,final_items))
  dif_ok <- tryCatch(qv_run_dif(),error=function(e){ qv_log("CANNOT ANALYSE","DIF","Technical error",conditionMessage(e),"Review the technical diagnostic."); FALSE })
  if(mixed_type_present)qv_label_mixed_dif_results(setNames(response_types,final_items))
}

mi_summary <- if(!is.null(QV$mi_summary)&&is.data.frame(QV$mi_summary)) QV$mi_summary else data.frame()
dif_summary <- if(!is.null(QV$dif_summary)&&is.data.frame(QV$dif_summary)) QV$dif_summary else data.frame()
# dev.289: fitted but numerically inadmissible models must not yield a
# positive comparability verdict. This check is independent of fit heuristics.
mi_fit_diag <- qv_mi_collect_diagnostics(QV$mi_fits)
mi_admissibility_blocked <- character()
if(nrow(mi_fit_diag) && is.data.frame(mi_summary) && nrow(mi_summary)) for(ii in seq_len(nrow(mi_summary))){
  gv <- as.character(mi_summary$Group_Variable[ii]);level<-as.character(mi_summary$Highest_Supported_Level[ii])
  if(is.na(level)||identical(level,'NONE'))next
  check <- mi_fit_diag[mi_fit_diag$Group_Variable==gv & mi_fit_diag$Model==level,,drop=FALSE]
  if(nrow(check)!=1L || !isTRUE(check$Admissible[1])){
    mi_admissibility_blocked<-unique(c(mi_admissibility_blocked,gv))
    mi_summary$Overall_Decision[ii]<-'NOT ESTABLISHED — ADMISSIBILITY REVIEW'
    detail<-if(nrow(check))as.character(check$Warning[1]) else 'Highest reported model has no auditable fit object'
    mi_summary$Reason[ii]<-paste(as.character(mi_summary$Reason[ii]),paste0('Admissibility gate: ',detail),sep='; ')
  }
}

if ((model_transfer_blocked || mixed_type_blocked) && length(keep_vars) && !nrow(mi_summary)) {
  reason <- if(model_transfer_blocked) model_transfer_reason else mixed_type_reason
  mi_summary <- do.call(rbind,lapply(keep_vars,function(gv){
    fr <- feas_df[feas_df$Grouping_Variable==gv,,drop=FALSE]
    data.frame(Group_Variable=gv,Groups=fr$Groups,Group_Sizes=fr$Group_Sizes,Category_Audit="NOT TESTED",Parameterization="—",Identification="—",Configural_Status="NOT ESTIMATED",Highest_Supported_Level="NONE",Overall_Decision="NOT ESTABLISHED",Reason=reason,stringsAsFactors=FALSE)
  }))
}
# Add blocked rows to summaries.
if(length(blocked_vars)){
  for(gv in blocked_vars){
    fr <- feas_df[feas_df$Grouping_Variable==gv,,drop=FALSE]
    mi_summary <- rbind(mi_summary,data.frame(Group_Variable=gv,Groups=fr$Groups,Group_Sizes=fr$Group_Sizes,Category_Audit="NOT TESTED",Parameterization="—",Identification="—",Configural_Status="NOT TESTED",Highest_Supported_Level="NONE",Overall_Decision="NOT ESTABLISHED",Reason=fr$Message,stringsAsFactors=FALSE))
    dif_summary <- rbind(dif_summary,data.frame(Group_Variable=gv,N_Groups=fr$Groups,Final_Items_Tested=0,Material_DIF_Items="Not tested",Local_Review_Items="Not tested",Category_Support_Limited_Items="Not tested",Cannot_Test_Items="All items",Anchor_Purification="Not run",Overall_Decision="NOT ESTABLISHED",stringsAsFactors=FALSE))
  }
}

# Unified comparability decision.
overall <- list()
for(gv in group_vars){
  mi <- mi_summary[mi_summary$Group_Variable==gv,,drop=FALSE]
  di <- dif_summary[dif_summary$Group_Variable==gv,,drop=FALSE]
  highest <- if(nrow(mi)) as.character(mi$Highest_Supported_Level[1]) else "NONE"
  mi_dec <- if(nrow(mi)) as.character(mi$Overall_Decision[1]) else "NOT ESTABLISHED"
  dif_dec <- if(nrow(di)) as.character(di$Overall_Decision[1]) else "NOT ESTABLISHED"
  dif_state <- qv_dif_evidence_status(di,completed=isTRUE(dif_ok),expected_items=length(final_items))
  blocked <- gv %in% blocked_vars || gv %in% mi_admissibility_blocked || model_transfer_blocked || mixed_type_blocked || mixed_type_present ||
             grepl("CANNOT|NOT ESTABLISHED",toupper(mi_dec)) || identical(highest,"NONE")
  status <- qv_mi_overall_status(highest,mi_complete=isTRUE(mi_ok),dif_status=dif_state,blocked=blocked)
  interpretation <- switch(status,
    "COMPARABLE"="Scalar/strong-equivalent measurement invariance was supported and no material DIF was detected.",
    "COMPARABLE WITH ITEM-LEVEL CAUTION"="Scalar/strong-equivalent measurement invariance was supported, but one or more items showed material DIF requiring substantive review.",
    "LIMITED COMPARABILITY"="Only configural/metric-level comparability was established; direct group mean interpretation is limited.",
    "NOT ESTABLISHED"="Measurement comparability could not be established for this grouping variable, or required item-level evidence was incomplete.")
  overall[[length(overall)+1]] <- data.frame(Grouping_Variable=gv,Highest_Invariance_Level=highest,Measurement_Invariance_Decision=mi_dec,DIF_Decision=dif_dec,DIF_Evidence_Status=dif_state,Overall_Status=status,Interpretation=interpretation,stringsAsFactors=FALSE)
}
overall_df <- do.call(rbind,overall)

safe_records <- function(x){ if(is.null(x)||!is.data.frame(x)||!nrow(x)) return(list()); jsonlite::fromJSON(jsonlite::toJSON(x,na="null",dataframe="rows",auto_unbox=TRUE),simplifyVector=FALSE) }
res <- list(
  schema_version="0.1.0",status=if(!length(keep_vars))"CANNOT_ANALYSE" else if(any(overall_df$Overall_Status %in% c("NOT ESTABLISHED","LIMITED COMPARABILITY","COMPARABLE WITH ITEM-LEVEL CAUTION")))"REVIEW_REQUIRED" else "SUPPORTED",
  module="GROUP_EQUIVALENCE",module_label="Measurement invariance & item fairness",structural_basis=scalar(req$structural_basis,"ORIGINAL_CFA"),
  structural_basis_label=scalar(req$structural_basis_label,if(scalar(req$structural_basis,"ORIGINAL_CFA")=="POSTHOC_REVISED") "Post-hoc Revised CFA" else "Original independent CFA"),
  analysis_sample_n=nrow(df), final_items_n=length(final_items), factors_n=length(structure_rows),
  structure_snapshot=lapply(structure_rows,function(z)list(factor=z$factor,items=as.list(z$items))),
  model_syntax=QV$final_cfa_model$model,model_transfer_verified=isTRUE(model_transfer_verified),
  model_transfer_policy=model_transfer_policy,
  response_types=as.list(setNames(response_types,final_items)),mixed_mi_implemented=TRUE,mixed_mi_numerically_validated=FALSE,
  group_variables=as.list(group_vars), feasibility=safe_records(feas_df), overall=safe_records(overall_df),
  measurement_invariance=list(mixed_candidate_unvalidated=mixed_type_present,parameters=safe_records(qv_mi_collect_parameters(QV$mi_fits)),fit_diagnostics=safe_records(qv_mi_collect_diagnostics(QV$mi_fits)),syntax=safe_records(QV$mi_syntax),constraint_audit=safe_records(QV$mi_constraint_audit),completed=isTRUE(mi_ok),summary=safe_records(mi_summary),fit_sequence=safe_records(QV$mi_fit_sequence),fit_changes=safe_records(QV$mi_fit_changes),category_audit=safe_records(QV$mi_category_audit),separate_group_fit=safe_records(QV$mi_separate_group_fit),decision=if(is.null(QV$mi_decision))"" else as.character(QV$mi_decision)),
  dif=list(completed=isTRUE(dif_ok),summary=safe_records(dif_summary),final_results=safe_records(QV$dif_final),anchor_exclusions=safe_records(QV$dif_anchor_exclusions),category_audit=safe_records(QV$dif_category_audit),decision=if(is.null(QV$dif_decision))"" else as.character(QV$dif_decision),fdr_method="Benjamini-Hochberg",delta_r2_review=0.01,delta_r2_material=0.02,anchor_purification_passes=1),
  safeguards=list(min_group_block=30,min_group_strong_caution=50,min_group_caution=100,max_groups_block=10,group_count_caution_above=5,partial_invariance_automated=FALSE,pairwise_measurement_invariance=FALSE,automatic_category_collapse=FALSE,automatic_item_deletion=FALSE)
)
jsonlite::write_json(res,result_path,auto_unbox=TRUE,pretty=TRUE,na="null",digits=15)
