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

# ==============================================================================
# QuestionnaireValidator v1.14.0 - structural diagnostic review reporting
# ==============================================================================

qv_adaptation_diagnostic_text <- function() {
  s <- QV$adaptation_diagnostic_summary
  getv <- function(m,d="NA") { z<-s$Value[s$Metric==m]; if(length(z)) as.character(z[1]) else d }
  item_note <- if(!is.null(QV$adaptation_diagnostic_items) && nrow(QV$adaptation_diagnostic_items)) {
    paste0(" Localized review involved: ", paste(QV$adaptation_diagnostic_items$Item,collapse=", "), ".")
  } else " No item-level structural localization signal met the diagnostic reporting rules."
  paste0(
    "ADAPTATION STRUCTURAL DIAGNOSTIC REVIEW — AUTOMATIC RESULTS DRAFT\n",
    "================================================================\n\n",
    "The prespecified original CFA was evaluated first. QVal then created diagnostic candidate tables without changing the model, deleting items, freeing residual covariances, reassigning items, or changing scoring. Original-model fit was CFI=",getv("CFI"),", TLI=",getv("TLI"),", RMSEA=",getv("RMSEA"),", SRMR=",getv("SRMR"),".\n\n",
    "Student-facing diagnostic counts: residual covariance candidates = ",getv("Residual covariance candidates"),"; cross-loading candidates = ",getv("Cross-loading candidates"),"; reassignment candidates = ",getv("Reassignment candidates"),"; diagnostic ESEM status = ",getv("Diagnostic ESEM status"),".",item_note,"\n\n",
    "How to use the tables: a residual covariance candidate indicates possible local dependence between two items; a cross-loading candidate indicates that an item may still belong to its prespecified factor while also reflecting a second factor; a reassignment candidate indicates that a diagnostic alternative loading is clearly stronger than the prespecified target loading. These are review prompts, not automatic model changes.\n\n",
    "Redevelopment decision: ",qv_value(QV$adaptation_redevelopment_decision),". ",qv_value(QV$adaptation_diagnostic_reason),"\n\n",
    "Teaching note: automatic detection answers where to look; the researcher still decides what, if anything, should change after reviewing item content, theory and the convergence of diagnostic evidence."
  )
}

qv_write_adaptation_diagnostic_report <- function(input_file) {
  outdir <- qv_output_dir(input_file); if(!dir.exists(outdir)) dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  xlsx <- file.path(outdir,"07B_Original_CFA_Diagnostic_Review.xlsx")
  txt <- file.path(outdir,"07B_CFA_Diagnostic_Draft.txt")
  wb <- openxlsx::createWorkbook(creator="QuestionnaireValidator",title="Original CFA diagnostic review")
  qv_add_styled_sheet(wb,"00_Summary",QV$adaptation_diagnostic_summary,"#A65F00")
  if(!is.null(QV$adaptation_structural_issues_summary) && is.data.frame(QV$adaptation_structural_issues_summary)) qv_add_styled_sheet(wb,"01_Structural_Issues",QV$adaptation_structural_issues_summary,"#9E480E")
  rc <- QV$adaptation_residual_candidates
  if(!is.null(rc)&&is.data.frame(rc)&&nrow(rc)&&"Diagnostic_Pattern"%in%names(rc)) rc <- rc[rc$Diagnostic_Pattern%in%c("LOCAL DEPENDENCE CANDIDATE","CROSS-FACTOR RESIDUAL TENSION"),,drop=FALSE]
  if(is.null(rc)||!is.data.frame(rc)||!nrow(rc)) rc <- qv_master_blank_table_ms(c("Item_1","Item_2","Factor_1","Factor_2","MI","Standardized_EPC","Standardized_Residual_r","Diagnostic_Pattern"),3L) else rc <- head(rc,7L)
  qv_add_styled_sheet(wb,"02_Residual_Candidates",rc,"#C55A11")
  cl <- QV$adaptation_crossloading_candidates
  if(is.null(cl)||!is.data.frame(cl)||!nrow(cl)) cl <- qv_master_blank_table_ms(c("Item","Prespecified_Factor","Candidate_Secondary_Factor","Target_Loading","Secondary_Loading","Diagnostic_Pattern"),3L)
  qv_add_styled_sheet(wb,"03_CrossLoading_Candidates",cl,"#5B9BD5")
  ra <- QV$adaptation_reassignment_candidates
  if(is.null(ra)||!is.data.frame(ra)||!nrow(ra)) ra <- qv_master_blank_table_ms(c("Item","Current_Factor","Alternative_Factor","Current_Loading","Alternative_Loading","Alternative_Minus_Current","Diagnostic_Pattern"),3L)
  qv_add_styled_sheet(wb,"04_Reassignment_Candidates",ra,"#70AD47")
  if(!is.null(QV$adaptation_diagnostic_esem_fit_summary) && nrow(QV$adaptation_diagnostic_esem_fit_summary)) qv_add_styled_sheet(wb,"05_Diagnostic_ESEM_Fit",QV$adaptation_diagnostic_esem_fit_summary,"#4472C4")
  if(!is.null(QV$adaptation_diagnostic_esem_loadings) && nrow(QV$adaptation_diagnostic_esem_loadings)) qv_add_styled_sheet(wb,"06_Diagnostic_ESEM_Loadings",QV$adaptation_diagnostic_esem_loadings,"#4472C4")
  if(!is.null(QV$adaptation_diagnostic_items) && nrow(QV$adaptation_diagnostic_items)) qv_add_styled_sheet(wb,"07_Localized_Items",QV$adaptation_diagnostic_items,"#6B5B95")
  if(!is.null(QV$cfa_factor_correlations) && nrow(QV$cfa_factor_correlations)) qv_add_styled_sheet(wb,"08_Factor_Correlations",QV$cfa_factor_correlations,"#4F81BD")
  if(!is.null(QV$cfa_modification_indices) && nrow(QV$cfa_modification_indices)) qv_add_styled_sheet(wb,"09_Modification_Indices",head(QV$cfa_modification_indices,100),"#4F81BD")
  if(!is.null(QV$cfa_residual_long) && nrow(QV$cfa_residual_long)) qv_add_styled_sheet(wb,"10_Residual_Diagnostics",head(QV$cfa_residual_long,150),"#4F81BD")
  openxlsx::saveWorkbook(wb,xlsx,overwrite=TRUE)
  if(!file.exists(xlsx)) stop("QVal could not write the expected CFA diagnostic workbook: ",xlsx,call.=FALSE)
  writeLines(qv_adaptation_diagnostic_text(),txt,useBytes=TRUE)
  if(!file.exists(txt)) stop("QVal could not write the expected CFA diagnostic text report: ",txt,call.=FALSE)
  list(report_file=xlsx,text_file=txt)
}
