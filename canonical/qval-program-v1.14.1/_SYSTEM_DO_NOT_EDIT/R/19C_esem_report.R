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
# QuestionnaireValidator v1.14.0 - ESEM report
# ==============================================================================

qv_esem_report_fit_table <- function() {
  z <- QV$esem_fit_summary
  if(is.null(z)||!nrow(z)) return(data.frame(Message="ESEM fit unavailable."))
  k <- if(qv_is_revised_posthoc()) length(unique(QV$revised_posthoc_map$Revised_Factor)) else if(is.finite(QV$efa_primary_n)) QV$efa_primary_n else QV$efa_parallel_n
  data.frame(
    Model=if(qv_is_revised_posthoc()) paste0("Target-rotated ",k,"-factor post-hoc ESEM structural representation") else paste0("Target-rotated ",k,"-factor ESEM"),
    N=z$N,Items=z$Items,CFI=z$CFI,TLI=z$TLI,
    RMSEA_90CI=paste0(sprintf("%.3f",z$RMSEA)," [",sprintf("%.3f",z$RMSEA_90CI_Low),", ",sprintf("%.3f",z$RMSEA_90CI_High),"]"),
    SRMR=z$SRMR,Interpretation=qv_esem_fit_assessment(z),stringsAsFactors=FALSE
  )
}

qv_esem_report_loadings <- function() {
  z <- QV$esem_loadings
  if(is.null(z)||!nrow(z)) return(data.frame(Message="ESEM loadings unavailable."))
  z <- z[order(as.character(z$Factor),-abs(z$Primary_Loading),as.character(z$Item)),,drop=FALSE]
  z$Secondary_Factor[is.na(z$Secondary_Factor)] <- "—"
  z$Secondary_Loading <- ifelse(is.finite(z$Secondary_Loading),sprintf("%.3f",z$Secondary_Loading),"—")
  z$Primary_Loading <- ifelse(is.finite(z$Primary_Loading),sprintf("%.3f",z$Primary_Loading),"NA")
  z[,c("Factor","Item","Primary_Loading","Primary_95CI","Secondary_Factor","Secondary_Loading","Review"),drop=FALSE]
}

qv_esem_report_reassignment_candidates <- function() {
  if(qv_is_revised_posthoc()) return(data.frame())
  qv_master_esem_reassignment_candidates_ms()
}

qv_write_esem_report <- function(input_file) {
  out_dir <- qv_output_dir(input_file); if(!dir.exists(out_dir))dir.create(out_dir,recursive=TRUE,showWarnings=FALSE)
  posthoc <- qv_is_revised_posthoc()
  # Keep the post-hoc filename compact. QVal is commonly run from deeply nested
  # OneDrive/course folders on Windows, where the former descriptive filename
  # could exceed the path limit and silently prevent this workbook from being
  # written even though the analysis itself completed.
  report_file <- file.path(out_dir,if(posthoc)"07D_PostHoc_ESEM_Report.xlsx" else "07A_ESEM_Sensitivity_Report.xlsx")
  text_file <- file.path(out_dir,if(posthoc)"07D_PostHoc_ESEM_Results_Draft.txt" else "07A_ESEM_Sensitivity_Results_Draft.txt")
  wb <- openxlsx::createWorkbook()
  qv_add_styled_sheet(wb,"01_Summary",if(nrow(QV$esem_summary))QV$esem_summary else data.frame(Metric="Decision",Value=qv_value(QV$esem_decision)),"#355C7D")
  qv_add_styled_sheet(wb,"02_Structural_Fit",qv_esem_report_fit_table(),"#355C7D")
  qv_add_styled_sheet(wb,"03_Primary_Secondary_Loadings",qv_esem_report_loadings(),"#355C7D")
  if(posthoc) {
    qv_add_styled_sheet(wb,"04_Target_Retention",if(!is.null(QV$esem_primary_retention)&&nrow(QV$esem_primary_retention))QV$esem_primary_retention else data.frame(Message="Target-retention summary unavailable."),"#B26A00")
    qv_add_styled_sheet(wb,"05_CFA_vs_ESEM",if(nrow(QV$esem_comparison))QV$esem_comparison else data.frame(Message="Comparison unavailable."),"#355C7D")
    qv_add_styled_sheet(wb,"06_Factor_Correlations",if(nrow(QV$esem_factor_correlations))QV$esem_factor_correlations else data.frame(Message="Factor correlations unavailable."),"#355C7D")
    qv_add_styled_sheet(wb,"07_ESEM_Split_Stability",if(!is.null(QV$esem_stability_summary)&&nrow(QV$esem_stability_summary))QV$esem_stability_summary else data.frame(Message=qv_value(QV$esem_stability_status)),"#355C7D")
    qv_add_styled_sheet(wb,"08_ESEM_Loading_Stability",if(!is.null(QV$esem_stability_loadings)&&nrow(QV$esem_stability_loadings))QV$esem_stability_loadings else data.frame(Message="Screening-level loading stability unavailable."),"#355C7D")
    qv_add_styled_sheet(wb,"09_Full_Target_Matrix",as.data.frame(QV$esem_target_matrix),"#6B5B95")
    qv_add_styled_sheet(wb,"10_Model_Syntax",data.frame(Line=strsplit(QV$esem_model_syntax,"\n",fixed=TRUE)[[1]],stringsAsFactors=FALSE),"#6B5B95")
    qv_add_styled_sheet(wb,"11_Estimation_Warnings",data.frame(Warning=if(length(QV$esem_estimation_warnings))QV$esem_estimation_warnings else "No captured estimation warnings.",stringsAsFactors=FALSE),"#6B5B95")
    notes <- data.frame(
      Question=c("Why was post-hoc ESEM run?","Does ESEM replace the revised CFA?","What is the target?","What makes the result persuasive?","How should scoring be handled?","What does the ESEM split audit mean?"),
      Answer=c(
        "REVISED_POST_HOC routinely runs post-hoc ESEM after the researcher-specified revised CFA so remaining cross-loading and assignment tension can be evaluated consistently.",
        "No. ESEM is a post-hoc structural representation diagnostic. It can show that strict zero cross-loadings are unrealistic, but it is not independent confirmation.",
        "The researcher-specified revised factor assignment is the target. Each target loading is left untargeted, whereas all secondary loadings are encouraged toward zero but freely estimated.",
        "Evidence is strongest when ESEM materially improves fit while most items retain substantial target loadings, few items are dominated by secondary factors, the factor solution remains admissible, and the pattern reproduces reasonably in split samples.",
        "Provisional score construction remains based on the researcher-specified primary-factor map. ESEM secondary loadings do not automatically create multi-factor scoring rules.",
        "Because ESEM is computationally intensive, QVal uses 10 repeated 50:50 splits (20 ESEM fits) as a screening-level internal stability audit. This is internal resampling evidence, not external confirmation."
      ),stringsAsFactors=FALSE)
    qv_add_styled_sheet(wb,"12_Teaching_Notes",notes,"#6B5B95")
  } else {
    qv_add_styled_sheet(wb,"04_Reassignment_Candidates",if(nrow(qv_esem_report_reassignment_candidates())) qv_esem_report_reassignment_candidates() else data.frame(Message="No ESEM loading exceeded its EFA-target loading."),"#B26A00")
    qv_add_styled_sheet(wb,"05_CFA_vs_ESEM",if(nrow(QV$esem_comparison))QV$esem_comparison else data.frame(Message="Comparison unavailable."),"#355C7D")
    qv_add_styled_sheet(wb,"06_Factor_Correlations",if(nrow(QV$esem_factor_correlations))QV$esem_factor_correlations else data.frame(Message="Factor correlations unavailable."),"#355C7D")
    qv_add_styled_sheet(wb,"07_Full_Target_Matrix",as.data.frame(QV$esem_target_matrix),"#6B5B95")
    qv_add_styled_sheet(wb,"08_Model_Syntax",data.frame(Line=strsplit(QV$esem_model_syntax,"\n",fixed=TRUE)[[1]],stringsAsFactors=FALSE),"#6B5B95")
    qv_add_styled_sheet(wb,"09_Estimation_Warnings",data.frame(Warning=if(length(QV$esem_estimation_warnings))QV$esem_estimation_warnings else "No captured estimation warnings.",stringsAsFactors=FALSE),"#6B5B95")
    notes <- data.frame(
      Question=c("Why was ESEM run?","Does ESEM replace CFA?","What is target rotation?","Why are secondary loadings important?","How should scoring be handled?"),
      Answer=c(
        "The independent CFA required review and the development EFA showed meaningful cross-loadings. ESEM tests whether the CFA zero-cross-loading assumption is too restrictive.",
        "No. CFA remains the primary independent confirmatory test. ESEM is an advanced structural sensitivity analysis.",
        "The EFA-derived primary factor assignment is used as a target: primary loadings are left untargeted, while secondary loadings are encouraged toward zero but are not fixed to zero.",
        "A meaningful secondary loading indicates that an item may reflect more than one latent construct; this can explain part of poor strict-CFA fit.",
        "ESEM does not automatically establish final scores. Researcher judgement and adequate structural support are still required."
      ),stringsAsFactors=FALSE)
    qv_add_styled_sheet(wb,"10_Teaching_Notes",notes,"#6B5B95")
  }
  openxlsx::saveWorkbook(wb,report_file,overwrite=TRUE)
  if(!file.exists(report_file)) stop("QVal could not write the expected ESEM workbook: ",report_file,call.=FALSE)
  txt <- c(
    if(posthoc)"POST-HOC ESEM STRUCTURAL REPRESENTATION" else "ADVANCED STRUCTURAL SENSITIVITY — ESEM",
    "========================================","",
    paste0("Decision: ",qv_value(QV$esem_decision)),
    paste0("Eligibility: ",qv_value(QV$esem_eligibility_reason)),
    paste0("Complexity: ",qv_value(QV$esem_complexity_status)),
    if(posthoc)paste0("Screening-level ESEM stability: ",qv_value(QV$esem_stability_status)) else "",
    "",
    if(posthoc)"Interpretation: post-hoc ESEM evaluates whether the retained researcher-specified factor structure is better represented with freely estimated small secondary loadings. It does not constitute independent confirmation or automatically redefine scoring." else "Interpretation: ESEM is a sensitivity analysis of the strict CFA zero-cross-loading assumption and does not automatically replace the CFA or establish final scoring."
  )
  writeLines(txt,text_file,useBytes=TRUE)
  if(!file.exists(text_file)) stop("QVal could not write the expected ESEM text report: ",text_file,call.=FALSE)
  list(report_file=report_file,text_file=text_file)
}
