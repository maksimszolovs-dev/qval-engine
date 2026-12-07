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
# QuestionnaireValidator - REVISED_POST_HOC internal stability reporting
# ==============================================================================

qv_write_revised_posthoc_report <- function(input_file) {
  if(!qv_is_revised_posthoc()) return(NULL)
  outdir <- qv_output_dir(input_file); dir.create(outdir,showWarnings=FALSE,recursive=TRUE)
  f <- file.path(outdir,"07B_Revised_PostHoc_Stability_Report.xlsx")
  wb <- openxlsx::createWorkbook(creator="QuestionnaireValidator",title="Revised post-hoc candidate model internal stability")
  spec <- QV$revised_posthoc_spec
  if(is.null(spec)||!is.data.frame(spec)||!nrow(spec)) spec <- data.frame(Message="Revised model specification unavailable.")
  qv_add_styled_sheet(wb,"01_Revised_Specification",spec,"#355C7D")
  feas <- QV$revised_posthoc_stability_feasibility
  if(is.null(feas)||!is.data.frame(feas)||!nrow(feas)) feas <- data.frame(Message="Repeated-split feasibility was not evaluated.")
  qv_add_styled_sheet(wb,"02_Stability_Feasibility",feas,"#6C5B7B")
  ma <- QV$revised_posthoc_model_stability
  if(is.null(ma)||!is.data.frame(ma)||!nrow(ma)) ma <- data.frame(Message="Model-level repeated-split stability was not available.")
  qv_add_styled_sheet(wb,"03_Model_Stability",ma,"#2A6F97")
  adm <- QV$revised_posthoc_admissibility_summary
  if(is.null(adm)||!is.data.frame(adm)||!nrow(adm)) adm <- data.frame(Message="Admissibility summary was not available.")
  qv_add_styled_sheet(wb,"04_Admissibility",adm,"#9A4D55")
  ib <- QV$revised_posthoc_item_stability
  if(is.null(ib)||!is.data.frame(ib)||!nrow(ib)) ib <- data.frame(Message="Item-loading repeated-split stability was not available.")
  qv_add_styled_sheet(wb,"05_Item_Loading_Stability",ib,"#3A7D44")
  cl <- QV$revised_posthoc_crossloading_stability
  if(is.null(cl)||!is.data.frame(cl)||!nrow(cl)) cl <- data.frame(Message="No targeted cross-loading repeated-split stability was available.")
  qv_add_styled_sheet(wb,"05A_CrossLoading_Stability",cl,"#5B7FA3")
  fc <- QV$revised_posthoc_factor_correlation_review
  if(is.null(fc)||!is.data.frame(fc)||!nrow(fc)) fc <- data.frame(Message="Full-sample revised-model factor correlations were not available.")
  qv_add_styled_sheet(wb,"06_Factor_Correlation_Review",fc,"#6C5B7B")
  rr <- QV$revised_posthoc_split_results
  if(is.null(rr)||!is.data.frame(rr)||!nrow(rr)) rr <- data.frame(Message="Repeated-split model-level replication results were not available.")
  qv_add_styled_sheet(wb,"07_All_Split_Fits",rr,"#777777")
  note <- data.frame(
    Topic=c("Scientific status","Repeated split","External validation","Loading stability denominator","Targeted cross-loadings"),
    Guidance=c(
      "The revised model is post-hoc developmental because its specification was informed by previous analyses of the same overall dataset.",
      "Repeated 50:50 splitting evaluates internal stability of a fixed revised specification; it does not create a new independent external sample.",
      "Even INTERNALLY STABLE PROVISIONAL STRUCTURE requires confirmation in a new independent sample before being described as confirmed/validated.",
      "The percentage with |loading| >= .40 uses admissible split models as the denominator; converged but improper solutions are excluded.",
      "When 12_TARGETED_CROSS_LOADINGS is populated, the repeated-split model is the current fully specified provisional candidate. Primary-loadings and targeted secondary-loadings are summarized separately."
    ), stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"08_Interpretation_Notes",note,"#B26A00")
  openxlsx::saveWorkbook(wb,f,overwrite=TRUE)
  f
}
