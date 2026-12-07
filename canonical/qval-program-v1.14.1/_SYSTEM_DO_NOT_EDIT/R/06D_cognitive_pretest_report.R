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
# QuestionnaireValidator v1.12.0 - Cognitive Pretest (Pilot Study) reporting
# ==============================================================================

qv_cognitive_pretest_results_text <- function() {
  if(is.null(QV$cognitive_pretest_summary)||!nrow(QV$cognitive_pretest_summary)) return("Cognitive Pretest (Pilot Study) was not analysed.")
  s<-QV$cognitive_pretest_summary
  val<-function(m,d="NA"){z<-s$Value[s$Metric==m];if(length(z))as.character(z[1]) else d}
  paste0("Cognitive Pretest (Pilot Study) included ",val("Participants")," participants and ",val("Participant-item evaluations")," participant-item evaluations. Overall comprehension was ",val("Overall comprehension percent"),"%. Response-option problems: ",val("Response-option problems"),"; wording problems: ",val("Wording problems"),"; revision flags: ",val("Revision flags"),". Overall decision: ",val("Decision"),".")
}

qv_write_cognitive_pretest_report <- function(input_file) {
  out_dir<-qv_output_dir(input_file);if(!dir.exists(out_dir))dir.create(out_dir,recursive=TRUE,showWarnings=FALSE)
  report_file<-file.path(out_dir,"02B_Cognitive_Pretest_Report.xlsx")
  text_file<-file.path(out_dir,"02B_Cognitive_Pretest_Results_Draft.txt")
  wb<-openxlsx::createWorkbook(creator="QuestionnaireValidator",title="Cognitive Pretest (Pilot Study) report")
  qv_add_styled_sheet(wb,"00_Summary",QV$cognitive_pretest_summary,"#178F8F")
  qv_add_styled_sheet(wb,"01_Item_Summary",QV$cognitive_pretest_items,"#1F6FB2")
  qv_add_styled_sheet(wb,"02_Flagged_Rows",if(!is.null(QV$cognitive_pretest_flagged_rows)&&nrow(QV$cognitive_pretest_flagged_rows))QV$cognitive_pretest_flagged_rows else data.frame(Message="No participant-item row contained a Cognitive Pretest (Pilot Study) concern or non-empty comment."),"#B26A00")
  methods<-data.frame(
    Topic=c("Comprehension","Response-option problems","Wording problems","Revision flags","Review rule","Decision safeguard"),
    Program_Behaviour=c(
      "When Understood_1_0 is supplied, comprehension is the proportion coded 1.",
      "When Response_Option_Problem_1_0 is supplied, the program reports the proportion coded 1.",
      "When Wording_Problem_1_0 is supplied, the program reports the proportion coded 1.",
      "When Revision_Flag_1_0 is supplied, the program reports the proportion coded 1.",
      "Major item review is triggered by comprehension <90%, a response-option/wording problem rate >=20%, or revision flags >=10%; isolated smaller issues are labelled minor review.",
      "Cognitive Pretest (Pilot Study) flags prompt investigator review and never delete or rewrite an item automatically."
    ),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"03_Method_Notes",methods,"#6B5B95")
  openxlsx::saveWorkbook(wb,report_file,overwrite=TRUE)
  writeLines(c("COGNITIVE PRETEST (PILOT STUDY) — AUTOMATIC RESULTS DRAFT","===========================================","",qv_cognitive_pretest_results_text(),"","Teaching note: Cognitive Pretest (Pilot Study) percentages summarize observed participant-item evidence; wording changes remain investigator decisions."),text_file,useBytes=TRUE)
  list(report_file=report_file,text_file=text_file)
}
