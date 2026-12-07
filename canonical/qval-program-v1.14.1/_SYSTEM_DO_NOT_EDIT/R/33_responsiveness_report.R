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
# QuestionnaireValidator v1.12.0 - Module 13 Longitudinal Responsiveness reporting
# ==============================================================================

qv_resp_results_text <- function() {
  o <- QV$responsiveness_overall; m <- QV$responsiveness_mic
  d1 <- character()
  if(!is.null(o)&&nrow(o)) for(i in seq_len(nrow(o))) d1 <- c(d1,paste0(o$Score[i],": mean change=",sprintf("%.2f",o$Mean_Raw_Change[i])," [95% CI ",sprintf("%.2f",o$Change_CI95_Low[i]),", ",sprintf("%.2f",o$Change_CI95_High[i]),"], ES=",sprintf("%.2f",o$Effect_Size_ES[i]),", SRM=",sprintf("%.2f",o$Standardized_Response_Mean_SRM[i]),", anchor rho=",sprintf("%.2f",o$Anchor_Spearman_r[i])))
  d2 <- character()
  if(!is.null(m)&&nrow(m)) for(i in seq_len(nrow(m))) d2 <- c(d2,paste0(m$Score[i],": stable n=",m$N_Stable[i],", minimally improved n=",m$N_Minimally_Improved[i],", AUC=",sprintf("%.2f",m$AUC_Minimal_vs_Stable[i])," [95% CI ",sprintf("%.2f",m$AUC_CI95_Low[i]),", ",sprintf("%.2f",m$AUC_CI95_High[i]),"], candidate MIC=",sprintf("%.2f",m$Candidate_MIC[i])," [95% CI ",sprintf("%.2f",m$MIC_CI95_Low[i]),", ",sprintf("%.2f",m$MIC_CI95_High[i]),"], sensitivity=",sprintf("%.2f",m$Sensitivity[i])," [",sprintf("%.2f",m$Sensitivity_CI95_Low[i]),", ",sprintf("%.2f",m$Sensitivity_CI95_High[i]),"], specificity=",sprintf("%.2f",m$Specificity[i])," [",sprintf("%.2f",m$Specificity_CI95_Low[i]),", ",sprintf("%.2f",m$Specificity_CI95_High[i]),"], MDC95=",sprintf("%.2f",m$MDC95[i])," — responsiveness: ",m$Responsiveness_Assessment[i],"; MIC utility: ",m$MIC_Threshold_Utility[i],"; ",m$MIC_Granularity_Assessment[i]))
  paste0(
    "RESPONSIVENESS & CHANGE INTERPRETATION — AUTOMATIC RESULTS DRAFT\n",
    "===============================================================\n\n",
    "Longitudinal responsiveness was evaluated only after the final ",length(QV$final_items),"-item scoring structure had been fixed. Baseline and follow-up scores were reconstructed with the same retained items, reverse scoring, domain-completion rule and total-score weighting. Distribution-based responsiveness was summarized with effect size and standardized response mean. Raw follow-up-minus-baseline change is always reported. Because Input Architecture v2.2 intentionally contains no score-direction field, when an anchor is available QVal transparently orients standardized change toward the anchor-defined improved group using the observed anchor-change association; this orientation is reported as data-derived rather than prespecified.\n\n",
    "Observed change results: ",paste(d1,collapse="; "),".\n\n",
    "Anchor-based longitudinal responsiveness used the separate 10A_RESPONSIVENESS_ANCHOR sheet. Its fixed v2.2 labels are Stable and Minimally improved. Spearman correlation describes the observed direction and magnitude of association between anchor status and raw score change. Candidate MIC was estimated primarily by ROC discrimination of participants reporting minimal improvement versus no important change, using the sample-dependent Youden threshold. Results: ",paste(d2,collapse="; "),".\n\n",
    "Candidate MIC was compared with the independently estimated test-retest MDC95. MIC reflects importance; MDC95 reflects measurement error. Bootstrap 95% confidence intervals were estimated for candidate MIC, sensitivity and specificity. Stable and minimally improved sample sizes are reported explicitly. MIC threshold utility is interpreted separately from score responsiveness. A granularity review is added when a candidate MIC coincides with the nominal minimum attainable score increment. When MIC is below MDC95, minimal individual change cannot be confidently distinguished from measurement error even when group-level responsiveness is present. Overall teaching decision: ",QV$responsiveness_decision,".\n\n",
    "No item, score definition or clinical cut-off was changed automatically. Candidate MIC values require external validation and should not be treated as universal clinical thresholds.\n\n",
    "Teaching note: responsiveness, minimal important change and minimal detectable change answer related but different questions."
  )
}

qv_save_responsiveness_figures <- function(input_file) {
  if (!qv_yes(qv_get_setting("Create_Figures","YES"))) return(character())
  figdir <- file.path(qv_output_dir(input_file),"Figures"); dir.create(figdir,showWarnings=FALSE,recursive=TRUE)
  files <- character()
  ag <- QV$responsiveness_anchor_groups
  if(!is.null(ag)&&nrow(ag)) {
    ag$Anchor_Level <- factor(ag$Anchor_Level, levels=unique(ag$Anchor_Level[order(ag$Anchor_Code)]))
    p <- ggplot2::ggplot(ag,ggplot2::aes(x=Anchor_Level,y=Mean_Raw_Change,group=Score,shape=Score))+
      ggplot2::geom_hline(yintercept=0,linetype="dashed",linewidth=.4)+ggplot2::geom_line(linewidth=.5)+ggplot2::geom_point(size=2)+
      ggplot2::geom_errorbar(ggplot2::aes(ymin=Change_CI95_Low,ymax=Change_CI95_High),width=.12)+
      ggplot2::labs(title="Longitudinal score changes across global-change anchor groups",subtitle="Mean baseline-to-follow-up change with 95% CI",x="Global change anchor",y="Raw score change",shape="Score")+qv_clean_figure_theme(base_size=9)+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=25,hjust=1))
    f<-file.path(figdir,"Figure_42_Responsiveness_Anchor_Profile.png");ggplot2::ggsave(f,p,width=10,height=6,dpi=320,bg="white");files<-c(files,f)
  }
  o <- QV$responsiveness_overall
  if(!is.null(o)&&nrow(o)) {
    long <- rbind(data.frame(Score=o$Score,Statistic="Effect size (ES)",Value=o$Effect_Size_ES),data.frame(Score=o$Score,Statistic="SRM",Value=o$Standardized_Response_Mean_SRM))
    p2<-ggplot2::ggplot(long,ggplot2::aes(x=Value,y=reorder(Score,Value),shape=Statistic))+ggplot2::geom_vline(xintercept=0,linewidth=.4)+ggplot2::geom_point(size=2.5)+ggplot2::facet_wrap(~Statistic,scales="free_x")+ggplot2::labs(title="Longitudinal distribution-based responsiveness",subtitle="Standardized change metrics; magnitude should be interpreted with anchor evidence",x="Standardized change",y=NULL,shape=NULL)+qv_clean_figure_theme(base_size=9)
    f2<-file.path(figdir,"Figure_43_Responsiveness_ES_SRM.png");ggplot2::ggsave(f2,p2,width=9,height=5.5,dpi=320,bg="white");files<-c(files,f2)
  }
  m <- QV$responsiveness_mic
  if(!is.null(m)&&nrow(m)) {
    p3<-ggplot2::ggplot(m,ggplot2::aes(x=AUC_Minimal_vs_Stable,y=reorder(Score,AUC_Minimal_vs_Stable)))+ggplot2::geom_vline(xintercept=.70,linetype="dashed",linewidth=.4)+ggplot2::geom_errorbar(ggplot2::aes(xmin=AUC_CI95_Low,xmax=AUC_CI95_High),width=.15,orientation="y")+ggplot2::geom_point(size=2.4)+ggplot2::labs(title="Anchor-based longitudinal responsiveness",subtitle="AUC for minimally improved versus stable participants; .70 is a teaching review threshold",x="AUC with bootstrap 95% CI",y=NULL)+qv_clean_figure_theme(base_size=9)+ggplot2::coord_cartesian(xlim=c(.35,1))
    f3<-file.path(figdir,"Figure_44_Responsiveness_AUC.png");ggplot2::ggsave(f3,p3,width=8,height=5.5,dpi=320,bg="white");files<-c(files,f3)
    cmp<-rbind(data.frame(Score=m$Score,Threshold="Candidate MIC",Value=m$Candidate_MIC),data.frame(Score=m$Score,Threshold="MDC95",Value=m$MDC95))
    cmp<-cmp[is.finite(qv_safe_numeric(cmp$Value)),,drop=FALSE]
    p4<-ggplot2::ggplot(cmp,ggplot2::aes(x=Value,y=reorder(Score,Value),shape=Threshold))+ggplot2::geom_point(size=2.7,position=ggplot2::position_dodge(width=.35),na.rm=TRUE)+ggplot2::labs(title="Candidate MIC versus measurement error",subtitle="MIC below MDC95 means minimal individual important change is not reliably distinguishable from measurement error",x="Native score units",y=NULL,shape=NULL)+qv_clean_figure_theme(base_size=9)
    f4<-file.path(figdir,"Figure_45_MIC_vs_MDC95.png");ggplot2::ggsave(f4,p4,width=9,height=5.5,dpi=320,bg="white");files<-c(files,f4)
  }
  files
}

qv_write_responsiveness_report <- function(input_file) {
  out<-qv_output_dir(input_file);dir.create(out,showWarnings=FALSE,recursive=TRUE)
  report<-file.path(out,"14_Responsiveness_Report.xlsx"); text<-file.path(out,"14_Responsiveness_Results_Draft.txt")
  wb<-openxlsx::createWorkbook(creator="QuestionnaireValidator",title="Longitudinal responsiveness and change interpretation")
  qv_add_styled_sheet(wb,"00_Summary",QV$responsiveness_summary,"#178F8F")
  qv_add_styled_sheet(wb,"01_Overall_Change",QV$responsiveness_overall,"#1F6FB2")
  qv_add_styled_sheet(wb,"02_Anchor_Groups",QV$responsiveness_anchor_groups,"#1F6FB2")
  qv_add_styled_sheet(wb,"03_MIC_ROC",QV$responsiveness_mic,"#B65345")
  qv_add_styled_sheet(wb,"04_Anchor_Map",QV$responsiveness_anchor_map,"#6B5B95")
  mdc <- if(!is.null(QV$test_retest_reliability)&&nrow(QV$test_retest_reliability)) QV$test_retest_reliability[,c("Score","ICC","SEM","MDC95","MDC95_Percent_Native_Range"),drop=FALSE] else data.frame(Message="Test-retest MDC95 unavailable.")
  qv_add_styled_sheet(wb,"05_Measurement_Error_Context",mdc,"#B26A00")
  methods<-data.frame(Topic=c("Analysis stage","Change score","Effect size","SRM","Anchor association","Primary MIC contrast","ROC/MIC","MIC uncertainty","ROC group sizes","Score granularity","MIC threshold utility","Measurement error comparison","Interpretation when MIC<MDC95","Anchor labels","Automatic scoring change"),Program_Behaviour=c("Responsiveness is tested only after final scoring is fixed.","Raw follow-up minus baseline is always reported. If the anchor is available, QVal derives the orientation of standardized change from the observed anchor-change association and labels that orientation as data-derived; without an anchor, standardized change retains the raw score direction.","ES = mean direction-adjusted change / baseline SD.","SRM = mean direction-adjusted change / SD of change.","Spearman correlation between the fixed v2.2 anchor code (Stable=0; Minimally improved=1) and raw score change.","Minimally improved participants are compared with stable/no-important-change participants.","AUC with bootstrap 95% CI is reported; candidate MIC is the sample-dependent Youden threshold.","Stratified bootstrap 95% CIs are reported for candidate MIC, sensitivity and specificity.","Stable n and minimally improved n are reported for the primary ROC comparison.","For integer-coded ordinal/binary mean or sum scores, QVal compares MIC with the nominal minimum attainable score increment and flags equality for review.","MIC threshold utility is reported separately from the responsiveness classification; weak operating characteristics, score granularity or MIC <= MDC95 can limit individual-threshold interpretation.","Candidate MIC is compared with independent test-retest MDC95 for the same score.","Group-level responsiveness may exist, but minimal individual important change cannot be confidently separated from measurement error.","Input Architecture v2.2 uses fixed dropdown labels: Stable and Minimally improved. Other labels trigger REVIEW rather than silent recoding.","Never. MIC is not automatically converted into a clinical cut-off and does not alter validated scoring."),Scientific_Principle=c("Responsiveness belongs to the validated score, not to an unstable development version.","Direction-adjustment allows symptom and functioning instruments to share one interpretation convention.","Effect size standardizes average change against baseline heterogeneity.","SRM standardizes average change against variability of individual change.","An anchor should meaningfully track score change before it is used to interpret MIC.","The minimal-change group is the most direct anchor for a candidate minimal important change.","ROC quantifies discrimination, not clinical utility; the optimal threshold is sample-dependent.","MIC and operating characteristics can be unstable across resamples, so uncertainty should be visible.","ROC precision and operating characteristics depend on the effective anchor-group sample sizes.","A threshold equal to the smallest score step may reflect instrument granularity rather than a stable clinically meaningful boundary.","Evidence that a score changes appropriately is conceptually distinct from evidence that one sample-derived threshold is useful for individual decisions.","MDC and MIC answer different questions: error versus importance.","A change can be important in principle but too small to distinguish reliably for an individual using this instrument.","Anchor semantics must be defined before confirmatory interpretation; software should not silently invent meaning.","Responsiveness evidence requires external replication and substantive interpretation."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"06_Method_Notes",methods,"#6B5B95")
  teach<-data.frame(Question=c("Are ES and SRM enough to prove responsiveness?","Why compare 'a little better' with 'no important change'?","Is the Youden MIC a clinical cut-off?","What if MIC is smaller than MDC95?","Can a scale be responsive at group level but poor for individual monitoring?","Should a non-responsive subscale be deleted?"),Answer=c("No. They are distribution-based standardized changes and should be interpreted with anchor evidence.","It targets the smallest anchor-defined improvement rather than mixing minimal and large improvements.","No. It is a sample-dependent candidate threshold requiring independent validation and context-specific judgement.","Minimal important individual change cannot be distinguished confidently from measurement error at the 95% level, although mean/group change can still be informative.","Yes. Aggregated group differences can be detectable even when measurement error is too large for small individual changes.","No. Responsiveness is one measurement property. Item/factor retention has already been structurally validated; a weak responsiveness finding requires interpretation, not automatic redesign."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"07_Teaching_Notes",teach,"#178F8F")
  openxlsx::saveWorkbook(wb,report,overwrite=TRUE)
  writeLines(qv_resp_results_text(),text,useBytes=TRUE)
  figs<-qv_save_responsiveness_figures(input_file)
  list(report_file=report,results_file=text,figures=figs)
}
