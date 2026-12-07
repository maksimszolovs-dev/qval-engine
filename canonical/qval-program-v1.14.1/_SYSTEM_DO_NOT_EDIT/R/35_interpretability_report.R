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
# MODULE 14 REPORT — SCORE INTERPRETABILITY & REFERENCE VALUES
# ==============================================================================

qv_int_results_text <- function() {
  d <- QV$interpretability_distributions
  p <- QV$interpretability_percentiles
  c1 <- if(!is.null(QV$interpretability_measurement_context)) QV$interpretability_measurement_context else data.frame()
  dist_txt <- vapply(seq_len(nrow(d)),function(i) paste0(d$Score[i],": mean=",sprintf("%.2f",d$Mean[i]),", SD=",sprintf("%.2f",d$SD[i]),", median=",sprintf("%.2f",d$Median[i]),", P10=",sprintf("%.2f",p$Reference_Value[p$Score==d$Score[i]&p$Percentile=="P10"][1]),", P90=",sprintf("%.2f",p$Reference_Value[p$Score==d$Score[i]&p$Percentile=="P90"][1]),", floor=",sprintf("%.1f",d$Floor_Percent[i]),"%, ceiling=",sprintf("%.1f",d$Ceiling_Percent[i]),"%"),character(1))
  ctx <- if(nrow(c1)) vapply(seq_len(nrow(c1)),function(i){
    mic <- if(is.finite(c1$Candidate_MIC[i])) sprintf("%.2f",c1$Candidate_MIC[i]) else "not estimable"
    paste0(c1$Score[i],": SEM=",ifelse(is.finite(c1$SEM[i]),sprintf("%.2f",c1$SEM[i]),"NA"),", MDC95=",ifelse(is.finite(c1$MDC95[i]),sprintf("%.2f",c1$MDC95[i]),"NA"),", candidate MIC=",mic," — ",c1$Individual_Interpretation[i])
  },character(1)) else character()
  strat <- if(!is.null(QV$interpretability_reference_status)&&nrow(QV$interpretability_reference_status)&&"Grouping_Variable"%in%names(QV$interpretability_reference_status)) paste(vapply(seq_len(nrow(QV$interpretability_reference_status)),function(i) paste0(QV$interpretability_reference_status$Grouping_Variable[i],": ",QV$interpretability_reference_status$Reference_Values_Allowed[i]),character(1)),collapse="; ") else "None"
  paste0(
    "SCORE INTERPRETABILITY & REFERENCE VALUES — AUTOMATIC RESULTS DRAFT\n",
    "==============================================================\n\n",
    "Interpretability was evaluated only after the final ",length(QV$final_items),"-item scoring structure had been fixed. Final score distributions and empirical percentiles were summarized in the full study sample with available final scores. These values describe the present study sample; they are not population norms, clinical categories or diagnostic thresholds.\n\n",
    "Score distributions: ",paste(dist_txt,collapse="; "),". Exact theoretical score-boundary proportions were used for score-level floor/ceiling review.\n\n",
    "Empirical reference percentiles P5, P10, P25, P50, P75, P90 and P95 are reported for each final score. A statement such as 'score X is near the 80th study-sample percentile' is descriptive only and must not be translated automatically into labels such as good, impaired, normal or abnormal.\n\n",
    "Stratified reference values were permitted only for grouping variables with scalar/strong or strict measurement invariance. Availability: ",strat,". This protects group reference summaries from being presented when score meaning is not sufficiently comparable across groups.\n\n",
    if(length(ctx)) paste0("Measurement-error/change context: ",paste(ctx,collapse="; "),".\n\n") else "",
    "Reference values do not create clinical cut-offs. SEM describes score precision, MDC95 describes change beyond measurement error, and candidate MIC—when estimable—describes anchor-based importance. These quantities should not be substituted for one another.\n\n",
    "Overall teaching decision: ",QV$interpretability_decision,".\n\n",
    "Teaching note: reference values describe where a score lies in this study sample; clinical meaning requires external normative, prognostic or criterion-based evidence."
  )
}

qv_save_interpretability_figures <- function(input_file) {
  if (!qv_yes(qv_get_setting("Create_Figures","YES"))) return(character())
  figdir<-file.path(qv_output_dir(input_file),"Figures");dir.create(figdir,showWarnings=FALSE,recursive=TRUE);files<-character()
  sc<-grep("^Score_",names(QV$final_scores),value=TRUE);sc<-sc[!grepl("_0_100$",sc)]
  long<-do.call(rbind,lapply(sc,function(nm)data.frame(Score=nm,Value=qv_safe_numeric(QV$final_scores[[nm]]),stringsAsFactors=FALSE)))
  long<-long[is.finite(long$Value),,drop=FALSE]
  if(nrow(long)){
    p1<-ggplot2::ggplot(long,ggplot2::aes(x=Value))+ggplot2::geom_histogram(bins=24,boundary=0)+ggplot2::facet_wrap(~Score,scales="free_y")+ggplot2::labs(title="Final score distributions",subtitle="Study-sample distributions; no qualitative or clinical categories are implied",x="Native score",y="Participants")+qv_clean_figure_theme(base_size=9)
    f1<-file.path(figdir,"Figure_46_Final_Score_Distributions.png");ggplot2::ggsave(f1,p1,width=10,height=7,dpi=320,bg="white");files<-c(files,f1)
  }
  pp<-QV$interpretability_percentiles
  if(!is.null(pp)&&nrow(pp)){
    p2<-ggplot2::ggplot(pp,ggplot2::aes(x=Probability*100,y=Reference_Value,group=Score,shape=Score))+ggplot2::geom_line(linewidth=.5)+ggplot2::geom_point(size=2)+ggplot2::labs(title="Empirical study-sample reference percentiles",subtitle="Percentiles are descriptive reference values, not diagnostic thresholds",x="Percentile",y="Score value",shape="Score")+qv_clean_figure_theme(base_size=9)
    f2<-file.path(figdir,"Figure_47_Reference_Percentiles.png");ggplot2::ggsave(f2,p2,width=9,height=5.5,dpi=320,bg="white");files<-c(files,f2)
  }
  gr<-QV$interpretability_group_references
  if(!is.null(gr)&&nrow(gr)&&"Grouping_Variable"%in%names(gr)){
    p3<-ggplot2::ggplot(gr,ggplot2::aes(x=Mean,y=Score,shape=Group))+ggplot2::geom_errorbar(ggplot2::aes(xmin=Mean-SD,xmax=Mean+SD),width=.15,orientation="y",position=ggplot2::position_dodge(width=.5))+ggplot2::geom_point(size=2.3,position=ggplot2::position_dodge(width=.5))+ggplot2::facet_wrap(~Grouping_Variable,scales="free_y")+ggplot2::labs(title="Invariant-group descriptive reference profiles",subtitle="Mean ± SD; produced only when scalar/strong or strict invariance is supported",x="Final score",y=NULL,shape="Group")+qv_clean_figure_theme(base_size=9)
    f3<-file.path(figdir,"Figure_48_Invariant_Group_Reference_Profiles.png");ggplot2::ggsave(f3,p3,width=10,height=6,dpi=320,bg="white");files<-c(files,f3)
  }
  mc<-QV$interpretability_measurement_context
  if(!is.null(mc)&&nrow(mc)){
    z<-rbind(data.frame(Score=mc$Score,Quantity="SEM",Value=mc$SEM),data.frame(Score=mc$Score,Quantity="MDC95",Value=mc$MDC95),data.frame(Score=mc$Score,Quantity="Candidate MIC",Value=mc$Candidate_MIC));z<-z[is.finite(z$Value),,drop=FALSE]
    if(nrow(z)){
      p4<-ggplot2::ggplot(z,ggplot2::aes(x=Value,y=Score,shape=Quantity))+ggplot2::geom_point(size=2.5,position=ggplot2::position_dodge(width=.4))+ggplot2::labs(title="Score-interpretation context",subtitle="SEM, detectable change and candidate important change answer different questions",x="Native score units",y=NULL,shape=NULL)+qv_clean_figure_theme(base_size=9)
      f4<-file.path(figdir,"Figure_49_SEM_MDC_MIC_Context.png");ggplot2::ggsave(f4,p4,width=9,height=5.5,dpi=320,bg="white");files<-c(files,f4)
    }
  }
  files
}

qv_write_interpretability_report <- function(input_file) {
  out<-qv_output_dir(input_file);dir.create(out,showWarnings=FALSE,recursive=TRUE)
  report<-file.path(out,"15_Interpretability_Report.xlsx");text<-file.path(out,"15_Interpretability_Results_Draft.txt")
  wb<-openxlsx::createWorkbook(creator="QuestionnaireValidator",title="Score interpretability and reference values")
  qv_add_styled_sheet(wb,"00_Summary",QV$interpretability_summary,"#178F8F")
  qv_add_styled_sheet(wb,"01_Score_Distributions",QV$interpretability_distributions,"#1F6FB2")
  qv_add_styled_sheet(wb,"02_Reference_Percentiles",QV$interpretability_percentiles,"#2D6A7A")
  qv_add_styled_sheet(wb,"03_Group_Reference_Values",QV$interpretability_group_references,"#6B5B95")
  qv_add_styled_sheet(wb,"04_Group_Reference_Status",QV$interpretability_reference_status,"#6B5B95")
  qv_add_styled_sheet(wb,"05_SEM_MDC_MIC_Context",QV$interpretability_measurement_context,"#B26A00")
  methods<-data.frame(Topic=c("Reference population","Percentiles","Floor/ceiling","Group-specific reference values","Measurement invariance requirement","SEM","MDC95","Candidate MIC","Qualitative labels","Clinical cut-offs"),Program_Behaviour=c("Uses the current study sample with available final scores; it does not claim population norms.","Reports P5, P10, P25, P50, P75, P90 and P95 empirically.","Uses exact theoretical score boundaries and flags >15% as a teaching review heuristic.","Produced only for prespecified Sex/Administration grouping variables whose scalar/strong or strict invariance was supported.","Group reference values are withheld when sufficient invariance is not established.","Carries forward test-retest standard error of measurement when available.","Carries forward independent test-retest minimal detectable change at 95% confidence.","Carries forward only positive, interpretable anchor-based candidate MIC values; non-positive ROC thresholds are treated as not estimable.","Never generated automatically. Percentiles are not converted into good/poor/normal/abnormal.","Never generated from percentiles. Diagnostic/clinical thresholds require external criterion evidence and validation."),Scientific_Principle=c("A convenience/development study distribution is a reference sample, not a normative population.","Percentiles answer where a score lies relative to this sample.","Boundary concentration can limit discrimination at the extremes.","Between-group score interpretation requires comparable measurement meaning.","Without scalar/strong invariance, observed group score differences may not represent the same latent quantity.","SEM describes precision of an observed score.","MDC95 describes change unlikely to be explained by measurement error alone.","MIC describes importance, not measurement precision; it requires anchor validity and replication.","Clinical interpretation cannot be invented from empirical rank alone.","Reference values and diagnostic classification are different inferential tasks."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"06_Method_Notes",methods,"#6B5B95")
  teach<-data.frame(Question=c("Is the 90th percentile 'good'?","Can percentile cut-offs diagnose impairment?","Why show group reference values only after invariance?","What does SEM add to a percentile?","Is MDC95 the same as MIC?","What if MIC is below MDC95?"),Answer=c("Not automatically. It only means the score is higher than about 90% of this study sample.","No. Diagnostic classification requires an external criterion and independently validated threshold.","Because a group comparison is interpretable only when the score has sufficiently comparable measurement meaning across groups.","SEM expresses uncertainty/precision around the observed score; percentile rank alone does not show measurement error.","No. MDC95 concerns measurement error; MIC concerns importance to participants/clinicians or another external anchor.","A minimal important individual change may be smaller than measurement error, so it cannot be identified confidently for one person even if group-level responsiveness exists."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"07_Teaching_Notes",teach,"#178F8F")
  openxlsx::saveWorkbook(wb,report,overwrite=TRUE)
  writeLines(qv_int_results_text(),text,useBytes=TRUE)
  figs<-qv_save_interpretability_figures(input_file)
  list(report_file=report,results_file=text,figures=figs)
}
