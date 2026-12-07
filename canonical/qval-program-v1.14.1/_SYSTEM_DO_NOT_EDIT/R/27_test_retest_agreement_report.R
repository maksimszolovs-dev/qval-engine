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
# QuestionnaireValidator v1.12.0 - Module 10 Test-Retest reporting
# ==============================================================================

qv_tr_write_sheet <- function(wb,name,x) {
  qv_add_styled_sheet(wb,name,x,"#2F6F73")
}

qv_tr_results_text <- function() {
  r<-QV$test_retest_reliability; a<-QV$test_retest_agreement
  parts<-character()
  if(nrow(r)) for(i in seq_len(nrow(r))) parts<-c(parts,paste0(r$Score[i],": ICC=",sprintf("%.2f",r$ICC[i])," [95% CI ",sprintf("%.2f",r$ICC_CI95_Low[i]),", ",sprintf("%.2f",r$ICC_CI95_High[i]),"], SEM=",sprintf("%.2f",r$SEM[i]),", MDC95=",sprintf("%.2f",r$MDC95[i])," (",sprintf("%.1f",r$MDC95_Percent_Native_Range[i]),"% of native score range) — ",r$ICC_Assessment[i]))
  agr<-character(); if(nrow(a)) for(i in seq_len(nrow(a))) agr<-c(agr,paste0(a$Score[i],": mean change=",sprintf("%.2f",a$Mean_Change_T2_minus_T1[i])," [95% CI ",sprintf("%.2f",a$Change_CI95_Low[i]),", ",sprintf("%.2f",a$Change_CI95_High[i]),"], LoA ",sprintf("%.2f",a$Lower_LoA[i])," to ",sprintf("%.2f",a$Upper_LoA[i])))
  paste0(
    "TEST-RETEST RELIABILITY, MEASUREMENT ERROR & AGREEMENT — AUTOMATIC RESULTS DRAFT\n",
    "==========================================================================\n\n",
    "Test-retest reliability was evaluated only after the final scoring structure had been established. Final scores were reconstructed independently at T1 and T2 using the same retained items, reverse scoring and minimum-completion rules. The primary reliability coefficient was ICC(A,1), equivalent to ICC(2,1): a two-way random-effects, absolute-agreement, single-measure formulation, with F-based 95% confidence intervals (McGraw & Wong, 1996); participant bootstrap intervals are retained as a secondary check.\n\n",
    "Score-level results: ",paste(parts,collapse="; "),". Overall teaching decision: ",QV$test_retest_decision,".\n\n",
    "Agreement results were evaluated separately from relative reliability: ",paste(agr,collapse="; "),". Bland-Altman limits of agreement are descriptive sample-level agreement limits and should be judged against clinically or substantively acceptable change. Proportional bias is additionally screened by regression of T2-T1 differences on participant means; slope, 95% CI and p value are retained in the technical agreement table.\n\n",
    "SEM was calculated for absolute agreement from the two-way ANOVA variance components, SEM(agreement) = sqrt(occasion variance + error variance) (de Vet et al., 2006), and MDC95 as 1.96 × sqrt(2) × SEM(agreement). SEM(consistency), which excludes systematic T1–T2 change, is reported alongside. Item-level quadratic weighted kappa is provided only as a supplementary diagnostic and does not override score-level ICC evidence. No item or score definition was modified automatically.\n\n",
    "Teaching note: high ICC does not imply perfect agreement; reliability, systematic change and absolute measurement error answer different questions."
  )
}

qv_create_test_retest_outputs <- function(input_file) {
  out<-qv_output_dir(input_file);dir.create(out,showWarnings=FALSE,recursive=TRUE);figdir<-file.path(out,"Figures");dir.create(figdir,showWarnings=FALSE,recursive=TRUE)
  wb<-openxlsx::createWorkbook();qv_tr_write_sheet(wb,"00_Summary",QV$test_retest_summary);qv_tr_write_sheet(wb,"00B_Interval_Summary",if(!is.null(QV$test_retest_interval_summary))QV$test_retest_interval_summary else data.frame(Message="Interval context unavailable."));qv_tr_write_sheet(wb,"00C_Interval_Detail",if(!is.null(QV$test_retest_interval))QV$test_retest_interval else data.frame(Message="Interval context unavailable."));qv_tr_write_sheet(wb,"01_Score_Reliability",QV$test_retest_reliability);qv_tr_write_sheet(wb,"02_Agreement_Bland_Altman",QV$test_retest_agreement);qv_tr_write_sheet(wb,"03_Item_Weighted_Kappa",QV$test_retest_item_kappa)
  notes<-data.frame(Topic=c("ICC formulation","ICC interpretation","SEM","MDC95","Test-retest interval","Bland-Altman","Proportional bias","Heteroscedasticity review","Weighted kappa","Decision principle"),Note=c("ICC(A,1) / ICC(2,1): two-way random-effects, absolute agreement, single measurement; F-based 95% CI (McGraw & Wong, 1996), bootstrap CI secondary.","Teaching heuristics: <.50 poor/review; .50-.74 moderate; .75-.89 good; >=.90 excellent. The label follows the point estimate; the 95% CI span is reported alongside (Koo & Li, 2016).","SEM(agreement) = sqrt(occasion variance + error variance) from the two-way ANOVA; includes systematic T1–T2 shift. SEM(consistency) = sqrt(error variance). Native score units.","MDC95 = 1.96 × sqrt(2) × SEM(agreement); change larger than MDC95 is unlikely to be explained by measurement error alone under the model assumptions.","Input Architecture v2.2 keeps 09_TEST_RETEST intentionally minimal (ID, Time, Items). Test-retest interval timing is therefore treated as study-design context documented outside the QVal calculation workbook.","Mean T2−T1 change and 95% limits of agreement are reported separately from ICC. Statistical significance of mean change is not the main agreement criterion.","Proportional bias is screened by regressing T2−T1 differences on the participant mean; slope, 95% CI and p value are reported as a review diagnostic.","A technical heteroscedasticity screen regresses absolute centered T2−T1 differences on the participant mean. It remains in Excel unless a reviewer/investigator chooses to report it.","Quadratic weighted kappa is supplementary for retained ordinal items; the primary reliability target is the final scale/subscale score.","No ICC, kappa, SEM, MDC or Bland-Altman result automatically changes the validated scoring structure."),stringsAsFactors=FALSE);qv_tr_write_sheet(wb,"04_Method_Notes",notes)
  teach<-data.frame(Question=c("Can ICC be high when T2 is systematically higher?","Does a non-significant paired t-test prove agreement?","Is MDC95 a clinical minimal important change?","Should items be deleted to maximize kappa?"),Answer=c("Yes. ICC reflects reliability/rank ordering and absolute agreement formulation penalizes some systematic differences, but Bland-Altman and mean change must still be inspected.","No. Agreement is about the magnitude and spread of differences, not merely whether the mean difference is statistically significant.","No. MDC95 is a measurement-error threshold. Minimal important change requires separate anchor/distribution evidence.","No. Item-level kappa is supplementary; item retention is based on the established measurement model and cumulative evidence."),stringsAsFactors=FALSE);qv_tr_write_sheet(wb,"05_Teaching_Notes",teach)
  xfile<-file.path(out,"11_Test_Retest_Agreement_Report.xlsx");openxlsx::saveWorkbook(wb,xfile,overwrite=TRUE)
  txt<-qv_tr_results_text();tfile<-file.path(out,"11_Test_Retest_Agreement_Results_Draft.txt");writeLines(txt,tfile,useBytes=TRUE)
  # Figures are supplementary; plotting failure must not invalidate the report files.
  tryCatch({
  r<-QV$test_retest_reliability
  if(nrow(r)){
    p<-ggplot2::ggplot(r,ggplot2::aes(x=reorder(Score,ICC),y=ICC))+ggplot2::geom_col(width=.65)+ggplot2::geom_errorbar(ggplot2::aes(ymin=ICC_CI95_Low,ymax=ICC_CI95_High),width=.15)+ggplot2::geom_hline(yintercept=c(.5,.75,.9),linetype="dashed",linewidth=.35)+ggplot2::coord_flip()+qv_clean_figure_theme("Test-retest reliability (ICC(A,1))","ICC with bootstrap 95% CI","")+ggplot2::ylim(min(0,min(r$ICC_CI95_Low,na.rm=TRUE)),1)
    ggplot2::ggsave(file.path(figdir,"Figure_35_Test_Retest_ICC.png"),p,width=8,height=5,dpi=320)
    p2<-ggplot2::ggplot(r,ggplot2::aes(x=reorder(Score,MDC95),y=MDC95))+ggplot2::geom_col(width=.65)+ggplot2::coord_flip()+qv_clean_figure_theme("Minimal detectable change (95%)","MDC95 in native score units","")
    ggplot2::ggsave(file.path(figdir,"Figure_36_MDC95.png"),p2,width=8,height=5,dpi=320)
  }
  # Total-score Bland-Altman if available, otherwise first score.
  sl<-QV$test_retest_scores_long; id<-qv_get_setting("ID_Variable","ID");tv<-qv_get_setting("Test_Retest_Time_Variable","Time");t1<-qv_get_setting("Test_Retest_T1_Label","T1");t2<-qv_get_setting("Test_Retest_T2_Label","T2"); scn<-if("Score_Total"%in%names(sl))"Score_Total" else QV$test_retest_reliability$Score[1]
  if(nrow(sl)&&scn%in%names(sl)){
    a<-sl[as.character(sl[[tv]])==t1,c(id,scn),drop=FALSE];b<-sl[as.character(sl[[tv]])==t2,c(id,scn),drop=FALSE];names(a)[2]<-"T1";names(b)[2]<-"T2";w<-merge(a,b,by=id);w$Mean<-(qv_safe_numeric(w$T1)+qv_safe_numeric(w$T2))/2;w$Difference<-qv_safe_numeric(w$T2)-qv_safe_numeric(w$T1);md<-mean(w$Difference,na.rm=TRUE);sdif<-sd(w$Difference,na.rm=TRUE)
    p3<-ggplot2::ggplot(w,ggplot2::aes(x=Mean,y=Difference))+ggplot2::geom_point(alpha=.6)+ggplot2::geom_hline(yintercept=md,linewidth=.5)+ggplot2::geom_hline(yintercept=c(md-1.96*sdif,md+1.96*sdif),linetype="dashed",linewidth=.45)+qv_clean_figure_theme(paste0("Bland-Altman agreement: ",scn),"Mean of T1 and T2","T2 - T1")
    ggplot2::ggsave(file.path(figdir,"Figure_37_Bland_Altman.png"),p3,width=7,height=5.5,dpi=320)
  }
  }, error=function(e) {
    qv_log("REVIEW","Test-retest reliability & agreement","Figure generation","Test-retest Excel/TXT outputs were created, but one or more figures could not be generated.","Keep the valid report files and review the technical figure message.",conditionMessage(e))
  })
  list(report_file=xfile,results_file=tfile)
}
