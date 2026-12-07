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
# QuestionnaireValidator - Module 9 report: Criterion + Known-Groups Validity
# ==============================================================================

qv_cg_results_text <- function() {
  crit_txt <- if(!is.null(QV$criterion_results) && nrow(QV$criterion_results)) paste(vapply(seq_len(nrow(QV$criterion_results)),function(i){z<-QV$criterion_results[i,]; est<-if(z$Criterion_Type=="Binary")paste0("AUC=",sprintf("%.2f",z$Estimate))else paste0("r=",sprintf("%.2f",z$Estimate));paste0(z$Questionnaire_Score," ↔ ",z$Criterion_Variable," (",z$Criterion_Type,"): ",est," [95% CI ",sprintf("%.2f",z$CI95_Low),", ",sprintf("%.2f",z$CI95_High),"] — ",z$Hypothesis_Result)},character(1)),collapse="; ") else "not available"
  kg_txt<-if(!is.null(QV$known_groups_results)&&nrow(QV$known_groups_results)) paste(vapply(seq_len(nrow(QV$known_groups_results)),function(i){z<-QV$known_groups_results[i,]; est<-if(is.finite(z$Effect_Size))paste0(z$Effect_Size_Type,"=",sprintf("%.2f",z$Effect_Size)) else "not evaluated"; paste0(z$Questionnaire_Score," ↔ ",z$Grouping_Variable," (",z$Group_Type,"): ",est," — ",z$Hypothesis_Result)},character(1)),collapse="; ") else "not available"
  paste0("Criterion validity: ",crit_txt,". Overall criterion decision: ",QV$criterion_decision,". Binary criteria use ROC/AUC with 0/1 coding; ordinal criteria use Spearman association; continuous criteria use Pearson correlation with simple linear-regression diagnostics. Expected direction and magnitude are interpreted together. Known-groups hypotheses use the v2.2 DATA + PLAN architecture with Binary, Nominal, and Ordinal branches. Results: ",kg_txt,". Overall known-groups teaching decision: ",QV$known_groups_decision,".")
}

qv_cg_save_figures <- function(input_file) {
  outdir<-file.path(qv_output_dir(input_file),"Figures");dir.create(outdir,recursive=TRUE,showWarnings=FALSE);files<-character()
  if(nrow(QV$criterion_roc_summary)){
    d<-QV$criterion_roc_summary;d$Score<-gsub("^Score_","",d$Final_Score)
    p<-ggplot2::ggplot(d,ggplot2::aes(x=AUC,y=reorder(Score,AUC)))+ggplot2::geom_point(size=3)+ggplot2::geom_errorbar(ggplot2::aes(xmin=AUC_CI95_Low,xmax=AUC_CI95_High),orientation="y",width=.15)+ggplot2::geom_vline(xintercept=.5,linetype=3)+ggplot2::geom_vline(xintercept=qv_cg_num_setting("Criterion_Min_AUC",.70),linetype=2)+ggplot2::coord_cartesian(xlim=c(.45,1))+ggplot2::labs(title="Criterion validity: ROC AUC",subtitle="AUC with bootstrap 95% CI; .70 line is a teaching hypothesis threshold",x="AUC",y=NULL)+ggplot2::theme_minimal(base_size=11)
    f<-file.path(outdir,"Figure_31_Criterion_ROC_AUC.png");ggplot2::ggsave(f,p,width=9,height=5.5,dpi=320);files<-c(files,f)
  }
  if(nrow(QV$criterion_roc_summary)){
    d<-QV$criterion_roc_summary[,c("Final_Score","Sensitivity","Specificity","PPV","NPV")];long<-reshape(d,direction="long",varying=c("Sensitivity","Specificity","PPV","NPV"),v.names="Value",timevar="Metric",times=c("Sensitivity","Specificity","PPV","NPV"));long$Score<-gsub("^Score_","",long$Final_Score)
    # Extreme sample-derived thresholds can make PPV/NPV undefined. Those cells are
    # retained in the Excel diagnostics but omitted from the figure explicitly so
    # ggplot does not emit a misleading missing-point warning.
    long_plot<-long[is.finite(suppressWarnings(as.numeric(long$Value))),,drop=FALSE]
    p<-ggplot2::ggplot(long_plot,ggplot2::aes(x=Value,y=reorder(Score,Value),shape=Metric))+ggplot2::geom_point(size=2.6,position=ggplot2::position_dodge(width=.45),na.rm=TRUE)+ggplot2::coord_cartesian(xlim=c(0,1))+ggplot2::labs(title="Youden diagnostic operating characteristics",subtitle="Sample-dependent threshold diagnostics — not clinical cut-offs",x="Proportion",y=NULL,shape=NULL)+ggplot2::theme_minimal(base_size=11)
    f<-file.path(outdir,"Figure_32_Criterion_Operating_Characteristics.png");ggplot2::ggsave(f,p,width=9,height=6,dpi=320);files<-c(files,f)
  }
  if(!is.null(QV$known_groups_results)&&nrow(QV$known_groups_results)){
    d<-QV$known_groups_results[is.finite(QV$known_groups_results$Effect_Size),,drop=FALSE]
    if(nrow(d)){
      d$Label<-paste0(d$Questionnaire_Score," ↔ ",d$Grouping_Variable)
      p<-ggplot2::ggplot(d,ggplot2::aes(x=Effect_Size,y=reorder(Label,Effect_Size),shape=Group_Type))+ggplot2::geom_point(size=3)+ggplot2::geom_errorbar(ggplot2::aes(xmin=Effect_CI95_Low,xmax=Effect_CI95_High),orientation="y",width=.15)+ggplot2::geom_vline(xintercept=0,linetype=2)+ggplot2::labs(title="Known-groups validity: hypothesis effect sizes",subtitle="Effect metric depends on group type; interpret with the reported reference and expected pattern",x="Effect estimate",y=NULL,shape="Group type")+ggplot2::theme_minimal(base_size=11)
      f<-file.path(outdir,"Figure_33_Known_Groups_Effect_Sizes.png");ggplot2::ggsave(f,p,width=9,height=5.5,dpi=320);files<-c(files,f)
    }
  }
  if(!is.null(QV$known_groups_descriptives)&&nrow(QV$known_groups_descriptives)){
    d<-QV$known_groups_descriptives;d$Label<-paste0(gsub("^Score_","",d$Final_Score)," ↔ ",d$Grouping_Variable)
    # The combined profile can legitimately contain >6 distinct group labels across
    # several hypotheses. ggplot2's default discrete-shape scale warns above six, so
    # provide an explicit reusable palette while preserving shape-based distinction.
    group_levels<-unique(as.character(d$Group));shape_pool<-c(16,17,15,18,3,7,8,4,9,10,11,12,13,14,0,1,2,5,6)
    shape_values<-setNames(rep(shape_pool,length.out=length(group_levels)),group_levels)
    p<-ggplot2::ggplot(d,ggplot2::aes(x=Mean,y=reorder(Label,Mean),shape=Group))+ggplot2::geom_point(size=2.8,position=ggplot2::position_dodge(width=.5),na.rm=TRUE)+ggplot2::scale_shape_manual(values=shape_values,drop=FALSE)+ggplot2::labs(title="Known-groups score profiles",subtitle="Group means are descriptive; confirmatory conclusions follow each prespecified DATA + PLAN hypothesis",x="Mean final score",y=NULL,shape="Group")+ggplot2::theme_minimal(base_size=11)
    f<-file.path(outdir,"Figure_34_Known_Groups_Profile.png");ggplot2::ggsave(f,p,width=9,height=5.8,dpi=320);files<-c(files,f)
  }
  files
}

qv_write_criterion_known_groups_report <- function(input_file) {
  outdir<-qv_output_dir(input_file);dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  report_file<-file.path(outdir,"10_Criterion_Known_Groups_Validity_Report.xlsx");text_file<-file.path(outdir,"10_Validity_Results_Draft.txt")
  wb<-openxlsx::createWorkbook()
  qv_add_styled_sheet(wb,"00_Summary",QV$criterion_known_groups_summary,"#6A5D7B")
  qv_add_styled_sheet(wb,"01_Criterion_Hypotheses",if(!is.null(QV$criterion_results)&&nrow(QV$criterion_results))QV$criterion_results else data.frame(Message="Criterion validity unavailable."),"#6A5D7B")
  qv_add_styled_sheet(wb,"02_Binary_ROC_AUC",if(nrow(QV$criterion_roc_summary))QV$criterion_roc_summary else data.frame(Message="No binary criterion hypotheses."),"#6A5D7B")
  best_thr<-if(nrow(QV$criterion_roc_summary)) QV$criterion_roc_summary[,intersect(c("Hypothesis_ID","Questionnaire_Score","Criterion_Variable","Youden_Threshold","Sensitivity","Specificity","PPV","NPV","Youden_J","Cutpoint_Interpretation"),names(QV$criterion_roc_summary)),drop=FALSE] else data.frame(Message="Threshold diagnostics unavailable.")
  qv_add_styled_sheet(wb,"03_Binary_Thresholds",best_thr,"#6A5D7B")
  threshold_grid <- if(nrow(QV$criterion_thresholds)) {d<-QV$criterion_thresholds;for(nm in intersect(c("Threshold","Sensitivity","Specificity","PPV","NPV","Accuracy","Youden_J"),names(d)))d[[nm]]<-round(as.numeric(d[[nm]]),4);d} else data.frame(Message="Threshold grid unavailable.")
  qv_add_styled_sheet(wb,"04_All_Thresholds",threshold_grid,"#6A5D7B")
  qv_add_styled_sheet(wb,"05_Ordinal_Continuous",if(nrow(QV$criterion_association_summary))QV$criterion_association_summary else data.frame(Message="No ordinal/continuous criterion hypotheses."),"#6A5D7B")
  qv_add_styled_sheet(wb,"06_Known_Groups",if(nrow(QV$known_groups_results))QV$known_groups_results else data.frame(Message="Known-groups analysis unavailable."),"#6A5D7B")
  qv_add_styled_sheet(wb,"07_Group_Descriptives",if(nrow(QV$known_groups_descriptives))QV$known_groups_descriptives else data.frame(Message="Group descriptives unavailable."),"#6A5D7B")
  methods<-data.frame(Topic=c("Criterion plan","Binary criterion coding","Binary criterion analysis","Ordinal criterion coding","Ordinal criterion analysis","Continuous criterion analysis","Expected direction","Magnitude reference","ROC cut-point","P values","Automatic changes"),Program_Behaviour=c("Each 05A row links one final questionnaire score to one criterion variable.","Requires 0=criterion negative and 1=criterion positive.","ROC/AUC with bootstrap 95% CI; score orientation follows the prespecified expected direction.","Requires increasing numeric codes such as 1<2<3.","Spearman correlation with bootstrap 95% CI.","Pearson correlation with bootstrap 95% CI plus simple linear-regression slope and R-squared as diagnostics.","Positive, Negative, or Not prespecified. Without prespecification the analysis is descriptive/review rather than confirmatory.","AUC >= .70 for binary and |correlation| >= .30 for ordinal/continuous are QVal teaching/review heuristics, not universal validity laws.","Youden threshold is sample-dependent and not a clinical cut-off without external validation.","Reported as supplementary evidence; direction and magnitude drive the validity conclusion.","No item, score, factor or threshold is changed automatically."),Scientific_Principle=c("Criterion validity is hypothesis-specific, not one generic test for the entire questionnaire.","The positive class must be unambiguous for ROC interpretation.","AUC quantifies discrimination; confidence intervals quantify precision.","Ordered coding is necessary for an ordinal association to have interpretable direction.","Rank-based association respects ordered levels without assuming equal spacing.","Correlation quantifies association; regression provides an interpretable supplementary linear diagnostic.","Direction should ideally be prespecified before looking at the results.","Context matters; thresholds are review aids rather than universal pass/fail rules.","Clinical decision thresholds require independent validation and consideration of consequences.","Statistical significance alone does not establish criterion validity.","Researcher judgement remains central."),stringsAsFactors=FALSE)
  kg_methods<-data.frame(Topic=c("Known-groups input","Binary known groups","Nominal known groups","Ordinal known groups","Known-groups decisions"),Program_Behaviour=c("Each 06A row links one final questionnaire score to one grouping variable from 06_KNOWN_GROUPS_DATA.","Requires 0/1 coding and a prespecified higher-scoring group; uses Welch t/Hedges g or Mann-Whitney/rank-biserial r according to score distribution diagnostics.","Requires three or more unordered groups; uses Welch one-way ANOVA or Kruskal-Wallis and reports eta-squared as the omnibus effect magnitude.","Requires increasing numeric codes such as 1 < 2 < 3; uses a Spearman ordered-group trend with bootstrap CI.","Direction/pattern and effect magnitude are primary. Omnibus or pairwise p values are supplementary and do not alone establish validity."),Scientific_Principle=c("Known-groups validity is hypothesis-specific.","Binary contrasts need an interpretable a priori direction.","Nominal groups have no natural ordering, so the core course evaluates an omnibus difference rather than inventing pairwise directions.","Ordinal coding provides the prespecified order needed to evaluate monotonic score trends.","Validity is not defined by statistical significance alone."),stringsAsFactors=FALSE)
  methods<-rbind(methods,kg_methods)
  qv_add_styled_sheet(wb,"08_Method_Notes",methods,"#6A5D7B")
  openxlsx::saveWorkbook(wb,report_file,overwrite=TRUE)
  if(!file.exists(report_file)) stop("QVal could not write the expected criterion/known-groups workbook: ",report_file,call.=FALSE)
  writeLines(c("CRITERION & KNOWN-GROUPS VALIDITY — AUTOMATIC RESULTS DRAFT","===========================================================","",qv_cg_results_text(),"","Teaching note: criterion and known-groups validity follow the v2.2 DATA + PLAN architecture. Known-groups hypotheses support Binary, Nominal and Ordinal grouping variables; QVal does not invent a scientific direction or ordering that was not specified in the plan."),text_file,useBytes=TRUE)
  if(!file.exists(text_file)) stop("QVal could not write the expected criterion/known-groups text report: ",text_file,call.=FALSE)
  figs<-qv_cg_save_figures(input_file)
  list(report_file=report_file,text_file=text_file,figure_files=figs)
}
