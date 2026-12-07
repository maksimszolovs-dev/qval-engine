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
# QuestionnaireValidator - Module 8 reporting
# ==============================================================================

qv_cv_matrix_df <- function(M, diag_label=NULL) {
  if (is.null(M)) return(data.frame(Message="Matrix unavailable."))
  d <- data.frame(Row=rownames(M),round(M,4),check.names=FALSE,stringsAsFactors=FALSE)
  d
}

qv_cv_results_text <- function() {
  conv <- if(!is.null(QV$construct_external) && is.data.frame(QV$construct_external)) QV$construct_external[QV$construct_external$Family=="Convergent",,drop=FALSE] else data.frame()
  disc <- if(!is.null(QV$construct_external) && is.data.frame(QV$construct_external)) QV$construct_external[QV$construct_external$Family=="External discriminant",,drop=FALSE] else data.frame()
  fmt <- function(x) {
    if (!nrow(x)) return("not available")
    paste(vapply(seq_len(nrow(x)),function(i) paste0(x$Questionnaire_Score[i]," ↔ ",x$External_Variable[i],": r=",sprintf("%.2f",x$Estimate[i])," [95% CI ",sprintf("%.2f",x$CI95_Low[i]),", ",sprintf("%.2f",x$CI95_High[i]),"] — ",x$Hypothesis_Result[i]),character(1)),collapse="; ")
  }
  single_factor <- !is.null(QV$final_score_map) && is.data.frame(QV$final_score_map) && nrow(QV$final_score_map)==1L
  htmax <- if (!single_factor && !is.null(QV$construct_htmt) && is.data.frame(QV$construct_htmt) && nrow(QV$construct_htmt)) max(QV$construct_htmt$HTMT,na.rm=TRUE) else NA_real_
  avetxt <- if (!is.null(QV$construct_ave_cr) && is.data.frame(QV$construct_ave_cr) && nrow(QV$construct_ave_cr)) paste0("AVE ranged from ",sprintf("%.3f",min(QV$construct_ave_cr$AVE,na.rm=TRUE))," to ",sprintf("%.3f",max(QV$construct_ave_cr$AVE,na.rm=TRUE)),".") else "AVE was unavailable."
  internal_txt <- if(single_factor) {
    "HTMT and Fornell-Larcker internal discriminant-validity comparisons were not applicable because the final measurement model contained a single factor."
  } else {
    paste0("HTMT was evaluated across final subscales",ifelse(is.finite(htmax),paste0(" and the maximum HTMT was ",sprintf("%.3f",htmax)),""),". Fornell-Larcker was reported as a supplementary diagnostic rather than a stand-alone decision rule.")
  }
  layer_txt <- if(qv_is_revised_posthoc()) " In REVISED_POST_HOC, AVE, CR, latent-factor correlations and Fornell-Larcker are model-based outputs from the current refined CFA; AVE and CR summarize primary indicators only. HTMT and external construct-validity hypotheses are score/item-group based and use the final primary factor assignment. Thus exclusions and reassignments can change the scored results directly, whereas residual covariances and targeted secondary loadings remain structural parameters and do not by themselves duplicate an item across scores." else ""
  paste0(
    "Construct validity was evaluated only after the final ",length(QV$final_items),"-item scoring structure had been established. External hypotheses were tested using ",tools::toTitleCase(qv_cv_correlation_method())," correlations with bootstrap 95% confidence intervals; these external variables had not been used for item reduction or CFA model modification. Convergent results: ",fmt(conv),". External discriminant results: ",fmt(disc),". ",
    avetxt," ",internal_txt,layer_txt," Overall teaching decision: ",QV$construct_decision,". No item, factor, or residual covariance was modified automatically in response to these validity results."
  )
}

qv_save_cv_figures <- function(input_file) {
  outdir <- file.path(qv_output_dir(input_file),"Figures"); dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  files <- character()
  if (!is.null(QV$construct_external) && nrow(QV$construct_external)) {
    d<-QV$construct_external
    d<-d[is.finite(suppressWarnings(as.numeric(d$Estimate))) & is.finite(suppressWarnings(as.numeric(d$CI95_Low))) & is.finite(suppressWarnings(as.numeric(d$CI95_High))),,drop=FALSE]
    if(nrow(d)) {
      d$Label<-paste(d$Questionnaire_Score,d$External_Variable,d$Family,sep=" — ")
      p<-ggplot2::ggplot(d,ggplot2::aes(x=Estimate,y=reorder(Label,Estimate)))+ggplot2::geom_point(size=2.8)+ggplot2::geom_errorbar(ggplot2::aes(xmin=CI95_Low,xmax=CI95_High),orientation="y",width=.15)+ggplot2::geom_vline(xintercept=0,linetype=2)+ggplot2::labs(title="External construct-validity hypotheses",subtitle="Effect size with bootstrap 95% CI; hypothesis decisions use prespecified direction/magnitude rules",x=paste0(tools::toTitleCase(qv_cv_correlation_method())," correlation"),y=NULL)+ggplot2::theme_minimal(base_size=11)
      f<-file.path(outdir,"Figure_27_External_Construct_Validity.png"); ggplot2::ggsave(f,p,width=10,height=7,dpi=320); files<-c(files,f)
    }
  }
  if (!is.null(QV$construct_htmt) && nrow(QV$construct_htmt)) {
    d<-QV$construct_htmt; d$Pair<-paste(d$Domain_1,d$Domain_2,sep=" ↔ ")
    p<-ggplot2::ggplot(d,ggplot2::aes(x=HTMT,y=reorder(Pair,HTMT)))+ggplot2::geom_point(size=3)+ggplot2::geom_vline(xintercept=.85,linetype=2)+ggplot2::geom_vline(xintercept=.90,linetype=3)+ggplot2::coord_cartesian(xlim=c(0,1))+ggplot2::labs(title="HTMT discriminant-validity diagnostic",subtitle=".85 and .90 lines are review heuristics, not universal pass/fail rules",x="HTMT",y=NULL)+ggplot2::theme_minimal(base_size=11)
    f<-file.path(outdir,"Figure_28_HTMT.png"); ggplot2::ggsave(f,p,width=9,height=5.5,dpi=320); files<-c(files,f)
  }
  if (!is.null(QV$construct_ave_cr) && nrow(QV$construct_ave_cr)) {
    d<-QV$construct_ave_cr
    p<-ggplot2::ggplot(d,ggplot2::aes(x=AVE,y=reorder(Factor,AVE)))+ggplot2::geom_point(size=3)+ggplot2::geom_vline(xintercept=.50,linetype=2)+ggplot2::coord_cartesian(xlim=c(0,1))+ggplot2::labs(title="Average variance extracted (AVE)",subtitle=".50 is shown as a conventional review heuristic; interpretation is integrated with loadings and CR",x="AVE",y=NULL)+ggplot2::theme_minimal(base_size=11)
    f<-file.path(outdir,"Figure_29_AVE.png"); ggplot2::ggsave(f,p,width=8,height=5,dpi=320); files<-c(files,f)
  }
  if (!is.null(QV$construct_factor_cor) && is.matrix(QV$construct_factor_cor) && nrow(QV$construct_factor_cor) >= 2L) {
    M<-QV$construct_factor_cor; d<-as.data.frame(as.table(M),stringsAsFactors=FALSE); names(d)<-c("Factor_1","Factor_2","Correlation")
    p<-ggplot2::ggplot(d,ggplot2::aes(x=Factor_1,y=Factor_2,fill=Correlation))+ggplot2::geom_tile()+ggplot2::geom_text(ggplot2::aes(label=sprintf("%.2f",Correlation)),size=3.3)+ggplot2::scale_fill_gradient2(limits=c(-1,1),midpoint=0)+ggplot2::labs(title="Final latent-factor correlations",x=NULL,y=NULL,fill="r")+ggplot2::theme_minimal(base_size=10)+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=35,hjust=1))
    f<-file.path(outdir,"Figure_30_Final_Factor_Correlations.png"); ggplot2::ggsave(f,p,width=8,height=7,dpi=320); files<-c(files,f)
  }
  files
}

qv_write_construct_validity_report <- function(input_file) {
  outdir<-qv_output_dir(input_file); dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  report_file<-file.path(outdir,"09_Construct_Validity_Report.xlsx")
  text_file<-file.path(outdir,"09_Construct_Validity_Results_Draft.txt")
  wb<-openxlsx::createWorkbook()
  qv_add_styled_sheet(wb,"00_Summary",QV$construct_summary,"#4D7288")
  qv_add_styled_sheet(wb,"01_External_Hypotheses",if(nrow(QV$construct_external)) QV$construct_external else data.frame(Message="External construct-validity variables were not available."),"#4D7288")
  qv_add_styled_sheet(wb,"02_AVE_CR",if(nrow(QV$construct_ave_cr)) QV$construct_ave_cr else data.frame(Message="AVE/CR unavailable."),"#4D7288")
  qv_add_styled_sheet(wb,"03_HTMT_Pairs",if(!is.null(QV$construct_htmt) && is.data.frame(QV$construct_htmt) && nrow(QV$construct_htmt)) QV$construct_htmt else data.frame(Message=if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)==1L) "NOT APPLICABLE — SINGLE FACTOR" else "HTMT unavailable."),"#4D7288")
  qv_add_styled_sheet(wb,"04_HTMT_Matrix",qv_cv_matrix_df(QV$construct_htmt_matrix),"#4D7288")
  qv_add_styled_sheet(wb,"05_Factor_Correlations",qv_cv_matrix_df(QV$construct_factor_cor),"#4D7288")
  qv_add_styled_sheet(wb,"06_Fornell_Larcker",if(!is.null(QV$construct_fornell) && is.data.frame(QV$construct_fornell) && nrow(QV$construct_fornell)) QV$construct_fornell else data.frame(Message=if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)==1L) "NOT APPLICABLE — SINGLE FACTOR" else "Fornell-Larcker unavailable."),"#4D7288")
  qv_add_styled_sheet(wb,"07_FL_Matrix",qv_cv_matrix_df(QV$construct_fornell_matrix),"#4D7288")
  methods<-data.frame(Topic=c("Timing","External hypothesis plan","External convergent validity","External discriminant validity","Confidence intervals","Hypothesis decision","AVE / CR indicator set","HTMT","Factor correlations","Fornell-Larcker","REVISED_POST_HOC scoring layer","Automatic changes"),Program_Behaviour=c("Runs only after final scoring/structural validation.","Reads each prespecified row from 04A_CONSTRUCT_HYPOTHESES. Questionnaire_Score may be Total score or any final Domain; External_Variable is read from 04_CONSTRUCT_VALIDITY_DATA.","For each Convergent row, tests the prespecified direction and requires |r| to meet or exceed that row's Magnitude_Threshold.","For each Discriminant row, tests any prespecified direction and requires |r| to remain below that row's Magnitude_Threshold.","Uses nonparametric bootstrap 95% intervals for external correlations; default 1000 iterations.","Judges the prespecified direction and magnitude for each hypothesis row; p value is reported but does not define support.","Calculated from standardized primary loadings in the final CFA. In REVISED_POST_HOC, targeted secondary loadings remain in model estimation but are not counted as additional scored indicators.",if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)==1L) "Not applicable for a single-factor instrument because there is no pair of internal constructs to discriminate." else "Calculated from final ordinal-item polychoric correlations using the final primary item grouping; <.85 supportive, .85-.89 review, >=.90 strong review by default teaching heuristics.","Taken from the final correlated CFA latent-variable correlation matrix, so active residual covariances and targeted secondary loadings are part of the fitted structural model.",if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)==1L) "Not applicable for a single-factor instrument because there are no between-factor correlations to compare." else "sqrt(AVE) from primary indicators is compared with absolute latent factor correlations from the final refined CFA.",if(qv_is_revised_posthoc()) "Unit-weighted scores are defined by retained items and researcher-specified primary factor assignments. A targeted secondary loading does not place an item into two scored subscales." else "Not applicable outside REVISED_POST_HOC.","No item/factor/residual covariance is changed automatically."),Scientific_Principle=c("Validity evidence should evaluate a finalized score rather than guide hidden item optimization.","Prespecified score–external-variable pairs make construct-validity claims explicit and auditable.","Convergent validity is hypothesis-driven evidence of association with a theoretically related construct.","Discriminant validity requires limited association with theoretically distinct constructs.","Precision matters in addition to point estimates.","Statistical significance is sample-size dependent and is not a validity criterion by itself.","AVE and CR should represent the same primary indicators that define the scored construct while the full structural model can still include complexity parameters.","HTMT evaluates cross-construct item associations relative to within-construct associations.","Very high factor correlations can challenge distinct subscale interpretation.","Fornell-Larcker is retained for transparency but should not override HTMT and substantive evidence.","Structural complexity and practical scoring are related but not identical decisions.","Scientific interpretation remains a human responsibility."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"08_Method_Notes",methods,"#4D7288")
  teaching<-data.frame(Question=c("Why not use p < .05 as validity?","Why test hypotheses decided in advance?","Why can AVE < .50 coexist with acceptable CR?","Which is more important: HTMT or Fornell-Larcker?","Can a failed validity hypothesis delete an item?"),Answer=c("A tiny correlation can become statistically significant in a large sample; construct validity concerns expected direction and magnitude.","Prespecification reduces selective interpretation and turns validity into a falsifiable test of theory.","AVE is stricter about average explained item variance, while CR reflects reliability of the composite; both should be interpreted with loadings and content.","Neither is absolute. HTMT is usually the more sensitive diagnostic; Fornell-Larcker is reported as supplementary evidence.","No. A validity result concerns the score/construct. Item changes require a new documented measurement-development decision and ideally new validation data."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"09_Teaching_Notes",teaching,"#4D7288")
  openxlsx::saveWorkbook(wb,report_file,overwrite=TRUE)
  writeLines(c("CONSTRUCT VALIDITY — AUTOMATIC RESULTS DRAFT","============================================","",qv_cv_results_text(),"","Teaching note: construct validity is hypothesis-driven; effect magnitude and precision matter more than statistical significance alone."),text_file,useBytes=TRUE)
  figures<-qv_save_cv_figures(input_file)
  list(report_file=report_file,text_file=text_file,figure_files=figures)
}
