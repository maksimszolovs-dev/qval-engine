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
# QuestionnaireValidator - Module 7 report
# ==============================================================================

qv_fs_results_text <- function() {
  excluded <- setdiff(as.character(QV$items$Item[toupper(as.character(QV$items$Include))=="YES"]), QV$final_items)
  continuous_mode <- qv_all_items_mode(QV$final_items) == "CONTINUOUS"
  one <- !is.null(QV$final_score_map) && is.data.frame(QV$final_score_map) && nrow(QV$final_score_map)==1L
  reltxt <- paste(vapply(seq_len(nrow(QV$final_reliability)),function(i){
    r<-QV$final_reliability[i,]
    base<-paste0(r$Domain,": alpha=",sprintf("%.3f",r$Cronbach_Alpha))
    if(!continuous_mode && is.finite(r$Ordinal_Alpha)) base<-paste0(base,", ordinal alpha=",sprintf("%.3f",r$Ordinal_Alpha))
    paste0(base,", omega=",sprintf("%.3f",r$McDonalds_Omega),", CR=",sprintf("%.3f",r$Composite_Reliability_CR))
  },character(1)),collapse="; ")
  adaptation_prefix <- if (qv_is_revised_posthoc()) "The revised post-hoc structure is developmental. Reliability is calculated for the final primary scored item sets. Researcher-specified residual covariances and targeted secondary loadings remain active in the structural CFA, but a secondary loading does not place an item into a second unit-weighted score. Composite reliability is derived from the refined CFA using only the primary indicators of each scored factor. " else if (qv_is_adaptation() && isTRUE(QV$adaptation_full_diagnostic_mode)) "The prespecified original structure was not adequately supported by CFA; the following scoring and reliability results are therefore provisional diagnostics rather than evidence that a final scoring structure has been established. " else if (qv_is_adaptation()) "The prespecified original scoring structure was retained because the original measurement model was adequately supported. " else ""
  if(one) {
    paste0(adaptation_prefix,if(qv_is_adaptation() && isTRUE(QV$adaptation_full_diagnostic_mode)) "The diagnostic scoring representation contained " else "The final scoring candidate contained ",length(QV$final_items)," items forming the prespecified one-factor representation. Excluded items were: ",ifelse(length(excluded),paste(excluded,collapse=", "),"none"),". Source responses were not deleted or overwritten. Internal consistency was evaluated in the same full adaptation sample used for the original-model CFA; when CFA fit requires review, these coefficients are diagnostic rather than evidence of structural validity. ",reltxt,". The first-order one-factor CFA directly supports the unit-weighted scale score; a higher-order CFA is not applicable when only one first-order factor exists. Scale-score status: ",QV$total_score_status,". Item-if-deleted statistics are diagnostic only and were not used to optimize reliability mechanically.")
  } else {
    ho_fit <- if(!is.null(QV$higher_order_summary)&&nrow(QV$higher_order_summary)) paste0(" Higher-order fit: CFI=",sprintf("%.3f",QV$higher_order_summary$CFI[1]),", TLI=",sprintf("%.3f",QV$higher_order_summary$TLI[1]),", RMSEA=",sprintf("%.3f",QV$higher_order_summary$RMSEA[1]),", SRMR=",sprintf("%.3f",QV$higher_order_summary$SRMR[1]),".") else ""
    conditional_txt <- if (isTRUE(QV$conditional_scoring_design)) paste0(" Structural eligibility metadata identified conditional domain(s): ",paste(QV$conditional_domains,collapse=", "),". Their scores and reliability estimates are restricted to eligible participants. Completion denominators contain only items applicable to each participant. A common total score was not generated automatically because domain applicability differs across participants.") else ""
    total_explanation <- if (qv_is_adaptation() && toupper(qv_get_setting("Original_Total_Score_Status","UNKNOWN")) != "YES") {
      paste0(" No higher-order total-score model was fitted because the source total-score status was ",toupper(qv_get_setting("Original_Total_Score_Status","UNKNOWN")),"; adaptation data were not used to invent a new total score.")
    } else {
      if(!qv_is_adaptation()) " In NEW, higher-order CFA is not run automatically. A total-score model is an optional investigator-requested analysis considered only after adequate first-order structural support." else paste0(" A separate higher-order CFA was used to evaluate structural evidence for a general factor, but total-score authorization also requires a coherent scoring population.",ho_fit)
    }
    paste0(adaptation_prefix,if(qv_is_adaptation() && isTRUE(QV$adaptation_full_diagnostic_mode)) "The diagnostic scoring representation contained " else "The final scoring candidate contained ",length(QV$final_items)," items across ",nrow(QV$final_score_map)," prespecified subscales. Excluded items were: ",ifelse(length(excluded),paste(excluded,collapse=", "),"none"),". Source responses were not deleted or overwritten. Internal consistency was evaluated in the same full adaptation sample used for the original-model CFA; when CFA fit requires review, these coefficients are diagnostic rather than evidence of structural validity. ",reltxt,".",total_explanation," Total-score status: ",QV$total_score_status,".",conditional_txt," ",if(QV$total_score_status=="PROVISIONALLY SUPPORTED")"The total score is presented as provisionally supported and should still be externally validated." else "The retained subscales remain the primary interpretable scores; no new total score was generated automatically."," Item-if-deleted statistics are diagnostic only and were not used to optimize reliability mechanically.")
  }
}

qv_save_fs_figures <- function(input_file) {
  outdir <- file.path(qv_output_dir(input_file),"Figures"); dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  files <- character()

  # Reliability profile
  if (!is.null(QV$final_reliability) && nrow(QV$final_reliability)) {
    d<-QV$final_reliability
    continuous_mode <- identical(qv_response_mode(QV$final_items), "CONTINUOUS")
    parts <- list(
      data.frame(Domain=d$Domain,Coefficient="Cronbach alpha",Value=d$Cronbach_Alpha),
      data.frame(Domain=d$Domain,Coefficient="McDonald's omega",Value=d$McDonalds_Omega),
      data.frame(Domain=d$Domain,Coefficient="Composite reliability",Value=d$Composite_Reliability_CR)
    )
    if(!continuous_mode) parts <- append(parts,list(data.frame(Domain=d$Domain,Coefficient="Ordinal alpha",Value=d$Ordinal_Alpha)),after=1)
    long<-do.call(rbind,parts); long<-long[is.finite(long$Value),,drop=FALSE]
    p<-ggplot2::ggplot(long,ggplot2::aes(x=Value,y=Domain,shape=Coefficient))+ggplot2::geom_point(size=3,position=ggplot2::position_dodge(width=.45))+ggplot2::geom_vline(xintercept=.70,linetype=2)+ggplot2::coord_cartesian(xlim=c(.5,1))+ggplot2::labs(title=if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)==1L) "Internal consistency of the final scale" else "Final subscale internal consistency",subtitle="Reference line at .70 is a review heuristic, not a universal pass/fail rule",x="Reliability coefficient",y=NULL)+ggplot2::theme_minimal(base_size=12)+ggplot2::theme(legend.position="bottom")
    f<-file.path(outdir,"Figure_23_Final_Reliability_Profile.png"); ggplot2::ggsave(f,p,width=9,height=5,dpi=320); files<-c(files,f)
  }

  # Score distributions
  if (!is.null(QV$final_scores) && nrow(QV$final_scores)) {
    score_cols<-grep("^Score_",names(QV$final_scores),value=TRUE); score_cols<-score_cols[!grepl("_0_100$",score_cols)]
    if (length(score_cols)) {
      long<-do.call(rbind,lapply(score_cols,function(nm)data.frame(Score=nm,Value=QV$final_scores[[nm]],stringsAsFactors=FALSE)))
      long<-long[is.finite(long$Value),]
      p<-ggplot2::ggplot(long,ggplot2::aes(x=Value))+ggplot2::geom_histogram(bins=25,boundary=0)+ggplot2::facet_wrap(~Score,scales="free")+ggplot2::labs(title="Final score distributions",x="Score",y="Participants")+ggplot2::theme_minimal(base_size=11)
      f<-file.path(outdir,"Figure_24_Final_Score_Distributions.png"); ggplot2::ggsave(f,p,width=10,height=7,dpi=320); files<-c(files,f)
    }
  }

  if (!is.null(QV$higher_order_loadings) && nrow(QV$higher_order_loadings)) {
    d<-QV$higher_order_loadings
    p<-ggplot2::ggplot(d,ggplot2::aes(x=Standardized_Loading,y=reorder(First_Order_Factor,Standardized_Loading)))+ggplot2::geom_point(size=3)+ggplot2::geom_vline(xintercept=.50,linetype=2)+ggplot2::coord_cartesian(xlim=c(0,1))+ggplot2::labs(title="Higher-order structural check",subtitle=paste0("Total-score status: ",QV$total_score_status),x="Standardized second-order loading",y=NULL)+ggplot2::theme_minimal(base_size=12)
    f<-file.path(outdir,"Figure_25_Higher_Order_Loadings.png"); ggplot2::ggsave(f,p,width=8,height=4.8,dpi=320); files<-c(files,f)
  }

  if (!is.null(QV$final_decision_log) && nrow(QV$final_decision_log)) {
    d<-QV$final_decision_log; d$Status_Short<-ifelse(grepl("RETAINED",d$Final_Status),"Retained",ifelse(grepl("EXCLUDED",d$Final_Status),"Excluded","Review"))
    d$Item<-factor(d$Item,levels=rev(d$Item))
    p<-ggplot2::ggplot(d,ggplot2::aes(x=Status_Short,y=Item,shape=Status_Short))+ggplot2::geom_point(size=2.5)+ggplot2::labs(title="Final item decision trail",x=NULL,y=NULL)+ggplot2::theme_minimal(base_size=10)+ggplot2::theme(legend.position="none")
    f<-file.path(outdir,"Figure_26_Final_Item_Status.png"); ggplot2::ggsave(f,p,width=7,height=9,dpi=320); files<-c(files,f)
  }
  files
}

qv_write_final_scoring_reliability_report <- function(input_file) {
  outdir<-qv_output_dir(input_file); dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  report_file<-file.path(outdir,"08_Final_Scoring_Reliability_Report.xlsx")
  text_file<-file.path(outdir,"08_Final_Scoring_Reliability_Results_Draft.txt")
  scores_file<-file.path(outdir,"03_Final_Scores.xlsx")

  wb<-openxlsx::createWorkbook()
  qv_add_styled_sheet(wb,"00_Summary",QV$final_scoring_summary,"#2D6A7A")
  qv_add_styled_sheet(wb,"01_Final_Item_Map",QV$final_score_map,"#2D6A7A")
  qv_add_styled_sheet(wb,"02_Development_Decision_Log",QV$final_decision_log,"#2D6A7A")
  qv_add_styled_sheet(wb,"03_Scoring_Rules",QV$final_scoring_rules,"#2D6A7A")
  qv_add_styled_sheet(wb,if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)==1L) "04_Scale_Reliability" else "04_Subscale_Reliability",QV$final_reliability,"#2D6A7A")
  qv_add_styled_sheet(wb,"05_Item_If_Deleted",QV$final_item_if_deleted,"#2D6A7A")
  ho_fit<-if (!is.null(QV$higher_order_summary) && nrow(QV$higher_order_summary)) QV$higher_order_summary else data.frame(Message=if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)==1L) "NOT APPLICABLE — SINGLE FACTOR" else QV$higher_order_reason)
  qv_add_styled_sheet(wb,"06_Higher_Order_Fit",ho_fit,"#2D6A7A")
  ho_ld<-if (!is.null(QV$higher_order_loadings) && nrow(QV$higher_order_loadings)) QV$higher_order_loadings else data.frame(Message=QV$higher_order_reason)
  qv_add_styled_sheet(wb,"07_Higher_Order_Loadings",ho_ld,"#2D6A7A")
  qv_add_styled_sheet(wb,"08_Score_Distributions",QV$final_score_distributions,"#2D6A7A")
  if (!is.null(QV$conditional_scoring_summary) && nrow(QV$conditional_scoring_summary)) qv_add_styled_sheet(wb,"08b_Conditional_Scoring",QV$conditional_scoring_summary,"#A65F00")
  qv_add_styled_sheet(wb,"09_Higher_Order_Syntax",data.frame(Line=strsplit(ifelse(is.na(QV$higher_order_syntax),"Not estimated",QV$higher_order_syntax),"\n",fixed=TRUE)[[1]],stringsAsFactors=FALSE),"#2D6A7A")
  continuous_mode <- identical(qv_response_mode(QV$final_items), "CONTINUOUS")
  one <- !is.null(QV$final_score_map) && nrow(QV$final_score_map)==1L
  methods<-data.frame(Topic=c("Final item set",if(one) "Scale scoring" else "Subscale scoring","Missing items","Cronbach alpha","Ordinal alpha","McDonald's omega","Composite reliability",if(one) "Higher-order CFA" else "Total score","Item-if-deleted"),Program_Behaviour=c("Creates a transparent final candidate from accumulated development + independent CFA evidence; source data stay unchanged.","Uses unit-weighted mean or sum scores according to SETUP; default is mean.","Requires the configured proportion of items applicable to that participant; structural not-applicable items are excluded from the denominator.","Calculated from scored item responses in the independent CFA sample using pairwise item correlations.",if(continuous_mode) "Not calculated for continuous indicators; ordinal alpha is not applicable." else "Calculated from the polychoric correlation matrix of the final ordinal scale/domain.",if(continuous_mode) "Model-based one-factor omega calculated using MLR." else "Model-based one-factor omega calculated using categorical CFA.","Calculated from standardized loadings of the final CFA measurement model.",if(one) "Not applicable. A single first-order factor directly supports the unit-weighted scale score." else if(!qv_is_adaptation()) "Not evaluated automatically in NEW. A higher-order/total-score model is a separate optional analysis after adequate first-order structural support." else "Evaluated separately using a higher-order CFA when the source instrument prespecifies a total score; high reliability alone never authorizes a total score.","Reported as a diagnostic only; items are not removed to maximize alpha."),Scientific_Principle=c("Scoring follows the supported measurement model.","Simple unit weighting is transparent and reproducible unless validated weights are justified.","A scoring rule should be declared and applied consistently.","Alpha is reported but its tau-equivalence assumptions must be remembered.",if(continuous_mode) "Ordinal alpha belongs to ordered categorical indicators and should not be manufactured for continuous/VAS responses." else "Ordinal items can be better represented by polychoric associations.","Omega accommodates unequal factor loadings under a congeneric model.","CR summarizes reliability implied by the final CFA measurement model.",if(one) "A higher-order construct cannot be required when the instrument contains only one first-order factor." else "Multidimensional scales require evidence for a general/higher-order construct before a total score is interpreted.","Reliability optimization is not a substitute for content evidence and structural validity."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"10_Method_Notes",methods,"#2D6A7A")
  teaching<-data.frame(Question=c("Why calculate reliability only now?","Why can alpha be high in a multidimensional questionnaire?","Why are omega and CR included?","Why is Total score checked separately?","Does alpha-if-deleted tell us what to remove?"),Answer=c("Internal consistency is interpretable only after a sufficiently coherent structural score has been identified.","Alpha increases with item number and intercorrelation and does not by itself establish unidimensionality.","They are model-based/congeneric complements to alpha and are less dependent on equal-loading assumptions.","Correlated subscales do not automatically imply that all retained items can be collapsed into one interpretable total score.","No. It is a diagnostic; item retention must integrate content, EFA/CFA evidence and domain coverage."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"11_Teaching_Notes",teaching,"#2D6A7A")
  openxlsx::saveWorkbook(wb,report_file,overwrite=TRUE)

  swb<-openxlsx::createWorkbook(); qv_add_styled_sheet(swb,"Final_Scores",QV$final_scores,"#2D6A7A"); qv_add_styled_sheet(swb,"Scoring_Rules",QV$final_scoring_rules,"#2D6A7A"); openxlsx::saveWorkbook(swb,scores_file,overwrite=TRUE)
  writeLines(c("FINAL SCORING STRUCTURE & INTERNAL CONSISTENCY — AUTOMATIC RESULTS DRAFT","=====================================================================","",qv_fs_results_text(),"",if(!is.null(QV$final_score_map)&&nrow(QV$final_score_map)==1L) "Teaching note: for a unidimensional instrument, the first-order measurement model directly supports the scale score; higher-order CFA is not applicable." else "Teaching note: reliability is interpreted after structural validity; a total score requires separate structural evidence."),text_file,useBytes=TRUE)
  figures<-tryCatch(qv_save_fs_figures(input_file), error=function(e) {
    qv_log("REVIEW","Final scoring & reliability","Figure generation","Final-scoring tables and text were created, but one or more figures could not be generated.","Keep the valid report files and review the technical figure message.",conditionMessage(e)); character()
  })
  list(report_file=report_file,text_file=text_file,scores_file=scores_file,figure_files=figures)
}
