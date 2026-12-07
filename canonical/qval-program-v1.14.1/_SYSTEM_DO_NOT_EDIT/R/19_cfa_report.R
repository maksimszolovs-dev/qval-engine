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
# QuestionnaireValidator - Module 6 CFA reporting and figures
# ============================================================================== 

qv_cfa_results_text <- function() {
  revised_adaptation <- qv_adaptation_revised_phase()
  f <- QV$cfa_fit_summary
  ld <- if(!is.null(QV$cfa_primary_loadings) && is.data.frame(QV$cfa_primary_loadings) && nrow(QV$cfa_primary_loadings)) QV$cfa_primary_loadings else QV$cfa_loadings
  low <- if (nrow(ld)) ld$Item[ld$Loading_Review_lt_40] else character()
  fc <- QV$cfa_factor_correlations
  highfc <- if (nrow(fc)) fc[fc$High_Factor_Correlation_ge_85, , drop=FALSE] else data.frame()
  mi <- QV$cfa_modification_indices_reporting
  if(is.null(mi)||!is.data.frame(mi)||!nrow(mi)) mi <- QV$cfa_modification_indices
  topmi <- if (nrow(mi)) mi[seq_len(min(5,nrow(mi))), , drop=FALSE] else data.frame()

  continuous_mode <- identical(qv_response_mode(QV$cfa_retained_items), "CONTINUOUS")
  p1 <- paste0(
    if (revised_adaptation) "The redeveloped candidate factor structure was evaluated in an untouched independent confirmation subset: " else if (qv_is_adaptation()) "The prespecified original factor structure was evaluated first using confirmatory factor analysis in " else if(qv_is_revised_posthoc()) "Post-hoc developmental CFA of the researcher-specified revised candidate was conducted in " else "Confirmatory factor analysis was conducted for the first time in ", QV$cfa_sample_label,
    " (n = ", f$N[1], "), using the prespecified ", nrow(QV$cfa_factor_map),
    if (revised_adaptation) "-factor revised correlated model derived from the authorized redevelopment EFA/refined-EFA pathway. The model contained " else if (qv_is_adaptation()) "-factor original correlated model defined by the Domain assignments in 01_ITEMS. The model contained " else if(qv_is_revised_posthoc()) "-factor researcher-specified revised model. The model contained " else "-factor simple-structure model derived directly from primary EFA factor assignments. The model contained ",
    f$Items[1], " retained items. ",
    if (continuous_mode) "Continuous indicators were estimated with robust maximum likelihood (MLR), with FIML used for missing continuous responses" else "Ordinal/binary indicators were estimated with WLSMV",
    if(!is.null(QV$cfa_applied_residual_covariances) && nrow(QV$cfa_applied_residual_covariances)) paste0("; ",nrow(QV$cfa_applied_residual_covariances)," documented residual covariance(s) from 11_RESIDUAL_COVARIANCES were included in the fitted model") else "; no residual covariance was specified for this CFA phase",
    if(!is.null(QV$cfa_applied_targeted_cross_loadings) && nrow(QV$cfa_applied_targeted_cross_loadings)) paste0("; ",nrow(QV$cfa_applied_targeted_cross_loadings)," researcher-entered targeted secondary loading(s) from 12_TARGETED_CROSS_LOADINGS were freely estimated") else "",
    "; no data-suggested modification-index parameter was added automatically.",
    if(qv_has_conditional_items(QV$cfa_retained_items)) " Structural eligibility metadata were respected: not-applicable item cells remained structural NA rather than ordinary nonresponse. Because at least one factor is measured only in an eligible subgroup, the CFA should be interpreted as a conditional measurement design and not as evidence that every domain is measured in every participant." else ""
  )
  p2 <- paste0(
    "Model fit was: chi-square(", f$df[1], ") = ", sprintf("%.2f", f$Chi_Square[1]),
    ", p ", ifelse(is.finite(f$p[1]) && f$p[1] < .001, "< .001", paste0("= ", sprintf("%.3f", f$p[1]))),
    "; CFI = ", sprintf("%.3f", f$CFI[1]), "; TLI = ", sprintf("%.3f", f$TLI[1]),
    "; RMSEA = ", sprintf("%.3f", f$RMSEA[1]), " (90% CI ", sprintf("%.3f", f$RMSEA_90CI_Low[1]), "–", sprintf("%.3f", f$RMSEA_90CI_High[1]), ")",
    "; SRMR = ", sprintf("%.3f", f$SRMR[1]), ". Overall descriptive assessment: ", QV$cfa_decision, "."
  )
  p2 <- paste0(p2," Reported fit-index family: ", if("Fit_Type" %in% names(f)) as.character(f$Fit_Type[1]) else "not specified",
               "; reported chi-square test: ", if("Test_Type" %in% names(f)) as.character(f$Test_Type[1]) else "not specified",
               ". Standard, scaled and robust variants (where computed) are retained separately in the model-fit export.")
  p3 <- if (length(low)) paste0("Standardized loading(s) below .40 were observed for: ", paste(low, collapse=", "), ".") else "All retained items had standardized primary CFA loadings of at least .40."
  if (nrow(highfc)) p3 <- paste0(p3, " High factor correlation(s) >= .85 were observed and require discriminant-validity review.")

  p4 <- "Modification indices, standardized EPC values and standardized residual correlations were inspected diagnostically only. Data-suggested residual covariances were not added automatically."
  if(!is.null(QV$cfa_residual_covariance_review) && nrow(QV$cfa_residual_covariance_review)) {
    pairs <- paste0(QV$cfa_residual_covariance_review$Item_1,"–",QV$cfa_residual_covariance_review$Item_2)
    p4 <- paste0(p4," QVal flagged ",length(pairs)," pair(s) as REVIEW — consider residual covariance: ",paste(pairs,collapse=", "),". The review rule was MI >= 10 plus either |standardized EPC| >= .10 or |standardized residual r| >= .10; substantive justification is still required.")
  }
  if (nrow(topmi)) {
    desc <- paste0(topmi$lhs, " ", topmi$op, " ", topmi$rhs, " (MI=", sprintf("%.1f", as.numeric(topmi$mi)), ", std. EPC=", sprintf("%.2f", as.numeric(topmi$sepc.all)), ")")
    p4 <- paste0(p4, " Highest eligible diagnostics included: ", paste(desc, collapse="; "), ".")
  }

  targets <- if (!is.null(QV$cfa_targeted_review) && nrow(QV$cfa_targeted_review)) as.character(QV$cfa_targeted_review$Item) else character()
  p5 <- if(qv_is_revised_posthoc()) "The revised specification was informed by previous analyses of the same overall dataset; therefore this CFA is developmental/post-hoc and must not be described as independent confirmation. Repeated-split internal stability is reported separately when feasible." else if (revised_adaptation) "The revised CFA model was prespecified from the authorized redevelopment EFA/refined-EFA results before the independent confirmation subset was analyzed; no MI-driven modification was made in the confirmation sample." else if (qv_is_adaptation()) "No exploratory item-targeting or data-driven item-removal sensitivity analysis was performed before or within the original-model CFA." else if (length(targets)) paste0("Targeted independent review was prespecified for development-stage structurally ambiguous item(s): ", paste(targets, collapse=", "), ".") else "No development-stage targeted item remained in the primary CFA."
  if (length(targets)) {
    rr <- vapply(seq_len(nrow(QV$cfa_targeted_review)), function(i) {
      q <- QV$cfa_targeted_review[i,]
      paste0(q$Item, " loading=", sprintf("%.3f", q$Standardized_Loading), ", R2=", sprintf("%.3f", q$R2), ", top MI=", sprintf("%.1f", q$Top_MI_Involving_Item))
    }, character(1))
    p5 <- paste0(p5, " Independent diagnostics: ", paste(rr, collapse="; "), ".")
  }
  if (nrow(QV$cfa_sensitivity_summary)) {
    ss <- QV$cfa_sensitivity_summary[1,]
    p5 <- paste0(p5, " The prespecified targeted sensitivity CFA yielded CFI=", sprintf("%.3f",ss$CFI), ", TLI=", sprintf("%.3f",ss$TLI), ", RMSEA=", sprintf("%.3f",ss$RMSEA), ", SRMR=", sprintf("%.3f",ss$SRMR), ". This is a sensitivity comparison, not an automatic deletion command.")
  }
  if(isTRUE(QV$cfa_posthoc_model_refinement)) p5 <- paste0(p5," Researcher-specified post-hoc structural refinement was evaluated; refinement outcome: ",qv_value(QV$cfa_residual_specification_status),".")
  if(!is.null(QV$cfa_targeted_cross_loading_estimates) && nrow(QV$cfa_targeted_cross_loading_estimates)) {
    cltxt <- apply(QV$cfa_targeted_cross_loading_estimates,1,function(r) paste0(r[["Item"]]," ",r[["Primary_Factor"]],"→",r[["Secondary_Factor"]]," secondary=",r[["Secondary_Loading"]]," (",r[["Interpretation"]],")"))
    p5 <- paste0(p5," Targeted cross-loading estimates: ",paste(cltxt,collapse="; "),".")
  }
  paste(p1,p2,p3,p4,p5,sep="\n\n")
}

qv_save_cfa_figures <- function(input_file) {
  if (!qv_yes(qv_get_setting("Create_Figures", "YES"))) return(character())
  out_dir <- file.path(qv_output_dir(input_file), "Figures")
  if (!dir.exists(out_dir)) dir.create(out_dir, recursive=TRUE, showWarnings=FALSE)
  files <- character()

  revised_adaptation <- qv_adaptation_revised_phase()
  ld <- QV$cfa_loadings
  if (nrow(ld)) {
    # Facet by factor instead of mapping factor to shape. The default ggplot2
    # shape palette only supports six discrete values and caused missing points
    # for instruments with many factors (e.g. 10-factor FCQ).
    ld$Item <- factor(ld$Item, levels=rev(unique(as.character(ld$Item))))
    p <- ggplot2::ggplot(ld, ggplot2::aes(x=Standardized_Loading, y=Item)) +
      ggplot2::geom_point(size=2.4, colour="#1F6FB2", na.rm=TRUE) +
      ggplot2::geom_vline(xintercept=.40, linetype=2, linewidth=.5) +
      ggplot2::facet_wrap(~Factor, scales="free_y", ncol=2) +
      ggplot2::coord_cartesian(xlim=c(0,1)) +
      ggplot2::labs(title=if(qv_is_revised_posthoc()) "Revised post-hoc CFA standardized loadings" else if(revised_adaptation) "Revised-model independent CFA standardized loadings" else if(qv_is_adaptation()) "Original-model CFA standardized loadings" else "Independent CFA standardized loadings", subtitle="Dashed line = .40 review heuristic; items are not removed automatically", x="Standardized loading", y=NULL) +
      qv_clean_figure_theme(base_size=9) +
      ggplot2::theme(legend.position="none", strip.text=ggplot2::element_text(face="bold"))
    f <- file.path(out_dir,if(qv_is_revised_posthoc()) "Figure_19_CFA_Standardized_Loadings.png" else if(revised_adaptation) "Figure_23_Revised_CFA_Standardized_Loadings.png" else if(qv_is_adaptation()) "Figure_19_Original_CFA_Standardized_Loadings.png" else "Figure_19_CFA_Standardized_Loadings.png")
    fig_h <- max(8, min(13, 4 + 0.17*nrow(ld)))
    ggplot2::ggsave(f,p,width=9,height=fig_h,dpi=320,bg="white"); files<-c(files,f)
  }

  fc <- QV$cfa_factor_correlations
  if (nrow(fc)) {
    facs <- unique(c(as.character(fc$Factor_1),as.character(fc$Factor_2)))
    mat <- diag(1,length(facs)); rownames(mat)<-colnames(mat)<-facs
    for(i in seq_len(nrow(fc))) {a<-as.character(fc$Factor_1[i]);b<-as.character(fc$Factor_2[i]);mat[a,b]<-mat[b,a]<-fc$Standardized_Correlation[i]}
    long <- expand.grid(Factor_1=facs,Factor_2=facs,stringsAsFactors=FALSE)
    long$Correlation <- mapply(function(a,b) mat[a,b], long$Factor_1,long$Factor_2)
    p <- ggplot2::ggplot(long,ggplot2::aes(x=Factor_1,y=Factor_2,fill=Correlation)) + ggplot2::geom_tile(colour="white") +
      ggplot2::geom_text(ggplot2::aes(label=sprintf("%.2f",Correlation)),size=3) + ggplot2::scale_fill_gradient2(low="#3C78A8",mid="white",high="#B65345",midpoint=0,limits=c(-1,1)) +
      ggplot2::labs(title="CFA latent-factor correlations",x=NULL,y=NULL) + qv_clean_figure_theme() + ggplot2::theme(panel.grid=ggplot2::element_blank(),axis.text.x=ggplot2::element_text(angle=30,hjust=1))
    f<-file.path(out_dir,"Figure_20_CFA_Factor_Correlations.png"); ggplot2::ggsave(f,p,width=7.5,height=6.5,dpi=320,bg="white");files<-c(files,f)
  }

  mi <- QV$cfa_modification_indices_reporting
  if(is.null(mi)||!is.data.frame(mi)||!nrow(mi)) mi <- QV$cfa_modification_indices
  if (nrow(mi)) {
    z <- mi[seq_len(min(15,nrow(mi))),,drop=FALSE]
    z$Parameter <- paste(z$lhs,z$op,z$rhs)
    z$Parameter <- factor(z$Parameter,levels=rev(z$Parameter))
    p<-ggplot2::ggplot(z,ggplot2::aes(x=as.numeric(mi),y=Parameter)) + ggplot2::geom_col(fill="#1F6FB2",width=.65) +
      ggplot2::geom_vline(xintercept=10,linetype=2,linewidth=.5) + ggplot2::labs(title="Largest CFA modification indices",subtitle="Diagnostic only — no parameter is added automatically",x="Modification index",y=NULL) + qv_clean_figure_theme(base_size=9)
    f<-file.path(out_dir,"Figure_21_CFA_Modification_Indices.png");ggplot2::ggsave(f,p,width=9,height=6.5,dpi=320,bg="white");files<-c(files,f)
  }

  fits <- rbind(QV$cfa_fit_summary,QV$cfa_sensitivity_summary)
  if (nrow(fits)>=2) {
    m <- rbind(data.frame(Model=fits$Model,Index="CFI",Value=fits$CFI), data.frame(Model=fits$Model,Index="TLI",Value=fits$TLI),
               data.frame(Model=fits$Model,Index="RMSEA",Value=fits$RMSEA), data.frame(Model=fits$Model,Index="SRMR",Value=fits$SRMR))
    p<-ggplot2::ggplot(m,ggplot2::aes(x=Index,y=Value,group=Model,shape=Model,linetype=Model)) + ggplot2::geom_line(colour="#1F6FB2")+ggplot2::geom_point(size=2.5,colour="#1F6FB2")+
      ggplot2::labs(title="Primary CFA vs targeted-item sensitivity",subtitle="Sensitivity comparison is descriptive, not a model-selection command",x=NULL,y="Fit index",shape=NULL,linetype=NULL)+qv_clean_figure_theme()
    f<-file.path(out_dir,"Figure_22_CFA_Targeted_Sensitivity.png");ggplot2::ggsave(f,p,width=8.5,height=5.8,dpi=320,bg="white");files<-c(files,f)
  }
  files
}

qv_write_cfa_report <- function(input_file) {
  out_dir <- qv_output_dir(input_file); if(!dir.exists(out_dir)) dir.create(out_dir,recursive=TRUE,showWarnings=FALSE)
  revised_adaptation <- qv_adaptation_revised_phase()
  report_file <- file.path(out_dir,if(revised_adaptation) "07C_Revised_CFA_Report.xlsx" else "07_CFA_Report.xlsx")
  text_file <- file.path(out_dir,if(revised_adaptation) "07C_Revised_CFA_Results_Draft.txt" else "07_CFA_Results_Draft.txt")
  wb <- openxlsx::createWorkbook(creator="QuestionnaireValidator",title=if(qv_is_revised_posthoc()) "Revised post-hoc CFA report" else if(revised_adaptation) "Revised-model independent CFA report" else if(qv_is_adaptation()) "Original-model CFA report" else "Independent CFA report")
  qv_add_styled_sheet(wb,"00_Summary",QV$cfa_summary,"#178F8F")
  qv_add_styled_sheet(wb,"01_Model_Fit",rbind(QV$cfa_fit_summary,QV$cfa_sensitivity_summary),"#1F6FB2")
  qv_add_styled_sheet(wb,"02_Factor_Map",QV$cfa_factor_map,"#6B5B95")
  qv_add_styled_sheet(wb,"03_Standardized_Loadings",QV$cfa_loadings,"#1F6FB2")
  fc<-QV$cfa_factor_correlations;if(!nrow(fc))fc<-data.frame(Message="No factor-correlation table available.")
  qv_add_styled_sheet(wb,"04_Factor_Correlations",fc,"#1F6FB2")
  rr<-QV$cfa_residual_long;if(!nrow(rr))rr<-data.frame(Message="Residual-correlation table unavailable.")
  qv_add_styled_sheet(wb,"05_Residuals",rr,"#B26A00")
  mi<-QV$cfa_modification_indices_reporting
  if(is.null(mi)||!is.data.frame(mi)||!nrow(mi)) mi<-QV$cfa_modification_indices
  if(!nrow(mi))mi<-data.frame(Message="No eligible modification-index diagnostics available.")
  qv_add_styled_sheet(wb,"06_MI_EPC",mi,"#B26A00")
  qv_add_styled_sheet(wb,"06_MI_Reporting_Source",data.frame(Metric=c("MI diagnostic source","Reason"),Value=c(qv_value(QV$cfa_mi_reporting_source),if(isTRUE(QV$cfa_posthoc_residual_refinement) && !qv_is_revised_posthoc()) "Post-hoc residual covariance: MI reporting uses the baseline CFA before the covariance was freed." else if(qv_is_revised_posthoc() && isTRUE(QV$cfa_posthoc_model_refinement)) "REVISED_POST_HOC reports diagnostics from the current fully specified provisional candidate after researcher-entered refinements." else "No post-hoc provenance adjustment was required."),stringsAsFactors=FALSE),"#B26A00")
  applied<-QV$cfa_applied_residual_covariances;if(is.null(applied)||!nrow(applied))applied<-data.frame(Message="No documented residual covariance applied in this CFA phase.")
  qv_add_styled_sheet(wb,"06A_Specified_Residual_Cov",applied,"#6B5B95")
  cls<-QV$cfa_applied_targeted_cross_loadings;if(is.null(cls)||!is.data.frame(cls)||!nrow(cls))cls<-data.frame(Message="No targeted cross-loading specified in this CFA phase.")
  qv_add_styled_sheet(wb,"06AA_Targeted_Cross_Loadings",cls,"#5B7FA3")
  cle<-QV$cfa_targeted_cross_loading_estimates;if(is.null(cle)||!is.data.frame(cle)||!nrow(cle))cle<-data.frame(Message="No targeted cross-loading estimates available.")
  qv_add_styled_sheet(wb,"06AB_Cross_Loading_Estimates",cle,"#5B7FA3")
  rcdiag<-QV$cfa_residual_covariance_diagnostics;if(is.null(rcdiag)||!nrow(rcdiag))rcdiag<-data.frame(Message="No eligible item-pair residual-covariance diagnostics available.")
  qv_add_styled_sheet(wb,"06B_Residual_Cov_Review",rcdiag,"#B26A00")
  if(isTRUE(QV$cfa_posthoc_model_refinement)) {
    b<-QV$cfa_refinement_baseline_fit_summary; r<-QV$cfa_refined_fit_summary; c<-QV$cfa_refinement_comparison
    if(!is.null(b)&&is.data.frame(b)&&nrow(b)&&!is.null(r)&&is.data.frame(r)&&nrow(r)&&!is.null(c)&&is.data.frame(c)&&nrow(c)) {
      cmp<-data.frame(Model=c("Baseline revised CFA","Current post-hoc refined candidate"),
                      CFI=c(b$CFI[1],r$CFI[1]),TLI=c(b$TLI[1],r$TLI[1]),RMSEA=c(b$RMSEA[1],r$RMSEA[1]),SRMR=c(b$SRMR[1],r$SRMR[1]),
                      Converged=c(b$Converged[1],r$Converged[1]),
                      Inadmissibility_Warning=c(FALSE,isTRUE(c$Inadmissibility_Warning[1])),
                      Interpretation=c(as.character(c$Baseline_Assessment[1]),as.character(c$Outcome[1])),stringsAsFactors=FALSE)
      qv_add_styled_sheet(wb,"06C_Refinement_Comparison",cmp,"#B26A00")
      warn<-QV$cfa_estimation_warnings;if(!length(warn))warn<-"No flagged estimation or final-solution admissibility warning."
      qv_add_styled_sheet(wb,"06D_Refinement_Warnings",data.frame(Warning=warn,stringsAsFactors=FALSE),"#B26A00")
      if(!is.null(QV$cfa_refined_model_syntax) && length(QV$cfa_refined_model_syntax) && nzchar(QV$cfa_refined_model_syntax[1])) {
        qv_add_styled_sheet(wb,"06E_Refined_Model_Syntax",data.frame(Line=strsplit(QV$cfa_refined_model_syntax,"\n",fixed=TRUE)[[1]],stringsAsFactors=FALSE),"#B26A00")
      }
    }
  }
  catc<-QV$cfa_category_checks;if(!nrow(catc))catc<-data.frame(Message="Category checks unavailable.")
  qv_add_styled_sheet(wb,"07_Category_Checks",catc,"#B26A00")
  tq<-QV$cfa_targeted_review;if(!nrow(tq))tq<-data.frame(Message="No targeted development-stage item remained in the primary CFA.")
  qv_add_styled_sheet(wb,"08_Targeted_Item_Review",tq,"#6B5B95")
  qv_add_styled_sheet(wb,"09_Model_Syntax",data.frame(Line=strsplit(QV$cfa_model_syntax,"\n",fixed=TRUE)[[1]],stringsAsFactors=FALSE),"#6B5B95")
  continuous_mode <- identical(qv_response_mode(QV$cfa_retained_items), "CONTINUOUS")
  original_dev_phase <- qv_is_adaptation() && !revised_adaptation && identical(toupper(trimws(qv_get_setting("Allow_Exploratory_Redevelopment","NO"))),"YES")
  methods<-data.frame(Topic=c("Sample","Primary model","Estimator","Missingness","Fit indices","Standardized loadings","Residuals","MI/EPC","Targeted-item sensitivity","Model modification"),
    Program_Behaviour=c(if(revised_adaptation) "Uses the untouched independent CFA subset for revised-model confirmation." else if(original_dev_phase) "Uses the development-labelled subset for original-model confirmation/diagnostic review so the CFA-labelled subset remains untouched for possible revised-model confirmation." else "Uses only the independent CFA subset for the first confirmatory test.",if(revised_adaptation) "Uses the authorized redevelopment EFA/refined-EFA item set and exploratory factor-to-domain mapping fixed before confirmation." else if(qv_is_adaptation()) "Uses the prespecified source model defined by Domain assignments in 01_ITEMS." else "Uses all EFA items and the fixed primary EFA factor assignment; no provisional domain labels or automatic item deletions are used.",if(continuous_mode) "MLR for continuous indicators." else "WLSMV with ordered retained items.",if(continuous_mode) "FIML for missing continuous responses under the MLR model." else "Pairwise categorical handling; no FIML for ordered indicators.","Reports chi-square/df/p, CFI, TLI, RMSEA 90% CI and SRMR.","Reports standardized loadings and item R2.","Ranks item-pair residual correlations as localization diagnostics.","Reports eligible cross-loading/residual-covariance MI plus EPC/standardized EPC.","Fits a prespecified sensitivity model excluding development-stage structurally ambiguous item(s), if such items remain in the primary CFA.","Includes only researcher-entered residual covariances from 11_RESIDUAL_COVARIANCES and targeted cross-loadings from 12_TARGETED_CROSS_LOADINGS. QVal never frees a cross-loading or residual covariance automatically from MI alone."),
    Scientific_Principle=c("Discovery and confirmation must remain independent.","The CFA model is prespecified from development evidence.",if(continuous_mode) "Continuous indicators should be modeled as continuous rather than discretized into artificial categories." else "Ordinal/binary indicators require categorical estimation rather than default continuous ML.","Missing-data handling must match estimator capabilities and response scale.","Fit indices are complementary descriptive evidence, not universal pass/fail rules.","Low loading is a review cue, not an automatic deletion command.","Localized misfit can identify wording/redundancy/model-specification issues.","Large MI is not a theoretical justification; EPC helps assess practical magnitude.","Sensitivity checks a predeclared ambiguity without replacing the primary test.","Post-hoc residual covariances and targeted cross-loadings remain data-informed refinements. Targeted cross-loadings preserve the primary assignment while freeing only the researcher-entered secondary loading; independent reconfirmation remains required."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"10_Method_Notes",methods,"#6B5B95")
  teaching<-data.frame(Question=c("Why use the CFA sample only now?",if(continuous_mode) "Why MLR?" else "Why WLSMV?","Does CFI >= .95 prove validity?","What does a large MI mean?","When is a residual covariance defensible?","Why retain a targeted review item in the primary CFA?"),
    Answer=c("All exploratory discovery and EFA factor assignments were fixed without using these participants; this protects independent confirmation.",if(continuous_mode) "The retained items are continuous/VAS indicators; robust ML preserves their continuous metric and provides robust fit/SEs without inventing response categories." else "The retained items are ordinal/binary indicators; WLSMV is designed for categorical endogenous indicators in lavaan.","No. CFI is one model-fit index and must be interpreted with TLI, RMSEA, SRMR, loadings, residuals and substantive plausibility.","It estimates potential improvement if a fixed-zero parameter were freed; it does not explain why the parameter should be added.","Consider it only when two items share a plausible source of local dependence not explained by the factor, such as highly similar wording/content, a common item stem, reverse-keying/method effects, or a covariance prespecified in the established source model. Statistical diagnostics alone are insufficient.","In NEW, every EFA item is retained for the primary independent CFA. Weak or cross-loading items remain review signals; QVal does not delete them automatically."),stringsAsFactors=FALSE)
  qv_add_styled_sheet(wb,"11_Teaching_Notes",teaching,"#6B5B95")
  openxlsx::saveWorkbook(wb,report_file,overwrite=TRUE)
  writeLines(c("CONFIRMATORY FACTOR ANALYSIS — AUTOMATIC RESULTS DRAFT","=====================================================","",qv_cfa_results_text(),"","Teaching note: modification indices are diagnostics, not automatic model-building instructions."),text_file,useBytes=TRUE)
  figures<-qv_save_cfa_figures(input_file)
  list(report_file=report_file,text_file=text_file,figure_files=figures)
}


# Small-sample / unavailable independent-CFA reporting -------------------------
qv_write_cfa_unavailable_report <- function(input_file) {
  out_dir <- qv_output_dir(input_file)
  if(!dir.exists(out_dir)) dir.create(out_dir,recursive=TRUE,showWarnings=FALSE)
  report_file <- file.path(out_dir,"07_CFA_Report.xlsx")
  text_file <- file.path(out_dir,"07_CFA_Results_Draft.txt")
  s <- QV$cfa_unavailable_summary
  if (is.null(s) || !nrow(s)) s <- data.frame(Metric="CFA decision",Value=as.character(QV$cfa_decision),stringsAsFactors=FALSE)
  reason <- qv_value(QV$cfa_sample_reason)
  if (is.na(reason) || !nzchar(reason)) reason <- "Automated independent CFA was not performed."
  mixed_gate <- isTRUE(QV$cfa_mixed_indicator_block)

  if (mixed_gate) {
    report_text <- paste0(
      "Independent confirmatory factor analysis was NOT automated. ", reason, " ",
      "Exploratory Pearson-based diagnostics may be retained as development evidence, but they are not a substitute for a confirmatory mixed-indicator model. ",
      "No CFA fit indices, standardized confirmatory loadings, modification indices, final scoring structure, or downstream validation conclusions were generated from this stage."
    )
    notes <- data.frame(
      Topic=c("Decision","Why no automatic CFA?","What was NOT done","Next scientific step"),
      Note=c(
        as.character(QV$cfa_decision),
        reason,
        "The program did not discretize continuous/VAS indicators, did not treat all indicators as continuous, and did not select a single estimator by coercing part of the measurement model.",
        "Specify the mixed-indicator SEM manually, document estimator/identification choices, and confirm the model in an independent sample before establishing final scoring."
      ),stringsAsFactors=FALSE
    )
    teaching <- "Teaching note: a safe automated stop is preferable to silently applying an estimator whose assumptions are wrong for part of a mixed-indicator measurement model."
  } else {
    n_cfa <- suppressWarnings(as.integer(QV$prespecified_cfa_n))
    min_n <- suppressWarnings(as.integer(QV$cfa_min_feasibility_n)); if(!is.finite(min_n)) min_n <- 50L
    report_text <- paste0(
      "Independent confirmatory factor analysis was NOT performed. ", reason,
      if(is.finite(n_cfa)) paste0(" The prespecified CFA-labelled subset contained n = ",n_cfa," participants.") else "",
      " The program feasibility floor for a prespecified structural subsample is n = ",min_n,". This is a conservative software safeguard rather than a universal psychometric sample-size rule. ",
      "No CFA fit indices, standardized loadings, modification indices, final scoring structure, or downstream validation conclusions were generated from this stage. The exploratory/development data were not reused as confirmatory evidence."
    )
    notes <- data.frame(Topic=c("Decision","Why no CFA?","Development/confirmation independence","Interpretation"),
      Note=c(as.character(QV$cfa_decision), reason, "The program does not reuse data already used for exploratory development to manufacture a nominally confirmatory result.", "This is a sample-feasibility/independence safeguard, not evidence that the factor model itself failed."),stringsAsFactors=FALSE)
    teaching <- "Teaching note: a technically estimable model is not automatically an adequately independent confirmatory test."
  }

  wb <- openxlsx::createWorkbook(creator="QuestionnaireValidator",title="Independent CFA feasibility report")
  qv_add_styled_sheet(wb,"00_Summary",s,"#B26A00")
  qv_add_styled_sheet(wb,"01_Method_Notes",notes,"#6B5B95")
  openxlsx::saveWorkbook(wb,report_file,overwrite=TRUE)
  writeLines(c("CONFIRMATORY FACTOR ANALYSIS — AUTOMATIC RESULTS DRAFT","=====================================================","",report_text,"",teaching),text_file,useBytes=TRUE)
  list(report_file=report_file,text_file=text_file,figure_files=character())
}
