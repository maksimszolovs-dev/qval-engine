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
# QuestionnaireValidator v1.14.0
# REVISED_POST_HOC candidate model + admissibility-aware internal stability
# ==============================================================================

qv_validate_revised_posthoc_model <- function() {
  if (!qv_is_revised_posthoc()) return(TRUE)
  z <- QV$input_v22$revised_posthoc_model
  if (is.null(z) || !is.data.frame(z) || !nrow(z)) {
    qv_log("CANNOT ANALYSE","Revised post-hoc model","Required specification",
           "Validation_Scenario = REVISED_POST_HOC requires 01A_REVISED_POST_HOC_MODEL.",
           "List every originally included item exactly once and complete Include and Revised_Factor.")
    return(FALSE)
  }
  req <- c("Item","Include","Revised_Factor")
  miss <- setdiff(req,names(z))
  if(length(miss)) {
    qv_log("CANNOT ANALYSE","Revised post-hoc model","Required columns",
           paste0("01A_REVISED_POST_HOC_MODEL is missing: ",paste(miss,collapse=", "),"."),
           "Restore the template headers Item, Include, Revised_Factor.")
    return(FALSE)
  }
  z$Item <- trimws(as.character(z$Item))
  z$Include <- toupper(trimws(as.character(z$Include)))
  z$Revised_Factor <- trimws(as.character(z$Revised_Factor))
  original <- as.character(QV$items$Item[toupper(as.character(QV$items$Include))=="YES"])
  dup <- unique(z$Item[duplicated(z$Item) & nzchar(z$Item)])
  missing_items <- setdiff(original,z$Item)
  extra <- setdiff(z$Item,original); extra <- extra[nzchar(extra)]
  bad_inc <- unique(z$Include[!z$Include %in% c("YES","NO")])
  yes_missing_factor <- z$Item[z$Include=="YES" & (is.na(z$Revised_Factor)|!nzchar(z$Revised_Factor))]
  if(length(dup)) qv_log("CANNOT ANALYSE","Revised post-hoc model","Duplicate items",paste0("Duplicate item rows: ",paste(dup,collapse=", "),"."),"Keep each item exactly once.")
  if(length(missing_items)) qv_log("CANNOT ANALYSE","Revised post-hoc model","Missing item decisions",paste0("No revised-model row was supplied for: ",paste(missing_items,collapse=", "),"."),"Review every originally included item and enter it manually.")
  if(length(extra)) qv_log("CANNOT ANALYSE","Revised post-hoc model","Unknown items",paste0("Unknown item(s): ",paste(extra,collapse=", "),"."),"Use item IDs exactly as shown in 01_ITEMS.")
  if(length(bad_inc)) qv_log("CANNOT ANALYSE","Revised post-hoc model","Include values",paste0("Include must be YES or NO. Invalid value(s): ",paste(bad_inc,collapse=", "),"."),"Use the YES/NO dropdown.")
  if(length(yes_missing_factor)) qv_log("CANNOT ANALYSE","Revised post-hoc model","Revised factor required",paste0("Included item(s) without Revised_Factor: ",paste(yes_missing_factor,collapse=", "),"."),"Every Include=YES item requires a Revised_Factor. Include=NO rows ignore Revised_Factor.")
  if(any(QV$issues$Severity=="CANNOT ANALYSE" & QV$issues$Module=="Revised post-hoc model")) return(FALSE)
  z <- z[match(original,z$Item),req,drop=FALSE]
  keep <- z$Include=="YES"
  retained <- z$Item[keep]
  if(length(retained)<3L) {
    qv_log("CANNOT ANALYSE","Revised post-hoc model","Retained item count","Fewer than three items remain in the revised model.","Retain a defensible measurement model with at least three indicators overall.")
    return(FALSE)
  }
  tab <- table(z$Revised_Factor[keep])
  if(any(tab<2L)) {
    bad <- names(tab)[tab<2L]
    qv_log("CANNOT ANALYSE","Revised post-hoc model","Factor indicator count",paste0("Factor(s) with fewer than two retained indicators: ",paste(bad,collapse=", "),"."),"Each factor requires at least two indicators; three or more are preferable.")
    return(FALSE)
  }
  if(any(tab==2L)) qv_log("REVIEW","Revised post-hoc model","Two-indicator factor",paste0("Two-indicator factor(s): ",paste(names(tab)[tab==2L],collapse=", "),"."),"Two-indicator factors can be fragile; interpret repeated-split stability cautiously.")
  QV$revised_posthoc_spec <- z
  QV$revised_posthoc_map <- data.frame(Item=z$Item[keep], Revised_Factor=z$Revised_Factor[keep], stringsAsFactors=FALSE)
  qv_log("PASS","Revised post-hoc model","Specification",paste0(length(retained)," retained item(s) across ",length(tab)," revised factor(s) were specified manually."),"QVal will treat this model as post-hoc developmental, not independently confirmed.")
  TRUE
}


qv_validate_targeted_cross_loadings <- function() {
  z <- QV$input_v22$targeted_cross_loadings
  QV$targeted_cross_loadings_valid <- TRUE
  QV$targeted_cross_loadings <- data.frame()
  if (is.null(z) || !is.data.frame(z) || !nrow(z)) {
    qv_log("PASS","CFA specification","Targeted cross-loadings",
           "No targeted cross-loading was supplied in 12_TARGETED_CROSS_LOADINGS.",
           "The revised CFA will retain strict simple structure unless another documented refinement is supplied.")
    return(TRUE)
  }
  if (!qv_is_revised_posthoc()) {
    qv_log("CANNOT ANALYSE","CFA specification","Targeted cross-loading scenario",
           "12_TARGETED_CROSS_LOADINGS is supported only when Validation_Scenario = REVISED_POST_HOC.",
           "Use REVISED_POST_HOC for researcher-specified post-hoc structural refinement, or clear this sheet.")
    QV$targeted_cross_loadings_valid <- FALSE
    return(FALSE)
  }
  req <- c("Item","Primary_Factor","Secondary_Factor")
  miss <- setdiff(req,names(z))
  if(length(miss)) {
    qv_log("CANNOT ANALYSE","CFA specification","Targeted cross-loading columns",
           paste0("12_TARGETED_CROSS_LOADINGS is missing required column(s): ",paste(miss,collapse=", "),"."),
           "Restore the headers Item, Primary_Factor, Secondary_Factor.")
    QV$targeted_cross_loadings_valid <- FALSE
    return(FALSE)
  }
  z$Item <- qv_trim(z$Item)
  z$Primary_Factor <- qv_trim(z$Primary_Factor)
  z$Secondary_Factor <- qv_trim(z$Secondary_Factor)
  map <- QV$revised_posthoc_map
  valid_items <- as.character(map$Item)
  valid_factors <- unique(as.character(map$Revised_Factor))
  key <- paste(z$Item,z$Secondary_Factor,sep="||")
  dup <- duplicated(key)
  bad <- logical(nrow(z))
  for(i in seq_len(nrow(z))) {
    problems <- character()
    it <- z$Item[i]; pf <- z$Primary_Factor[i]; sf <- z$Secondary_Factor[i]
    true_pf <- if(it %in% valid_items) as.character(map$Revised_Factor[match(it,map$Item)]) else NA_character_
    if(is.na(it)||!nzchar(it)||!it %in% valid_items) problems<-c(problems,"Item is not a retained item in 01A_REVISED_POST_HOC_MODEL")
    if(is.na(pf)||!nzchar(pf)||!pf %in% valid_factors) problems<-c(problems,"Primary_Factor is not a retained revised factor")
    if(is.na(sf)||!nzchar(sf)||!sf %in% valid_factors) problems<-c(problems,"Secondary_Factor is not a retained revised factor")
    if(!is.na(true_pf)&&nzchar(pf)&&!identical(pf,true_pf)) problems<-c(problems,paste0("Primary_Factor must match the revised assignment (expected ",true_pf,")"))
    if(nzchar(pf)&&nzchar(sf)&&identical(pf,sf)) problems<-c(problems,"Primary_Factor and Secondary_Factor must be different")
    if(isTRUE(dup[i])) problems<-c(problems,"the same Item -> Secondary_Factor cross-loading is duplicated")
    if(length(problems)) {
      bad[i] <- TRUE
      qv_log("CANNOT ANALYSE","CFA specification",paste0("Targeted cross-loading row ",i),
             paste0("12_TARGETED_CROSS_LOADINGS row ",i,": ",paste(problems,collapse="; "),"."),
             "Use one retained item, its exact current primary factor, and one different retained secondary factor.")
    }
  }
  if(any(bad)) {
    QV$targeted_cross_loadings_valid <- FALSE
    return(FALSE)
  }
  QV$targeted_cross_loadings <- z[,req,drop=FALSE]
  ncl <- nrow(QV$targeted_cross_loadings)
  p <- nrow(map)
  if(ncl > 6L || (p>0L && ncl/p > .10)) {
    qv_log("REVIEW","CFA specification","Targeted cross-loading complexity",
           paste0(ncl," targeted secondary loading(s) were supplied for ",p," retained items."),
           "This is no longer a very small targeted refinement. Review whether ESEM is a more transparent sensitivity model; QVal will still estimate the researcher-specified model.")
  } else {
    qv_log("PASS","CFA specification","Targeted cross-loadings",
           paste0(ncl," targeted secondary loading(s) were validated."),
           "QVal will estimate only the researcher-entered cross-loadings; none are added automatically from modification indices.")
  }
  TRUE
}

qv_extract_targeted_cross_loading_estimates <- function(fit) {
  spec <- QV$targeted_cross_loadings
  if(is.null(spec)||!is.data.frame(spec)||!nrow(spec)||!inherits(fit,"lavaan")) return(data.frame())
  ss <- tryCatch(lavaan::standardizedSolution(fit,type="std.all",se=TRUE,zstat=TRUE,pvalue=TRUE,ci=TRUE,level=.95),error=function(e)data.frame())
  if(!nrow(ss)) return(data.frame())
  rows <- lapply(seq_len(nrow(spec)),function(i){
    it<-spec$Item[i]; pf<-spec$Primary_Factor[i]; sf<-spec$Secondary_Factor[i]
    pfn<-qv_cfa_safe_name(pf); sfn<-qv_cfa_safe_name(sf)
    pr<-ss[ss$op=="=~" & ss$lhs==pfn & ss$rhs==it,,drop=FALSE]
    sr<-ss[ss$op=="=~" & ss$lhs==sfn & ss$rhs==it,,drop=FALSE]
    pv<-if(nrow(pr))as.numeric(pr$est.std[1]) else NA_real_
    sv<-if(nrow(sr))as.numeric(sr$est.std[1]) else NA_real_
    gap<-if(is.finite(pv)&&is.finite(sv))abs(pv)-abs(sv) else NA_real_
    interp<-if(!is.finite(sv))"Unavailable" else if(abs(sv)>=.30) {
      if(is.finite(pv)&&abs(sv)>abs(pv)) "Secondary loading exceeds primary — reassignment should be reviewed" else "Meaningful secondary loading"
    } else if(abs(sv)>=.20) "Modest secondary loading" else "Weak secondary loading"
    data.frame(Item=it,Primary_Factor=pf,Secondary_Factor=sf,
               Primary_Loading=round(pv,3),Secondary_Loading=round(sv,3),
               Absolute_Primary_minus_Secondary=round(gap,3),Interpretation=interp,stringsAsFactors=FALSE)
  })
  do.call(rbind,rows)
}



# ------------------------------------------------------------------------------
# v1.14.0 student-facing REVISED_POST_HOC diagnostic candidates
# ------------------------------------------------------------------------------
qv_revised_posthoc_factor_map <- function(items=NULL) {
  if(is.null(items)) items <- as.character(QV$revised_posthoc_map$Item)
  fac <- as.character(QV$revised_posthoc_map$Revised_Factor[match(items,QV$revised_posthoc_map$Item)])
  setNames(fac,items)
}

qv_revised_posthoc_residual_candidates <- function() {
  z <- QV$cfa_residual_covariance_diagnostics
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(data.frame())
  fm <- qv_revised_posthoc_factor_map(unique(c(as.character(z$Item_1),as.character(z$Item_2))))
  z$Factor_1 <- unname(fm[as.character(z$Item_1)])
  z$Factor_2 <- unname(fm[as.character(z$Item_2)])
  z$Diagnostic_Pattern <- ifelse(z$Status=="REVIEW — consider residual covariance" & z$Same_Factor=="YES",
                                 "LOCAL DEPENDENCE CANDIDATE",
                                 ifelse(z$Status=="REVIEW — consider residual covariance",
                                        "CROSS-FACTOR RESIDUAL TENSION","TECHNICAL DIAGNOSTIC ONLY"))
  z$Researcher_Review <- ifelse(z$Diagnostic_Pattern=="LOCAL DEPENDENCE CANDIDATE",
    "Review shared wording/content, common stem, method effect or narrow shared facet before considering a residual covariance.",
    ifelse(z$Diagnostic_Pattern=="CROSS-FACTOR RESIDUAL TENSION",
      "Review broader item/factor overlap; do not free a cross-factor residual covariance mechanically.",
      "No model change is suggested by this diagnostic alone."))
  keep <- c("Item_1","Item_2","Factor_1","Factor_2","Same_Factor","MI","Standardized_EPC","Standardized_Residual_r","Diagnostic_Pattern","Researcher_Review")
  z <- z[,intersect(keep,names(z)),drop=FALSE]
  rank <- ifelse(z$Diagnostic_Pattern=="LOCAL DEPENDENCE CANDIDATE",0,ifelse(z$Diagnostic_Pattern=="CROSS-FACTOR RESIDUAL TENSION",1,2))
  z <- z[order(rank,-suppressWarnings(as.numeric(z$MI))),,drop=FALSE]
  rownames(z)<-NULL
  z
}

qv_revised_posthoc_loading_candidates <- function() {
  QV$revised_crossloading_candidates <- data.frame()
  QV$revised_reassignment_candidates <- data.frame()
  z <- QV$esem_loadings
  if(is.null(z)||!is.data.frame(z)||!nrow(z)) return(invisible(FALSE))
  prim <- suppressWarnings(as.numeric(z$Primary_Loading))
  sec <- if("Strongest_Secondary_Loading_All"%in%names(z)) suppressWarnings(as.numeric(z$Strongest_Secondary_Loading_All)) else suppressWarnings(as.numeric(z$Secondary_Loading))
  sf <- as.character(z$Secondary_Factor)
  target <- as.character(z$Factor)
  ap <- abs(prim); as <- abs(sec); delta <- as-ap
  # Reassignment is intentionally conservative: alternative must exceed target
  # by >= .15, OR target < .40 while alternative is at least .40.
  re <- is.finite(ap)&is.finite(as)&(((delta>=.15)&as>=.30) | (ap<.40 & as>=.40))
  # Cross-loading: meaningful secondary loading while target remains plausible
  # and no conservative reassignment rule is met.
  cr <- is.finite(ap)&is.finite(as)&as>=.30 & ap>=.40 & !re
  if(any(cr)) {
    QV$revised_crossloading_candidates <- data.frame(
      Item=as.character(z$Item[cr]),
      Prespecified_Factor=target[cr],
      Candidate_Secondary_Factor=sf[cr],
      Target_Loading=round(prim[cr],3),
      Secondary_Loading=round(sec[cr],3),
      Absolute_Difference=round(ap[cr]-as[cr],3),
      Diagnostic_Pattern=ifelse(abs(ap[cr]-as[cr])<.10,"NEAR-EQUAL — REVIEW CROSS-LOADING VS REASSIGNMENT","MEANINGFUL CROSS-LOADING CANDIDATE"),
      stringsAsFactors=FALSE)
    QV$revised_crossloading_candidates <- QV$revised_crossloading_candidates[order(-abs(QV$revised_crossloading_candidates$Secondary_Loading)),,drop=FALSE]
  }
  if(any(re)) {
    QV$revised_reassignment_candidates <- data.frame(
      Item=as.character(z$Item[re]),Current_Factor=target[re],Alternative_Factor=sf[re],
      Current_Loading=round(prim[re],3),Alternative_Loading=round(sec[re],3),
      Alternative_Minus_Current=round(delta[re],3),
      Diagnostic_Pattern="POSSIBLE REASSIGNMENT — ALTERNATIVE FACTOR CLEARLY STRONGER",
      stringsAsFactors=FALSE)
    QV$revised_reassignment_candidates <- QV$revised_reassignment_candidates[order(-QV$revised_reassignment_candidates$Alternative_Minus_Current),,drop=FALSE]
  }
  invisible(TRUE)
}

qv_revised_posthoc_stability_feasibility <- function() {
  n <- nrow(QV$main_scored)
  p <- nrow(QV$revised_posthoc_map)
  k <- length(unique(QV$revised_posthoc_map$Revised_Factor))
  half <- floor(n/2)
  min_half <- max(80L, as.integer(ceiling(4*p)), as.integer(ceiling(20*k)))
  ratio <- half/min_half
  status <- if(half < min_half) "REPEATED SPLIT NOT RECOMMENDED" else if(ratio < 1.25) "REPEATED SPLIT FEASIBLE WITH CAUTION" else "REPEATED SPLIT FEASIBLE"
  QV$revised_posthoc_stability_feasibility <- data.frame(
    Total_N=n,Half_Sample_N=half,Retained_Items=p,Factors=k,
    Complexity_Guidance_Min_Half_N=min_half,Status=status,
    stringsAsFactors=FALSE)
  status
}

qv_revised_posthoc_capture_fit <- function(dat_items, model_syntax, ordered_items) {
  warns <- character()
  fit <- withCallingHandlers(
    tryCatch(qv_cfa_fit_one(dat_items, model_syntax, ordered_items), error=function(e) e),
    warning=function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(fit=fit, warnings=unique(warns))
}

qv_revised_posthoc_admissibility <- function(fit, warning_messages=character()) {
  out <- list(
    Converged=FALSE, Admissible=FALSE,
    NonPD_Latent_Covariance=FALSE,
    Factor_Correlation_ge_1=FALSE,
    Negative_Observed_Residual_Variance=FALSE,
    Nonpositive_Latent_Variance=FALSE,
    Min_Latent_Cov_Eigenvalue=NA_real_,
    Max_Absolute_Factor_Correlation=NA_real_,
    Warning_Count=length(warning_messages),
    Warning_Text=if(length(warning_messages)) paste(warning_messages,collapse=" | ") else ""
  )
  if(!inherits(fit,"lavaan")) return(out)
  out$Converged <- isTRUE(tryCatch(lavaan::lavInspect(fit,"converged"),error=function(e) FALSE))
  if(!out$Converged) return(out)

  covlv <- tryCatch(as.matrix(lavaan::lavInspect(fit,"cov.lv")),error=function(e) NULL)
  if(!is.null(covlv) && nrow(covlv)) {
    ev <- tryCatch(eigen((covlv+t(covlv))/2,symmetric=TRUE,only.values=TRUE)$values,error=function(e) numeric())
    if(length(ev)) {
      out$Min_Latent_Cov_Eigenvalue <- min(ev,na.rm=TRUE)
      out$NonPD_Latent_Covariance <- !is.finite(out$Min_Latent_Cov_Eigenvalue) || out$Min_Latent_Cov_Eigenvalue <= 1e-8
    }
  }
  corlv <- tryCatch(as.matrix(lavaan::lavInspect(fit,"cor.lv")),error=function(e) NULL)
  if(!is.null(corlv) && nrow(corlv)>1L) {
    vals <- abs(corlv[upper.tri(corlv)])
    vals <- vals[is.finite(vals)]
    if(length(vals)) {
      out$Max_Absolute_Factor_Correlation <- max(vals)
      out$Factor_Correlation_ge_1 <- out$Max_Absolute_Factor_Correlation >= .999999
    }
  }
  pe <- tryCatch(lavaan::parameterEstimates(fit,standardized=TRUE),error=function(e) data.frame())
  if(nrow(pe)) {
    ov <- tryCatch(lavaan::lavNames(fit,type="ov"),error=function(e) character())
    lv <- tryCatch(lavaan::lavNames(fit,type="lv"),error=function(e) character())
    diagv <- pe[pe$op=="~~" & pe$lhs==pe$rhs,,drop=FALSE]
    if(nrow(diagv)) {
      obs_var <- suppressWarnings(as.numeric(diagv$est[diagv$lhs %in% ov]))
      lat_var <- suppressWarnings(as.numeric(diagv$est[diagv$lhs %in% lv]))
      if(length(obs_var)) out$Negative_Observed_Residual_Variance <- any(is.finite(obs_var) & obs_var < -1e-8)
      if(length(lat_var)) out$Nonpositive_Latent_Variance <- any(!is.finite(lat_var) | lat_var <= 1e-8)
    }
  }
  out$Admissible <- out$Converged &&
    !out$NonPD_Latent_Covariance &&
    !out$Factor_Correlation_ge_1 &&
    !out$Negative_Observed_Residual_Variance &&
    !out$Nonpositive_Latent_Variance
  out
}

qv_revised_posthoc_fit_metrics <- function(fit, n_items, warning_messages=character()) {
  adm <- qv_revised_posthoc_admissibility(fit,warning_messages)
  if(inherits(fit,"lavaan")) {
    fr <- qv_cfa_extract_fit(fit,"Repeated-split revised CFA",n_items)
    cfi <- fr$CFI[1]; tli <- fr$TLI[1]; rmsea <- fr$RMSEA[1]; srmr <- fr$SRMR[1]
  } else {
    cfi <- tli <- rmsea <- srmr <- NA_real_
  }
  data.frame(
    Converged=adm$Converged,Admissible=adm$Admissible,
    NonPD_Latent_Covariance=adm$NonPD_Latent_Covariance,
    Factor_Correlation_ge_1=adm$Factor_Correlation_ge_1,
    Negative_Observed_Residual_Variance=adm$Negative_Observed_Residual_Variance,
    Nonpositive_Latent_Variance=adm$Nonpositive_Latent_Variance,
    Min_Latent_Cov_Eigenvalue=adm$Min_Latent_Cov_Eigenvalue,
    Max_Absolute_Factor_Correlation=adm$Max_Absolute_Factor_Correlation,
    Warning_Count=adm$Warning_Count,Warning_Text=adm$Warning_Text,
    CFI=cfi,TLI=tli,RMSEA=rmsea,SRMR=srmr,
    stringsAsFactors=FALSE)
}

qv_revised_posthoc_factor_correlation_review <- function() {
  fc <- QV$cfa_factor_correlations
  if(is.null(fc)||!is.data.frame(fc)||!nrow(fc)) return(data.frame())
  z <- fc
  z$Abs_Correlation <- abs(suppressWarnings(as.numeric(z$Standardized_Correlation)))
  z <- z[order(-z$Abs_Correlation),,drop=FALSE]
  z$Interpretation <- ifelse(z$Abs_Correlation>=.95,"Very high — factors may be empirically indistinct",
                             ifelse(z$Abs_Correlation>=.85,"High — factor distinctness requires review","Below .85 review threshold"))
  z <- z[seq_len(min(10L,nrow(z))),c("Factor_1","Factor_2","Standardized_Correlation","Interpretation"),drop=FALSE]
  rownames(z)<-NULL
  z
}

qv_run_revised_posthoc_stability <- function() {
  if(!qv_is_revised_posthoc()) return(FALSE)
  QV$revised_posthoc_factor_correlation_review <- qv_revised_posthoc_factor_correlation_review()
  status <- qv_revised_posthoc_stability_feasibility()
  if(identical(status,"REPEATED SPLIT NOT RECOMMENDED")) {
    fit_assess <- if(!is.null(QV$cfa_fit_summary)&&is.data.frame(QV$cfa_fit_summary)&&nrow(QV$cfa_fit_summary)) qv_cfa_model_assessment(QV$cfa_fit_summary[1,,drop=FALSE]) else "MODEL REQUIRES REVIEW"
    QV$revised_posthoc_status <- if(fit_assess %in% c("SUPPORTED / STRONG DESCRIPTIVE FIT","SUPPORTED WITH REVIEW")) "PROMISING PROVISIONAL STRUCTURE — INTERNAL STABILITY NOT ESTABLISHED" else "PROVISIONAL STRUCTURE — GLOBAL FIT REQUIRES REVIEW; INTERNAL STABILITY NOT ESTABLISHED"
    qv_set_module("Repeated-split internal stability","SKIPPED","Splitting the available sample would create half-samples too small for the revised model complexity.",paste0("half n=",QV$revised_posthoc_stability_feasibility$Half_Sample_N,"; status=",QV$revised_posthoc_status))
    return(FALSE)
  }

  retained <- as.character(QV$revised_posthoc_map$Item)
  model_syntax <- if(!is.null(QV$cfa_model_syntax) && length(QV$cfa_model_syntax) && nzchar(QV$cfa_model_syntax[1])) QV$cfa_model_syntax[1] else qv_cfa_build_model(retained)$model
  dat <- QV$main_scored; scored <- paste0(retained,"__SCORED")
  cdat <- as.data.frame(dat[,scored,drop=FALSE]); names(cdat)<-retained; cdat[]<-lapply(cdat,qv_safe_numeric)
  n <- nrow(cdat); B <- 50L; seed <- 2026L
  set.seed(seed)
  rows <- vector("list",2L*B); loads <- list(); idx <- 0L

  for(b in seq_len(B)) {
    a <- sort(sample.int(n,floor(n/2),replace=FALSE)); halves <- list(A=a,B=setdiff(seq_len(n),a))
    for(h in names(halves)) {
      idx <- idx+1L; dd <- cdat[halves[[h]],,drop=FALSE]
      cap <- qv_revised_posthoc_capture_fit(dd,model_syntax,retained)
      fit <- cap$fit
      m <- qv_revised_posthoc_fit_metrics(fit,length(retained),cap$warnings)
      m$Split<-b; m$Half<-h; rows[[idx]]<-m
      if(isTRUE(m$Admissible[1]) && inherits(fit,"lavaan")) {
        ld <- qv_cfa_extract_loadings(fit,setNames(QV$revised_posthoc_map$Revised_Factor,QV$revised_posthoc_map$Item))
        if(nrow(ld)) {
          pf <- as.character(QV$revised_posthoc_map$Revised_Factor[match(ld$Item,QV$revised_posthoc_map$Item)])
          ld$Loading_Type <- ifelse(ld$Factor == vapply(pf,qv_cfa_safe_name,character(1)),"PRIMARY","SECONDARY")
          ld$Split<-b; ld$Half<-h
          loads[[length(loads)+1L]]<-ld[,c("Item","Factor","Standardized_Loading","Loading_Type","Split","Half"),drop=FALSE]
        }
      }
    }
  }

  rr <- do.call(rbind,rows); QV$revised_posthoc_split_results <- rr
  conv <- rr$Converged %in% TRUE
  admiss <- rr$Admissible %in% TRUE
  q <- function(x,p) { x<-x[is.finite(x)]; if(!length(x)) NA_real_ else as.numeric(stats::quantile(x,p,na.rm=TRUE,names=FALSE,type=7)) }
  interp_fit <- function(metric, med) {
    if(!is.finite(med)) return("Unavailable")
    if(metric %in% c("CFI","TLI")) { if(med>=.95) "Strong median fit" else if(med>=.90) "Acceptable median fit" else "Median fit requires review" }
    else if(metric=="RMSEA") { if(med<=.06) "Strong median fit" else if(med<=.08) "Acceptable median fit" else "Median fit requires review" }
    else { if(med<=.08) "Acceptable median residual fit" else "Median residual fit requires review" }
  }
  metrics <- c("CFI","TLI","RMSEA","SRMR")
  mt <- do.call(rbind,lapply(metrics,function(m){
    x<-rr[[m]][admiss]; med<-if(length(x))median(x,na.rm=TRUE) else NA_real_
    data.frame(Metric=m,Median=round(med,3),P10=round(q(x,.10),3),P90=round(q(x,.90),3),Interpretation=interp_fit(m,med),stringsAsFactors=FALSE)
  }))
  convpct <- 100*sum(conv)/nrow(rr)
  admpct <- 100*sum(admiss)/nrow(rr)
  mt <- rbind(mt,
    data.frame(Metric="Converged model fits",Median=paste0(sum(conv),"/",nrow(rr)," (",sprintf("%.1f",convpct),"%)"),P10="—",P90="—",Interpretation=if(convpct>=95)"Very good computational convergence" else if(convpct>=90)"Acceptable convergence" else if(convpct>=75)"Convergence requires caution" else "Poor convergence",stringsAsFactors=FALSE),
    data.frame(Metric="Admissible model fits",Median=paste0(sum(admiss),"/",nrow(rr)," (",sprintf("%.1f",admpct),"%)"),P10="—",P90="—",Interpretation=if(admpct>=95)"Very good admissible-solution stability" else if(admpct>=90)"Generally good admissibility" else if(admpct>=75)"Admissibility requires caution" else "Frequent improper solutions",stringsAsFactors=FALSE)
  )
  QV$revised_posthoc_model_stability <- mt

  QV$revised_posthoc_admissibility_summary <- data.frame(
    Diagnostic=c("Total fitted split models","Converged models","Admissible models","Non-positive-definite latent covariance","Factor correlation |r| >= 1","Negative observed residual variance","Non-positive latent variance"),
    Count=c(nrow(rr),sum(conv),sum(admiss),sum(rr$NonPD_Latent_Covariance %in% TRUE),sum(rr$Factor_Correlation_ge_1 %in% TRUE),sum(rr$Negative_Observed_Residual_Variance %in% TRUE),sum(rr$Nonpositive_Latent_Variance %in% TRUE)),
    Percent=round(100*c(1,mean(conv),mean(admiss),mean(rr$NonPD_Latent_Covariance %in% TRUE),mean(rr$Factor_Correlation_ge_1 %in% TRUE),mean(rr$Negative_Observed_Residual_Variance %in% TRUE),mean(rr$Nonpositive_Latent_Variance %in% TRUE)),1),
    stringsAsFactors=FALSE)

  if(length(loads)) {
    ll <- do.call(rbind,loads)
    items <- retained
    itab <- do.call(rbind,lapply(items,function(it){
      x<-ll$Standardized_Loading[ll$Item==it & ll$Loading_Type=="PRIMARY"]; x<-x[is.finite(x)]
      pct<-if(length(x))100*mean(abs(x)>=.40) else NA_real_
      fac<-QV$revised_posthoc_map$Revised_Factor[match(it,QV$revised_posthoc_map$Item)]
      lab<-if(!is.finite(pct))"Unavailable" else if(pct>=90)"Stable" else if(pct>=75)"Generally stable" else if(pct>=50)"Variable" else "Unstable"
      data.frame(Item=it,Factor=fac,Median_Loading=round(if(length(x))median(x) else NA_real_,3),P10=round(q(x,.10),3),P90=round(q(x,.90),3),Models_Loading_ge_40_Percent=round(pct,1),Admissible_Models_With_Item=length(x),Interpretation=lab,stringsAsFactors=FALSE)
    }))
    QV$revised_posthoc_item_stability <- itab
  } else QV$revised_posthoc_item_stability <- data.frame()

  QV$revised_posthoc_crossloading_stability <- data.frame()
  if(length(loads) && !is.null(QV$targeted_cross_loadings) && nrow(QV$targeted_cross_loadings)) {
    ll <- do.call(rbind,loads)
    spec <- QV$targeted_cross_loadings
    cr <- lapply(seq_len(nrow(spec)),function(i){
      it<-spec$Item[i]; pf<-spec$Primary_Factor[i]; sf<-spec$Secondary_Factor[i]
      pfn<-qv_cfa_safe_name(pf); sfn<-qv_cfa_safe_name(sf)
      xp<-ll$Standardized_Loading[ll$Item==it & ll$Factor==pfn]
      xs<-ll$Standardized_Loading[ll$Item==it & ll$Factor==sfn]
      xp<-xp[is.finite(xp)]; xs<-xs[is.finite(xs)]
      spct<-if(length(xs))100*mean(abs(xs)>=.30) else NA_real_
      sint<-if(!is.finite(spct))"Unavailable" else if(spct>=90)"Stable meaningful secondary loading" else if(spct>=75)"Generally stable secondary loading" else if(spct>=50)"Variable secondary loading" else "Weak/unstable secondary loading"
      data.frame(Item=it,Primary_Factor=pf,Secondary_Factor=sf,
                 Median_Primary_Loading=round(if(length(xp))median(xp) else NA_real_,3),
                 Median_Secondary_Loading=round(if(length(xs))median(xs) else NA_real_,3),
                 Secondary_P10=round(q(xs,.10),3),Secondary_P90=round(q(xs,.90),3),
                 Models_Secondary_Loading_ge_30_Percent=round(spct,1),Interpretation=sint,stringsAsFactors=FALSE)
    })
    QV$revised_posthoc_crossloading_stability <- do.call(rbind,cr)
  }

  unstable <- if(nrow(QV$revised_posthoc_item_stability)) mean(QV$revised_posthoc_item_stability$Models_Loading_ge_40_Percent<75,na.rm=TRUE) else 1
  fit_assess <- qv_cfa_model_assessment(QV$cfa_fit_summary[1,,drop=FALSE])
  fit_supported <- fit_assess %in% c("SUPPORTED / STRONG DESCRIPTIVE FIT","SUPPORTED WITH REVIEW")
  stability_strong <- admpct>=90 && unstable<=.25
  stability_failed <- admpct<75 || unstable>.50

  QV$revised_posthoc_status <- if(stability_failed) {
    "REFINEMENT NOT SUPPORTED"
  } else if(stability_strong && fit_supported) {
    "INTERNALLY STABLE PROVISIONAL STRUCTURE"
  } else if(stability_strong && !fit_supported) {
    "INTERNALLY STABLE PROVISIONAL STRUCTURE — GLOBAL FIT REQUIRES REVIEW"
  } else if(fit_supported) {
    "PROMISING PROVISIONAL STRUCTURE"
  } else {
    "PROMISING PROVISIONAL STRUCTURE — GLOBAL FIT AND INTERNAL STABILITY REQUIRE REVIEW"
  }

  qv_set_module("Repeated-split internal stability","COMPLETE",status,paste0(B," splits; ",sum(conv),"/",nrow(rr)," converged; ",sum(admiss),"/",nrow(rr)," admissible; status=",QV$revised_posthoc_status))
  TRUE
}
