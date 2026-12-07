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
# QuestionnaireValidator - Module 8: Construct Validity
# ==============================================================================
# Principles:
#   * Structural decisions are completed before external validity hypotheses.
#   * External convergent/discriminant validity is evaluated against prespecified
#     directional/magnitude hypotheses, not p values alone.
#   * AVE, HTMT, factor correlations and Fornell-Larcker are complementary
#     internal construct-validity diagnostics, not interchangeable pass/fail tests.
#   * No item or factor is modified automatically in response to validity results.
# ==============================================================================

qv_cv_num_setting <- function(name, default) {
  x <- suppressWarnings(as.numeric(qv_get_setting(name, as.character(default))))
  if (!is.finite(x)) default else x
}

qv_cv_correlation_method <- function() {
  x <- toupper(qv_get_setting("Construct_Validity_Correlation", "SPEARMAN"))
  if (!x %in% c("SPEARMAN", "PEARSON")) x <- "SPEARMAN"
  tolower(x)
}

qv_cv_boot_ci <- function(x, y, method="spearman", B=1000L, seed=2026L) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]
  n <- length(x)
  if (n < 10L || length(unique(x)) < 2L || length(unique(y)) < 2L) {
    return(c(low=NA_real_, high=NA_real_))
  }
  B <- max(200L, min(as.integer(B), 5000L))
  set.seed(as.integer(seed))
  vals <- replicate(B, {
    ii <- sample.int(n, n, replace=TRUE)
    suppressWarnings(cor(x[ii], y[ii], method=method, use="complete.obs"))
  })
  vals <- vals[is.finite(vals)]
  if (length(vals) < max(100L, floor(B*.5))) return(c(low=NA_real_, high=NA_real_))
  as.numeric(stats::quantile(vals, c(.025,.975), na.rm=TRUE, names=FALSE, type=6))
}

qv_cv_cor_one <- function(x, y, method, B, seed) {
  ok <- is.finite(x) & is.finite(y)
  n <- sum(ok)
  if (n < 10L || length(unique(x[ok])) < 2L || length(unique(y[ok])) < 2L) {
    return(c(n=n, estimate=NA_real_, p=NA_real_, ci_low=NA_real_, ci_high=NA_real_))
  }
  tt <- tryCatch(suppressWarnings(cor.test(x[ok], y[ok], method=method, exact=FALSE)), error=function(e) NULL)
  est <- if (is.null(tt)) suppressWarnings(cor(x[ok],y[ok],method=method)) else unname(tt$estimate[1])
  p <- if (is.null(tt)) NA_real_ else tt$p.value
  ci <- qv_cv_boot_ci(x[ok],y[ok],method=method,B=B,seed=seed)
  c(n=n, estimate=est, p=p, ci_low=ci[1], ci_high=ci[2])
}

qv_cv_score_columns <- function() {
  cols <- grep("^Score_", names(QV$final_scores), value=TRUE)
  cols <- cols[!grepl("_0_100$", cols)]
  cols
}

qv_cv_scalar <- function(x) {
  z <- qv_value(x)
  if (is.na(z)) "" else z
}

qv_cv_score_lookup <- function(questionnaire_score) {
  requested <- qv_cv_scalar(questionnaire_score)
  if (!nzchar(requested)) return(list(ok=FALSE, requested=requested, column=NA_character_, label=requested, reason="Questionnaire_Score is blank."))

  # Student-facing labels come from the v2.2 dropdown: Total score + unique Domain values.
  if (toupper(requested) == "TOTAL SCORE") {
    col <- "Score_Total"
    if (!col %in% names(QV$final_scores)) {
      return(list(ok=FALSE, requested=requested, column=col, label="Total score", reason="A total score was requested, but the final structural model did not authorize/generate Score_Total."))
    }
    return(list(ok=TRUE, requested=requested, column=col, label="Total score", reason=""))
  }

  map <- QV$final_score_map
  if (!is.null(map) && is.data.frame(map) && nrow(map)) {
    domains <- as.character(map$Domain)
    hit <- which(tolower(trimws(domains)) == tolower(trimws(requested)))
    if (length(hit)) {
      domain <- domains[hit[1]]
      col <- paste0("Score_", qv_cfa_safe_name(domain))
      if (col %in% names(QV$final_scores)) return(list(ok=TRUE, requested=requested, column=col, label=domain, reason=""))
      return(list(ok=FALSE, requested=requested, column=col, label=domain, reason=paste0("The requested domain exists, but its final score column was not generated: ", col, ".")))
    }
  }

  # Defensive compatibility for a technically supplied internal score name.
  if (requested %in% names(QV$final_scores) && grepl("^Score_", requested)) {
    return(list(ok=TRUE, requested=requested, column=requested, label=gsub("^Score_", "", requested), reason=""))
  }

  list(ok=FALSE, requested=requested, column=NA_character_, label=requested, reason="Questionnaire_Score does not match Total score or any final questionnaire domain.")
}

qv_cv_external_joined <- function() {
  dat <- QV$input_v22$construct_data
  if (is.null(dat) || !is.data.frame(dat) || !nrow(dat) || !"ID" %in% names(dat)) return(data.frame())
  ids <- as.character(QV$final_scores$ID)
  idx <- match(ids, as.character(dat$ID))
  ext <- dat[idx, setdiff(names(dat), "ID"), drop=FALSE]
  data.frame(QV$final_scores, ext, check.names=FALSE, stringsAsFactors=FALSE)
}

qv_cv_external_analysis <- function() {
  plan <- QV$input_v22$construct_plan
  joined <- qv_cv_external_joined()
  if (is.null(plan) || !is.data.frame(plan) || !nrow(plan) || !nrow(joined)) return(data.frame())

  method <- qv_cv_correlation_method()
  B <- as.integer(qv_cv_num_setting("Construct_Validity_Bootstrap_Iterations", 1000))
  seed <- as.integer(qv_cv_num_setting("Random_Seed", 2026))
  rows <- vector("list", nrow(plan))

  for (i in seq_len(nrow(plan))) {
    requested_score <- qv_cv_scalar(plan$Questionnaire_Score[i])
    ext <- qv_cv_scalar(plan$External_Variable[i])
    type <- toupper(qv_cv_scalar(plan$Validity_Type[i]))
    expected_dir <- toupper(qv_cv_scalar(plan$Expected_Direction[i]))
    threshold <- suppressWarnings(as.numeric(plan$Magnitude_Threshold[i]))

    family <- if (type == "CONVERGENT") "Convergent" else if (type == "DISCRIMINANT") "External discriminant" else as.character(plan$Validity_Type[i])
    score_info <- qv_cv_score_lookup(requested_score)
    input_problem <- character()
    if (!type %in% c("CONVERGENT", "DISCRIMINANT")) input_problem <- c(input_problem, "Validity_Type must be Convergent or Discriminant.")
    if (!expected_dir %in% c("POSITIVE", "NEGATIVE", "ANY")) input_problem <- c(input_problem, "Expected_Direction must be Positive, Negative, or Any.")
    if (!is.finite(threshold) || threshold < 0 || threshold > 1) input_problem <- c(input_problem, "Magnitude_Threshold must be between 0 and 1.")
    if (!ext %in% names(joined)) input_problem <- c(input_problem, paste0("External variable not found: ", ext, "."))
    if (!isTRUE(score_info$ok)) input_problem <- c(input_problem, score_info$reason)

    if (length(input_problem)) {
      rows[[i]] <- data.frame(
        Hypothesis_ID=sprintf("CV_%03d", i), Plan_Row=i, Family=family,
        Questionnaire_Score=requested_score, Final_Score=ifelse(is.na(score_info$column), "", score_info$column),
        External_Variable=ext, Correlation_Method=tools::toTitleCase(method),
        N=NA_integer_, Estimate=NA_real_, CI95_Low=NA_real_, CI95_High=NA_real_, p_value=NA_real_,
        Expected_Direction=tools::toTitleCase(tolower(expected_dir)),
        Magnitude_Threshold=threshold,
        Magnitude_Rule=if (type=="CONVERGENT") paste0("|r| >= ", ifelse(is.finite(threshold), sprintf("%.2f",threshold), "NA")) else if (type=="DISCRIMINANT") paste0("|r| < ", ifelse(is.finite(threshold), sprintf("%.2f",threshold), "NA")) else "INVALID",
        Direction_Met="NOT EVALUATED", Magnitude_Met="NOT EVALUATED",
        Hypothesis_Result="NOT EVALUATED", Input_Status="REVIEW",
        Review_Reason=paste(unique(input_problem), collapse=" "), stringsAsFactors=FALSE
      )
      next
    }

    x <- qv_safe_numeric(joined[[score_info$column]])
    y <- qv_safe_numeric(joined[[ext]])
    rr <- qv_cv_cor_one(x, y, method, B, seed + 1000L + i)
    r <- as.numeric(rr["estimate"])
    direction_ok <- if (!is.finite(r)) FALSE else if (expected_dir=="POSITIVE") r > 0 else if (expected_dir=="NEGATIVE") r < 0 else TRUE
    magnitude_ok <- if (!is.finite(r)) FALSE else if (type=="CONVERGENT") abs(r) >= threshold else abs(r) < threshold
    evaluable <- is.finite(r)
    result <- if (!evaluable) "NOT EVALUATED" else if (direction_ok && magnitude_ok) "SUPPORTED" else "NOT SUPPORTED"

    rows[[i]] <- data.frame(
      Hypothesis_ID=sprintf("CV_%03d", i), Plan_Row=i, Family=family,
      Questionnaire_Score=requested_score, Final_Score=score_info$column,
      External_Variable=ext, Correlation_Method=tools::toTitleCase(method),
      N=as.integer(rr["n"]), Estimate=round(r,4), CI95_Low=round(as.numeric(rr["ci_low"]),4), CI95_High=round(as.numeric(rr["ci_high"]),4), p_value=as.numeric(rr["p"]),
      Expected_Direction=tools::toTitleCase(tolower(expected_dir)), Magnitude_Threshold=round(threshold,4),
      Magnitude_Rule=if (type=="CONVERGENT") paste0("|r| >= ",sprintf("%.2f",threshold)) else paste0("|r| < ",sprintf("%.2f",threshold)),
      Direction_Met=if (!evaluable) "NOT EVALUATED" else ifelse(direction_ok,"YES","NO"),
      Magnitude_Met=if (!evaluable) "NOT EVALUATED" else ifelse(magnitude_ok,"YES","NO"),
      Hypothesis_Result=result,
      Input_Status=ifelse(evaluable,"OK","REVIEW"),
      Review_Reason=ifelse(evaluable,"","Insufficient paired numeric observations or no variation in one of the variables."),
      stringsAsFactors=FALSE
    )
  }

  do.call(rbind, rows)
}

qv_cv_final_loading_table <- function() {
  pe <- tryCatch(lavaan::parameterEstimates(QV$final_cfa_fit, standardized=TRUE), error=function(e) data.frame())
  if (!nrow(pe)) return(data.frame())
  z <- pe[pe$op=="=~",c("lhs","rhs","std.all"),drop=FALSE]
  names(z) <- c("Factor","Item","Standardized_Loading")
  z$Standardized_Loading <- as.numeric(z$Standardized_Loading)
  if(qv_is_revised_posthoc() && !is.null(QV$targeted_cross_loadings) && is.data.frame(QV$targeted_cross_loadings) && nrow(QV$targeted_cross_loadings)) {
    pf <- as.character(QV$revised_posthoc_map$Revised_Factor[match(z$Item,QV$revised_posthoc_map$Item)])
    z <- z[z$Factor == vapply(pf,qv_cfa_safe_name,character(1)),,drop=FALSE]
  }
  z
}

qv_cv_ave_cr <- function() {
  ld <- qv_cv_final_loading_table()
  if (!nrow(ld)) return(data.frame())
  facs <- unique(ld$Factor)
  out <- lapply(facs,function(f){
    x <- ld$Standardized_Loading[ld$Factor==f]
    x <- x[is.finite(x)]
    theta <- pmax(0,1-x^2)
    ave <- if (length(x)) sum(x^2)/(sum(x^2)+sum(theta)) else NA_real_
    cr <- if (length(x)) (sum(x)^2)/((sum(x)^2)+sum(theta)) else NA_real_
    data.frame(Factor=f,N_Items=length(x),AVE=round(ave,4),Sqrt_AVE=round(sqrt(ave),4),CR=round(cr,4),AVE_Review=ifelse(is.finite(ave)&&ave>=.50,"MEETS .50 HEURISTIC","REVIEW < .50"),stringsAsFactors=FALSE)
  })
  do.call(rbind,out)
}

qv_cv_factor_cor_matrix <- function() {
  if (is.null(QV$final_cfa_fit) || !inherits(QV$final_cfa_fit,"lavaan")) return(NULL)
  psi <- tryCatch(lavaan::lavInspect(QV$final_cfa_fit,"cor.lv"), error=function(e) NULL)
  if (is.null(psi)) return(NULL)
  as.matrix(psi)
}

qv_cv_htmt <- function() {
  map <- QV$final_score_map
  if (is.null(map) || !is.data.frame(map) || !nrow(map)) return(list(matrix=NULL,long=data.frame(),applicability="NOT AVAILABLE"))
  if (nrow(map) < 2L) return(list(matrix=NULL,long=data.frame(),applicability="NOT APPLICABLE — SINGLE FACTOR"))
  all_items <- unique(unlist(strsplit(as.character(map$Items),", ",fixed=TRUE)))
  cols <- paste0(all_items,"__SCORED")
  dat <- as.data.frame(QV$main_scored[,cols,drop=FALSE]); names(dat)<-all_items; dat[]<-lapply(dat,qv_safe_numeric)
  mode <- qv_response_mode(all_items)
  R <- if (identical(mode,"CONTINUOUS")) {
    tryCatch(stats::cor(dat,use="pairwise.complete.obs",method="pearson"), error=function(e) NULL)
  } else {
    tryCatch(suppressWarnings(psych::polychoric(dat,correct=.5)$rho), error=function(e) NULL)
  }
  if (is.null(R)) return(list(matrix=NULL,long=data.frame(),applicability="UNAVAILABLE"))
  R <- as.matrix(R)
  facs <- as.character(map$Factor)
  domains <- as.character(map$Domain); names(domains) <- facs
  item_by_factor <- setNames(lapply(seq_len(nrow(map)),function(i) strsplit(as.character(map$Items[i]),", ",fixed=TRUE)[[1]]),facs)
  H <- matrix(1,length(facs),length(facs),dimnames=list(facs,facs))
  rows <- list(); k<-0L
  for (i in seq_along(facs)) for (j in seq_along(facs)) if (j>i) {
    a<-item_by_factor[[facs[i]]]; b<-item_by_factor[[facs[j]]]
    hetero <- abs(R[a,b,drop=FALSE]); hetero <- hetero[is.finite(hetero)]
    wa <- abs(R[a,a,drop=FALSE][upper.tri(R[a,a,drop=FALSE])]); wa<-wa[is.finite(wa)]
    wb <- abs(R[b,b,drop=FALSE][upper.tri(R[b,b,drop=FALSE])]); wb<-wb[is.finite(wb)]
    ht <- if (length(hetero)&&length(wa)&&length(wb)&&mean(wa)>0&&mean(wb)>0) mean(hetero)/sqrt(mean(wa)*mean(wb)) else NA_real_
    H[i,j]<-H[j,i]<-ht
    k<-k+1L
    rows[[k]]<-data.frame(Factor_1=facs[i],Factor_2=facs[j],Domain_1=domains[facs[i]],Domain_2=domains[facs[j]],HTMT=round(ht,4),Assessment=ifelse(!is.finite(ht),"UNAVAILABLE",ifelse(ht<.85,"SUPPORTED",ifelse(ht<.90,"REVIEW","STRONG REVIEW"))),stringsAsFactors=FALSE)
  }
  long <- if(length(rows)) do.call(rbind,rows) else data.frame()
  list(matrix=H,long=long,applicability="APPLICABLE")
}

qv_cv_fornell_larcker <- function(ave_table, factor_cor) {
  if (is.null(factor_cor) || !is.matrix(factor_cor) || nrow(factor_cor) < 2L) return(list(matrix=NULL,long=data.frame(),applicability="NOT APPLICABLE — SINGLE FACTOR"))
  if (is.null(ave_table) || !is.data.frame(ave_table) || !nrow(ave_table)) return(list(matrix=NULL,long=data.frame(),applicability="UNAVAILABLE"))
  facs <- rownames(factor_cor)
  sq <- setNames(ave_table$Sqrt_AVE,ave_table$Factor)
  M <- abs(factor_cor); diag(M) <- sq[facs]
  rows<-list();k<-0L
  for (i in seq_along(facs)) for (j in seq_along(facs)) if(j>i){
    corr<-abs(factor_cor[i,j]); pass<-is.finite(corr)&&is.finite(sq[facs[i]])&&is.finite(sq[facs[j]])&&sq[facs[i]]>corr&&sq[facs[j]]>corr
    k<-k+1L; rows[[k]]<-data.frame(Factor_1=facs[i],Factor_2=facs[j],Abs_Factor_Correlation=round(corr,4),Sqrt_AVE_Factor_1=round(sq[facs[i]],4),Sqrt_AVE_Factor_2=round(sq[facs[j]],4),Result=ifelse(pass,"SUPPORTED","REVIEW"),stringsAsFactors=FALSE)
  }
  list(matrix=M,long=if(length(rows))do.call(rbind,rows)else data.frame(),applicability="APPLICABLE")
}

qv_cv_family_assessment <- function(tab, family) {
  x <- tab[tab$Family==family,,drop=FALSE]
  if (!nrow(x)) return(c(status="NOT AVAILABLE", supported=NA_character_))
  evaluated <- x$Hypothesis_Result %in% c("SUPPORTED","NOT SUPPORTED")
  n_all <- nrow(x); n_eval <- sum(evaluated)
  if (!n_eval) return(c(status="REVIEW — NOT EVALUATED", supported=paste0("0/",n_all," evaluated")))
  s <- sum(x$Hypothesis_Result[evaluated]=="SUPPORTED",na.rm=TRUE)
  prop <- s/n_eval
  status <- if (prop>=.75) "SUPPORTED" else if (prop>=.50) "PARTIALLY SUPPORTED" else "NOT SUPPORTED"
  if (n_eval < n_all && status == "SUPPORTED") status <- "SUPPORTED WITH REVIEW"
  else if (n_eval < n_all) status <- paste0(status," / INCOMPLETE")
  c(status=status,supported=paste0(s,"/",n_eval," evaluated; ",n_all-n_eval," not evaluated"))
}

qv_run_construct_validity <- function() {
  if (is.null(QV$final_scores) || !nrow(QV$final_scores) || is.null(QV$final_cfa_fit) || !inherits(QV$final_cfa_fit,"lavaan")) {
    qv_log("CANNOT ANALYSE","Construct validity","Module 8 prerequisites","Construct validity could not start because final scoring/CFA results are unavailable.","Complete Module 7 first.")
    qv_set_module("Construct validity","CANNOT ANALYSE","Final scoring/CFA unavailable.","")
    return(FALSE)
  }

  QV$construct_external <- qv_cv_external_analysis()
  QV$construct_ave_cr <- qv_cv_ave_cr()
  QV$construct_factor_cor <- qv_cv_factor_cor_matrix()
  ht <- qv_cv_htmt(); QV$construct_htmt_matrix<-ht$matrix; QV$construct_htmt<-ht$long; QV$construct_htmt_applicability <- ht$applicability
  fl <- qv_cv_fornell_larcker(QV$construct_ave_cr,QV$construct_factor_cor); QV$construct_fornell_matrix<-fl$matrix; QV$construct_fornell<-fl$long; QV$construct_fornell_applicability <- fl$applicability

  conv <- qv_cv_family_assessment(QV$construct_external,"Convergent")
  disc_ext <- qv_cv_family_assessment(QV$construct_external,"External discriminant")
  single_factor <- !is.null(QV$final_score_map) && is.data.frame(QV$final_score_map) && nrow(QV$final_score_map) == 1L
  ht_status <- if (single_factor) "NOT APPLICABLE — SINGLE FACTOR" else if (is.null(QV$construct_htmt) || !is.data.frame(QV$construct_htmt) || !nrow(QV$construct_htmt)) "NOT AVAILABLE" else if (all(QV$construct_htmt$HTMT<.85,na.rm=TRUE)) "SUPPORTED" else if (all(QV$construct_htmt$HTMT<.90,na.rm=TRUE)) "REVIEW" else "NOT SUPPORTED / STRONG REVIEW"
  fl_status <- if (single_factor) "NOT APPLICABLE — SINGLE FACTOR" else if (is.null(QV$construct_fornell) || !is.data.frame(QV$construct_fornell) || !nrow(QV$construct_fornell)) "NOT AVAILABLE" else if (all(QV$construct_fornell$Result=="SUPPORTED")) "SUPPORTED" else "REVIEW"
  ave_n <- if (nrow(QV$construct_ave_cr)) sum(QV$construct_ave_cr$AVE>=.50,na.rm=TRUE) else 0L
  ave_status <- if (!nrow(QV$construct_ave_cr)) "NOT AVAILABLE" else if (ave_n==nrow(QV$construct_ave_cr)) "ALL FACTORS >= .50" else paste0(ave_n,"/",nrow(QV$construct_ave_cr)," factors >= .50; interpret with CR/loadings")

  QV$construct_summary <- data.frame(
    Metric=c("External convergent validity","Convergent hypotheses supported","External discriminant validity","External discriminant hypotheses supported","AVE summary","HTMT internal discriminant validity","Fornell-Larcker supplementary check","Analysis sample for external correlations","Automatic model/item modification"),
    Value=c(conv["status"],conv["supported"],disc_ext["status"],disc_ext["supported"],ave_status,ht_status,fl_status,paste0("Full available post-structural-validation sample (maximum n=",nrow(QV$main_scored),")"),"None"),
    stringsAsFactors=FALSE
  )

  major_review <- any(grepl("NOT SUPPORTED", c(conv["status"],disc_ext["status"]), fixed=TRUE)) || (!single_factor && grepl("NOT SUPPORTED",ht_status))
  review_pool <- c(conv["status"],disc_ext["status"], if(!single_factor) c(ht_status,fl_status) else character())
  has_review <- any(grepl("REVIEW|PARTIALLY|INCOMPLETE|NOT EVALUATED", review_pool))
  overall <- if (major_review) "CONSTRUCT VALIDITY REQUIRES REVIEW" else if (has_review) "SUPPORTED WITH REVIEW" else "SUPPORTED"
  if (qv_is_revised_posthoc()) {
    overall <- paste0("PROVISIONAL POST-HOC DIAGNOSTICS — ", overall)
  } else if (qv_is_adaptation() && isTRUE(QV$adaptation_full_diagnostic_mode)) {
    overall <- paste0("PROVISIONAL DIAGNOSTICS — STRUCTURAL VALIDITY REQUIRES REVIEW; ", overall)
  }
  QV$construct_decision <- overall
  QV$construct_summary <- rbind(data.frame(Metric="Overall construct-validity teaching decision",Value=overall,stringsAsFactors=FALSE),QV$construct_summary)

  if (major_review) qv_log("REVIEW","Construct validity","Validity hypotheses","One or more prespecified validity families or internal discriminant diagnostics require review.","Inspect effect sizes, confidence intervals, HTMT and theoretical expectations; do not change items automatically.")
  qv_set_module("Construct validity",if(qv_is_revised_posthoc()) "REVIEW" else "AVAILABLE",paste0(if(qv_is_revised_posthoc()) "Provisional construct-validity diagnostics completed: " else "Construct-validity analysis completed: ",overall,"."),paste0("external hypotheses=",nrow(QV$construct_external),"; HTMT=",ht_status,if(qv_is_revised_posthoc()) "; independent confirmation required" else ""))
  TRUE
}
