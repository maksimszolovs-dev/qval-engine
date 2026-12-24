#!/usr/bin/env Rscript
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

args <- commandArgs(trailingOnly=TRUE)
get_arg <- function(prefix, default=NULL){ hit <- args[startsWith(args,prefix)]; if(!length(hit)) return(default); sub(prefix,"",hit[[1]],fixed=TRUE) }
request_path <- get_arg("--request=")
result_path <- get_arg("--result=")
if (is.null(request_path) || is.null(result_path)) stop("--request and --result are required", call.=FALSE)
if (!requireNamespace("jsonlite", quietly=TRUE)) stop("jsonlite is required", call.=FALSE)
req <- jsonlite::fromJSON(request_path, simplifyVector=FALSE)
`%||%` <- function(x,y) if(is.null(x)||length(x)==0) y else x
qv284_script_path <- sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly=FALSE), value=TRUE)[1])
source(file.path(dirname(normalizePath(qv284_script_path,winslash="/",mustWork=TRUE)),"qval_score_core_v284.R"),local=TRUE)
source(file.path(dirname(normalizePath(qv284_script_path,winslash="/",mustWork=TRUE)),"qval_group_regression_v284.R"),local=TRUE)
scalar <- function(x, d="") { if(is.null(x)||!length(x)) return(d); as.character(x[[1]]) }
num <- function(x, d=NA_real_) { z<-suppressWarnings(as.numeric(x)); if(!length(z)||!is.finite(z[1])) d else z[1] }
read_source <- function(path){
  ext <- tolower(tools::file_ext(path))
  if(ext=="csv") return(utils::read.csv(path, check.names=FALSE, stringsAsFactors=FALSE))
  if(ext %in% c("xlsx","xls")){
    if(!requireNamespace("readxl",quietly=TRUE)) stop("readxl is required for Excel input",call.=FALSE)
    sheets <- readxl::excel_sheets(path)
    if(!length(sheets)) stop("The Excel file contains no worksheets.",call.=FALSE)
    sheet_scores <- vapply(seq_along(sheets),function(i){
      probe <- tryCatch(readxl::read_excel(path,sheet=sheets[[i]],n_max=50,.name_repair="minimal"),error=function(e)NULL)
      if(is.null(probe)) -Inf else ncol(probe)*1000+nrow(probe)
    },numeric(1))
    pick <- which.max(sheet_scores)
    return(as.data.frame(readxl::read_excel(path,sheet=sheets[[pick]],.name_repair="minimal"),check.names=FALSE,stringsAsFactors=FALSE))
  }
  stop("KNOWN_GROUPS supports CSV/XLSX/XLS source files.", call.=FALSE)
}
clean_numeric <- function(x){ suppressWarnings(as.numeric(as.character(x))) }
skewness <- function(x){ x<-x[is.finite(x)]; n<-length(x); if(n<3) return(NA_real_); s<-stats::sd(x); if(!is.finite(s)||s==0) return(0); m<-mean(x); (n/((n-1)*(n-2))) * sum(((x-m)/s)^3) }
extreme_outliers <- function(x){ x<-x[is.finite(x)]; if(length(x)<4) return(0L); q<-stats::quantile(x,c(.25,.75),na.rm=TRUE,type=7); iq<-q[2]-q[1]; if(!is.finite(iq)||iq==0) return(0L); sum(x < q[1]-3*iq | x > q[2]+3*iq) }
shapiro_p <- function(x){ x<-x[is.finite(x)]; if(length(x)<3||length(unique(x))<3) return(NA_real_); if(length(x)>5000) x<-x[seq_len(5000)]; tryCatch(stats::shapiro.test(x)$p.value,error=function(e)NA_real_) }
classify_distribution <- function(x){
  x<-x[is.finite(x)]; n<-length(x); sk<-skewness(x); sp<-shapiro_p(x); eo<-extreme_outliers(x)
  if(n < 5) return(list(n=n,skew=sk,shapiro=sp,extreme=eo,assessment="INSUFFICIENT",parametric=FALSE,reason="Group has fewer than 5 evaluable scores."))
  if(n < 15){
    ok <- is.finite(sk) && abs(sk)<=1 && (is.na(sp)||sp>=.05) && eo==0
    return(list(n=n,skew=sk,shapiro=sp,extreme=eo,assessment=if(ok)"COMPATIBLE" else "CLEARLY_NON_NORMAL",parametric=ok,reason=if(ok)"Small group met the conservative parametric-compatibility rule." else "Small group did not meet the conservative parametric-compatibility rule."))
  }
  bad <- (is.finite(sk) && abs(sk)>2) || (eo>=1 && is.finite(sk) && abs(sk)>1) || (!is.na(sp)&&sp<.01&&is.finite(sk)&&abs(sk)>1&&eo>=1)
  list(n=n,skew=sk,shapiro=sp,extreme=eo,assessment=if(bad)"CLEARLY_NON_NORMAL" else "COMPATIBLE",parametric=!bad,reason=if(bad)"Substantial distributional departure detected by the predefined QVal rule." else "Distribution is suitable for the parametric comparison branch under the predefined QVal rule.")
}
brown_forsythe_p <- function(x,g){
  ok<-is.finite(x)&!is.na(g); x<-x[ok]; g<-droplevels(as.factor(g[ok])); if(nlevels(g)<2) return(NA_real_)
  z<-ave(x,g,FUN=function(v)abs(v-stats::median(v,na.rm=TRUE)))
  fit<-tryCatch(stats::aov(z~g),error=function(e)NULL); if(is.null(fit)) return(NA_real_)
  sm<-summary(fit)[[1]]; if(!nrow(sm)) return(NA_real_); as.numeric(sm[1,"Pr(>F)"])
}
hedges_g <- function(a,b){
  a<-a[is.finite(a)]; b<-b[is.finite(b)]; n1<-length(a);n2<-length(b); if(n1<2||n2<2)return(NA_real_)
  sp2<-((n1-1)*stats::var(a)+(n2-1)*stats::var(b))/(n1+n2-2); if(!is.finite(sp2)||sp2<=0)return(NA_real_)
  d<-(mean(a)-mean(b))/sqrt(sp2); df<-n1+n2-2; J<-1-(3/(4*df-1)); J*d
}
rank_biserial <- function(a,b){
  a<-a[is.finite(a)]; b<-b[is.finite(b)]; if(!length(a)||!length(b)) return(NA_real_)
  r<-rank(c(a,b),ties.method="average"); R1<-sum(r[seq_along(a)]); U1<-R1-length(a)*(length(a)+1)/2
  2*U1/(length(a)*length(b))-1
}
omega_sq <- function(x,g){
  g<-droplevels(as.factor(g)); fit<-stats::aov(x~g); sm<-summary(fit)[[1]]; ssb<-sm[1,"Sum Sq"]; dfb<-sm[1,"Df"]; mse<-sm[2,"Mean Sq"]; sst<-sum((x-mean(x))^2); max(0,(ssb-dfb*mse)/(sst+mse))
}
# dev.317: (H - k + 1)/(n - k) is eta-squared H (Cohen, 2008; Tomczak & Tomczak, 2014), as in rstatix::kruskal_effsize; it is labelled accordingly.
epsilon_sq <- function(H,n,k){ if(!is.finite(H)||n<=k) return(NA_real_); max(0,(H-k+1)/(n-k)) }
bootstrap_ci <- function(a,b,fun,B=600,seed=2026,level=.95){
  a<-a[is.finite(a)];b<-b[is.finite(b)]; if(length(a)<2||length(b)<2)return(c(NA_real_,NA_real_)); set.seed(seed); z<-rep(NA_real_,B)
  for(i in seq_len(B)) z[i]<-fun(sample(a,length(a),TRUE),sample(b,length(b),TRUE))
  if(sum(is.finite(z))<max(50,B*.5)) return(c(NA_real_,NA_real_)); as.numeric(stats::quantile(z,c((1-level)/2,1-(1-level)/2),na.rm=TRUE,type=7))
}
fmt_pattern <- function(x) toupper(trimws(as.character(x %||% "ANY DIFFERENCE")))
pattern_eval_2 <- function(m1,m2,pattern,level1,level2,p){
  pat<-fmt_pattern(pattern); if(pat %in% c("NOT PRESPECIFIED","NONE","")) return("NOT PRESPECIFIED"); dir<-"NOT PRESPECIFIED"; correct<-TRUE
  if(grepl("^HIGHER:",pat)){ tgt<-trimws(sub("^HIGHER:","",pat)); dir<-paste(tgt,"higher"); if(tgt==toupper(level1)) correct<-m1>m2 else if(tgt==toupper(level2)) correct<-m2>m1 }
  if(grepl("^LOWER:",pat)){ tgt<-trimws(sub("^LOWER:","",pat)); dir<-paste(tgt,"lower"); if(tgt==toupper(level1)) correct<-m1<m2 else if(tgt==toupper(level2)) correct<-m2<m1 }
  if(p<.05 && correct) "SUPPORTED" else "NOT SUPPORTED"
}
dunn_holm <- function(x,g){
  g<-droplevels(as.factor(g)); lev<-levels(g); r<-rank(x,ties.method="average"); N<-length(x); ties<-table(x); C<-1-sum(ties^3-ties)/(N^3-N); if(!is.finite(C)||C<=0) C<-1
  out<-list(); k<-0L
  for(i in seq_len(length(lev)-1)) for(j in (i+1):length(lev)){
    k<-k+1L; gi<-g==lev[i];gj<-g==lev[j]; ni<-sum(gi);nj<-sum(gj); mr1<-mean(r[gi]);mr2<-mean(r[gj]); se<-sqrt((N*(N+1)/12)*C*(1/ni+1/nj)); z<-(mr1-mr2)/se; p<-2*stats::pnorm(-abs(z)); a<-x[gi];b<-x[gj]
    out[[k]]<-data.frame(Group_1=lev[i],Group_2=lev[j],Statistic=z,Raw_p=p,Effect_Size_Type="Rank-biserial r",Effect_Size=rank_biserial(a,b),stringsAsFactors=FALSE)
  }
  d<-do.call(rbind,out); d$Adjusted_p<-stats::p.adjust(d$Raw_p,method="holm"); d
}

# dev.319: per-pair evaluation is returned row by row (shown on screen and exported),
# and "=" is evaluated as equivalence: the 90% bootstrap CI of Hedges' g must lie
# entirely within +/- the prespecified margin (TOST logic, alpha = .05; Lakens, 2017).
evaluate_pair_hypotheses <- function(specs, pair_rows, x, g, parametric, score_name="", B=600, seed=2026){
  empty <- list(result="NOT PRESPECIFIED", rows=list())
  if(is.null(specs) || !length(specs)) return(empty)
  specified <- list()
  for(i in seq_along(specs)){
    sp <- specs[[i]]
    rel <- scalar(sp$relation, "")
    if(rel %in% c(">","<","=")) specified[[length(specified)+1L]] <- sp
  }
  if(!length(specified)) return(empty)
  central <- tapply(x, g, if(parametric) mean else stats::median)
  rows <- list(); n_total <- 0L; n_supported <- 0L
  for(k in seq_along(specified)){
    sp <- specified[[k]]
    a <- scalar(sp$group1); b <- scalar(sp$group2); rel <- scalar(sp$relation)
    n_total <- n_total + 1L
    mag <- suppressWarnings(as.numeric(scalar(sp$expected_magnitude, "")))
    row <- list(Score=score_name,Group_1=a,Relation=rel,Group_2=b,Central_Type=if(parametric)"Mean" else "Median",
                Central_1=NA_real_,Central_2=NA_real_,Method="",Adjusted_p=NA_real_,Effect_Size_Type="",Effect_Size=NA_real_,
                Effect_CI_Low=NA_real_,Effect_CI_High=NA_real_,CI_Level=NA_real_,Threshold=if(is.finite(mag)) abs(mag) else NA_real_,Threshold_Effect=if(is.finite(mag)) abs(mag) else NA_real_,
                Result="NOT EVALUATED",Reason="")
    if(!a %in% names(central) || !b %in% names(central)){ row$Reason <- "Group not observed."; rows[[k]] <- row; next }
    row$Central_1 <- unname(central[[a]]); row$Central_2 <- unname(central[[b]])
    xa <- x[g==a]; xb <- x[g==b]
    if(rel == "="){
      margin <- if(is.finite(mag) && mag > 0) abs(mag) else 0.30
      gval <- hedges_g(xa, xb); ci <- bootstrap_ci(xa, xb, hedges_g, B, seed + k, level=.90)
      row$Method <- "Equivalence: 90% bootstrap CI of Hedges' g within the margin"
      row$Effect_Size_Type <- "Hedges' g"; row$Effect_Size <- gval; row$Effect_CI_Low <- ci[1]; row$Effect_CI_High <- ci[2]; row$CI_Level <- .90; row$Threshold <- margin
      if(!all(is.finite(ci))){ row$Result <- "NOT EVALUATED"; row$Reason <- "Bootstrap CI could not be estimated." }
      else if(ci[1] > -margin && ci[2] < margin){ row$Result <- "SUPPORTED"; row$Reason <- sprintf("The 90%% CI of g lies within +/-%.2f.", margin); n_supported <- n_supported + 1L }
      else if(ci[1] >= margin || ci[2] <= -margin){ row$Result <- "NOT SUPPORTED"; row$Reason <- sprintf("The 90%% CI of g lies entirely beyond +/-%.2f: the groups differ.", margin) }
      else { row$Result <- "INCONCLUSIVE"; row$Reason <- sprintf("The 90%% CI of g extends beyond +/-%.2f: equivalence is not shown (the sample may be too small).", margin) }
      rows[[k]] <- row; next
    }
    direction_ok <- if(rel == ">") central[[a]] > central[[b]] else central[[a]] < central[[b]]
    pr <- NULL; flip <- FALSE
    if(!is.null(pair_rows) && nrow(pair_rows)){
      hit <- which((pair_rows$Group_1==a & pair_rows$Group_2==b) | (pair_rows$Group_1==b & pair_rows$Group_2==a))
      if(length(hit)){ pr <- pair_rows[hit[1],,drop=FALSE]; flip <- pr$Group_1[1]==b }
    }
    if(!is.null(pr)){
      row$Method <- as.character(pr$Method[1]); row$Adjusted_p <- pr$Adjusted_p[1]; row$Effect_Size_Type <- as.character(pr$Effect_Size_Type[1])
      e <- pr$Effect_Size[1]; lo <- pr$Effect_CI95_Low[1]; hi <- pr$Effect_CI95_High[1]
      row$Effect_Size <- if(flip) -e else e
      if(is.finite(lo) && is.finite(hi)){ row$Effect_CI_Low <- if(flip) -hi else lo; row$Effect_CI_High <- if(flip) -lo else hi; row$CI_Level <- .95 }
    }
    p_ok <- is.finite(row$Adjusted_p) && row$Adjusted_p < .05
    mag_ok <- TRUE
    # dev.330: the minimum effect is entered as Hedges' g. When a rank test is used the effect
    # is a rank-biserial r, so the g threshold is converted to the equivalent rank-biserial r
    # under normality: r_rb = 2*Phi(g/sqrt(2)) - 1 (g = 0.50 -> r_rb = 0.276).
    mag_eff <- if(is.finite(mag)) abs(mag) else NA_real_
    if(is.finite(mag) && startsWith(as.character(row$Effect_Size_Type), "Rank")) mag_eff <- 2*stats::pnorm(abs(mag)/sqrt(2))-1
    row$Threshold_Effect <- mag_eff
    if(is.finite(mag)) mag_ok <- is.finite(row$Effect_Size) && abs(row$Effect_Size) >= mag_eff
    if(direction_ok && p_ok && mag_ok){ row$Result <- "SUPPORTED"; n_supported <- n_supported + 1L; row$Reason <- "Expected direction, adjusted p < 0.05" }
    else {
      row$Result <- "NOT SUPPORTED"
      row$Reason <- paste(c(if(!direction_ok)"observed direction is opposite to the hypothesis", if(!p_ok)"adjusted p >= 0.05", if(!mag_ok)(if(startsWith(as.character(row$Effect_Size_Type),"Rank")) sprintf("|r| below %.2f (equivalent of g = %.2f)", mag_eff, abs(mag)) else sprintf("|g| below %.2f", mag_eff))), collapse="; ")
    }
    if(row$Result=="SUPPORTED" && is.finite(mag)) row$Reason <- paste0(row$Reason, if(startsWith(as.character(row$Effect_Size_Type),"Rank")) sprintf(", |r| >= %.2f (equivalent of g = %.2f)", mag_eff, abs(mag)) else sprintf(", |g| >= %.2f", mag_eff))
    if(row$Result=="SUPPORTED") row$Reason <- paste0(row$Reason, ".")
    rows[[k]] <- row
  }
  result <- if(n_supported==n_total) "SUPPORTED" else if(n_supported>0L) "PARTIALLY SUPPORTED" else if(all(vapply(rows,function(r)r$Result %in% c("INCONCLUSIVE","NOT EVALUATED"),logical(1)))) "INCONCLUSIVE" else "NOT SUPPORTED"
  list(result=result, rows=rows)
}


source_file <- scalar(req$source_file)
if(!nzchar(source_file)||!file.exists(source_file)) stop("Source dataset was not found.",call.=FALSE)
df <- read_source(source_file)
id_col <- scalar(req$id_column)
group_var <- scalar(req$group_variable)
if(!group_var %in% names(df)) stop(paste0("Grouping variable not found: ",group_var),call.=FALSE)
score_defs <- req$scores %||% list(); if(!length(score_defs)) stop("No finalized questionnaire score was selected.",call.=FALSE)
hypotheses <- req$hypotheses %||% list()
item_meta_map <- setNames(req$items %||% list(),vapply(req$items %||% list(),function(z)scalar(z$name),character(1)))
score_provenance<-list()
default_score_method <- toupper(scalar(req$score_method,"MEAN"))
B <- as.integer(num(req$bootstrap_iterations,600)); if(!is.finite(B)||B<200) B<-600L

all_results<-list(); all_desc<-list(); all_diag<-list(); all_pair<-list();adjusted_models<-list(); rr<-dd<-gg<-pp<-0L; all_ph<-list(); hh<-0L
for(si in seq_along(score_defs)){
  sd<-score_defs[[si]];score_name<-scalar(sd$name,paste0('Score_',si))
  scored<-qv284_score(df,sd,item_meta_map,default_min_fraction=1)
  score<-scored$values;score_method<-toupper(scored$score_method)
  score_provenance[[score_name]]<-list(source=scored$source,source_column=scored$source_column,valid_n=scored$n,method=scored$score_method,minimum_fraction=scored$min_fraction)
  adjustment<-req$adjustment %||% list()
  if(isTRUE(adjustment$enabled)){
    adjusted_models[[length(adjusted_models)+1L]]<-list(score=score_name,
      model=tryCatch(qv284_group_regression(df,score,group_var,NULL,
       adjustment$covariates %||% list(),scalar(adjustment$second_group),
       isTRUE(adjustment$interaction),isTRUE(adjustment$hc3),.95,
       scalar(adjustment$p_adjust,'holm')),
       error=function(e)list(status='NOT_ESTIMABLE',reason=conditionMessage(e))))
  }
  graw<-df[[group_var]]; ok<-is.finite(score)&!is.na(graw)&nzchar(trimws(as.character(graw))); x<-score[ok]; g<-droplevels(as.factor(as.character(graw[ok]))); lev<-levels(g); kgrp<-length(lev)
  hyp<-if(length(hypotheses)>=si) hypotheses[[si]] else list(); pair_specs<-hyp$pair_hypotheses %||% list(); expected<-scalar(hyp$expected_pattern,"NOT PRESPECIFIED")
  if(kgrp<2) stop("Known-groups analysis requires at least two observed groups.",call.=FALSE)
  assessments<-lapply(lev,function(L)classify_distribution(x[g==L])); names(assessments)<-lev
  if(any(vapply(assessments,function(z) z$n<5,logical(1)))){
    rr<-rr+1L; all_results[[rr]]<-data.frame(Score=score_name,Score_Method=score_method,Grouping_Variable=group_var,Groups=kgrp,N=length(x),Selected_Test="NOT EVALUATED",Statistic=NA_real_,df1=NA_real_,df2=NA_real_,p_value=NA_real_,Brown_Forsythe_p=NA_real_,Effect_Size_Type="",Effect_Size=NA_real_,Hypothesis_Result="INCONCLUSIVE",Expected_Pattern="NOT PRESPECIFIED",Selection_Reason="At least one group has fewer than 5 evaluable scores.",stringsAsFactors=FALSE); next
  }
  for(L in lev){ z<-assessments[[L]]; gg<-gg+1L; all_diag[[gg]]<-data.frame(Score=score_name,Group=L,N=z$n,Skewness=z$skew,Shapiro_p=z$shapiro,Extreme_Outliers=z$extreme,Distribution_Assessment=z$assessment,stringsAsFactors=FALSE); vals<-x[g==L]; dd<-dd+1L; all_desc[[dd]]<-data.frame(Score=score_name,Group=L,N=length(vals),Mean=mean(vals),SD=stats::sd(vals),Median=stats::median(vals),Q1=as.numeric(stats::quantile(vals,.25)),Q3=as.numeric(stats::quantile(vals,.75)),stringsAsFactors=FALSE) }
  param_ok<-all(vapply(assessments,function(z)isTRUE(z$parametric),logical(1)))
  bf_p<-if(param_ok) brown_forsythe_p(x,g) else NA_real_
  method<-""; stat<-df1<-df2<-pval<-eff<-NA_real_; eff_type<-""; sel_reason<-""; pair<-NULL; pair_start<-pp+1L
  if(kgrp==2){
    a<-x[g==lev[1]];b<-x[g==lev[2]]
    if(param_ok){
      equal<-is.na(bf_p)||bf_p>=.05
      tt<-stats::t.test(a,b,var.equal=equal); method<-if(equal)"Student independent-samples t-test" else "Welch independent-samples t-test"; stat<-unname(tt$statistic); df1<-unname(tt$parameter); pval<-tt$p.value; eff_type<-"Hedges' g"; eff<-hedges_g(a,b)
      eff_ci<-bootstrap_ci(a,b,hedges_g,B,2026+si); diff_ci<-as.numeric(tt$conf.int); sel_reason<-if(equal)"Distributions were compatible with the parametric branch and Brown-Forsythe did not indicate unequal variances." else "Distributions were compatible with the parametric branch and Brown-Forsythe indicated unequal variances."
    } else {
      wt<-suppressWarnings(stats::wilcox.test(a,b,exact=FALSE,correct=TRUE)); method<-"Mann-Whitney U test"; stat<-unname(wt$statistic); pval<-wt$p.value; eff_type<-"Rank-biserial r"; eff<-rank_biserial(a,b)
      eff_ci<-bootstrap_ci(a,b,rank_biserial,B,2026+si);diff_ci<-c(NA_real_,NA_real_); sel_reason<-"At least one group showed substantial distributional departure under the predefined QVal rule."
    }
    central1<-if(param_ok)mean(a) else stats::median(a); central2<-if(param_ok)mean(b) else stats::median(b); hres<-pattern_eval_2(central1,central2,expected,lev[1],lev[2],pval)
    pp<-pp+1L; all_pair[[pp]]<-data.frame(Score=score_name,Group_1=lev[1],Group_2=lev[2],Method=method,Estimate_Difference=central1-central2,CI95_Low=diff_ci[1],CI95_High=diff_ci[2],Effect_CI95_Low=eff_ci[1],Effect_CI95_High=eff_ci[2],Raw_p=pval,Adjusted_p=pval,Effect_Size_Type=eff_type,Effect_Size=eff,stringsAsFactors=FALSE)
  } else {
    if(param_ok){
      equal<-is.na(bf_p)||bf_p>=.05
      if(equal){ fit<-stats::aov(x~g); sm<-summary(fit)[[1]]; method<-"One-way ANOVA"; stat<-sm[1,"F value"];df1<-sm[1,"Df"];df2<-sm[2,"Df"];pval<-sm[1,"Pr(>F)"];eff_type<-"Omega-squared";eff<-omega_sq(x,g);sel_reason<-"Distributions were compatible with the parametric branch and Brown-Forsythe did not indicate unequal variances."; if(TRUE){ tk<-as.data.frame(stats::TukeyHSD(fit)$g); rn<-rownames(tk); for(j in seq_len(nrow(tk))){parts<-NULL; for(left in lev)for(right in lev)if(!identical(left,right)&&identical(rn[j],paste(left,right,sep="-")))parts<-c(left,right);if(is.null(parts))next;pp<-pp+1L;a<-x[g==parts[1]];b<-x[g==parts[2]];all_pair[[pp]]<-data.frame(Score=score_name,Group_1=parts[1],Group_2=parts[2],Method="Tukey HSD",Estimate_Difference=tk$diff[j],CI95_Low=tk$lwr[j],CI95_High=tk$upr[j],Effect_CI95_Low=NA_real_,Effect_CI95_High=NA_real_,Raw_p=tk$`p adj`[j],Adjusted_p=tk$`p adj`[j],Effect_Size_Type="Hedges' g",Effect_Size=hedges_g(a,b),stringsAsFactors=FALSE)}} }
      else { wt<-stats::oneway.test(x~g,var.equal=FALSE);method<-"Welch one-way ANOVA";stat<-unname(wt$statistic);df1<-unname(wt$parameter[1]);df2<-unname(wt$parameter[2]);pval<-wt$p.value;eff_type<-"";eff<-NA_real_;sel_reason<-"Distributions were compatible with the parametric branch and Brown-Forsythe indicated unequal variances."; if(TRUE){ # Games-Howell pairwise
        means<-tapply(x,g,mean); vars<-tapply(x,g,var); ns<-table(g); cmb<-combn(lev,2,simplify=FALSE); raw<-numeric(length(cmb)); tmp<-vector("list",length(cmb)); for(j in seq_along(cmb)){u<-cmb[[j]][1];v<-cmb[[j]][2]; se<-sqrt(vars[u]/ns[u]+vars[v]/ns[v]); tval<-(means[u]-means[v])/se; dfg<-(vars[u]/ns[u]+vars[v]/ns[v])^2/((vars[u]^2)/(ns[u]^2*(ns[u]-1))+(vars[v]^2)/(ns[v]^2*(ns[v]-1))); qval<-sqrt(2)*abs(tval); raw[j]<-stats::ptukey(qval,nmeans=kgrp,df=dfg,lower.tail=FALSE); tmp[[j]]<-c(u,v,means[u]-means[v],se,dfg) }; for(j in seq_along(cmb)){u<-cmb[[j]][1];v<-cmb[[j]][2]; dif<-as.numeric(tmp[[j]][3]); se<-as.numeric(tmp[[j]][4]); dfg<-as.numeric(tmp[[j]][5]); qcrit<-stats::qtukey(.95,nmeans=kgrp,df=dfg)/sqrt(2); pp<-pp+1L; all_pair[[pp]]<-data.frame(Score=score_name,Group_1=u,Group_2=v,Method="Games-Howell",Estimate_Difference=dif,CI95_Low=dif-qcrit*se,CI95_High=dif+qcrit*se,Effect_CI95_Low=NA_real_,Effect_CI95_High=NA_real_,Raw_p=raw[j],Adjusted_p=raw[j],Effect_Size_Type="Hedges' g",Effect_Size=hedges_g(x[g==u],x[g==v]),stringsAsFactors=FALSE)}} }
    } else {
      kw<-stats::kruskal.test(x~g);method<-"Kruskal-Wallis test";stat<-unname(kw$statistic);df1<-unname(kw$parameter);pval<-kw$p.value;eff_type<-"Eta-squared H, (H - k + 1)/(n - k)";eff<-epsilon_sq(stat,length(x),kgrp);sel_reason<-"At least one group showed substantial distributional departure under the predefined QVal rule."; if(TRUE){ d<-dunn_holm(x,g); for(j in seq_len(nrow(d))){pp<-pp+1L; all_pair[[pp]]<-data.frame(Score=score_name,Group_1=d$Group_1[j],Group_2=d$Group_2[j],Method="Dunn test with Holm adjustment",Estimate_Difference=NA_real_,CI95_Low=NA_real_,CI95_High=NA_real_,Effect_CI95_Low=NA_real_,Effect_CI95_High=NA_real_,Raw_p=d$Raw_p[j],Adjusted_p=d$Adjusted_p[j],Effect_Size_Type=d$Effect_Size_Type[j],Effect_Size=d$Effect_Size[j],stringsAsFactors=FALSE)} }
    }
    means_by<-tapply(if(param_ok)x else rank(x),g,mean); order_obs<-names(sort(means_by,decreasing=TRUE)); if(fmt_pattern(expected) %in% c("NOT PRESPECIFIED","NONE","")) hres<-"NOT PRESPECIFIED" else if(is.finite(pval)&&pval<.05) hres<-"SUPPORTED" else hres<-"NOT SUPPORTED"; if(grepl("^ORDER:",toupper(expected))){ wanted<-trimws(strsplit(sub("^ORDER:","",expected,ignore.case=TRUE),">")[[1]]); if(length(wanted)==kgrp && !identical(toupper(order_obs),toupper(wanted))) hres<-"NOT SUPPORTED" }
  }
  pair_rows_for_score <- if(pp >= pair_start) do.call(rbind, all_pair[pair_start:pp]) else data.frame()
  if(length(pair_specs)){ ev <- evaluate_pair_hypotheses(pair_specs, pair_rows_for_score, x, g, param_ok, score_name, B, 2026+si*100); hres <- ev$result; for(rw in ev$rows){ hh<-hh+1L; all_ph[[hh]]<-as.data.frame(c(rw,list(Grouping_Variable=group_var)),stringsAsFactors=FALSE) } }
  rr<-rr+1L; all_results[[rr]]<-data.frame(Score=score_name,Score_Method=score_method,Grouping_Variable=group_var,Groups=kgrp,N=length(x),Selected_Test=method,Statistic=stat,df1=df1,df2=df2,p_value=pval,Brown_Forsythe_p=bf_p,Effect_Size_Type=eff_type,Effect_Size=eff,Hypothesis_Result=hres,Expected_Pattern=expected,Selection_Reason=sel_reason,stringsAsFactors=FALSE)
}
if(length(all_results)){
  pv<-vapply(all_results,function(z)as.numeric(z$p_value),numeric(1))
  idx<-which(is.finite(pv))
  for(j in idx)all_results[[j]]$Adjusted_p<-NA_real_
  if(length(idx)){
    adj<-stats::p.adjust(pv[idx],method='holm')
    for(j in seq_along(idx))all_results[[idx[j]]]$Adjusted_p<-adj[j]
  }
  for(j in setdiff(seq_along(all_results),idx))all_results[[j]]$Adjusted_p<-NA_real_
}
res <- list(schema_version="0.1.0",status="READY",module="KNOWN_GROUPS",pair_hypotheses=if(length(all_ph))do.call(rbind,all_ph)else data.frame(),source_file=basename(source_file),structural_basis=scalar(req$structural_basis,"ORIGINAL_CFA"),group_variable=group_var,adjusted_regression=adjusted_models,score_provenance=score_provenance,results=if(length(all_results))do.call(rbind,all_results)else data.frame(),descriptives=if(length(all_desc))do.call(rbind,all_desc)else data.frame(),diagnostics=if(length(all_diag))do.call(rbind,all_diag)else data.frame(),pairwise=if(length(all_pair))do.call(rbind,all_pair)else data.frame(),algorithm=list(min_group_n=5L,small_group_n=15L,shapiro_small_alpha=.05,shapiro_large_support_alpha=.01,skew_acceptable=1,skew_strong=2,extreme_outlier_rule="3*IQR",variance_test="Brown-Forsythe",pairwise_gate="All prespecified comparisons independent of omnibus significance",p_adjustment="Holm within omnibus score tests for one grouping variable"))
jsonlite::write_json(res,result_path,auto_unbox=TRUE,pretty=TRUE,na="null",digits=15)
