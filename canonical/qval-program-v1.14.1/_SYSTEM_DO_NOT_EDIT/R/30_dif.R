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
# QVal v1.12.0: generic 07_GROUP_EQUIVALENCE_DATA / PLAN integration
# QuestionnaireValidator - Module 12: Differential Item Functioning (v1.4)
# ==============================================================================
# Primary teaching method:
#   ordinal logistic regression DIF using ordinal::clm()
#   multidimensional rest-score matching within each final subscale
#   M0: item ~ matching score
#   M1: item ~ matching score + group               (uniform DIF)
#   M2: item ~ matching score * group               (non-uniform DIF added)
#
# Evidence:
#   likelihood-ratio tests + Benjamini-Hochberg FDR correction
#   McFadden pseudo-R2 change as effect magnitude
#   one transparent anchor-purification pass
#
# Safety:
# - final questionnaire structure is frozen before DIF
# - raw responses are never changed
# - categories are never collapsed automatically
# - no item is automatically deleted because of DIF
# - support mismatch/no variation is explicitly audited
# ==============================================================================

qv_dif_group_variables <- function(dat) {
  vars <- qv_group_equivalence_selected("DIF")
  vars <- vars[vars %in% names(dat)]
  vars[vapply(vars, function(v) qv_group_variable_is_categorical(dat[[v]]), logical(1))]
}

qv_dif_domain_map <- function() {
  if (is.null(QV$final_score_map) || !nrow(QV$final_score_map)) return(data.frame())
  rows <- list(); k <- 0L
  for (i in seq_len(nrow(QV$final_score_map))) {
    its <- strsplit(as.character(QV$final_score_map$Items[i]), ", ", fixed = TRUE)[[1]]
    for (it in its) {
      k <- k + 1L
      rows[[k]] <- data.frame(Item = it,
                              Domain = as.character(QV$final_score_map$Domain[i]),
                              Factor = as.character(QV$final_score_map$Factor[i]),
                              stringsAsFactors = FALSE)
    }
  }
  if (!length(rows)) data.frame() else do.call(rbind, rows)
}

qv_dif_matching_score <- function(dat, rest_items, min_prop = .80) {
  cols <- paste0(rest_items, "__SCORED")
  cols <- cols[cols %in% names(dat)]
  if (!length(cols)) return(rep(NA_real_, nrow(dat)))
  x <- as.data.frame(dat[, cols, drop = FALSE])
  x[] <- lapply(x, qv_safe_numeric)
  req <- max(1L, ceiling(length(cols) * min_prop))
  n_valid <- rowSums(!is.na(x))
  out <- rep(NA_real_, nrow(x))
  ok <- n_valid >= req
  if (any(ok)) out[ok] <- rowMeans(x[ok, , drop = FALSE], na.rm = TRUE)
  out
}

qv_dif_lrt <- function(fit0, fit1) {
  if (inherits(fit0, "error") || inherits(fit1, "error")) return(c(chisq = NA_real_, df = NA_real_, p = NA_real_))
  ll0 <- tryCatch(logLik(fit0), error = function(e) NULL)
  ll1 <- tryCatch(logLik(fit1), error = function(e) NULL)
  if (is.null(ll0) || is.null(ll1)) return(c(chisq = NA_real_, df = NA_real_, p = NA_real_))
  ddf <- as.numeric(attr(ll1, "df") - attr(ll0, "df"))
  dchi <- 2 * (as.numeric(ll1) - as.numeric(ll0))
  if (!is.finite(ddf) || ddf <= 0 || !is.finite(dchi)) return(c(chisq = NA_real_, df = ddf, p = NA_real_))
  c(chisq = max(0, dchi), df = ddf, p = stats::pchisq(max(0, dchi), df = ddf, lower.tail = FALSE))
}

qv_dif_loglik <- function(fit) {
  if (inherits(fit, "error")) return(NA_real_)
  tryCatch(as.numeric(logLik(fit)), error = function(e) NA_real_)
}

qv_dif_coef_summary <- function(fit, prefix) {
  if (inherits(fit, "error")) return(c(term = NA_character_, beta = NA_real_, or = NA_real_))
  cf <- tryCatch(stats::coef(fit), error = function(e) numeric())
  if (!length(cf)) return(c(term = NA_character_, beta = NA_real_, or = NA_real_))
  nm <- names(cf)
  idx <- grep(prefix, nm, fixed = TRUE)
  # Exclude threshold parameters, which contain '|'.
  idx <- idx[!grepl("\\|", nm[idx])]
  if (!length(idx)) return(c(term = NA_character_, beta = NA_real_, or = NA_real_))
  j <- idx[which.max(abs(cf[idx]))]
  c(term = nm[j], beta = as.numeric(cf[j]), or = exp(as.numeric(cf[j])))
}


qv_dif_fit_one_continuous <- function(dat, item, group_var, domain, rest_items, pass_label, min_prop=.80) {
  item_col <- paste0(item,"__SCORED")
  match_score <- qv_dif_matching_score(dat,rest_items,min_prop)
  y<-qv_safe_numeric(dat[[item_col]]); g<-as.character(dat[[group_var]])
  d<-data.frame(Y=y,Match=match_score,G=g,stringsAsFactors=FALSE)
  d<-d[is.finite(d$Y)&is.finite(d$Match)&!is.na(d$G)&nzchar(trimws(d$G)),,drop=FALSE]; d$G<-factor(d$G)
  gs<-table(d$G)
  if(nrow(d)<60L || nlevels(d$G)<2L || length(unique(d$Y))<3L) {
    return(data.frame(Group_Variable=group_var,Item=item,Domain=domain,Pass=pass_label,N=nrow(d),Groups=paste(names(gs),as.integer(gs),sep="=",collapse="; "),Rest_Items=paste(rest_items,collapse=", "),N_Rest_Items=length(rest_items),
      Uniform_LR=NA_real_,Uniform_df=NA_real_,Uniform_p=NA_real_,Nonuniform_LR=NA_real_,Nonuniform_df=NA_real_,Nonuniform_p=NA_real_,Any_DIF_LR=NA_real_,Any_DIF_df=NA_real_,Any_DIF_p=NA_real_,Delta_R2_Uniform=NA_real_,Delta_R2_Nonuniform=NA_real_,Delta_R2_Any=NA_real_,Strongest_Group_Term=NA_character_,Group_Beta=NA_real_,Group_OR=NA_real_,Strongest_Interaction_Term=NA_character_,Interaction_Beta=NA_real_,Interaction_OR=NA_real_,Model_Status="CANNOT TEST — INSUFFICIENT VARIATION/DATA",Technical_Message="",stringsAsFactors=FALSE))
  }
  f0<-tryCatch(stats::lm(Y~Match,data=d),error=function(e)e); f1<-tryCatch(stats::lm(Y~Match+G,data=d),error=function(e)e); f2<-tryCatch(stats::lm(Y~Match*G,data=d),error=function(e)e)
  if(any(vapply(list(f0,f1,f2),inherits,logical(1),what="error"))) {
    msg<-paste(unique(vapply(Filter(function(z)inherits(z,"error"),list(f0,f1,f2)),conditionMessage,character(1))),collapse=" | ")
    return(data.frame(Group_Variable=group_var,Item=item,Domain=domain,Pass=pass_label,N=nrow(d),Groups=paste(names(gs),as.integer(gs),sep="=",collapse="; "),Rest_Items=paste(rest_items,collapse=", "),N_Rest_Items=length(rest_items),Uniform_LR=NA_real_,Uniform_df=NA_real_,Uniform_p=NA_real_,Nonuniform_LR=NA_real_,Nonuniform_df=NA_real_,Nonuniform_p=NA_real_,Any_DIF_LR=NA_real_,Any_DIF_df=NA_real_,Any_DIF_p=NA_real_,Delta_R2_Uniform=NA_real_,Delta_R2_Nonuniform=NA_real_,Delta_R2_Any=NA_real_,Strongest_Group_Term=NA_character_,Group_Beta=NA_real_,Group_OR=NA_real_,Strongest_Interaction_Term=NA_character_,Interaction_Beta=NA_real_,Interaction_OR=NA_real_,Model_Status="CANNOT TEST — CONTINUOUS MODEL ERROR",Technical_Message=msg,stringsAsFactors=FALSE))
  }
  cmp<-function(a,b){x<-tryCatch(stats::anova(a,b),error=function(e)NULL);if(is.null(x)||nrow(x)<2)return(c(stat=NA,df=NA,p=NA)); c(stat=as.numeric(x$F[2]),df=as.numeric(x$Df[2]),p=as.numeric(x$`Pr(>F)`[2]))}
  u<-cmp(f0,f1); nu<-cmp(f1,f2); any<-cmp(f0,f2)
  r20<-summary(f0)$r.squared; r21<-summary(f1)$r.squared; r22<-summary(f2)$r.squared
  dr_u<-max(0,r21-r20); dr_nu<-max(0,r22-r21); dr_any<-max(0,r22-r20)
  cf1<-coef(f1); gi<-grep("^G",names(cf1)); gb<-if(length(gi))cf1[gi[which.max(abs(cf1[gi]))]] else NA_real_; gt<-if(length(gi))names(cf1)[gi[which.max(abs(cf1[gi]))]] else NA_character_
  cf2<-coef(f2); ii<-grep("Match:G|G.*:Match",names(cf2)); ib<-if(length(ii))cf2[ii[which.max(abs(cf2[ii]))]] else NA_real_; it<-if(length(ii))names(cf2)[ii[which.max(abs(cf2[ii]))]] else NA_character_
  data.frame(Group_Variable=group_var,Item=item,Domain=domain,Pass=pass_label,N=nrow(d),Groups=paste(names(gs),as.integer(gs),sep="=",collapse="; "),Rest_Items=paste(rest_items,collapse=", "),N_Rest_Items=length(rest_items),
    Uniform_LR=round(u["stat"],4),Uniform_df=u["df"],Uniform_p=u["p"],Nonuniform_LR=round(nu["stat"],4),Nonuniform_df=nu["df"],Nonuniform_p=nu["p"],Any_DIF_LR=round(any["stat"],4),Any_DIF_df=any["df"],Any_DIF_p=any["p"],Delta_R2_Uniform=round(dr_u,5),Delta_R2_Nonuniform=round(dr_nu,5),Delta_R2_Any=round(dr_any,5),Strongest_Group_Term=gt,Group_Beta=round(as.numeric(gb),4),Group_OR=NA_real_,Strongest_Interaction_Term=it,Interaction_Beta=round(as.numeric(ib),4),Interaction_OR=NA_real_,Model_Status="ESTIMATED",Technical_Message="CONTINUOUS LINEAR DIF",stringsAsFactors=FALSE)
}

qv_dif_fit_one <- function(dat, item, group_var, domain, rest_items, pass_label,
                           min_prop = .80, effect_review = .01, effect_material = .02) {
  if (identical(qv_response_mode(item), "CONTINUOUS")) {
    return(qv_dif_fit_one_continuous(dat,item,group_var,domain,rest_items,pass_label,min_prop))
  }
  item_col <- paste0(item, "__SCORED")
  if (!item_col %in% names(dat) || !group_var %in% names(dat)) return(NULL)

  match_score <- qv_dif_matching_score(dat, rest_items, min_prop)
  y <- qv_safe_numeric(dat[[item_col]])
  g <- as.character(dat[[group_var]])
  d <- data.frame(Y = y, Match = match_score, G = g, stringsAsFactors = FALSE)
  d <- d[is.finite(d$Y) & is.finite(d$Match) & !is.na(d$G) & nzchar(trimws(d$G)), , drop = FALSE]
  d$G <- factor(d$G)
  d$Y <- ordered(d$Y, levels = sort(unique(d$Y)))

  group_sizes <- table(d$G)
  group_cats <- tapply(as.numeric(d$Y), d$G, function(z) length(unique(z)))
  if (nrow(d) < 60L || nlevels(d$G) < 2L || length(unique(d$Y)) < 2L || any(group_cats < 2L)) {
    return(data.frame(
      Group_Variable = group_var, Item = item, Domain = domain, Pass = pass_label,
      N = nrow(d), Groups = paste(names(group_sizes), as.integer(group_sizes), sep = "=", collapse = "; "),
      Rest_Items = paste(rest_items, collapse = ", "), N_Rest_Items = length(rest_items),
      Uniform_LR = NA_real_, Uniform_df = NA_real_, Uniform_p = NA_real_,
      Nonuniform_LR = NA_real_, Nonuniform_df = NA_real_, Nonuniform_p = NA_real_,
      Any_DIF_LR = NA_real_, Any_DIF_df = NA_real_, Any_DIF_p = NA_real_,
      Delta_R2_Uniform = NA_real_, Delta_R2_Nonuniform = NA_real_, Delta_R2_Any = NA_real_,
      Strongest_Group_Term = NA_character_, Group_Beta = NA_real_, Group_OR = NA_real_,
      Strongest_Interaction_Term = NA_character_, Interaction_Beta = NA_real_, Interaction_OR = NA_real_,
      Model_Status = "CANNOT TEST — INSUFFICIENT VARIATION/DATA", Technical_Message = "",
      stringsAsFactors = FALSE
    ))
  }

  fnull <- tryCatch(suppressWarnings(ordinal::clm(Y ~ 1, data = d, link = "logit", Hess = TRUE)), error = function(e) e)
  f0 <- tryCatch(suppressWarnings(ordinal::clm(Y ~ Match, data = d, link = "logit", Hess = TRUE)), error = function(e) e)
  f1 <- tryCatch(suppressWarnings(ordinal::clm(Y ~ Match + G, data = d, link = "logit", Hess = TRUE)), error = function(e) e)
  f2 <- tryCatch(suppressWarnings(ordinal::clm(Y ~ Match * G, data = d, link = "logit", Hess = TRUE)), error = function(e) e)

  technical <- character()
  for (z in list(fnull, f0, f1, f2)) if (inherits(z, "error")) technical <- c(technical, conditionMessage(z))
  if (any(vapply(list(fnull, f0, f1, f2), inherits, logical(1), what = "error"))) {
    return(data.frame(
      Group_Variable = group_var, Item = item, Domain = domain, Pass = pass_label,
      N = nrow(d), Groups = paste(names(group_sizes), as.integer(group_sizes), sep = "=", collapse = "; "),
      Rest_Items = paste(rest_items, collapse = ", "), N_Rest_Items = length(rest_items),
      Uniform_LR = NA_real_, Uniform_df = NA_real_, Uniform_p = NA_real_,
      Nonuniform_LR = NA_real_, Nonuniform_df = NA_real_, Nonuniform_p = NA_real_,
      Any_DIF_LR = NA_real_, Any_DIF_df = NA_real_, Any_DIF_p = NA_real_,
      Delta_R2_Uniform = NA_real_, Delta_R2_Nonuniform = NA_real_, Delta_R2_Any = NA_real_,
      Strongest_Group_Term = NA_character_, Group_Beta = NA_real_, Group_OR = NA_real_,
      Strongest_Interaction_Term = NA_character_, Interaction_Beta = NA_real_, Interaction_OR = NA_real_,
      Model_Status = "CANNOT TEST — ORDINAL MODEL ERROR", Technical_Message = paste(unique(technical), collapse = " | "),
      stringsAsFactors = FALSE
    ))
  }

  u <- qv_dif_lrt(f0, f1)
  nu <- qv_dif_lrt(f1, f2)
  any <- qv_dif_lrt(f0, f2)
  lnull <- qv_dif_loglik(fnull); l0 <- qv_dif_loglik(f0); l1 <- qv_dif_loglik(f1); l2 <- qv_dif_loglik(f2)
  denom <- abs(lnull)
  dr_u <- if (is.finite(denom) && denom > 0 && all(is.finite(c(l0, l1)))) max(0, (l1 - l0) / denom) else NA_real_
  dr_nu <- if (is.finite(denom) && denom > 0 && all(is.finite(c(l1, l2)))) max(0, (l2 - l1) / denom) else NA_real_
  dr_any <- if (is.finite(denom) && denom > 0 && all(is.finite(c(l0, l2)))) max(0, (l2 - l0) / denom) else NA_real_

  gc <- qv_dif_coef_summary(f1, "G")
  ic <- qv_dif_coef_summary(f2, "Match:G")
  if (is.na(ic["beta"])) ic <- qv_dif_coef_summary(f2, "G:Match")

  data.frame(
    Group_Variable = group_var, Item = item, Domain = domain, Pass = pass_label,
    N = nrow(d), Groups = paste(names(group_sizes), as.integer(group_sizes), sep = "=", collapse = "; "),
    Rest_Items = paste(rest_items, collapse = ", "), N_Rest_Items = length(rest_items),
    Uniform_LR = round(as.numeric(u["chisq"]), 4), Uniform_df = as.numeric(u["df"]), Uniform_p = as.numeric(u["p"]),
    Nonuniform_LR = round(as.numeric(nu["chisq"]), 4), Nonuniform_df = as.numeric(nu["df"]), Nonuniform_p = as.numeric(nu["p"]),
    Any_DIF_LR = round(as.numeric(any["chisq"]), 4), Any_DIF_df = as.numeric(any["df"]), Any_DIF_p = as.numeric(any["p"]),
    Delta_R2_Uniform = round(dr_u, 5), Delta_R2_Nonuniform = round(dr_nu, 5), Delta_R2_Any = round(dr_any, 5),
    Strongest_Group_Term = unname(gc["term"]), Group_Beta = round(as.numeric(gc["beta"]), 4), Group_OR = round(as.numeric(gc["or"]), 4),
    Strongest_Interaction_Term = unname(ic["term"]), Interaction_Beta = round(as.numeric(ic["beta"]), 4), Interaction_OR = round(as.numeric(ic["or"]), 4),
    Model_Status = "ESTIMATED", Technical_Message = "", stringsAsFactors = FALSE
  )
}

qv_dif_adjust_and_classify <- function(x, effect_review = .01, effect_material = .02) {
  if (!nrow(x)) return(x)
  x$Uniform_FDR <- NA_real_; x$Nonuniform_FDR <- NA_real_; x$Any_DIF_FDR <- NA_real_
  for (gv in unique(x$Group_Variable)) {
    ii <- which(x$Group_Variable == gv & x$Model_Status == "ESTIMATED")
    if (!length(ii)) next
    x$Uniform_FDR[ii] <- p.adjust(x$Uniform_p[ii], method = "BH")
    x$Nonuniform_FDR[ii] <- p.adjust(x$Nonuniform_p[ii], method = "BH")
    x$Any_DIF_FDR[ii] <- p.adjust(x$Any_DIF_p[ii], method = "BH")
  }
  x$Uniform_DIF <- FALSE; x$Nonuniform_DIF <- FALSE; x$DIF_Type <- "NONE"
  x$Effect_Magnitude <- "NEGLIGIBLE"
  x$DIF_Decision <- ifelse(x$Model_Status == "ESTIMATED", "NO MATERIAL DIF", x$Model_Status)
  for (i in seq_len(nrow(x))) {
    if (x$Model_Status[i] != "ESTIMATED") next
    u_sig <- is.finite(x$Uniform_FDR[i]) && x$Uniform_FDR[i] < .05
    n_sig <- is.finite(x$Nonuniform_FDR[i]) && x$Nonuniform_FDR[i] < .05
    u_eff <- ifelse(is.finite(x$Delta_R2_Uniform[i]), x$Delta_R2_Uniform[i], 0)
    n_eff <- ifelse(is.finite(x$Delta_R2_Nonuniform[i]), x$Delta_R2_Nonuniform[i], 0)
    x$Uniform_DIF[i] <- u_sig && u_eff >= effect_review
    x$Nonuniform_DIF[i] <- n_sig && n_eff >= effect_review
    if (x$Uniform_DIF[i] && x$Nonuniform_DIF[i]) x$DIF_Type[i] <- "UNIFORM + NON-UNIFORM"
    else if (x$Uniform_DIF[i]) x$DIF_Type[i] <- "UNIFORM"
    else if (x$Nonuniform_DIF[i]) x$DIF_Type[i] <- "NON-UNIFORM"
    maxeff <- max(c(u_eff, n_eff), na.rm = TRUE)
    x$Effect_Magnitude[i] <- if (maxeff >= effect_material) "MATERIAL (teaching threshold >= .02 Delta R2)" else if (maxeff >= effect_review) "SMALL / REVIEW (.01-.019 Delta R2)" else "NEGLIGIBLE (< .01 Delta R2)"
    if ((u_sig && u_eff >= effect_material) || (n_sig && n_eff >= effect_material)) {
      x$DIF_Decision[i] <- "MATERIAL DIF"
    } else if (x$Uniform_DIF[i] || x$Nonuniform_DIF[i]) {
      # Local review requires BOTH FDR-supported statistical evidence and
      # Delta R2 >= effect_review. A small non-zero effect below .01 is
      # retained in the technical output but must not change the decision.
      x$DIF_Decision[i] <- "LOCAL DIF REVIEW"
    }
  }
  x
}

qv_dif_run_pass <- function(dat, group_vars, domain_map, anchor_exclusions = list(), pass_label = "Pass 1") {
  min_prop <- suppressWarnings(as.numeric(qv_get_setting("DIF_Rest_Score_Minimum_Completion", .80)))
  if (!is.finite(min_prop)) min_prop <- .80
  min_prop <- min(max(min_prop, .50), 1)
  rows <- list(); k <- 0L
  for (gv in group_vars) {
    excl <- anchor_exclusions[[gv]]
    if (is.null(excl)) excl <- character()
    for (i in seq_len(nrow(domain_map))) {
      item <- domain_map$Item[i]; domain <- domain_map$Domain[i]
      domain_items <- domain_map$Item[domain_map$Domain == domain]
      rest <- setdiff(domain_items, c(item, excl))
      # Purification is not allowed to destroy the matching construct.
      if (length(rest) < 3L) rest <- setdiff(domain_items, item)
      z <- qv_dif_fit_one(dat, item, gv, domain, rest, pass_label, min_prop)
      if (!is.null(z)) { k <- k + 1L; rows[[k]] <- z }
    }
  }
  if (!length(rows)) return(data.frame())
  qv_dif_adjust_and_classify(do.call(rbind, rows))
}

qv_dif_category_audit <- function(dat, items, group_vars) {
  rows <- list(); k <- 0L
  for (gv in group_vars) {
    md <- qv_mi_model_data(dat, items, gv)
    if (is.null(md)) next
    a <- qv_mi_category_audit(md, items, gv)
    if (nrow(a)) { k <- k + 1L; rows[[k]] <- a }
  }
  if (!length(rows)) data.frame() else do.call(rbind, rows)
}

qv_run_dif <- function() {
  if (is.null(QV$final_items) || !length(QV$final_items) || is.null(QV$final_score_map) || !nrow(QV$final_score_map)) {
    QV$dif_decision <- "SKIPPED — FINAL SCORING STRUCTURE UNAVAILABLE"
    qv_set_module("Differential item functioning", "SKIPPED", "Final item/subscale structure unavailable.", "")
    return(FALSE)
  }
  dat <- qv_group_equivalence_join(QV$main_scored)
  if (qv_has_conditional_items(QV$final_items)) {
    elig_all <- qv_joint_eligibility_mask(QV$final_items, dat)
    QV$dif_conditional_population_n <- sum(elig_all)
    QV$dif_conditional_population_note <- paste0("Conditional measurement design: DIF was restricted to participants eligible for every final item (n=",sum(elig_all),").")
    dat <- dat[elig_all,,drop=FALSE]
    qv_log("REVIEW","Differential item functioning","Conditional measurement population",QV$dif_conditional_population_note,
           "Interpret DIF only for the fully eligible population; structural not-applicable responses were not used as missing item responses.")
  } else {
    QV$dif_conditional_population_n <- NA_integer_
    QV$dif_conditional_population_note <- ""
  }
  group_vars <- qv_dif_group_variables(dat)
  if (!length(group_vars)) {
    requested <- qv_group_equivalence_selected("DIF")
    rejected <- requested[requested %in% names(dat) & vapply(requested[requested %in% names(dat)], function(v) {
      pr <- qv_group_variable_profile(dat[[v]])
      isTRUE(pr$continuous_like || pr$high_cardinality)
    }, logical(1))]
    detail <- if(length(rejected)) paste0("Requested grouping variable(s) rejected as continuous-like/high-cardinality rather than categorical: ", paste(rejected, collapse=", "), ".") else ""
    QV$dif_decision <- "SKIPPED — NO ELIGIBLE CATEGORICAL GROUPING VARIABLE"
    qv_set_module("Differential item functioning", "SKIPPED", "No eligible categorical grouping variable is available.", detail)
    return(FALSE)
  }
  domain_map <- qv_dif_domain_map()
  if (!nrow(domain_map)) return(FALSE)

  continuous_mode <- identical(qv_response_mode(QV$final_items), "CONTINUOUS")
  QV$dif_continuous_mode <- continuous_mode
  QV$dif_category_audit <- if (continuous_mode) data.frame(Message="Not applicable: continuous DIF does not use response-category support auditing.",stringsAsFactors=FALSE) else qv_dif_category_audit(dat, as.character(QV$final_items), group_vars)
  QV$dif_pass1 <- qv_dif_run_pass(dat, group_vars, domain_map, list(), "Pass 1 — all other domain items as anchors")
  if (!nrow(QV$dif_pass1)) {
    qv_set_module("Differential item functioning", "CANNOT ANALYSE", if(continuous_mode) "No continuous linear DIF models were estimable." else "No ordinal DIF models were estimable.", "")
    return(FALSE)
  }

  # One transparent purification pass. Provisional flags require both FDR evidence and >= .01 Delta R2.
  anchor_exclusions <- list()
  for (gv in group_vars) {
    z <- QV$dif_pass1[QV$dif_pass1$Group_Variable == gv, , drop = FALSE]
    flag <- z$Item[(is.finite(z$Uniform_FDR) & z$Uniform_FDR < .05 & is.finite(z$Delta_R2_Uniform) & z$Delta_R2_Uniform >= .01) |
                   (is.finite(z$Nonuniform_FDR) & z$Nonuniform_FDR < .05 & is.finite(z$Delta_R2_Nonuniform) & z$Delta_R2_Nonuniform >= .01)]
    anchor_exclusions[[gv]] <- unique(as.character(flag))
  }
  QV$dif_anchor_exclusions <- data.frame(
    Group_Variable = group_vars,
    Provisional_DIF_Items_Removed_From_Other_Rest_Scores = vapply(group_vars, function(gv) {
      z <- anchor_exclusions[[gv]]; if (!length(z)) "None" else paste(z, collapse = ", ")
    }, character(1)), stringsAsFactors = FALSE
  )

  QV$dif_final <- qv_dif_run_pass(dat, group_vars, domain_map, anchor_exclusions, "Pass 2 — one-step purified anchors")
  if (!nrow(QV$dif_final)) QV$dif_final <- QV$dif_pass1

  # Response-support interpretation.
  QV$dif_final$Category_Support <- if (continuous_mode) "NOT APPLICABLE — CONTINUOUS" else "COMMON SUPPORT"
  if (!continuous_mode && nrow(QV$dif_category_audit)) {
    for (i in seq_len(nrow(QV$dif_final))) {
      a <- QV$dif_category_audit[QV$dif_category_audit$Group_Variable == QV$dif_final$Group_Variable[i] & QV$dif_category_audit$Item == QV$dif_final$Item[i], , drop = FALSE]
      if (nrow(a)) {
        sts <- unique(as.character(a$Support_Status))
        if (any(sts == "NO VARIATION")) QV$dif_final$Category_Support[i] <- "NO VARIATION"
        else if (any(sts == "CATEGORY SUPPORT MISMATCH")) QV$dif_final$Category_Support[i] <- "CATEGORY SUPPORT MISMATCH — INTERPRET CAUTIOUSLY"
        else if (any(sts == "EXTREME CATEGORY ABSENT")) QV$dif_final$Category_Support[i] <- "EXTREME CATEGORY ABSENT — INTERPRET CAUTIOUSLY"
        else if (any(a$Sparse_Category_lt_3pct %in% TRUE)) QV$dif_final$Category_Support[i] <- "COMMON SUPPORT, SPARSE CELL REVIEW"
      }
    }
  }

  # Category-support mismatches limit interpretation of ordinal DIF for affected items.
  support_limited <- if (continuous_mode) rep(FALSE,nrow(QV$dif_final)) else grepl("MISMATCH|ABSENT|NO VARIATION", QV$dif_final$Category_Support)
  QV$dif_final$DIF_Interpretability <- ifelse(
    support_limited,
    "CATEGORY SUPPORT REVIEW — DIF RESULT NOT INTERPRETED AS EVIDENCE OF NO BIAS",
    "INTERPRETABLE WITH USUAL DIF CAUTIONS"
  )

  sums <- list(); k <- 0L
  for (gv in group_vars) {
    z <- QV$dif_final[QV$dif_final$Group_Variable == gv, , drop = FALSE]
    limited_mask <- grepl("MISMATCH|ABSENT|NO VARIATION", z$Category_Support)
    zi <- z[!limited_mask, , drop = FALSE]
    material <- unique(zi$Item[zi$DIF_Decision == "MATERIAL DIF"])
    review <- unique(zi$Item[zi$DIF_Decision == "LOCAL DIF REVIEW"])
    cannot <- unique(z$Item[grepl("CANNOT", z$DIF_Decision, fixed = TRUE)])
    limited <- unique(z$Item[limited_mask])
    decision <- if (length(material)) {
      "MATERIAL DIF PRESENT — REVIEW SCORE IMPACT"
    } else if (length(review)) {
      "LOCAL DIF REVIEW — GLOBAL INVARIANCE MAY STILL HOLD"
    } else if (length(limited)) {
      "CATEGORY-SUPPORT LIMITED — NO MATERIAL DIF AMONG INTERPRETABLE ITEMS"
    } else {
      "NO MATERIAL DIF DETECTED"
    }
    k <- k + 1L
    sums[[k]] <- data.frame(
      Group_Variable = gv,
      N_Groups = length(unique(as.character(dat[[gv]][!is.na(dat[[gv]])]))),
      Final_Items_Tested = nrow(z),
      Material_DIF_Items = if (length(material)) paste(material, collapse = ", ") else "None",
      Local_Review_Items = if (length(review)) paste(review, collapse = ", ") else "None",
      Category_Support_Limited_Items = if (length(limited)) paste(limited, collapse = ", ") else "None",
      Cannot_Test_Items = if (length(cannot)) paste(cannot, collapse = ", ") else "None",
      Anchor_Purification = QV$dif_anchor_exclusions$Provisional_DIF_Items_Removed_From_Other_Rest_Scores[QV$dif_anchor_exclusions$Group_Variable == gv],
      Overall_Decision = decision,
      stringsAsFactors = FALSE
    )
  }
  QV$dif_summary <- do.call(rbind, sums)
  QV$dif_decision <- if (any(QV$dif_summary$Material_DIF_Items != "None", na.rm = TRUE)) {
    "MATERIAL DIF PRESENT"
  } else if (any(QV$dif_summary$Local_Review_Items != "None", na.rm = TRUE)) {
    "LOCAL DIF REVIEW"
  } else if (any(QV$dif_summary$Category_Support_Limited_Items != "None", na.rm = TRUE)) {
    "CATEGORY-SUPPORT LIMITED — DIF NOT FULLY INTERPRETABLE"
  } else {
    "NO MATERIAL DIF DETECTED"
  }

  # Compare with preceding global invariance conclusion for teaching.
  QV$dif_invariance_context <- data.frame()
  if (!is.null(QV$mi_summary) && nrow(QV$mi_summary)) {
    QV$dif_invariance_context <- merge(
      QV$mi_summary[, c("Group_Variable", "Overall_Decision"), drop = FALSE],
      QV$dif_summary[, c("Group_Variable", "Overall_Decision"), drop = FALSE],
      by = "Group_Variable", all = TRUE, suffixes = c("_Invariance", "_DIF")
    )
  }

  if (QV$dif_decision != "NO MATERIAL DIF DETECTED") {
    qv_log("REVIEW", "DIF", "Local item-level DIF signal",
           "At least one final item showed a local DIF signal after FDR correction and effect-size screening.",
           "Inspect uniform/non-uniform DIF, category support, anchor purification and substantive wording. Do not delete the item automatically.")
  }
  qv_set_module("Differential item functioning", "AVAILABLE", paste0(if(continuous_mode) "Continuous linear-regression DIF completed; overall: " else "Ordinal logistic DIF completed; overall: ", QV$dif_decision, "."), paste0("grouping variables=", length(group_vars), "; items=", length(QV$final_items)))
  TRUE
}
