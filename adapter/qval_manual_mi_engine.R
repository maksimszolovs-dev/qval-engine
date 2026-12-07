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

# Adapted from frozen canonical 28_measurement_invariance.R; manual-only options.
# The canonical file is not edited. The mathematical fit functions are inherited unchanged.
# ==============================================================================
# QVal v1.12.0: generic 07_GROUP_EQUIVALENCE_DATA / PLAN integration
# QuestionnaireValidator - Module 11: Categorical Measurement Invariance (v1.7.7)
# ==============================================================================
# Final measurement model is frozen before this module.
# Ordinal multi-group WLSMV sequence using semTools::measEq.syntax():
#   M0 configural
#   M1 thresholds equal
#   M2 thresholds + loadings equal (metric/weak)
#   M3 thresholds + loadings + intercepts equal (scalar/strong)
#   M4 + residual variances equal (strict)
#
# Identification / parameterization:
#   parameterization = "theta"
#   ID.fac = "std.lv"
#   ID.cat = "Wu.Estabrook.2016"
#
# Safety rules:
# - Category-support mismatches are audited BEFORE multi-group estimation.
# - Categories are NEVER collapsed or merged automatically.
# - Each stricter level must add degrees of freedom (Delta df > 0).
# - If a level is not actually more restrictive, its status is NOT TESTED.
# - More restrictive levels are not fitted after an unsupported stage.
# ==============================================================================

qv_group_equivalence_join <- function(dat) {
  ge <- QV$input_v22$group_equivalence_data
  if (is.null(ge) || !is.data.frame(ge) || !nrow(ge) || !"ID" %in% names(ge)) return(dat)
  id_var <- qv_get_setting("ID_Variable", "ID")
  if (!id_var %in% names(dat)) return(dat)
  keep <- setdiff(names(ge), "ID")
  if (!length(keep)) return(dat)
  add <- as.data.frame(ge[, c("ID", keep), drop = FALSE])
  names(add)[1] <- id_var
  # Validation requires unique IDs in the role-specific sheet. Keep the main
  # participant order and never duplicate participant rows during the join.
  idx <- match(as.character(dat[[id_var]]), as.character(add[[id_var]]))
  for (v in keep) dat[[v]] <- add[[v]][idx]
  dat
}

qv_group_equivalence_selected <- function(flag = c("Measurement_Invariance", "DIF")) {
  flag <- match.arg(flag)
  plan <- QV$input_v22$group_equivalence_plan
  if (is.null(plan) || !is.data.frame(plan) || !nrow(plan) ||
      !all(c("Grouping_Variable", flag) %in% names(plan))) return(character())
  use <- toupper(trimws(as.character(plan[[flag]]))) == "YES"
  vars <- trimws(as.character(plan$Grouping_Variable[use]))
  unique(vars[!is.na(vars) & nzchar(vars)])
}

qv_group_variable_profile <- function(x) {
  raw <- x
  z <- as.character(raw)
  z <- trimws(z)
  keep <- !is.na(z) & nzchar(z)
  z <- z[keep]
  n <- length(z)
  k <- length(unique(z))
  num <- suppressWarnings(as.numeric(z))
  numeric_like <- n > 0L && all(is.finite(num))
  high_cardinality <- k > 20L && n > 0L && (k / n) >= 0.20
  continuous_like <- numeric_like && k >= 10L && n > 0L && (k / n) >= 0.20
  list(n=n, k=k, numeric_like=numeric_like, high_cardinality=high_cardinality,
       continuous_like=continuous_like, eligible=(k >= 2L && !high_cardinality && !continuous_like))
}

qv_group_variable_is_categorical <- function(x) {
  isTRUE(qv_group_variable_profile(x)$eligible)
}

qv_mi_group_variables <- function(dat) {
  vars <- qv_group_equivalence_selected("Measurement_Invariance")
  vars <- vars[vars %in% names(dat)]
  vars[vapply(vars, function(v) qv_group_variable_is_categorical(dat[[v]]), logical(1))]
}

qv_mi_all_binary <- function(items) {
  m <- QV$items[match(as.character(items), as.character(QV$items$Item)), , drop = FALSE]
  if (!nrow(m) || !"Response_Type" %in% names(m) || any(is.na(m$Item))) return(FALSE)
  all(toupper(trimws(as.character(m$Response_Type))) == "BINARY")
}

qv_mi_separate_group_cfa <- function(dat, items, group_var, model) {
  if (is.null(dat) || !is.data.frame(dat) || !nrow(dat) || !group_var %in% names(dat)) return(data.frame())
  groups <- sort(unique(as.character(dat[[group_var]])))
  groups <- groups[!is.na(groups) & nzchar(trimws(groups))]
  rows <- lapply(groups, function(g) {
    d <- dat[as.character(dat[[group_var]]) == g, items, drop = FALSE]
    d[items] <- lapply(d[items], qv_safe_numeric)
    fit <- tryCatch(
      suppressWarnings(lavaan::cfa(model = model, data = d, ordered = items, estimator = "WLSMV",
                                   missing = "pairwise", parameterization = "theta", std.lv = TRUE)),
      error = function(e) e
    )
    rr <- qv_mi_fit_row(fit, group_var, "Separate-group CFA", "No cross-group equality constraints", length(items), 1L)
    data.frame(Group_Variable = group_var, Group = g, N = nrow(d),
               Converged = rr$Converged[1], Chi_Square = rr$Chi_Square[1], df = rr$df[1], p = rr$p[1],
               CFI = rr$CFI[1], TLI = rr$TLI[1], RMSEA = rr$RMSEA[1], SRMR = rr$SRMR[1],
               Technical_Message = rr$Technical_Message[1], stringsAsFactors = FALSE)
  })
  if (length(rows)) do.call(rbind, rows) else data.frame()
}

qv_mi_model_data <- function(dat, items, group_var) {
  scored <- paste0(items, "__SCORED")
  if (any(!scored %in% names(dat))) return(NULL)
  out <- as.data.frame(dat[, c(group_var, scored), drop = FALSE])
  names(out) <- c(group_var, items)
  out[[group_var]] <- as.character(out[[group_var]])
  out <- out[!is.na(out[[group_var]]) & trimws(out[[group_var]]) != "", , drop = FALSE]
  out[items] <- lapply(out[items], qv_safe_numeric)
  out
}

qv_mi_expected_categories <- function(item) {
  m <- QV$items[as.character(QV$items$Item) == item, , drop = FALSE]
  if (!nrow(m)) return(character())
  lo <- suppressWarnings(as.numeric(m$Min_Value[1]))
  hi <- suppressWarnings(as.numeric(m$Max_Value[1]))
  if (is.finite(lo) && is.finite(hi) && hi >= lo &&
      abs(lo - round(lo)) < 1e-8 && abs(hi - round(hi)) < 1e-8) {
    return(as.character(seq.int(round(lo), round(hi))))
  }
  character()
}

qv_mi_category_audit <- function(dat, items, group_var) {
  groups <- sort(unique(as.character(dat[[group_var]])))
  rows <- list(); k <- 0L
  for (it in items) {
    expected <- qv_mi_expected_categories(it)
    observed_sets <- list()
    for (g in groups) {
      x <- dat[dat[[group_var]] == g, it]
      x <- x[!is.na(x)]
      observed_sets[[g]] <- as.character(sort(unique(x)))
    }
    all_observed <- sort(unique(unlist(observed_sets)))
    signatures <- vapply(observed_sets, function(z) paste(z, collapse = "|"), character(1))
    same_support <- length(unique(signatures)) == 1L
    common_ncat <- if (same_support && length(observed_sets)) length(observed_sets[[1]]) else NA_integer_

    for (g in groups) {
      raw_g <- dat[dat[[group_var]] == g, it]
      x <- raw_g[!is.na(raw_g)]
      tab <- table(x)
      obs <- observed_sets[[g]]
      missing_global <- setdiff(as.character(all_observed), obs)
      missing_expected <- if (length(expected)) setdiff(expected, obs) else character()

      support_class <- "COMMON SUPPORT"
      if (length(obs) < 2L) {
        support_class <- "NO VARIATION"
      } else if (!same_support) {
        missing_num <- suppressWarnings(as.numeric(missing_global))
        global_num <- suppressWarnings(as.numeric(all_observed))
        extreme_only <- length(missing_num) > 0L && all(is.finite(missing_num)) &&
          length(global_num) > 0L && all(is.finite(global_num)) &&
          all(missing_num %in% c(min(global_num), max(global_num)))
        support_class <- if (extreme_only) "EXTREME CATEGORY ABSENT" else "CATEGORY SUPPORT MISMATCH"
      } else if (length(missing_expected)) {
        support_class <- "UNUSED CATEGORY IN ALL GROUPS"
      }

      id_note <- ""
      if (same_support && is.finite(common_ncat)) {
        if (common_ncat == 2L) {
          id_note <- "Binary indicator: threshold/intercept/residual equality are not all independently testable; constraint-audit safeguards apply."
        } else if (common_ncat == 3L) {
          id_note <- "Three-category indicator: some categorical invariance restrictions are identification-linked; constraint-audit safeguards apply."
        }
      }

      k <- k + 1L
      rows[[k]] <- data.frame(
        Group_Variable = group_var,
        Group = g,
        Item = it,
        N_Valid = length(x),
        N_Missing = sum(is.na(raw_g)),
        Observed_Categories = length(obs),
        Observed_Levels = paste(obs, collapse = ", "),
        Missing_vs_Global = paste(missing_global, collapse = ", "),
        Missing_vs_Expected = paste(missing_expected, collapse = ", "),
        Minimum_Category_n = if (length(tab)) min(tab) else 0,
        Minimum_Category_Percent = if (length(x) && length(tab)) round(100 * min(tab) / length(x), 2) else NA_real_,
        Sparse_Category_lt_3pct = if (length(x) && length(tab)) (100 * min(tab) / length(x) < 3) else NA,
        Same_Category_Support_Across_Groups = same_support,
        Support_Status = support_class,
        Identification_Note = id_note,
        stringsAsFactors = FALSE
      )
    }
  }
  do.call(rbind, rows)
}

qv_mi_generate_syntax <- function(dat, model, items, group_var, equal = character()) {
  args <- list(
    configural.model = model,
    data = dat,
    ordered = items,
    parameterization = "theta",
    ID.fac = "std.lv",
    ID.cat = "Wu.Estabrook.2016",
    group = group_var
  )
  if (length(equal)) args$group.equal <- equal
  tryCatch(
    suppressWarnings(do.call(semTools::measEq.syntax, args)),
    error = function(e) e
  )
}

qv_mi_fit <- function(dat, model, items, group_var, equal = character()) {
  syn <- qv_mi_generate_syntax(dat, model, items, group_var, equal)
  if (inherits(syn, "error")) return(list(fit = syn, syntax = syn))
  syntax_text <- tryCatch(as.character(syn), error = function(e) e)
  if (inherits(syntax_text, "error")) return(list(fit = syntax_text, syntax = syn))

  fit <- tryCatch(
    suppressWarnings(lavaan::cfa(
      model = syntax_text,
      data = dat,
      group = group_var,
      ordered = items,
      estimator = "WLSMV",
      missing = "pairwise",
      parameterization = "theta"
    )),
    error = function(e) e
  )
  list(fit = fit, syntax = syntax_text)
}

qv_mi_fit_row <- function(fit, group_var, model_name, constraints, n_items, n_groups) {
  if (inherits(fit, "error") || !inherits(fit, "lavaan")) {
    return(data.frame(
      Group_Variable = group_var, Model = model_name, Constraints = constraints,
      Parameterization = "theta", Identification = "Wu.Estabrook.2016 / std.lv",
      Converged = FALSE, Groups = n_groups, Items = n_items,
      Chi_Square = NA_real_, df = NA_real_, p = NA_real_,
      CFI = NA_real_, CFI_Raw = NA_real_, TLI = NA_real_, TLI_Raw = NA_real_,
      RMSEA = NA_real_, RMSEA_90CI_Low = NA_real_, RMSEA_90CI_High = NA_real_, SRMR = NA_real_,
      Technical_Message = if (inherits(fit, "error")) conditionMessage(fit) else "Model unavailable",
      stringsAsFactors = FALSE
    ))
  }
  converged <- isTRUE(tryCatch(lavaan::lavInspect(fit, "converged"), error = function(e) FALSE))
  if (!converged) {
    iterations <- tryCatch(as.integer(lavaan::lavInspect(fit, "iterations")), error=function(e) NA_integer_)
    opt_message <- tryCatch(as.character(fit@optim$message),error=function(e)character())
    opt_message <- opt_message[!is.na(opt_message) & nzchar(opt_message)]
    message <- paste0("lavaan returned a fit object but the optimizer did not converge",
                      if(length(iterations) && is.finite(iterations[1])) paste0(" (iterations: ",iterations[1],")") else "",
                      if(length(opt_message)) paste0("; optimizer: ",paste(opt_message,collapse="; ")) else "",
                      ". Inspect factor assignment, group sizes, sparse categories and model identification.")
    return(data.frame(
      Group_Variable=group_var, Model=model_name, Constraints=constraints,
      Parameterization="theta", Identification="Wu.Estabrook.2016 / std.lv",
      Converged=FALSE, Groups=n_groups, Items=n_items,
      Chi_Square=NA_real_, df=NA_real_, p=NA_real_,
      CFI=NA_real_, CFI_Raw=NA_real_, TLI=NA_real_, TLI_Raw=NA_real_,
      RMSEA=NA_real_, RMSEA_90CI_Low=NA_real_, RMSEA_90CI_High=NA_real_, SRMR=NA_real_,
      Technical_Message=message, stringsAsFactors=FALSE))
  }
  fm <- tryCatch(lavaan::fitMeasures(fit), error = function(e) numeric())
  pick <- function(x) {
    for (nm in x) if (nm %in% names(fm) && is.finite(as.numeric(fm[[nm]]))) return(as.numeric(fm[[nm]]))
    NA_real_
  }
  cfi_raw <- pick(c("cfi.robust", "cfi.scaled", "cfi"))
  tli_raw <- pick(c("tli.robust", "tli.scaled", "tli"))
  data.frame(
    Group_Variable = group_var, Model = model_name, Constraints = constraints,
    Parameterization = "theta", Identification = "Wu.Estabrook.2016 / std.lv",
    Converged = isTRUE(tryCatch(lavaan::lavInspect(fit, "converged"), error = function(e) FALSE)),
    Groups = n_groups, Items = n_items,
    Chi_Square = round(pick(c("chisq.scaled", "chisq")), 3),
    df = pick(c("df.scaled", "df")),
    p = pick(c("pvalue.scaled", "pvalue")),
    CFI = round(if (is.finite(cfi_raw)) min(cfi_raw, 1) else NA_real_, 4),
    CFI_Raw = round(cfi_raw, 4),
    TLI = round(if (is.finite(tli_raw)) min(tli_raw, 1) else NA_real_, 4),
    TLI_Raw = round(tli_raw, 4),
    RMSEA = round(pick(c("rmsea.robust", "rmsea.scaled", "rmsea")), 4),
    RMSEA_90CI_Low = round(pick(c("rmsea.ci.lower.robust", "rmsea.ci.lower.scaled", "rmsea.ci.lower")), 4),
    RMSEA_90CI_High = round(pick(c("rmsea.ci.upper.robust", "rmsea.ci.upper.scaled", "rmsea.ci.upper")), 4),
    SRMR = round(pick(c("srmr")), 4),
    Technical_Message = "",
    stringsAsFactors = FALSE
  )
}

qv_mi_lrt <- function(prev, cur) {
  if (!inherits(prev, "lavaan") || !inherits(cur, "lavaan")) return(c(NA_real_, NA_real_, NA_real_))
  x <- tryCatch(suppressWarnings(lavaan::lavTestLRT(prev, cur)), error = function(e) NULL)
  if (is.null(x) || nrow(x) < 2L) return(c(NA_real_, NA_real_, NA_real_))
  dchi_cols <- grep("Chisq diff", names(x), fixed = TRUE)
  ddf_cols <- grep("Df diff", names(x), fixed = TRUE)
  p_cols <- grep("Pr(>Chisq)", names(x), fixed = TRUE)
  dchi <- if (length(dchi_cols)) suppressWarnings(as.numeric(x[2, dchi_cols[1]])) else NA_real_
  ddf <- if (length(ddf_cols)) suppressWarnings(as.numeric(x[2, ddf_cols[1]])) else NA_real_
  pv <- if (length(p_cols)) suppressWarnings(as.numeric(x[2, p_cols[1]])) else NA_real_
  c(dchi, ddf, pv)
}

# dev.314: Delta CFI from the UNTRUNCATED index. CFI is displayed capped at
# 1, but differences between two capped values can hide real deterioration
# (e.g. 1.012 -> 0.999 would otherwise show 0.000 instead of -0.013).
qv314_delta_cfi <- function(cur, prev) {
  pick <- function(r) {
    v <- if ("CFI_Raw" %in% names(r)) suppressWarnings(as.numeric(r$CFI_Raw[1])) else NA_real_
    if (!is.finite(v)) v <- suppressWarnings(as.numeric(r$CFI[1]))
    v
  }
  as.numeric(pick(cur) - pick(prev))
}

qv_mi_stage_decision <- function(stage, dcfi, drmsea, dsrmr, delta_df, converged = TRUE) {
  if (!isTRUE(converged)) return("CANNOT ANALYSE")
  if (!is.finite(delta_df) || delta_df <= 0) return("NOT TESTED — NO NEW CONSTRAINTS")
  # dev.319: Chen (2007) two-index rule. Delta CFI is required; at least one of
  # Delta RMSEA / Delta SRMR must also meet its limit (Delta RMSEA alone produced
  # spurious REVIEW decisions with WLSMV).
  if (!is.finite(dcfi) || !any(is.finite(c(drmsea, dsrmr)))) return("REVIEW")
  srmr_limit <- if (grepl("Metric", stage, fixed = TRUE)) .qv_mi_limits$srmr_metric else .qv_mi_limits$srmr_other
  ok_cfi <- dcfi >= -.qv_mi_limits$cfi
  ok_rmsea <- drmsea <= .qv_mi_limits$rmsea
  ok_srmr <- dsrmr <= srmr_limit
  ok_rmsea <- isTRUE(ok_rmsea); ok_srmr <- isTRUE(ok_srmr)
  if (isTRUE(ok_cfi) && (ok_rmsea || ok_srmr)) "SUPPORTED" else "REVIEW / POSSIBLE NON-INVARIANCE"
}

# Partial-invariance localization is intentionally not implemented in the core QVal course/program.

# v1.7.9 continuous measurement-invariance branch ----------------------------
qv_mi_fit_continuous <- function(dat, model, group_var, equal = character()) {
  args <- list(model = model, data = dat, group = group_var,
               estimator = "MLR", missing = "fiml", std.lv = TRUE)
  if (length(equal)) args$group.equal <- equal
  tryCatch(suppressWarnings(do.call("cfa", args, envir = asNamespace("lavaan"))), error = function(e) e)
}

qv_mi_cont_row <- function(fit, group_var, model_name, constraints, n_items, n_groups) {
  r <- qv_mi_fit_row(fit, group_var, model_name, constraints, n_items, n_groups)
  r$Parameterization <- "Continuous covariance structure"
  r$Identification <- "std.lv; robust ML (MLR)"
  r
}

qv_run_measurement_invariance_continuous <- function(dat, gvars, items, model) {
  QV$mi_binary_mode <- FALSE
  QV$mi_continuous_mode <- TRUE
  stages <- list(
    list(name="C0 Configural", eq=character(), label="Same factor pattern; loadings/intercepts/residuals free across groups"),
    list(name="C1 Metric", eq=c("loadings"), label="Factor loadings equal"),
    list(name="C2 Scalar", eq=c("loadings","intercepts"), label="Loadings + observed intercepts equal"),
    list(name="C3 Strict", eq=c("loadings","intercepts","residuals"), label="Loadings + intercepts + residual variances equal")
  )
  if (.qv_mi_max_level == "configural") stages <- stages[1L]
  else if (.qv_mi_max_level == "metric") stages <- stages[1:2]
  else if (.qv_mi_max_level == "scalar") stages <- stages[1:3]
  all_fit<-list(); all_delta<-list(); all_sum<-list(); all_loc<-list(); all_constraint<-list(); fits_store<-list()
  audit_rows<-list()
  for (gv in gvars) {
    d <- qv_mi_model_data(dat, items, gv)
    groups <- sort(unique(as.character(d[[gv]]))); ng <- length(groups); sizes <- table(d[[gv]])
    audit_rows[[gv]] <- data.frame(Group_Variable=gv, Group=groups,
      Status="CONTINUOUS — CATEGORY SUPPORT AUDIT NOT APPLICABLE",
      stringsAsFactors=FALSE)
    # basic groupwise variance audit instead of category support
    bad <- character()
    for (g in groups) for (it in items) {
      x <- qv_safe_numeric(d[d[[gv]]==g,it]); x <- x[is.finite(x)]
      if (length(x)<2L || length(unique(x))<2L) bad <- unique(c(bad,paste0(g,"/",it)))
    }
    if (length(bad)) {
      all_sum[[gv]] <- data.frame(Group_Variable=gv,Groups=ng,
        Group_Sizes=paste(names(sizes),as.integer(sizes),sep="=",collapse="; "),
        Category_Audit="NOT APPLICABLE — CONTINUOUS; GROUPWISE VARIANCE FAILURE",
        Parameterization="Continuous covariance structure",Identification="std.lv; robust ML (MLR)",
        Configural_Status="NOT ESTIMATED",Highest_Supported_Level="NONE",
        Overall_Decision="CANNOT TEST CONTINUOUS INVARIANCE — ZERO VARIANCE IN A GROUP",
        Reason=paste0("At least one continuous item lacked within-group variance: ",paste(bad,collapse=", "),"."),stringsAsFactors=FALSE)
      next
    }
    fits<-list(); rows<-list(); deltas<-list(); cons<-list()
    for (i in seq_along(stages)) {
      st<-stages[[i]]; fit<-qv_mi_fit_continuous(d,model,gv,st$eq); fits[[st$name]]<-fit
      rows[[i]]<-qv_mi_cont_row(fit,gv,st$name,st$label,length(items),ng)
      # Core course/program does not implement partial invariance or parameter-localization workflows.
      if (i>1L) {
        prev<-rows[[i-1]]; cur<-rows[[i]]; prevfit<-fits[[stages[[i-1]]$name]]
        ddf<-suppressWarnings(as.numeric(cur$df[1]-prev$df[1])); lrt<-qv_mi_lrt(prevfit,fit)
        dcfi<-qv314_delta_cfi(cur,prev); drm<-cur$RMSEA[1]-prev$RMSEA[1]; dsr<-cur$SRMR[1]-prev$SRMR[1]
        dec<-qv_mi_stage_decision(st$name,dcfi,drm,dsr,ddf,cur$Converged[1])
        deltas[[i-1]]<-data.frame(Group_Variable=gv,Comparison=paste(stages[[i-1]]$name,"→",st$name),Stage=st$name,
          Previous_df=prev$df[1],Current_df=cur$df[1],Delta_df=ddf,Actually_Tested=is.finite(ddf)&&ddf>0,
          Delta_CFI=round(dcfi,4),Delta_RMSEA=round(drm,4),Delta_SRMR=round(dsr,4),
          Robust_Delta_ChiSquare=round(lrt[1],3),Robust_LRT_Delta_df=lrt[2],Robust_LRT_p=lrt[3],
          Practical_Fit_Decision=dec,Constraint_Audit_Message=if(is.finite(ddf)&&ddf>0) "More restrictive continuous model added estimable constraints." else "No increase in model df: level not independently tested.",stringsAsFactors=FALSE)
        cons[[i-1]]<-deltas[[i-1]][,c("Group_Variable","Comparison","Previous_df","Current_df","Delta_df","Actually_Tested","Constraint_Audit_Message","Practical_Fit_Decision"),drop=FALSE]
        if ((!identical(dec,"SUPPORTED") && !isTRUE(.qv_mi_continue)) || !isTRUE(cur$Converged[1])) break
      }
    }
    ft<-do.call(rbind,rows); dt<-if(length(deltas))do.call(rbind,deltas)else data.frame();
    all_fit[[gv]]<-ft; all_delta[[gv]]<-dt; all_constraint[[gv]]<-if(length(cons))do.call(rbind,cons)else data.frame(); fits_store[[gv]]<-fits
    highest<-if(nrow(ft)&&isTRUE(ft$Converged[1]))"C0 Configural" else "NONE"; stop_reason<-""
    if(nrow(dt)) for(i in seq_len(nrow(dt))) { if(identical(dt$Practical_Fit_Decision[i],"SUPPORTED")) highest<-as.character(dt$Stage[i]) else {stop_reason<-as.character(dt$Practical_Fit_Decision[i]);break} }
    overall<-if(highest=="C3 Strict") "STRICT INVARIANCE SUPPORTED" else if(highest=="C2 Scalar") {
      if(grepl("NOT TESTED",stop_reason,fixed=TRUE)) "SCALAR INVARIANCE SUPPORTED; STRICT NOT TESTED" else "SCALAR INVARIANCE SUPPORTED; STRICT REVIEW"
    } else if(highest=="C1 Metric") {
      if(grepl("NOT TESTED",stop_reason,fixed=TRUE)) "METRIC INVARIANCE SUPPORTED; SCALAR NOT TESTED" else "METRIC INVARIANCE SUPPORTED; SCALAR REVIEW"
    } else if(highest=="C0 Configural") "CONFIGURAL ONLY / REVIEW" else "CANNOT ANALYSE"
    all_sum[[gv]]<-data.frame(Group_Variable=gv,Groups=ng,Group_Sizes=paste(names(sizes),as.integer(sizes),sep="=",collapse="; "),
      Category_Audit="NOT APPLICABLE — CONTINUOUS",Parameterization="Continuous covariance structure",Identification="std.lv; robust ML (MLR)",
      Configural_Status=if(nrow(ft)&&isTRUE(ft$Converged[1]))"CONVERGED" else "FAILED",Highest_Supported_Level=highest,
      Overall_Decision=overall,Reason=if(nzchar(stop_reason))paste0("Sequential continuous invariance testing stopped at: ",stop_reason,".") else "Practical fit-change heuristics were primary; robust likelihood-ratio testing was supplementary.",stringsAsFactors=FALSE)
  }
  QV$mi_category_audit<-do.call(rbind,audit_rows); QV$mi_fit_sequence<-if(length(all_fit))do.call(rbind,all_fit)else data.frame()
  QV$mi_fit_changes<-if(length(all_delta))do.call(rbind,all_delta)else data.frame(); QV$mi_constraint_audit<-if(length(all_constraint))do.call(rbind,all_constraint)else data.frame()
  QV$mi_separate_group_fit<-data.frame(); QV$mi_localization<-data.frame(); QV$mi_summary<-do.call(rbind,all_sum); QV$mi_syntax<-data.frame(); QV$mi_fits<-fits_store
  decs<-QV$mi_summary$Overall_Decision
  QV$mi_decision<-if(all(grepl("STRICT INVARIANCE SUPPORTED",decs,fixed=TRUE))) "SUPPORTED THROUGH STRICT" else if(all(grepl("SCALAR INVARIANCE SUPPORTED",decs,fixed=TRUE))) "SUPPORTED THROUGH SCALAR; STRICT REVIEW/NOT TESTED" else "PARTIALLY SUPPORTED / REVIEW"
  qv_set_module("Measurement invariance","AVAILABLE",paste0("Continuous MLR invariance evaluation completed for ",length(gvars)," grouping variable(s); overall: ",QV$mi_decision,"."),paste(gvars,collapse=", "))
  TRUE
}

qv_run_measurement_invariance <- function() {
  if (is.null(QV$final_items) || length(QV$final_items) < 4L || is.null(QV$final_cfa_model$model)) {
    QV$mi_decision <- "NOT AVAILABLE — FINAL SCORING/CFA MODEL UNAVAILABLE"
    qv_set_module("Measurement invariance", "CANNOT ANALYSE", "Final scoring/CFA model unavailable.", "")
    return(FALSE)
  }
  dat <- qv_group_equivalence_join(QV$main_scored)
  if (qv_has_conditional_items(QV$final_items)) {
    elig_all <- qv_joint_eligibility_mask(QV$final_items, dat)
    QV$mi_conditional_population_n <- sum(elig_all)
    QV$mi_conditional_population_note <- paste0("Conditional measurement design: invariance was restricted to participants eligible for every final item (n=",sum(elig_all),").")
    dat <- dat[elig_all,,drop=FALSE]
    qv_log("REVIEW","Measurement invariance","Conditional measurement population",QV$mi_conditional_population_note,
           "This avoids treating structurally not-applicable item slots as ordinary missing responses in the multi-group model; interpret invariance for the fully eligible population.")
  } else {
    QV$mi_conditional_population_n <- NA_integer_
    QV$mi_conditional_population_note <- ""
  }
  gvars <- qv_mi_group_variables(dat)
  if (!length(gvars)) {
    requested <- qv_group_equivalence_selected("Measurement_Invariance")
    rejected <- requested[requested %in% names(dat) & vapply(requested[requested %in% names(dat)], function(v) {
      pr <- qv_group_variable_profile(dat[[v]])
      isTRUE(pr$continuous_like || pr$high_cardinality)
    }, logical(1))]
    detail <- if(length(rejected)) {
      paste0("Requested grouping variable(s) rejected as continuous-like/high-cardinality rather than categorical: ", paste(rejected, collapse=", "), ". Use a genuinely categorical grouping variable; do not discretize a continuous variable automatically.")
    } else if(length(requested)) {
      paste0("Requested variables: ", paste(requested, collapse=", "), ". After ID linkage, none had >=2 observed categorical groups in the analysis data.")
    } else "No Measurement_Invariance=YES row was available in 07A_GROUP_EQUIVALENCE_PLAN."
    QV$mi_decision <- "NOT AVAILABLE — NO ELIGIBLE CATEGORICAL GROUPING VARIABLE"
    qv_set_module("Measurement invariance", "SKIPPED", "No eligible categorical grouping variable is available.", detail)
    return(FALSE)
  }

  items <- as.character(QV$final_items)
  model <- QV$final_cfa_model$model
  all_binary <- qv_mi_all_binary(items)
  mixed_categorical <- identical(get0('.qv_mi_indicator_treatment', ifnotfound=''), 'mixed') && !all_binary
  joint_categorical <- all_binary || mixed_categorical
  if (identical(qv_response_mode(items), "CONTINUOUS")) {
    return(qv_run_measurement_invariance_continuous(dat, gvars, items, model))
  }
  QV$mi_binary_mode <- all_binary
  QV$mi_continuous_mode <- FALSE
  all_audit <- list(); all_fit <- list(); all_delta <- list(); all_sep <- list()
  all_loc <- list(); all_sum <- list(); all_constraint <- list(); all_syntax <- list(); fits_store <- list()

  stages <- if (joint_categorical) {
    # semTools/Wu-Estabrook guidance for dichotomous indicators: threshold,
    # intercept, and residual-variance equality are not independently testable.
    # Therefore do NOT use the ordinary threshold -> metric -> scalar -> strict
    # ladder. The first meaningful cross-group test jointly constrains
    # thresholds, loadings, and intercepts. We stop there rather than claiming
    # an independently established strict level.
    list(
      list(name = if (mixed_categorical) "X0 Configural" else "B0 Configural", eq = character(), label = if (mixed_categorical) "Mixed binary/ordinal pattern; parameters free across groups" else "Same factor pattern; binary item-response parameters free across groups"),
      list(name = if (mixed_categorical) "X1 Mixed Strong (Joint)" else "B1 Binary Strong (Joint)", eq = c("thresholds", "loadings", "intercepts"), label = "Joint categorical test: thresholds + loadings + intercepts constrained; separate threshold-only claims withheld")
    )
  } else {
    list(
      list(name = "M0 Configural", eq = character(), label = "Same factor pattern; parameters free across groups"),
      list(name = "M1 Threshold", eq = c("thresholds"), label = "Thresholds equal"),
      list(name = "M2 Metric", eq = c("thresholds", "loadings"), label = "Thresholds + loadings equal"),
      list(name = "M3 Scalar/Strong", eq = c("thresholds", "loadings", "intercepts"), label = "Thresholds + loadings + intercepts equal"),
      list(name = "M4 Strict", eq = c("thresholds", "loadings", "intercepts", "residuals"), label = "Thresholds + loadings + intercepts + residual variances equal")
    )
  }

  if (.qv_mi_max_level == "configural") stages <- stages[1L]
  else if (.qv_mi_max_level == "threshold") stages <- stages[seq_len(min(2L,length(stages)))]
  else if (.qv_mi_max_level == "metric") stages <- stages[seq_len(min(if (joint_categorical) 2L else 3L,length(stages)))]
  else if (.qv_mi_max_level == "scalar") stages <- stages[seq_len(min(if (joint_categorical) 2L else 4L,length(stages)))]
  for (gv in gvars) {
    d <- qv_mi_model_data(dat, items, gv)
    audit <- qv_mi_category_audit(d, items, gv); all_audit[[gv]] <- audit
    groups <- sort(unique(as.character(d[[gv]]))); ng <- length(groups)
    sizes <- table(d[[gv]])
    mismatch <- any(!audit$Same_Category_Support_Across_Groups)
    no_var <- any(audit$Observed_Categories < 2L)
    extreme <- any(audit$Support_Status == "EXTREME CATEGORY ABSENT")
    internal <- any(audit$Support_Status == "CATEGORY SUPPORT MISMATCH")
    sparse <- sum(audit$Sparse_Category_lt_3pct %in% TRUE, na.rm = TRUE)
    sep <- qv_mi_separate_group_cfa(d, items, gv, model); all_sep[[gv]] <- sep

    if (no_var || mismatch) {
      reason <- if (no_var) {
        "At least one item has <2 observed categories in a group."
      } else if (internal) {
        "Category support differs across groups, including a non-extreme category."
      } else if (extreme) {
        "An extreme response category is absent in at least one group."
      } else {
        "Observed category support differs across groups."
      }
      all_sum[[gv]] <- data.frame(
        Group_Variable = gv, Groups = ng,
        Group_Sizes = paste(names(sizes), as.integer(sizes), sep = "=", collapse = "; "),
        Category_Audit = if (no_var) "NO VARIATION" else if (internal) "CATEGORY SUPPORT MISMATCH" else "EXTREME CATEGORY MISMATCH",
        Parameterization = "theta",
        Identification = if (mixed_categorical) "Wu.Estabrook.2016 / std.lv — mixed categorical joint-constraint branch" else if (all_binary) "Wu.Estabrook.2016 / std.lv — binary joint-constraint branch" else "Wu.Estabrook.2016 / std.lv",
        Configural_Status = if (mixed_categorical) "NOT ESTIMATED AS MULTI-GROUP MIXED CATEGORICAL MODEL" else if (all_binary) "NOT ESTIMATED AS MULTI-GROUP BINARY MODEL" else "NOT ESTIMATED AS MULTI-GROUP ORDINAL MODEL",
        Highest_Supported_Level = "NONE",
        Overall_Decision = if (mixed_categorical) "CANNOT TEST MIXED CATEGORICAL INVARIANCE AS CODED" else if (all_binary) "CANNOT TEST BINARY INVARIANCE AS CODED" else "CANNOT TEST ORDINAL INVARIANCE AS CODED",
        Reason = paste0(reason, " Threshold counts/support are not comparable. Categories were not merged automatically."),
        stringsAsFactors = FALSE
      )
      qv_log(
        "REVIEW", "Measurement invariance", paste0(gv, " category support"), reason,
        "Do not merge categories automatically. Consider additional data or a prespecified, substantively defensible harmonization applied consistently before re-running invariance.",
        paste(unique(audit$Item[!audit$Same_Category_Support_Across_Groups | audit$Observed_Categories < 2L]), collapse = ", ")
      )
      next
    }

    fits <- list(); rows <- list(); deltas <- list(); constraints <- list(); syntax_rows <- list()

    # Configural model ---------------------------------------------------------
    z0 <- qv_mi_fit(d, model, items, gv, stages[[1]]$eq)
    fits[[stages[[1]]$name]] <- z0$fit
    rows[[1]] <- qv_mi_fit_row(z0$fit, gv, stages[[1]]$name, stages[[1]]$label, length(items), ng)
    syntax_rows[[1]] <- data.frame(Group_Variable = gv, Model = stages[[1]]$name,
                                   Syntax = if (is.character(z0$syntax)) paste(z0$syntax, collapse = "\n") else "SYNTAX GENERATION FAILED",
                                   stringsAsFactors = FALSE)

    if (inherits(z0$fit, "lavaan") && isTRUE(rows[[1]]$Converged[1])) {
      # Core course/program does not implement partial invariance or parameter-localization workflows.

      # Fit one stricter level at a time; stop after first unsupported/unidentifiable level.
      for (i in if (length(stages)>1L) 2:length(stages) else integer()) {
        s <- stages[[i]]
        zi <- qv_mi_fit(d, model, items, gv, s$eq)
        fits[[s$name]] <- zi$fit
        rows[[i]] <- qv_mi_fit_row(zi$fit, gv, s$name, s$label, length(items), ng)
        syntax_rows[[i]] <- data.frame(Group_Variable = gv, Model = s$name,
                                       Syntax = if (is.character(zi$syntax)) paste(zi$syntax, collapse = "\n") else "SYNTAX GENERATION FAILED",
                                       stringsAsFactors = FALSE)

        prev_row <- rows[[i - 1]]; cur_row <- rows[[i]]
        prev_fit <- fits[[stages[[i - 1]]$name]]; cur_fit <- fits[[s$name]]
        delta_df_model <- suppressWarnings(as.numeric(cur_row$df[1] - prev_row$df[1]))
        lrt <- qv_mi_lrt(prev_fit, cur_fit)
        dcfi <- qv314_delta_cfi(cur_row, prev_row)
        drm <- cur_row$RMSEA[1] - prev_row$RMSEA[1]
        dsr <- cur_row$SRMR[1] - prev_row$SRMR[1]
        decision <- qv_mi_stage_decision(s$name, dcfi, drm, dsr, delta_df_model, cur_row$Converged[1])

        deltas[[i - 1]] <- data.frame(
          Group_Variable = gv,
          Comparison = paste(stages[[i - 1]]$name, "→", s$name),
          Stage = s$name,
          Previous_df = prev_row$df[1], Current_df = cur_row$df[1],
          Delta_df = delta_df_model,
          Actually_Tested = is.finite(delta_df_model) && delta_df_model > 0,
          Delta_CFI = round(dcfi, 4), Delta_RMSEA = round(drm, 4), Delta_SRMR = round(dsr, 4),
          Robust_Delta_ChiSquare = round(lrt[1], 3),
          Robust_LRT_Delta_df = lrt[2], Robust_LRT_p = lrt[3],
          Practical_Fit_Decision = decision,
          Constraint_Audit_Message = if (is.finite(delta_df_model) && delta_df_model > 0) "More restrictive model added estimable constraints." else "No increase in model df: this invariance level was not independently tested.",
          stringsAsFactors = FALSE
        )
        constraints[[i - 1]] <- deltas[[i - 1]][, c("Group_Variable", "Comparison", "Previous_df", "Current_df", "Delta_df", "Actually_Tested", "Constraint_Audit_Message", "Practical_Fit_Decision"), drop = FALSE]

        # Do not proceed to a stronger level after failure/review/not-tested.
        if ((!identical(decision, "SUPPORTED") && !isTRUE(.qv_mi_continue)) || !isTRUE(cur_row$Converged[1])) break
      }
    }

    ft <- do.call(rbind, rows); all_fit[[gv]] <- ft; fits_store[[gv]] <- fits
    dt <- if (length(deltas)) do.call(rbind, deltas) else data.frame(); all_delta[[gv]] <- dt
    ca <- if (length(constraints)) do.call(rbind, constraints) else data.frame(); all_constraint[[gv]] <- ca
    sy <- if (length(syntax_rows)) do.call(rbind, syntax_rows) else data.frame(); all_syntax[[gv]] <- sy

    highest <- if (nrow(ft) && isTRUE(ft$Converged[1])) {
      if (mixed_categorical) "X0 Configural" else if (all_binary) "B0 Configural" else "M0 Configural"
    } else "NONE"
    stop_reason <- ""
    if (nrow(dt)) {
      for (i in seq_len(nrow(dt))) {
        if (identical(dt$Practical_Fit_Decision[i], "SUPPORTED")) {
          highest <- as.character(dt$Stage[i])
        } else {
          stop_reason <- as.character(dt$Practical_Fit_Decision[i])
          break
        }
      }
    }

    overall <- if (mixed_categorical) {
      if (highest == "NONE") "CANNOT ANALYSE"
      else if (highest == "X1 Mixed Strong (Joint)") "MIXED CATEGORICAL JOINT STRONG INVARIANCE SUPPORTED"
      else if (grepl("NOT TESTED",stop_reason,fixed=TRUE)) "CONFIGURAL SUPPORTED; MIXED JOINT STRONG NOT INDEPENDENTLY TESTED"
      else "CONFIGURAL SUPPORTED; MIXED JOINT STRONG REVIEW"
    } else if (all_binary) {
      if (highest == "NONE") {
        "CANNOT ANALYSE"
      } else if (highest == "B1 Binary Strong (Joint)") {
        "BINARY JOINT STRONG INVARIANCE SUPPORTED; STRICT NOT INDEPENDENTLY TESTED"
      } else if (grepl("NOT TESTED", stop_reason, fixed = TRUE)) {
        "CONFIGURAL SUPPORTED; BINARY JOINT STRONG NOT INDEPENDENTLY TESTED"
      } else {
        "CONFIGURAL SUPPORTED; BINARY JOINT STRONG REVIEW"
      }
    } else if (highest == "NONE") {
      "CANNOT ANALYSE"
    } else if (highest == "M4 Strict") {
      "STRICT INVARIANCE SUPPORTED"
    } else if (highest == "M3 Scalar/Strong") {
      if (grepl("NOT TESTED", stop_reason, fixed = TRUE)) "SCALAR/STRONG INVARIANCE SUPPORTED; STRICT NOT TESTED" else "SCALAR/STRONG INVARIANCE SUPPORTED; STRICT REVIEW"
    } else if (highest == "M2 Metric") {
      if (grepl("NOT TESTED", stop_reason, fixed = TRUE)) "METRIC INVARIANCE SUPPORTED; SCALAR NOT TESTED" else "METRIC INVARIANCE SUPPORTED; SCALAR REVIEW"
    } else if (highest == "M1 Threshold") {
      if (grepl("NOT TESTED", stop_reason, fixed = TRUE)) "THRESHOLD INVARIANCE SUPPORTED; METRIC NOT TESTED" else "THRESHOLD INVARIANCE SUPPORTED; METRIC REVIEW"
    } else {
      "CONFIGURAL ONLY / REVIEW"
    }

    all_sum[[gv]] <- data.frame(
      Group_Variable = gv, Groups = ng,
      Group_Sizes = paste(names(sizes), as.integer(sizes), sep = "=", collapse = "; "),
      Category_Audit = if (sparse > 0) paste0("COMMON SUPPORT; ", sparse, " sparse item-group cells <3%") else "COMMON SUPPORT",
      Parameterization = "theta",
      Identification = if (mixed_categorical) "Wu.Estabrook.2016 / std.lv — mixed categorical joint-constraint branch" else if (all_binary) "Wu.Estabrook.2016 / std.lv — binary joint-constraint branch" else "Wu.Estabrook.2016 / std.lv",
      Configural_Status = if (nrow(ft) && isTRUE(ft$Converged[1])) "CONVERGED" else "FAILED",
      Highest_Supported_Level = highest,
      Overall_Decision = overall,
      Reason = if (nzchar(stop_reason)) paste0("Sequential testing stopped at the first non-supported or non-independent level: ", stop_reason, ".") else if (mixed_categorical) "Mixed binary/ordinal indicators used a conservative configural -> joint strong test (thresholds + loadings + intercepts). This does not establish separate threshold/metric/scalar/strict stages; additional constraints require a separately validated identification sequence." else if (all_binary) "Binary indicators used a configural -> joint strong test (thresholds + loadings + intercepts simultaneously). Separate threshold/scalar/strict labels were not claimed because these restrictions are identification-linked for dichotomous indicators." else "Practical fit-change heuristics were primary; robust chi-square difference tests were supplementary.",
      stringsAsFactors = FALSE
    )
  }

  QV$mi_category_audit <- do.call(rbind, all_audit)
  QV$mi_fit_sequence <- if (length(all_fit)) do.call(rbind, all_fit) else data.frame()
  QV$mi_fit_changes <- if (length(all_delta)) do.call(rbind, all_delta) else data.frame()
  QV$mi_constraint_audit <- if (length(all_constraint)) do.call(rbind, all_constraint) else data.frame()
  QV$mi_separate_group_fit <- if (length(all_sep)) do.call(rbind, all_sep) else data.frame()
  QV$mi_localization <- data.frame()
  QV$mi_summary <- do.call(rbind, all_sum)
  QV$mi_syntax <- if (length(all_syntax)) do.call(rbind, all_syntax) else data.frame()
  QV$mi_fits <- fits_store

  cannot_mask <- grepl("CANNOT", QV$mi_summary$Overall_Decision)
  QV$mi_decision <- if (all(cannot_mask)) {
    "CANNOT TEST CATEGORICAL INVARIANCE AS CODED — CATEGORY SUPPORT MISMATCH"
  } else if (any(cannot_mask)) {
    "SUPPORTED FOR SOME GROUPINGS / CATEGORY SUPPORT REVIEW REQUIRED"
  } else if (mixed_categorical && all(grepl("MIXED CATEGORICAL JOINT STRONG INVARIANCE SUPPORTED", QV$mi_summary$Overall_Decision, fixed=TRUE))) {
    "MIXED CATEGORICAL JOINT STRONG INVARIANCE SUPPORTED"
  } else if (mixed_categorical) {
    "MIXED CATEGORICAL INVARIANCE REVIEW / NOT ESTABLISHED"
  } else if (all_binary && all(grepl("BINARY JOINT STRONG INVARIANCE SUPPORTED", QV$mi_summary$Overall_Decision, fixed = TRUE))) {
    "BINARY JOINT STRONG INVARIANCE SUPPORTED; STRICT NOT INDEPENDENTLY TESTED"
  } else if (all_binary) {
    "BINARY INVARIANCE PARTIALLY SUPPORTED / REVIEW"
  } else if (all(grepl("STRICT INVARIANCE SUPPORTED", QV$mi_summary$Overall_Decision, fixed = TRUE))) {
    "SUPPORTED THROUGH STRICT"
  } else if (all(grepl("SCALAR/STRONG INVARIANCE SUPPORTED", QV$mi_summary$Overall_Decision, fixed = TRUE))) {
    "SUPPORTED THROUGH SCALAR/STRONG; STRICT REVIEW/NOT TESTED"
  } else {
    "PARTIALLY SUPPORTED / REVIEW"
  }

  mi_module_status <- if (any(cannot_mask)) "REVIEW" else "AVAILABLE"
  qv_set_module("Measurement invariance", mi_module_status,
                paste0(if (mixed_categorical) "Mixed categorical" else if (all_binary) "Binary/categorical" else "Ordinal", " invariance category audit/evaluation completed for ", length(gvars), " grouping variable(s) using theta/Wu-Estabrook identification; overall: ", QV$mi_decision, "."),
                paste(gvars, collapse = ", "))
  TRUE
}
