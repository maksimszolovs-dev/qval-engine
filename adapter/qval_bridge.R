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


# QVal Desktop engine adapter — Thin Vertical Architecture Spike
# Infrastructure only: no statistical formula or decision rule is reimplemented here.

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(flag) {
  idx <- match(flag, args)
  if (is.na(idx) || idx >= length(args)) return(NA_character_)
  args[idx + 1L]
}

request_path <- arg_value("--request")
result_path <- arg_value("--result")
canonical_root <- arg_value("--canonical-root")
desktop_version <- arg_value("--desktop-version")

if (is.na(request_path) || is.na(result_path) || is.na(canonical_root)) {
  stop("Required arguments: --request <json> --result <json> --canonical-root <path>", call. = FALSE)
}
if (is.na(desktop_version)) desktop_version <- "0.1.0-dev.180"

qval_path_trace <- function() {
  cli_root <- as.character(canonical_root)
  rust_root <- Sys.getenv("QVAL_CANONICAL_ROOT_RUST", unset = "")
  engine_root <- Sys.getenv("QVAL_ENGINE_ROOT_RUST", unset = "")
  adapter_path <- Sys.getenv("QVAL_ADAPTER_PATH_RUST", unset = "")
  cli_module <- file.path(cli_root, "_SYSTEM_DO_NOT_EDIT", "R", "01_utils.R")
  rust_module <- if (nzchar(rust_root)) file.path(rust_root, "_SYSTEM_DO_NOT_EDIT", "R", "01_utils.R") else ""
  r_dir <- file.path(cli_root, "_SYSTEM_DO_NOT_EDIT", "R")
  list_preview <- if (dir.exists(r_dir)) {
    tryCatch(head(sort(list.files(r_dir, all.files = TRUE, no.. = TRUE)), 20L), error = function(e) character())
  } else character()
  list(
    canonical_root_cli = cli_root,
    canonical_root_rust_env = if (nzchar(rust_root)) rust_root else NULL,
    engine_root_rust_env = if (nzchar(engine_root)) engine_root else NULL,
    adapter_path_rust_env = if (nzchar(adapter_path)) adapter_path else NULL,
    cli_equals_rust = if (nzchar(rust_root)) identical(cli_root, rust_root) else NULL,
    canonical_root_cli_exists = dir.exists(cli_root),
    canonical_root_rust_exists = if (nzchar(rust_root)) dir.exists(rust_root) else NULL,
    canonical_module_cli = cli_module,
    canonical_module_cli_exists = file.exists(cli_module),
    canonical_module_rust = if (nzchar(rust_module)) rust_module else NULL,
    canonical_module_rust_exists = if (nzchar(rust_module)) file.exists(rust_module) else NULL,
    canonical_r_dir_cli = r_dir,
    canonical_r_dir_cli_exists = dir.exists(r_dir),
    canonical_r_dir_preview = as.list(list_preview),
    working_directory = getwd(),
    canonical_root_cli_nchar = nchar(cli_root, type = "chars"),
    canonical_root_cli_bytes = paste(sprintf("%02X", as.integer(charToRaw(enc2utf8(cli_root)))), collapse = " ")
  )
}

if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("QVal Desktop adapter dependency 'jsonlite' is unavailable in the private runtime.", call. = FALSE)
}

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

request <- jsonlite::fromJSON(request_path, simplifyVector = FALSE)
request_id <- as.character(request$request_id %||% "unknown")
progress_file <- as.character(request$options$progress_file %||% "")
qv_desktop_progress <- function(stage, message = "") {
  if (!nzchar(progress_file)) return(invisible(FALSE))
  payload <- list(stage = as.character(stage), message = as.character(message), request_id = request_id)
  try(jsonlite::write_json(payload, progress_file, auto_unbox = TRUE, pretty = FALSE), silent = TRUE)
  invisible(TRUE)
}
operation <- as.character(request$operation %||% "unknown")

clean_scalar <- function(x) {
  if (is.null(x) || length(x) == 0L || all(is.na(x))) return(NULL)
  as.character(x[[1L]])
}

# CFA exports must never render unavailable metrics as numerical zero.
# Keep internal columns numeric/NA; map absent figures to the explicit string
# N/A only when constructing user-facing records.
qv_cfa_export_na <- function(df, columns) {
  if(!is.data.frame(df) || !nrow(df)) return(df)
  for(nm in intersect(columns,names(df))) {
    value <- df[[nm]]
    unavailable <- is.na(value) | !is.finite(suppressWarnings(as.numeric(as.character(value))))
    if(any(unavailable)) {
      value <- as.character(value)
      value[unavailable] <- 'N/A'
      df[[nm]] <- value
    }
  }
  df
}

source(file.path(dirname(normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(trailingOnly=FALSE), value=TRUE)[1]))), 'qval_cfa_precision_v292.R'), local=.GlobalEnv)
source(file.path(dirname(normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(trailingOnly=FALSE), value=TRUE)[1]))), 'qval_admissibility_v307.R'), local=.GlobalEnv)
# dev.316: shared test-retest estimands (ANOVA SEM, F-based ICC CI) so Guided,
# Manual and the standalone runner report identical SEM/MDC95.
source(file.path(dirname(normalizePath(sub('^--file=', '', grep('^--file=', commandArgs(trailingOnly=FALSE), value=TRUE)[1]))), 'qval_test_retest_shared_v293.R'), local=.GlobalEnv)

qv292_precision_bundle <- function(fit, fmap, sample, types=NULL) {
  empty <- list(residuals=list(),reliability_ci=list(),ave_cr_ci=list())
  if(is.null(fit) || !is.data.frame(fmap) || !nrow(fmap))return(empty)
  if(!isTRUE(tryCatch(lavaan::lavInspect(fit,'converged'),error=function(e)FALSE)))return(empty)
  tryCatch(list(
    residuals=safe_df_records(qv292_residuals(fit,fmap)),
    reliability_ci=safe_df_records(qv292_reliability_ci(sample,fmap,types)),
    ave_cr_ci=safe_df_records(qv292_model_ave_cr_ci(fit,fmap))
  ),error=function(e){message('QVAL292_PRECISION_UNAVAILABLE: ',conditionMessage(e));empty})
}

# dev.327: corrected item-rest correlation for Guided CFA Table B. Each item is
# correlated (Pearson, pairwise complete) with the mean of the OTHER items of its
# CFA factor in the CFA sample (QV$main_scored rows, i.e. after reverse scoring).
# Primary factor = the factor with the largest |standardized loading| for the item.
# Rest mean uses the Module 2 completion rule (Minimum_Item_Completion, default 0.80).
qval328_item_rest_vec <- function(dat, items, primary) {
  # dev.328: shared by CFA Table B (dev.327) and EFA sample descriptives.
  # items: item names; primary: their primary factor labels (same length).
  out <- rep(NA_real_, length(items))
  if (!is.data.frame(dat) || !nrow(dat) || !length(items)) return(out)
  items <- as.character(items); primary <- as.character(primary)
  # Use the reverse-scored columns (<item>__SCORED) when the sample carries them;
  # QV$main_scored keeps both the raw and the scored versions of every item.
  for (it in unique(items)) {
    sc <- paste0(it, "__SCORED")
    if (sc %in% names(dat)) dat[[it]] <- dat[[sc]]
  }
  min_comp <- suppressWarnings(as.numeric(tryCatch(qv_get_setting("Minimum_Item_Completion", "0.80"), error = function(e) "0.80")))
  if (!is.finite(min_comp) || min_comp <= 0 || min_comp > 1) min_comp <- 0.80
  for (k in seq_along(items)) {
    item <- items[k]
    if (is.na(primary[k]) || !(item %in% names(dat))) next
    rest <- setdiff(items[!is.na(primary) & primary == primary[k]], item)
    rest <- rest[rest %in% names(dat)]
    if (!length(rest)) next
    m <- as.matrix(dat[, rest, drop = FALSE]); storage.mode(m) <- "numeric"
    n_ok <- rowSums(!is.na(m)); need <- max(1L, ceiling(min_comp * length(rest)))
    rs <- rep(NA_real_, nrow(m))
    rs[n_ok >= need] <- rowMeans(m[n_ok >= need, , drop = FALSE], na.rm = TRUE)
    x <- suppressWarnings(as.numeric(dat[[item]]))
    ok <- stats::complete.cases(x, rs)
    if (sum(ok) >= 3L && stats::sd(x[ok]) > 0 && stats::sd(rs[ok]) > 0)
      out[k] <- round(stats::cor(x[ok], rs[ok]), 3)
  }
  out
}

qval333_range_missing <- function(dat, items, scored = FALSE) {
  # dev.333: observed minimum, maximum and number of missing responses per item,
  # taken from the same column the table's mean uses (scored = TRUE: the
  # reverse-scored <item>__SCORED column when the sample carries it).
  items <- as.character(items)
  out <- data.frame(Min = rep(NA_real_, length(items)), Max = NA_real_, Missing_N = NA_integer_)
  if (!is.data.frame(dat) || !nrow(dat)) return(out)
  for (k in seq_along(items)) {
    col <- items[k]
    if (scored && paste0(col, "__SCORED") %in% names(dat)) col <- paste0(col, "__SCORED")
    if (!(col %in% names(dat))) next
    x <- suppressWarnings(as.numeric(dat[[col]]))
    ok <- is.finite(x)
    out$Missing_N[k] <- sum(!ok)
    if (any(ok)) { out$Min[k] <- min(x[ok]); out$Max[k] <- max(x[ok]) }
  }
  out
}

qval333_scored_sample <- function(dat) {
  # dev.333: one rule everywhere. When the researcher marks an item Reverse,
  # every downstream statistic uses the reverse-scored values. The CFA sample
  # keeps raw responses under the item name and scored ones in <item>__SCORED;
  # the canonical descriptive primitive reads the item name, so hand it a copy
  # in which the item columns hold the scored values.
  if (!is.data.frame(dat) || !nrow(dat)) return(dat)
  sc <- grep("__SCORED$", names(dat), value = TRUE)
  for (s in sc) { it <- sub("__SCORED$", "", s); if (it %in% names(dat)) dat[[it]] <- dat[[s]] }
  dat
}

qval333_add_range_cols <- function(desc, dat) {
  # CFA Table B: reverse-scored values, as for its mean, SD and quartiles.
  if (!is.data.frame(desc) || !nrow(desc) || !("Item" %in% names(desc))) return(desc)
  rm <- tryCatch(qval333_range_missing(dat, desc$Item, scored = TRUE), error = function(e) NULL)
  if (!is.data.frame(rm) || nrow(rm) != nrow(desc)) return(desc)
  desc[["Missing (n)"]] <- rm$Missing_N; desc[["Min"]] <- rm$Min; desc[["Max"]] <- rm$Max
  desc
}

qval327_add_item_rest <- function(desc, dat, loadings) {
  if (!is.data.frame(desc) || !nrow(desc) || !("Item" %in% names(desc))) return(desc)
  desc[["Corrected item-rest r"]] <- NA_real_
  if (!is.data.frame(dat) || !nrow(dat) || !is.data.frame(loadings) || !nrow(loadings) ||
      !all(c("Factor", "Item") %in% names(loadings))) return(desc)
  ld <- loadings
  ld$abs_l <- abs(suppressWarnings(as.numeric(ld$Standardized_Loading)))
  ld$abs_l[!is.finite(ld$abs_l)] <- -1
  ld <- ld[order(as.character(ld$Item), -ld$abs_l), , drop = FALSE]
  ld <- ld[!duplicated(as.character(ld$Item)), , drop = FALSE]
  r <- qval328_item_rest_vec(dat, as.character(ld$Item), as.character(ld$Factor))
  desc[["Corrected item-rest r"]] <- r[match(as.character(desc$Item), as.character(ld$Item))]
  desc
}

safe_df_records <- function(x) {
  if (is.null(x) || !is.data.frame(x) || nrow(x) == 0L) return(list())
  jsonlite::fromJSON(jsonlite::toJSON(x, dataframe = "rows", na = "null", null = "null", auto_unbox = TRUE), simplifyVector = FALSE)
}


normalize_record_name <- function(x) {
  x <- trimws(as.character(x))
  x <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", x, perl = TRUE)
  x <- gsub("[^A-Za-z0-9]+", "_", x, perl = TRUE)
  x <- gsub("^_+|_+$", "", x, perl = TRUE)
  tolower(x)
}

safe_normalized_records <- function(x) {
  if (is.null(x) || !is.data.frame(x) || nrow(x) == 0L) return(list())
  y <- x
  names(y) <- vapply(names(y), normalize_record_name, character(1))
  safe_df_records(y)
}

qval_runtime_manifest_info <- function() {
  path <- Sys.getenv("QVAL_RUNTIME_MANIFEST", unset = "")
  if (!nzchar(path) || !file.exists(path)) return(list(path = NULL, runtime_id = NULL))
  manifest <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
  list(
    path = basename(path),
    runtime_id = if (is.null(manifest)) NULL else clean_scalar(manifest$runtime_id)
  )
}

qval_runtime_package_versions <- function() {
  packages <- c("readxl", "openxlsx", "ggplot2", "psych", "GPArotation", "lavaan", "semTools", "ordinal", "officer", "flextable", "jsonlite", "xml2")
  out <- lapply(packages, function(pkg) {
    if (!requireNamespace(pkg, quietly = TRUE)) return(NULL)
    list(package = pkg, version = as.character(utils::packageVersion(pkg)))
  })
  Filter(Negate(is.null), out)
}

base_provenance <- function(input_file = NULL) {
  runtime_info <- qval_runtime_manifest_info()
  list(
    desktop_version = desktop_version,
    engine_api_version = "0.4.0",
    canonical_engine_version = "1.14.1",
    canonical_engine_channel = "stable",
    result_schema_version = "0.4.0",
    r_version = R.version.string,
    runtime_mode = Sys.getenv("QVAL_RUNTIME_MODE", unset = "development_system"),
    runtime_manifest = runtime_info$path,
    runtime_id = runtime_info$runtime_id,
    runtime_package_versions = qval_runtime_package_versions(),
    runtime_library = {
      p <- Sys.getenv("QVAL_R_LIBRARY", unset = "")
      if (nzchar(p)) basename(p) else NULL
    },
    engine_path_trace = qval_path_trace(),
    input_file_name = if (is.null(input_file)) NULL else basename(input_file)
  )
}

write_result <- function(status, payload = list(), issues = list(), input_file = NULL) {
  # dev.332: release bootstrap worker processes before the result is written.
  if (exists("qv332_stop_cluster", mode = "function")) try(qv332_stop_cluster(), silent = TRUE)
  out <- list(
    schema_version = "0.4.0",
    request_id = request_id,
    operation = operation,
    module_id = clean_scalar(request$module_id),
    status = status,
    provenance = base_provenance(input_file),
    issues = issues,
    payload = payload
  )
  jsonlite::write_json(out, result_path, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  invisible(out)
}

issue_records <- function() {
  if (!exists("QV", inherits = TRUE) || is.null(QV$issues) || !is.data.frame(QV$issues) || nrow(QV$issues) == 0L) return(list())
  keep <- c("Severity", "Module", "Check", "Message", "Recommended_Action")
  x <- QV$issues[, keep, drop = FALSE]
  names(x) <- c("severity", "module", "check", "message", "recommended_action")
  x <- qv357_binary_response_pattern_text(x)
  safe_df_records(x)
}

# dev.357: with yes/no items only, the same answer to every item is common (for example, people
# without symptoms answer "no" to every question of a screening checklist). The canonical message
# speaks of straight-lining/long-string; for all-binary questionnaires it is reworded in plain English.
# dev.357: participant quality plus the shared raw answer of participants who gave the same answer to
# every item (Same_Answer), so the student can see WHAT they answered (e.g. all 0 = all "no").
qv357_participant_quality_records <- function() {
  pq <- QV$participant_quality
  if (is.null(pq) || !is.data.frame(pq) || !nrow(pq)) return(list())
  out <- tryCatch({
    ms <- QV$main_scored; nm <- names(QV$scored_item_names)
    nm <- nm[nm %in% names(ms)]
    if (length(nm) && nrow(ms) == nrow(pq)) {
      m <- as.matrix(ms[, nm, drop = FALSE])
      pq$Same_Answer <- apply(m, 1L, function(r) { r <- r[!is.na(r) & nzchar(trimws(as.character(r)))]; u <- unique(trimws(as.character(r))); if (length(u) == 1L) u else NA_character_ })
    }
    pq
  }, error = function(e) pq)
  nn <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", trimws(names(out)), perl = TRUE)
  nn <- gsub("^_+|_+$", "", gsub("[^A-Za-z0-9]+", "_", nn, perl = TRUE), perl = TRUE)
  names(out) <- tolower(nn)
  safe_df_records(out)
}

qv357_binary_response_pattern_text <- function(x) {
  out <- tryCatch({
    it <- QV$items
    if (is.null(it) || !"Response_Type" %in% names(it)) return(x)
    inc <- if ("Include" %in% names(it)) toupper(as.character(it$Include)) == "YES" else rep(TRUE, nrow(it))
    types <- toupper(as.character(it$Response_Type[inc]))
    if (!length(types) || !all(types == "BINARY")) return(x)
    hit <- which(x$check == "Response-pattern diagnostics" & toupper(x$severity) == "REVIEW")
    for (i in hit) {
      n <- suppressWarnings(as.integer(sub("^([0-9]+) participant.*$", "\\1", x$message[i])))
      if (is.na(n)) next
      x$message[i] <- paste0(n, " participant(s) gave the same answer to every item (for example, \"no\" to all). ",
        "With yes/no items this is common: in a screening checklist, people without the problem answer no to every question.")
      x$recommended_action[i] <- "Check who they are before you decide anything. Do not remove them only because of this pattern: it is not proof of careless responding."
    }
    x
  }, error = function(e) x)
  out
}

load_canonical_module <- function(name) {
  path <- file.path(canonical_root, "_SYSTEM_DO_NOT_EDIT", "R", name)
  if (!file.exists(path)) {
    trace <- qval_path_trace()
    stop(
      paste0(
        "Canonical QVal v1.14.1 module is missing: ", name,
        " | canonical_root_cli=", trace$canonical_root_cli,
        " | cli_root_exists=", trace$canonical_root_cli_exists,
        " | module_path=", path,
        " | module_exists=", file.exists(path),
        " | canonical_root_rust_env=", trace$canonical_root_rust_env %||% "<unset>",
        " | rust_module_exists=", trace$canonical_module_rust_exists %||% NA
      ),
      call. = FALSE
    )
  }
  source(path, local = .GlobalEnv)
  # dev.298 desktop-only scientific policy overlay. Keep the checksummed,
  # immutable v1.14.1 canonical program untouched. Override only the two
  # EFA gateway functions after their dependencies have been loaded.
  overlay <- switch(name,
    "12_factorability.R" = "qval_dev298_factorability_override.R",
    "14_efa.R" = "qval_dev298_efa_override.R",
    "18_cfa.R" = "qval_cross_loading_v355.R",
    "18C_esem.R" = "qval_cross_loading_v355.R",
    NULL)
  if (!is.null(overlay)) {
    source(file.path(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly=FALSE), value=TRUE)[1]))), overlay), local = .GlobalEnv)
  }
}

# The Desktop adapter loads individual canonical modules (unlike the full
# questionnaire runner). Load the shared EFA correlation implementation first,
# so factorability and EFA routes have the same implementation as Manual.
# Fail explicitly if this required program component is absent or invalid.
load_canonical_module("00_efa_correlation_shared.R")
load_canonical_module("00_efa_parallel_shared.R")
load_canonical_module("00_cfa_shared.R")
if (!exists("qv_efa_shared_parallel", mode="function", inherits=TRUE)) stop("Shared EFA parallel analysis was not loaded.")
if (!exists("qv_efa_shared_cor", mode = "function", inherits = TRUE)) {
  stop("Required shared EFA correlation function was not loaded.", call. = FALSE)
}

run_engine_info <- function() {
  write_result(
    "SUPPORTED",
    payload = list(
      adapter = "qval_bridge.R",
      supported_operations = c("engine_info", "run_module"),
      supported_modules = c(
        "data_quality", "item_analysis", "factorability", "efa", "cfa",
        "adaptation_original_cfa", "adaptation_redevelopment",
        "final_scoring_reliability", "adaptation_scoring_reliability",
        "construct_validity", "adaptation_construct_validity",
        "criterion_known_groups", "measurement_invariance", "dif", "test_retest_agreement", "responsiveness", "interpretability", "master_report"
      ),
      adapter_dependency = "jsonlite",
      canonical_root_present = dir.exists(canonical_root),
      canonical_engine_version = "1.14.1",
      canonical_engine_channel = "stable",
      runtime_routing = "single_canonical_engine"
    )
  )
}

run_data_quality <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal .xlsx workbook and try again."
      )),
      input_file = input_file
    ))
  }

  # Source only the canonical v1.14.1 logic needed for validated import + Module 1.
  # 00_packages.R is intentionally not executed: Desktop runtime dependencies must
  # be pre-bundled and must never install packages at end-user runtime.
  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R", "08_data_quality.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result("CANNOT_ANALYSE", payload = list(validation_completed = TRUE), issues = issue_records(), input_file = input_file))
  }

  ok <- tryCatch(
    qv_run_data_quality(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Data quality", "Module 1 technical error",
             "Module 1 encountered a technical error.",
             "Input validation remains available. Review the technical diagnostic.",
             conditionMessage(e))
      FALSE
    }
  )

  if (!isTRUE(ok)) {
    return(write_result("CANNOT_ANALYSE", payload = list(validation_completed = TRUE), issues = issue_records(), input_file = input_file))
  }

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()
  status <- if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) "REVIEW_REQUIRED" else "SUPPORTED"

  participant_flags <- list(
    below_minimum_completion = sum(QV$participant_quality$Below_Minimum_Completion, na.rm = TRUE),
    all_answered_identical = sum(QV$participant_quality$All_Answered_Items_Identical, na.rm = TRUE),
    long_string_review = sum(QV$participant_quality$Long_String_Review_Flag, na.rm = TRUE)
  )

  item_flags <- if (is.data.frame(QV$item_quality) && nrow(QV$item_quality)) {
    flagged <- QV$item_quality[
      QV$item_quality$Missing_Percent > 10 |
      QV$item_quality$Floor_Review_gt15 |
      QV$item_quality$Ceiling_Review_gt15 |
      QV$item_quality$Binary_Strong_Review |
      QV$item_quality$Binary_Review,
      c("Item", "Domain", "Response_Type", "Missing_Percent", "Floor_Percent", "Ceiling_Percent", "Binary_Endorsement_Status"),
      drop = FALSE
    ]
    names(flagged) <- c("item", "domain", "response_type", "missing_percent", "floor_percent", "ceiling_percent", "binary_endorsement_status")
    safe_df_records(flagged)
  } else list()

  write_result(
    status,
    payload = list(
      module = "data_quality",
      module_label = "Data preparation & data quality",
      summary = safe_df_records(QV$data_quality_summary),
      participant_flag_counts = participant_flags,
      flagged_items = item_flags,
      module_state = safe_df_records(QV$modules[QV$modules$Module == "Data preparation & data quality", , drop = FALSE])
    ),
    issues = issue_records(),
    input_file = input_file
  )
}

run_item_analysis <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal .xlsx workbook and try again."
      )),
      input_file = input_file
    ))
  }

  # Item Analysis is a downstream module. The adapter executes the preserved
  # validated prerequisites from canonical v1.14.1 in-process before calling Module 2.
  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result("CANNOT_ANALYSE", payload = list(validation_completed = TRUE), issues = issue_records(), input_file = input_file))
  }

  dq_ok <- tryCatch(
    qv_run_data_quality(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Data quality", "Module 1 technical error",
             "Module 1 encountered a technical error.",
             "Item Analysis cannot run until Data Quality prerequisites complete.",
             conditionMessage(e))
      FALSE
    }
  )

  if (!isTRUE(dq_ok)) {
    return(write_result("CANNOT_ANALYSE", payload = list(prerequisite = "data_quality"), issues = issue_records(), input_file = input_file))
  }

  item_ok <- tryCatch(
    qv_run_item_analysis(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Item analysis", "Module 2 technical error",
             "Module 2 encountered a technical error.",
             "Review the local technical diagnostic and input metadata.",
             conditionMessage(e))
      FALSE
    }
  )

  if (!isTRUE(item_ok)) {
    return(write_result("CANNOT_ANALYSE", payload = list(prerequisite = "data_quality"), issues = issue_records(), input_file = input_file))
  }

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()
  status <- if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) "REVIEW_REQUIRED" else "SUPPORTED"

  reviewed <- if (is.data.frame(QV$item_recommendations) && nrow(QV$item_recommendations)) {
    x <- QV$item_recommendations[
      QV$item_recommendations$Recommendation != "NO MAJOR ITEM-ANALYSIS FLAG",
      c(
        "Item", "Domain", "Response_Type", "Provisional_Domain_CITC",
        "Max_Absolute_InterItem_r", "Strongest_Associated_Item",
        "Cross_Domain_Review", "Recommendation", "Reasons"
      ),
      drop = FALSE
    ]
    names(x) <- c(
      "item", "domain", "response_type", "provisional_domain_citc",
      "max_absolute_interitem_r", "strongest_associated_item",
      "cross_domain_review", "recommendation", "reasons"
    )
    safe_df_records(x)
  } else list()

  statistics <- if (is.data.frame(QV$item_statistics) && nrow(QV$item_statistics)) {
    x <- QV$item_statistics[, c(
      "Item", "Domain", "N_Valid", "Missing_Percent", "Mean_Scored", "SD_Scored",
      "Floor_Percent", "Ceiling_Percent", "Provisional_Domain_CITC",
      "Max_Absolute_InterItem_r", "Recommendation"
    ), drop = FALSE]
    names(x) <- c(
      "item", "domain", "n_valid", "missing_percent", "mean_scored", "sd_scored",
      "floor_percent", "ceiling_percent", "provisional_domain_citc",
      "max_absolute_interitem_r", "recommendation"
    )
    safe_df_records(x)
  } else list()

  write_result(
    status,
    payload = list(
      module = "item_analysis",
      module_label = "Item analysis",
      summary = safe_df_records(QV$item_analysis_summary),
      item_statistics = statistics,
      reviewed_items = reviewed,
      correlation_method = clean_scalar(QV$item_cor_method),
      module_state = safe_df_records(QV$modules[QV$modules$Module == "Item analysis", , drop = FALSE])
    ),
    issues = issue_records(),
    input_file = input_file
  )
}

run_factorability <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal .xlsx workbook and try again."
      )),
      input_file = input_file
    ))
  }

  # Factorability is Module 3. The adapter runs canonical v1.14.1
  # prerequisites in-process and then invokes qv_run_factorability().
  # No KMO, Bartlett, MSA, eigenvalue or matrix-conditioning formula
  # is reimplemented in the Desktop adapter.
  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R", "12_factorability.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  dq_ok <- tryCatch(
    qv_run_data_quality(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Data quality", "Module 1 technical error",
             "Module 1 encountered a technical error.",
             "Factorability cannot run until upstream prerequisites complete.",
             conditionMessage(e))
      FALSE
    }
  )

  if (!isTRUE(dq_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(prerequisite = "data_quality"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  item_ok <- tryCatch(
    qv_run_item_analysis(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Item analysis", "Module 2 technical error",
             "Module 2 encountered a technical error.",
             "Factorability cannot run until Item Analysis prerequisites complete.",
             conditionMessage(e))
      FALSE
    }
  )

  if (!isTRUE(item_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(prerequisite = "item_analysis"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  factor_ok <- tryCatch(
    qv_run_factorability(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Factorability", "Module 3 technical error",
             "Module 3 encountered a technical error.",
             "Review the local technical diagnostic and upstream matrix evidence.",
             conditionMessage(e))
      FALSE
    }
  )

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()
  decision <- clean_scalar(QV$factorability_decision)

  status <- if (!isTRUE(factor_ok) || identical(decision, "CANNOT ANALYSE") ||
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else {
    "SUPPORTED"
  }

  # v1.14 factorability tables are additive canonical outputs.
  # Normalize their column names generically instead of maintaining a fragile
  # positional/shape-specific Desktop mapping.
  normalize_column_name <- function(x) {
    x <- trimws(as.character(x))
    x <- gsub("([a-z0-9])([A-Z])", "\\1_\\2", x, perl = TRUE)
    x <- gsub("[^A-Za-z0-9]+", "_", x, perl = TRUE)
    x <- gsub("^_+|_+$", "", x, perl = TRUE)
    tolower(x)
  }

  canonical_records <- function(x) {
    if (is.null(x) || !is.data.frame(x) || !nrow(x)) return(list())
    y <- x
    names(y) <- vapply(names(y), normalize_column_name, character(1))
    safe_df_records(y)
  }

  msa <- canonical_records(QV$factorability_msa)
  bartlett <- canonical_records(QV$factorability_bartlett)
  diagnostics <- canonical_records(QV$factorability_matrix_diagnostics)
  eigenvalues <- canonical_records(QV$factorability_eigenvalues)
  high_pairs <- canonical_records(QV$factorability_high_pairs)


  write_result(
    status,
    payload = list(
      module = "factorability",
      module_label = "Factorability",
      factorability_decision = decision,
      summary = safe_df_records(QV$factorability_summary),
      msa = msa,
      bartlett = bartlett,
      matrix_diagnostics = diagnostics,
      eigenvalues = eigenvalues,
      high_correlations = high_pairs,
      participant_quality = qv357_participant_quality_records(),
      item_quality = canonical_records(QV$item_quality),
      response_distributions = canonical_records(QV$response_distributions),
      data_quality_summary = canonical_records(QV$data_quality_summary),
      module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Factorability", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}

run_efa <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal .xlsx workbook and try again."
      )),
      input_file = input_file
    ))
  }

  # EFA is Module 4. The Desktop adapter only orchestrates the preserved
  # QVal v1.14.1 chain. No factor-retention, loading, communality,
  # cross-loading, rotation, or recommendation rule is reimplemented here.
  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R", "12_factorability.R", "14_efa.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  dq_ok <- tryCatch(
    qv_run_data_quality(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Data quality", "Module 1 technical error",
             "Module 1 encountered a technical error.",
             "EFA cannot run until upstream prerequisites complete.",
             conditionMessage(e))
      FALSE
    }
  )
  if (!isTRUE(dq_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(prerequisite = "data_quality"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  item_ok <- tryCatch(
    qv_run_item_analysis(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Item analysis", "Module 2 technical error",
             "Module 2 encountered a technical error.",
             "EFA cannot run until Item Analysis completes.",
             conditionMessage(e))
      FALSE
    }
  )
  if (!isTRUE(item_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(prerequisite = "item_analysis"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  factor_ok <- tryCatch(
    qv_run_factorability(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "Factorability", "Module 3 technical error",
             "Module 3 encountered a technical error.",
             "EFA cannot run until Factorability completes.",
             conditionMessage(e))
      FALSE
    }
  )
  if (!isTRUE(factor_ok) ||
      (!is.null(QV$factorability_decision) &&
       identical(as.character(QV$factorability_decision[1]), "CANNOT ANALYSE"))) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(prerequisite = "factorability"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  efa_ok <- tryCatch(
    qv_run_efa(),
    error = function(e) {
      qv_log("CANNOT ANALYSE", "EFA", "Module 4 technical error",
             "Module 4 encountered a technical error.",
             "Review the local technical diagnostic and upstream factorability evidence.",
             conditionMessage(e))
      FALSE
    }
  )

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()

  status <- if (!isTRUE(efa_ok) ||
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else {
    "SUPPORTED"
  }

  primary_loadings <- if (is.data.frame(QV$efa_primary_loadings) &&
                          nrow(QV$efa_primary_loadings)) {
    safe_df_records(QV$efa_primary_loadings)
  } else list()

  item_diagnostics <- if (is.data.frame(QV$efa_item_diagnostics) &&
                          nrow(QV$efa_item_diagnostics)) {
    safe_df_records(QV$efa_item_diagnostics)
  } else list()

  recommendations <- if (is.data.frame(QV$efa_recommendations) &&
                         nrow(QV$efa_recommendations)) {
    safe_df_records(QV$efa_recommendations)
  } else list()

  # Canonical Module 2 item statistics are calculated in the protected
  # development/EFA sample. Desktop exposes a publication-oriented subset here;
  # no descriptive statistic is recalculated in TypeScript.
  efa_sample_descriptives <- list()
  if (is.data.frame(QV$item_statistics) && nrow(QV$item_statistics)) {
    needed_desc <- c(
      "Item", "N_Valid", "Missing_Percent", "Mean_Scored", "SD_Scored",
      "Median_Scored", "Q1", "Q3", "Floor_Percent", "Ceiling_Percent"
    )
    if (all(needed_desc %in% names(QV$item_statistics))) {
      desc_i <- QV$item_statistics[, needed_desc, drop = FALSE]
      names(desc_i) <- c(
        "Item", "Valid_N", "Missing_Percent", "Mean", "SD",
        "Median", "Q1", "Q3", "Floor_Percent", "Ceiling_Percent"
      )
      rm_i <- tryCatch(qval333_range_missing(QV$item_analysis_sample, desc_i$Item, scored = TRUE), error = function(e) NULL)
      if (is.data.frame(rm_i) && nrow(rm_i) == nrow(desc_i)) { desc_i$Missing_N <- rm_i$Missing_N; desc_i$Min <- rm_i$Min; desc_i$Max <- rm_i$Max }
      efa_sample_descriptives <- safe_normalized_records(desc_i)
    }
  }


  # The canonical EFA engine already estimates the PA solution and its neighboring
  # candidate solutions. Desktop exposes those existing canonical results so that
  # the focused review always matches the researcher's selected factor count.
  # No loading/communality/cross-loading rule is recomputed in TypeScript.
  candidate_details <- list()
  if (is.list(QV$efa_solutions) && length(QV$efa_solutions)) {
    for (nm in names(QV$efa_solutions)) {
      sol_i <- QV$efa_solutions[[nm]]
      L_i <- sol_i$loadings
      if (is.null(L_i) || !is.matrix(L_i) || !nrow(L_i)) next

      detail_i <- data.frame(Item = rownames(L_i), stringsAsFactors = FALSE)
      for (j in seq_len(ncol(L_i))) {
        detail_i[[paste0("F", j)]] <- round(L_i[, j], 3)
      }
      detail_i$Communality_h2 <- round(as.numeric(sol_i$h2), 3)
      detail_i$Uniqueness_u2 <- round(as.numeric(sol_i$u2), 3)
      detail_i$Primary_Factor <- paste0("F", as.integer(sol_i$primary_factor))
      detail_i$Primary_Absolute_Loading <- round(as.numeric(sol_i$primary), 3)
      detail_i$Second_Factor <- if (ncol(L_i) >= 2L) {
        paste0("F", as.integer(sol_i$second_factor))
      } else {
        NA_character_
      }
      detail_i$Second_Absolute_Loading <- if (ncol(L_i) >= 2L) {
        round(as.numeric(sol_i$second), 3)
      } else {
        NA_real_
      }
      detail_i$Loading_Gap <- round(as.numeric(sol_i$primary) - as.numeric(sol_i$second), 3)
      detail_i$Weak_Loading_lt_40 <- as.logical(sol_i$weak)
      detail_i$Cross_Loading_ge_30 <- as.logical(sol_i$cross)
      detail_i$Low_Communality_lt_30 <- as.logical(sol_i$low_h2)
      # dev.328: corrected item-rest r within the item's primary factor of THIS candidate
      # solution, in the development/EFA sample (QV$item_analysis_sample, reverse-scored).
      detail_i$Item_Rest_r <- tryCatch(qval328_item_rest_vec(QV$item_analysis_sample, detail_i$Item, detail_i$Primary_Factor),
                                       error = function(e) rep(NA_real_, nrow(detail_i)))

      phi_i <- sol_i$Phi
      phi_rows <- list()
      kk_i <- 0L
      nf_i <- ncol(L_i)
      if (!is.null(phi_i) && nf_i > 1L) {
        for (a in seq_len(nf_i - 1L)) {
          for (b in (a + 1L):nf_i) {
            kk_i <- kk_i + 1L
            phi_rows[[kk_i]] <- data.frame(
              Factor_1 = paste0("F", a),
              Factor_2 = paste0("F", b),
              Correlation = round(as.numeric(phi_i[a, b]), 3),
              stringsAsFactors = FALSE
            )
          }
        }
      }
      phi_df <- if (length(phi_rows)) do.call(rbind, phi_rows) else data.frame(
        Factor_1 = character(), Factor_2 = character(), Correlation = numeric(),
        stringsAsFactors = FALSE
      )

      candidate_details[[length(candidate_details) + 1L]] <- list(
        factors = as.integer(nm),
        loadings = safe_normalized_records(detail_i),
        factor_correlations = safe_normalized_records(phi_df),
        variance_explained = if (is.data.frame(sol_i$variance)) safe_normalized_records(sol_i$variance) else list(),
        salient_item_counts = as.list(as.integer(sol_i$salient_counts))
      )
    }
  }

  # dev.170 — always write an EFA-stage machine-readable diagnostic sidecar.
  # This is independent of the later CFA lifecycle, so EFA-only and CFA-pending
  # workflows remain observable even when run_cfa_core() is never invoked.
  efa_n_diag <- if (!is.null(QV$item_analysis_sample) && is.data.frame(QV$item_analysis_sample)) nrow(QV$item_analysis_sample) else {
    z <- suppressWarnings(as.integer(QV$auto_split_efa_n)); if (length(z) && is.finite(z[1])) z[1] else 0L
  }
  cfa_reserved_n_diag <- {
    z <- suppressWarnings(as.integer(QV$auto_split_cfa_n)); if (length(z) && is.finite(z[1])) z[1] else 0L
  }
  cfa_stage_status_diag <- if (cfa_reserved_n_diag <= 0L) "NOT_AVAILABLE_EFA_ONLY" else "NOT_YET_RUN"
  efa_diag <- list(
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    desktop_version = desktop_version,
    canonical_engine_version = "1.14.1",
    input_file = normalizePath(input_file, winslash = "/", mustWork = FALSE),
    status = status,
    module = "efa",
    efa_ok = isTRUE(efa_ok),
    efa_decision = clean_scalar(QV$efa_decision),
    factorability_decision = clean_scalar(QV$factorability_decision),
    parallel_suggested_factors = clean_scalar(QV$efa_parallel_n),
    primary_factor_count = clean_scalar(QV$efa_primary_n),
    sample = list(
      efa_n = efa_n_diag,
      cfa_reserved_n = cfa_reserved_n_diag,
      cfa_status = cfa_stage_status_diag,
      sample_plan = clean_scalar(QV$efa_cfa_sample_plan),
      efa_label = clean_scalar(QV$item_analysis_sample_label)
    ),
    tables = list(
      primary_loadings_rows_n = if (is.data.frame(QV$efa_primary_loadings)) nrow(QV$efa_primary_loadings) else 0L,
      item_diagnostics_rows_n = if (is.data.frame(QV$efa_item_diagnostics)) nrow(QV$efa_item_diagnostics) else 0L,
      candidate_solutions_rows_n = if (is.data.frame(QV$efa_candidate_summary)) nrow(QV$efa_candidate_summary) else 0L
    ),
    issues = issue_records()
  )
  efa_diag_path <- NULL
  # dev.264: audit remains in the result/history; no automatic sidecar file.
  efa_diag_path <- NULL

  write_result(
    status,
    payload = list(
      module = "efa",
      diagnostic_report_path = efa_diag_path,
      diagnostic_audit = efa_diag,
      module_label = "Exploratory factor analysis",
      efa_decision = clean_scalar(QV$efa_decision),
      parallel_suggested_factors = clean_scalar(QV$efa_parallel_n),
      primary_factor_count = clean_scalar(QV$efa_primary_n),
      matrix_note = clean_scalar(QV$efa_matrix_note),
      summary = safe_df_records(QV$efa_summary),
      parallel_analysis = safe_df_records(QV$efa_parallel),
      parallel_analysis_basis = clean_scalar(QV$efa_parallel_basis),
      parallel_analysis_iterations = clean_scalar(QV$efa_parallel_iterations),
      parallel_analysis_seed = clean_scalar(QV$efa_parallel_seed),
      candidate_solutions = safe_df_records(QV$efa_candidate_summary),
      candidate_details = candidate_details,
      efa_sample_descriptives = efa_sample_descriptives,
      primary_loadings = primary_loadings,
      factor_correlations = safe_df_records(QV$efa_primary_factor_correlations),
      factor_domain_map = safe_df_records(QV$efa_factor_domain_map),
      item_diagnostics = item_diagnostics,
      recommendations = recommendations,
      module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Exploratory factor analysis", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}


qv_desktop_esem_diagnostic <- function(workflow, ok=FALSE, error=NULL, implementation="CANONICAL_QV_RUN_ESEM", sample_dat=NULL, items=NULL, factor_map=NULL, fit_summary=NULL, loadings=NULL, signals=NULL) {
  if (is.null(items)) {
    if (!is.null(QV$revised_posthoc_map) && is.data.frame(QV$revised_posthoc_map) && nrow(QV$revised_posthoc_map)) items <- as.character(QV$revised_posthoc_map$Item)
    else if (!is.null(QV$cfa_retained_items)) items <- as.character(QV$cfa_retained_items)
    else items <- character()
  }
  items <- unique(as.character(items))
  if (is.null(sample_dat)) {
    sample_dat <- if (identical(workflow,"REVISED_POST_HOC") && !is.null(QV$main_scored)) QV$main_scored else QV$cfa_sample
  }
  if (is.null(factor_map)) {
    if (!is.null(QV$revised_posthoc_map) && is.data.frame(QV$revised_posthoc_map) && nrow(QV$revised_posthoc_map)) {
      factor_map <- data.frame(Item=as.character(QV$revised_posthoc_map$Item),Factor=as.character(QV$revised_posthoc_map$Revised_Factor),stringsAsFactors=FALSE)
    } else if (!is.null(QV$cfa_loadings) && is.data.frame(QV$cfa_loadings) && nrow(QV$cfa_loadings)) {
      factor_map <- unique(data.frame(Item=as.character(QV$cfa_loadings$Item),Factor=as.character(QV$cfa_loadings$Factor),stringsAsFactors=FALSE))
    } else factor_map <- data.frame(Item=character(),Factor=character())
  }
  scored <- paste0(items,"__SCORED")
  target_info <- QV$esem_target_info
  target_matrix <- QV$esem_target_matrix
  target_mask <- QV$esem_target_mask
  if (is.null(fit_summary)) fit_summary <- QV$esem_fit_summary
  if (is.null(loadings)) loadings <- QV$esem_loadings
  if (is.null(signals)) signals <- QV$esem_crossloading_signals
  fit_row <- if (is.data.frame(fit_summary) && nrow(fit_summary)) fit_summary[1,,drop=FALSE] else data.frame()
  missing_scored <- if(is.data.frame(sample_dat)) scored[!scored %in% names(sample_dat)] else scored
  fit_converged <- if(is.data.frame(fit_row) && nrow(fit_row) && "Converged" %in% names(fit_row)) isTRUE(fit_row$Converged[1]) else NA
  # dev.281: clean_scalar() intentionally returns NULL for absent values.
  # grepl(NULL) is logical(0); that cannot be used in an if/else chain.
  error_text <- clean_scalar(error)
  if(is.null(error_text) || !length(error_text) || is.na(error_text[1L])) error_text <- ""
  decision_text <- clean_scalar(QV$esem_decision)
  if(is.null(decision_text) || !length(decision_text) || is.na(decision_text[1L])) decision_text <- ""
  failure_stage <- if(isTRUE(ok)) NULL else if(grepl("NOT SUPPORTED", error_text, fixed=TRUE)) "not_supported" else if(!is.null(QV$esem_eligible) && !isTRUE(QV$esem_eligible)) "eligibility" else if(length(missing_scored)) "sample_preparation" else if(nzchar(error_text)) "estimation_exception" else if(is.data.frame(fit_row) && nrow(fit_row) && identical(fit_converged,FALSE)) "convergence" else if(grepl("inadmissible", decision_text, ignore.case=TRUE)) "admissibility" else if(!is.data.frame(fit_row) || !nrow(fit_row)) "estimation_or_fit_extraction" else "post_fit_extraction"
  list(
    generated_at=format(Sys.time(),"%Y-%m-%dT%H:%M:%S%z"),
    desktop_version=desktop_version,
    canonical_engine_version="1.14.1",
    workflow=workflow,
    implementation=implementation,
    ok=isTRUE(ok),
    failure_stage=failure_stage,
    decision=clean_scalar(QV$esem_decision),
    eligibility=list(
      eligible=if(!is.null(QV$esem_eligible)) isTRUE(QV$esem_eligible) else NA,
      status=clean_scalar(QV$esem_eligibility_status),
      reason=clean_scalar(QV$esem_eligibility_reason)
    ),
    error=if(is.null(error)) NULL else as.character(error),
    response_mode=if(length(items)) clean_scalar(qv_response_mode(items)) else NULL,
    estimator=if(length(items)) if(identical(qv_response_mode(items),"CONTINUOUS")) "MLR" else "WLSMV" else NULL,
    sample=list(
      n=if(is.data.frame(sample_dat)) nrow(sample_dat) else 0L,
      columns_n=if(is.data.frame(sample_dat)) ncol(sample_dat) else 0L,
      requested_items_n=length(items),
      scored_columns_required=unname(scored),
      scored_columns_missing=unname(missing_scored)
    ),
    factor_map=list(
      factors_n=if(is.data.frame(factor_map) && nrow(factor_map)) length(unique(as.character(factor_map$Factor))) else 0L,
      rows_n=if(is.data.frame(factor_map)) nrow(factor_map) else 0L,
      assignments=if(is.data.frame(factor_map) && nrow(factor_map)) safe_df_records(factor_map) else list()
    ),
    target=list(
      available=!is.null(target_matrix),
      dimensions=if(!is.null(target_matrix)) unname(dim(target_matrix)) else integer(),
      mask_dimensions=if(!is.null(target_mask)) unname(dim(target_mask)) else integer(),
      missing_primary_assignments=if(!is.null(target_info) && !is.null(target_info$primary_number)) sum(!is.finite(target_info$primary_number)) else NA_integer_
    ),
    model_syntax=if(!is.null(QV$esem_model_syntax)) as.character(QV$esem_model_syntax) else NULL,
    rotation="partially specified target rotation (PST)",
    rstarts=50L,
    revised_cfa_constraints=list(
      residual_covariances_rows_n=if(!is.null(QV$cfa_applied_residual_covariances) && is.data.frame(QV$cfa_applied_residual_covariances)) nrow(QV$cfa_applied_residual_covariances) else 0L,
      targeted_crossloadings_rows_n=if(!is.null(QV$cfa_applied_targeted_cross_loadings) && is.data.frame(QV$cfa_applied_targeted_cross_loadings)) nrow(QV$cfa_applied_targeted_cross_loadings) else 0L
    ),
    constraint_interaction_caution={
      rc_n <- if(!is.null(QV$cfa_applied_residual_covariances) && is.data.frame(QV$cfa_applied_residual_covariances)) nrow(QV$cfa_applied_residual_covariances) else 0L
      ww <- if(!is.null(QV$esem_estimation_warnings)) as.character(QV$esem_estimation_warnings) else character()
      flagged <- !isTRUE(ok) && rc_n > 0L && any(grepl("not identified|positive definite|solution has NOT been found|optimizer",ww,ignore.case=TRUE))
      list(
        flagged=flagged,
        residual_covariances_included=rc_n,
        interpretation=if(flagged) "The target-rotated ESEM retained researcher-specified residual covariances from the Revised CFA. Because ESEM also estimates secondary loadings, the combination may create local parameter redundancy or near-identification in this dataset. This is a diagnostic caution, not proof that either the residual covariance or ESEM specification is incorrect." else NULL
      )
    },
    estimation_warnings=if(!is.null(QV$esem_estimation_warnings)) as.list(as.character(QV$esem_estimation_warnings)) else list(),
    fit=list(
      available=is.data.frame(fit_row) && nrow(fit_row)>0L,
      converged=fit_converged,
      summary=if(is.data.frame(fit_row) && nrow(fit_row)) safe_df_records(fit_row) else list()
    ),
    extraction=list(
      loadings_rows_n=if(is.data.frame(loadings)) nrow(loadings) else 0L,
      crossloading_signal_rows_n=if(is.data.frame(signals)) nrow(signals) else 0L,
      factor_correlation_rows_n=if(!is.null(QV$esem_factor_correlations) && is.data.frame(QV$esem_factor_correlations)) nrow(QV$esem_factor_correlations) else 0L
    )
  )
}

qv_desktop_write_esem_diagnostic <- function(input_file, diagnostic, suffix) {
  # dev.264: do not create unsolicited diagnostic files. Audit data remains in memory.
  NULL
}

run_cfa_core <- function(input_file) {
  qv_desktop_progress("prepare", "Preparing the independent CFA specification and prerequisites.")
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal .xlsx workbook and try again."
      )),
      input_file = input_file
    ))
  }

  # Step 1.7A intentionally exposes the NEW-workflow CFA core first.
  # ADAPTATION-specific original/revised-model gates will be added only after
  # this confirmatory core has its own successful Windows runtime evidence.
  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R", "12_factorability.R",
    "14_efa.R", "16_item_reduction_refined_efa.R",
    "18B_adaptation_redevelopment.R", "18C_esem.R", "18D_revised_posthoc.R", "18E_residual_structure_audit.R",
    "18_cfa.R", "20_final_scoring_reliability.R", "37_master_report_output.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  # Do not silently route ADAPTATION through the NEW-workflow CFA core.
  if (isTRUE(qv_is_adaptation())) {
    qv_log(
      "CANNOT ANALYSE", "CFA", "Step 1.7A workflow scope",
      "The current Desktop CFA core spike is restricted to the NEW workflow.",
      "Use the later ADAPTATION core substep after the original-model diagnostic and redevelopment gates are exposed explicitly."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "cfa",
        module_label = "Confirmatory factor analysis",
        workflow_scope = "NEW only in Step 1.7A"
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  dq_ok <- tryCatch(qv_run_data_quality(), error = function(e) {
    qv_log("CANNOT ANALYSE", "Data quality", "Module 1 technical error",
           "Module 1 encountered a technical error.",
           "CFA cannot run until upstream prerequisites complete.",
           conditionMessage(e))
    FALSE
  })
  if (!isTRUE(dq_ok)) {
    return(write_result("CANNOT_ANALYSE",
                        payload = list(prerequisite = "data_quality"),
                        issues = issue_records(),
                        input_file = input_file))
  }

  item_ok <- tryCatch(qv_run_item_analysis(), error = function(e) {
    qv_log("CANNOT ANALYSE", "Item analysis", "Module 2 technical error",
           "Module 2 encountered a technical error.",
           "CFA cannot run until Item Analysis completes.",
           conditionMessage(e))
    FALSE
  })
  if (!isTRUE(item_ok)) {
    return(write_result("CANNOT_ANALYSE",
                        payload = list(prerequisite = "item_analysis"),
                        issues = issue_records(),
                        input_file = input_file))
  }

  factor_ok <- tryCatch(qv_run_factorability(), error = function(e) {
    qv_log("CANNOT ANALYSE", "Factorability", "Module 3 technical error",
           "Module 3 encountered a technical error.",
           "CFA cannot run until Factorability completes.",
           conditionMessage(e))
    FALSE
  })
  if (!isTRUE(factor_ok)) {
    return(write_result("CANNOT_ANALYSE",
                        payload = list(prerequisite = "factorability"),
                        issues = issue_records(),
                        input_file = input_file))
  }

  efa_ok <- tryCatch(qv_run_efa(), error = function(e) {
    qv_log("CANNOT ANALYSE", "EFA", "Module 4 technical error",
           "Module 4 encountered a technical error.",
           "CFA cannot run until EFA completes.",
           conditionMessage(e))
    FALSE
  })
  if (!isTRUE(efa_ok)) {
    return(write_result("CANNOT_ANALYSE",
                        payload = list(prerequisite = "efa"),
                        issues = issue_records(),
                        input_file = input_file))
  }

  reduction_ok <- tryCatch(qv_run_item_reduction_refined_efa(), error = function(e) {
    qv_log("CANNOT ANALYSE", "Item reduction", "Module 5 technical error",
           "Module 5 encountered a technical error.",
           "CFA requires the preserved refined-EFA sensitivity workflow before independent confirmation.",
           conditionMessage(e))
    FALSE
  })
  if (!isTRUE(reduction_ok)) {
    return(write_result("CANNOT_ANALYSE",
                        payload = list(prerequisite = "item_reduction_refined_efa"),
                        issues = issue_records(),
                        input_file = input_file))
  }

  # Desktop compatibility shim for the canonical local residual-covariance review.
  # dev.149 Windows evidence showed that Module 6 reached fit/loadings/MI extraction
  # but failed before QV$cfa_residual_covariance_diagnostics was assigned.  Keep the
  # statistical rule identical to canonical v1.14.1 (MI >= 10 and |std EPC| >= .10
  # or |standardised residual r| >= .10), while making column access length-safe.
  # This remains engine-side; React receives only completed evidence records.
  qv_cfa_local_residual_review <- function(mi, residual_long, item_domain) {
    empty <- list(all = data.frame(), review = data.frame())
    if (is.null(mi) || !is.data.frame(mi) || !nrow(mi) || !("op" %in% names(mi))) return(empty)
    z <- mi[as.character(mi$op) == "~~", , drop = FALSE]
    if (!nrow(z) || !("lhs" %in% names(z)) || !("rhs" %in% names(z))) return(empty)

    pair_key <- function(a, b) {
      a <- as.character(a); b <- as.character(b)
      lo <- ifelse(a <= b, a, b); hi <- ifelse(a <= b, b, a)
      paste(lo, hi, sep = "||")
    }
    z$Pair_ID <- pair_key(z$lhs, z$rhs)

    resid <- rep(NA_real_, nrow(z))
    rr <- residual_long
    if (!is.null(rr) && is.data.frame(rr) && nrow(rr) &&
        all(c("Item_1", "Item_2", "Residual_Correlation") %in% names(rr))) {
      rr_key <- pair_key(rr$Item_1, rr$Item_2)
      j <- match(z$Pair_ID, rr_key)
      ok <- !is.na(j)
      if (any(ok)) resid[ok] <- suppressWarnings(as.numeric(rr$Residual_Correlation[j[ok]]))
    }

    mi_val <- if ("mi" %in% names(z)) suppressWarnings(as.numeric(z$mi)) else rep(NA_real_, nrow(z))
    std_epc <- if ("sepc.all" %in% names(z)) suppressWarnings(as.numeric(z$sepc.all)) else rep(NA_real_, nrow(z))
    if (length(mi_val) != nrow(z)) mi_val <- rep(NA_real_, nrow(z))
    if (length(std_epc) != nrow(z)) std_epc <- rep(NA_real_, nrow(z))

    dom <- if (is.null(item_domain)) character() else as.character(item_domain)
    names(dom) <- if (is.null(item_domain)) NULL else names(item_domain)
    d1 <- unname(dom[as.character(z$lhs)])
    d2 <- unname(dom[as.character(z$rhs)])
    if (length(d1) != nrow(z)) d1 <- rep(NA_character_, nrow(z))
    if (length(d2) != nrow(z)) d2 <- rep(NA_character_, nrow(z))
    same <- !is.na(d1) & !is.na(d2) & d1 == d2

    review <- is.finite(mi_val) & mi_val >= 10 &
      ((is.finite(std_epc) & abs(std_epc) >= .10) |
       (is.finite(resid) & abs(resid) >= .10))

    out <- data.frame(
      Item_1 = as.character(z$lhs), Item_2 = as.character(z$rhs),
      MI = round(mi_val, 3), Standardized_EPC = round(std_epc, 3),
      Standardized_Residual_r = round(resid, 3),
      Same_Factor = ifelse(same, "YES", "NO"),
      Status = ifelse(review, "REVIEW — consider residual covariance", "TECHNICAL DIAGNOSTIC ONLY"),
      stringsAsFactors = FALSE
    )
    ord_mi <- ifelse(is.finite(out$MI), out$MI, -Inf)
    out <- out[order(ifelse(review, 0, 1), -ord_mi), , drop = FALSE]
    rownames(out) <- NULL
    list(all = out, review = out[out$Status == "REVIEW — consider residual covariance", , drop = FALSE])
  }

  qv_desktop_progress("estimate", "Estimating the independent CFA model.")
  cfa_technical_error <- NULL
  # Desktop NEW handoff: EFA-stage researcher decisions define the candidate
  # that is tested for the first time in the untouched CFA sample. They are not
  # post-hoc modifications. The canonical CFA estimator and fit rules remain unchanged.
  candidate_sheet <- tryCatch(openxlsx::read.xlsx(input_file, sheet="01C_NEW_CFA_CANDIDATE", startRow=5, check.names=FALSE), error=function(e) NULL)
  if (!is.null(candidate_sheet) && is.data.frame(candidate_sheet) && nrow(candidate_sheet)) {
    need <- c("Item","Include","CFA_Factor")
    miss <- setdiff(need,names(candidate_sheet))
    if (length(miss)) {
      qv_log("CANNOT ANALYSE","CFA","Researcher-defined CFA candidate",paste0("01C_NEW_CFA_CANDIDATE is missing: ",paste(miss,collapse=", "),"."),"Rebuild the NEW EFA-to-CFA handoff.")
      return(write_result("CANNOT_ANALYSE",payload=list(prerequisite="cfa_candidate"),issues=issue_records(),input_file=input_file))
    }
    candidate_sheet$Item <- as.character(candidate_sheet$Item)
    candidate_sheet$Include <- toupper(trimws(as.character(candidate_sheet$Include)))
    candidate_sheet$CFA_Factor <- trimws(as.character(candidate_sheet$CFA_Factor))
    if (anyDuplicated(candidate_sheet$Item) || any(!candidate_sheet$Include %in% c("YES","NO"))) {
      qv_log("CANNOT ANALYSE","CFA","Researcher-defined CFA candidate","The CFA candidate contains duplicate items or invalid Include values.","Rebuild the NEW EFA-to-CFA handoff.")
      return(write_result("CANNOT_ANALYSE",payload=list(prerequisite="cfa_candidate"),issues=issue_records(),input_file=input_file))
    }
    retained <- candidate_sheet[candidate_sheet$Include=="YES",,drop=FALSE]
    valid_items <- as.character(QV$items$Item)
    if (!nrow(retained) || any(!retained$Item %in% valid_items) || any(!nzchar(retained$CFA_Factor))) {
      qv_log("CANNOT ANALYSE","CFA","Researcher-defined CFA candidate","The retained CFA candidate contains unavailable items or missing factor assignments.","Return to Focused EFA review and confirm the structure again.")
      return(write_result("CANNOT_ANALYSE",payload=list(prerequisite="cfa_candidate"),issues=issue_records(),input_file=input_file))
    }
    QV$efa_primary_n <- length(unique(retained$CFA_Factor))
    QV$efa_primary_loadings <- data.frame(Item=retained$Item,Primary_Factor=retained$CFA_Factor,stringsAsFactors=FALSE)
    QV$desktop_new_cfa_candidate <- candidate_sheet
    QV$desktop_new_cfa_candidate_source <- if(any(candidate_sheet$Include=="NO")) "RESEARCHER_DEFINED_EFA_STAGE" else "RESEARCHER_SELECTED_EFA_SOLUTION"
    qv_log("PASS","CFA","Researcher-defined CFA candidate",paste0("Independent CFA will test ",nrow(retained)," retained item(s) across ",QV$efa_primary_n," factor(s) on the untouched confirmation sample."),"Interpret this as independent confirmation because all candidate decisions were finalized before the CFA sample was analyzed.")
  }

  cfa_ok <- tryCatch(qv_run_cfa(), error = function(e) {
    cfa_technical_error <<- conditionMessage(e)
    qv_log("CANNOT ANALYSE", "CFA", "Module 6 technical error",
           "Module 6 encountered a technical error.",
           "Review the local technical diagnostic and the independent-confirmation safeguards.",
           conditionMessage(e))
    message("QVAL_CFA_TECHNICAL_ERROR: ", conditionMessage(e))
    FALSE
  })

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()
  # 1.0.1: the decision field agrees with the admissibility check shown on screen.
  if (qv368_inadmissible(QV$cfa_fit)) {
    QV$cfa_decision <- QV368_INADMISSIBLE_DECISION
    if (is.data.frame(QV$cfa_summary) && "Metric" %in% names(QV$cfa_summary)) QV$cfa_summary$Value[QV$cfa_summary$Metric == "Primary model assessment"] <- QV368_INADMISSIBLE_DECISION
  }
  cfa_decision <- clean_scalar(QV$cfa_decision)

  status <- if (!isTRUE(cfa_ok) ||
                identical(cfa_decision, "CANNOT ANALYSE") ||
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else {
    "SUPPORTED"
  }
  if (identical(status, "SUPPORTED") && identical(cfa_decision, QV368_INADMISSIBLE_DECISION)) status <- "REVIEW_REQUIRED"

  qv_desktop_progress("global_item", "Preparing global fit, loadings and item-level evidence.")

  # Desktop presentation contract: attach factor labels to residual-covariance
  # diagnostics from the already fitted canonical CFA model. This is metadata
  # enrichment only; no statistic is recomputed in the Desktop/React layer.
  enrich_residual_factors <- function(x) {
    if (is.null(x) || !is.data.frame(x) || !nrow(x)) return(x)
    ld <- QV$cfa_loadings
    if (is.null(ld) || !is.data.frame(ld) || !nrow(ld) ||
        !("Item" %in% names(ld)) || !("Factor" %in% names(ld))) return(x)
    factor_map <- setNames(as.character(ld$Factor), as.character(ld$Item))
    x$Factor_1 <- unname(factor_map[as.character(x$Item_1)])
    x$Factor_2 <- unname(factor_map[as.character(x$Item_2)])
    x
  }
  cfa_residual_covariance_diagnostics_desktop <- enrich_residual_factors(QV$cfa_residual_covariance_diagnostics)
  cfa_residual_covariance_review_desktop <- enrich_residual_factors(QV$cfa_residual_covariance_review)

  # Desktop CFA workspace: expose confirmation-sample descriptives already
  # produced by the canonical engine reporting layer. No statistics are
  # recomputed in React.
  cfa_sample_descriptives <- list()
  # Call the canonical sample-descriptive primitive directly.  The wrapper used
  # by the master report can legitimately depend on downstream final-item state;
  # the Desktop core needs the independent CFA sample immediately after Module 6.
  # This remains engine-side canonical computation -- React only renders records.
  cfa_desc_items <- if (!is.null(QV$cfa_retained_items) && length(QV$cfa_retained_items)) {
    as.character(QV$cfa_retained_items)
  } else if (!is.null(QV$cfa_loadings) && is.data.frame(QV$cfa_loadings) && nrow(QV$cfa_loadings) && "Item" %in% names(QV$cfa_loadings)) {
    unique(as.character(QV$cfa_loadings$Item))
  } else {
    character()
  }
  cfa_desc <- tryCatch({
    if (exists("qv_master_item_descriptives_from_sample_ms", mode = "function") &&
        !is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample) && nrow(QV$cfa_sample) &&
        length(cfa_desc_items)) {
      qv_master_item_descriptives_from_sample_ms(qval333_scored_sample(QV$cfa_sample), cfa_desc_items)
    } else data.frame()
  }, error = function(e) {
    message("QVAL_CFA_DESCRIPTIVES_ERROR: ", conditionMessage(e))
    data.frame()
  })
  if (is.data.frame(cfa_desc) && nrow(cfa_desc) && !("Message" %in% names(cfa_desc))) {
    cfa_desc <- tryCatch(qval327_add_item_rest(cfa_desc, QV$cfa_sample, QV$cfa_loadings), error = function(e) { message("QVAL_CFA_ITEM_REST_ERROR: ", conditionMessage(e)); cfa_desc })
    cfa_desc <- qval333_add_range_cols(cfa_desc, QV$cfa_sample)
    # Preserve canonical display-column names for the Desktop CFA contract.
    # safe_normalized_records() lower-cased these names in dev.147, while the
    # CFA renderer consumes the canonical names (Item, Valid (N), Missing (%), ...).
    cfa_sample_descriptives <- safe_df_records(cfa_desc)
  }

  qv_desktop_progress("local", "Preparing residual-covariance and local structural diagnostics.")

  # dev.154 — Part 2 psychometric evidence is computed engine-side from the
  # independent CFA sample. React only renders these records and stores researcher decisions.
  # ESEM remains the canonical target-rotated sensitivity model.
  qv_desktop_progress("esem", "Running ESEM structural-complexity diagnostics.")
  cfa_esem_error <- NULL
  esem_ok <- tryCatch(qv_run_esem(), error=function(e) { cfa_esem_error <<- conditionMessage(e); message("QVAL_CFA_ESEM_ERROR: ",conditionMessage(e)); FALSE })
  cfa_esem_loadings <- if (!is.null(QV$esem_loadings) && is.data.frame(QV$esem_loadings)) QV$esem_loadings else data.frame()
  cfa_esem_crossloading_signals <- if (!is.null(QV$esem_crossloading_signals) && is.data.frame(QV$esem_crossloading_signals)) QV$esem_crossloading_signals else data.frame()
  cfa_esem_diagnostic <- qv_desktop_esem_diagnostic(
    workflow="NEW_CFA", ok=esem_ok, error=cfa_esem_error, implementation="CANONICAL_QV_RUN_ESEM",
    sample_dat=QV$cfa_sample, items=QV$cfa_retained_items, factor_map=if(exists("cfa_factor_map")) cfa_factor_map else NULL,
    fit_summary=QV$esem_fit_summary, loadings=cfa_esem_loadings, signals=cfa_esem_crossloading_signals
  )
  cfa_cross_loading_review <- tryCatch(qv355_cross_loading_review(QV$cfa_fit, QV$cfa_loadings, QV$cfa_modification_indices,
    if (isTRUE(esem_ok)) QV$esem_fit else NULL, if (isTRUE(esem_ok)) QV$esem_target_info else NULL), error=function(e) data.frame())
  cfa_esem_ran <- isTRUE(esem_ok)
  cfa_esem_reason <- if (cfa_esem_ran) "" else (cfa_esem_error %||% QV$esem_eligibility_reason %||% "")
  cfa_esem_diag_path <- qv_desktop_write_esem_diagnostic(input_file,cfa_esem_diagnostic,"NEW_CFA")

  # Current CFA factor map (unchanged EFA-derived primary assignment).
  cfa_factor_map <- if (!is.null(QV$cfa_loadings) && is.data.frame(QV$cfa_loadings) && nrow(QV$cfa_loadings)) {
    unique(QV$cfa_loadings[,c("Factor","Item"),drop=FALSE])
  } else data.frame(Factor=character(),Item=character())

  qv_desktop_progress("psychometrics", "Computing reliability and convergent/discriminant evidence.")
  cfa_reliability <- data.frame(); cfa_item_if_deleted <- data.frame(); cfa_ave_cr <- data.frame(); cfa_htmt <- data.frame()
  if (nrow(cfa_factor_map) && !is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample) && nrow(QV$cfa_sample)) {
    rel_rows <- list(); del_rows <- list(); ave_rows <- list()
    for (f in unique(as.character(cfa_factor_map$Factor))) {
      its <- as.character(cfa_factor_map$Item[cfa_factor_map$Factor==f])
      cols <- paste0(its,"__SCORED"); cols <- cols[cols %in% names(QV$cfa_sample)]
      if (!length(cols)) next
      dd <- as.data.frame(QV$cfa_sample[,cols,drop=FALSE]); names(dd)<-sub("__SCORED$","",cols); dd[]<-lapply(dd,qv_safe_numeric)
      its2 <- names(dd)
      continuous_mode <- identical(qv_response_mode(its2), "CONTINUOUS")
      rel <- qv_cfa_shared_construct_reliability(dd,ordinal=!continuous_mode,item_types=setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))[names(dd)])
      a <- qv_fs_alpha(dd); a$raw <- rel$alpha; a$item <- qv_cfa_shared_item_diagnostics(dd)
      oa <- list(alpha=rel$ordinal_alpha)
      om <- rel$omega
      cr <- qv_fs_cr_from_multifactor(QV$cfa_fit,f,its2)
      rel_rows[[length(rel_rows)+1L]] <- data.frame(Factor=f,N_Items=length(its2),Cronbach_Alpha=round(a$raw,4),Standardized_Cronbach_Alpha=round(rel$standardized_alpha,4),Ordinal_Alpha=round(oa$alpha,4),McDonalds_Omega=round(om,4),Omega_Latent_Response=round(rel$omega_latent,4),Reliability_N=rel$n_complete,Omega_Method=rel$omega_method,stringsAsFactors=FALSE)
      if (is.data.frame(a$item) && nrow(a$item)) {
        z<-a$item; z$Factor<-f; z$Current_Cronbach_Alpha<-round(a$raw,4); z$Change_if_Deleted<-round(z$Alpha_if_Deleted-a$raw,4); del_rows[[length(del_rows)+1L]]<-z
      }
      ld <- QV$cfa_loadings[QV$cfa_loadings$Factor==f & QV$cfa_loadings$Item %in% its2,,drop=FALSE]
      x <- suppressWarnings(as.numeric(ld$Standardized_Loading)); x<-x[is.finite(x)]
      theta<-pmax(0,1-x^2); ave<-if(length(x))sum(x^2)/(sum(x^2)+sum(theta)) else NA_real_
      cr2<-if(length(x))(sum(x)^2)/((sum(x)^2)+sum(theta)) else cr
      ave_rows[[length(ave_rows)+1L]]<-data.frame(Factor=f,N_Items=length(x),Loading_Min=if(length(x))min(x) else NA_real_,Loading_Max=if(length(x))max(x) else NA_real_,AVE=round(ave,4),CR=round(cr2,4),stringsAsFactors=FALSE)
    }
    if(length(rel_rows)) cfa_reliability<-do.call(rbind,rel_rows)
    if(length(del_rows)) cfa_item_if_deleted<-do.call(rbind,del_rows)
    if(length(ave_rows)) cfa_ave_cr<-do.call(rbind,ave_rows)

    # HTMT on the same independent CFA sample and the same primary item grouping.
    facs<-unique(as.character(cfa_factor_map$Factor))
    if(length(facs)>=2L) {
      all_items<-unique(as.character(cfa_factor_map$Item)); cols<-paste0(all_items,"__SCORED")
      if(all(cols %in% names(QV$cfa_sample))) {
        dat<-as.data.frame(QV$cfa_sample[,cols,drop=FALSE]); names(dat)<-all_items; dat[]<-lapply(dat,qv_safe_numeric)
        R<-tryCatch(qv_cfa_shared_htmt_matrix(dat,ordinal=!identical(qv_response_mode(all_items),"CONTINUOUS"),item_types=setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))[all_items]),error=function(e){message("QVAL_MIXED_HTMT_UNAVAILABLE: ",conditionMessage(e));NULL})
        if(!is.null(R)) {
          rows_ht<-list()
          for(i in seq_along(facs)) for(j in seq_along(facs)) if(j>i) {
            aa<-as.character(cfa_factor_map$Item[cfa_factor_map$Factor==facs[i]]); bb<-as.character(cfa_factor_map$Item[cfa_factor_map$Factor==facs[j]])
            ht<-qv_cfa_shared_htmt(R,aa,bb)
            rows_ht[[length(rows_ht)+1L]]<-data.frame(Factor_1=facs[i],Factor_2=facs[j],HTMT=round(ht,4),HTMT_Basis=attr(R,"qv_htmt_basis"),stringsAsFactors=FALSE)
          }
          if(length(rows_ht)) cfa_htmt<-do.call(rbind,rows_ht)
        }
      }
    }
  }
  # Combine factor-pair evidence: latent r + HTMT + AVE for both factors.
  cfa_discriminant <- if (!is.null(QV$cfa_factor_correlations) && is.data.frame(QV$cfa_factor_correlations) && nrow(QV$cfa_factor_correlations)) QV$cfa_factor_correlations else data.frame()
  if(nrow(cfa_discriminant)) {
    if(nrow(cfa_htmt)) {
      key<-paste(cfa_htmt$Factor_1,cfa_htmt$Factor_2,sep="|"); keyr<-paste(cfa_discriminant$Factor_1,cfa_discriminant$Factor_2,sep="|")
      cfa_discriminant$HTMT<-cfa_htmt$HTMT[match(keyr,key)];cfa_discriminant$HTMT_Basis<-cfa_htmt$HTMT_Basis[match(keyr,key)]
    } else cfa_discriminant$HTMT<-NA_real_
    if(nrow(cfa_ave_cr)) {
      av<-setNames(cfa_ave_cr$AVE,cfa_ave_cr$Factor); cfa_discriminant$AVE_1<-unname(av[as.character(cfa_discriminant$Factor_1)]); cfa_discriminant$AVE_2<-unname(av[as.character(cfa_discriminant$Factor_2)]); cfa_discriminant$Sqrt_AVE_1<-sqrt(pmax(cfa_discriminant$AVE_1,0)); cfa_discriminant$Sqrt_AVE_2<-sqrt(pmax(cfa_discriminant$AVE_2,0))
    } else { cfa_discriminant$AVE_1<-NA_real_; cfa_discriminant$AVE_2<-NA_real_; cfa_discriminant$Sqrt_AVE_1<-NA_real_; cfa_discriminant$Sqrt_AVE_2<-NA_real_ }
  }

  # dev.332: all bootstrap 95% CIs are computed in one visible step (parallel workers).
  qv_desktop_progress("precision", "Computing bootstrap 95% confidence intervals.")
  cfa_discriminant <- qv292_attach_discriminant_ci(cfa_discriminant,QV$cfa_fit,cfa_factor_map,QV$cfa_sample,
    setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item)),B=200L,seed=294L)
  cfa_precision_bundle_dev332 <- qv292_precision_bundle(QV$cfa_fit,cfa_factor_map,QV$cfa_sample,
    setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item)))

  # dev.149 — always write a machine-readable CFA diagnostic sidecar.
  # This report is deliberately generated even when the UI tables are empty, so
  # a Windows trial can distinguish: missing engine object, adapter-contract
  # mismatch, and a genuinely empty scientific review set.
  cfa_diag <- list(
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
    desktop_version = desktop_version,
    canonical_engine_version = "1.14.1",
    input_file = normalizePath(input_file, winslash = "/", mustWork = FALSE),
    status = status,
    cfa_decision = cfa_decision,
    cfa_ok = isTRUE(cfa_ok),
    technical_error = cfa_technical_error,
    failure_stage = if (!isTRUE(cfa_ok)) {
      if (is.null(QV$cfa_fit)) "before CFA fit"
      else if (is.null(QV$cfa_loadings) || !is.data.frame(QV$cfa_loadings) || !nrow(QV$cfa_loadings)) "after fit / before loadings"
      else if (is.null(QV$cfa_modification_indices)) "after loadings / before modification indices"
      else if (is.null(QV$cfa_residual_covariance_diagnostics)) "after MI/residual extraction / before residual-covariance diagnostics"
      else "after residual-covariance diagnostics"
    } else NULL,
    modification_indices_rows_n = if (is.data.frame(QV$cfa_modification_indices)) nrow(QV$cfa_modification_indices) else 0L,
    cross_loading_review_rows_n = if (is.data.frame(QV$cfa_modification_indices_reporting) && nrow(QV$cfa_modification_indices_reporting)) {
      z <- QV$cfa_modification_indices_reporting
      sum(z$op == "=~" & suppressWarnings(as.numeric(z$mi)) >= 10 & abs(suppressWarnings(as.numeric(z$sepc.all))) >= .10, na.rm = TRUE)
    } else 0L,
    residual_long_rows_n = if (is.data.frame(QV$cfa_residual_long)) nrow(QV$cfa_residual_long) else 0L,
    esem = cfa_esem_diagnostic,
    reliability = list(rows_n=if(is.data.frame(cfa_reliability)) nrow(cfa_reliability) else 0L, item_deleted_rows_n=if(is.data.frame(cfa_item_if_deleted)) nrow(cfa_item_if_deleted) else 0L),
    convergent_discriminant = list(ave_cr_rows_n=if(is.data.frame(cfa_ave_cr)) nrow(cfa_ave_cr) else 0L, discriminant_rows_n=if(is.data.frame(cfa_discriminant)) nrow(cfa_discriminant) else 0L),
    sample = list(
      available = !is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample),
      n = if (!is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample)) nrow(QV$cfa_sample) else 0L,
      columns_n = if (!is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample)) ncol(QV$cfa_sample) else 0L,
      label = clean_scalar(QV$cfa_sample_label),
      status = clean_scalar(QV$cfa_sample_status)
    ),
    descriptives = list(
      helper_exists = exists("qv_master_item_descriptives_from_sample_ms", mode = "function"),
      requested_items_n = length(cfa_desc_items),
      requested_items = unname(cfa_desc_items),
      rows_n = if (is.data.frame(cfa_desc)) nrow(cfa_desc) else 0L,
      columns = if (is.data.frame(cfa_desc)) names(cfa_desc) else character(),
      message = if (is.data.frame(cfa_desc) && "Message" %in% names(cfa_desc) && nrow(cfa_desc)) as.character(cfa_desc$Message[1]) else NULL
    ),
    residual_covariance = list(
      diagnostics_rows_n = if (is.data.frame(cfa_residual_covariance_diagnostics_desktop)) nrow(cfa_residual_covariance_diagnostics_desktop) else 0L,
      review_rows_n = if (is.data.frame(cfa_residual_covariance_review_desktop)) nrow(cfa_residual_covariance_review_desktop) else 0L,
      diagnostics_columns = if (is.data.frame(cfa_residual_covariance_diagnostics_desktop)) names(cfa_residual_covariance_diagnostics_desktop) else character(),
      top_diagnostics = if (is.data.frame(cfa_residual_covariance_diagnostics_desktop) && nrow(cfa_residual_covariance_diagnostics_desktop)) {
        z <- cfa_residual_covariance_diagnostics_desktop
        if ("MI" %in% names(z)) z <- z[order(suppressWarnings(as.numeric(z$MI)), decreasing = TRUE, na.last = TRUE), , drop = FALSE]
        jsonlite::fromJSON(jsonlite::toJSON(utils::head(z, 20L), dataframe = "rows", na = "null", null = "null", auto_unbox = TRUE), simplifyVector = FALSE)
      } else list()
    ),
    fit_summary_rows_n = if (is.data.frame(QV$cfa_fit_summary)) nrow(QV$cfa_fit_summary) else 0L,
    loadings_rows_n = if (is.data.frame(QV$cfa_loadings)) nrow(QV$cfa_loadings) else 0L,
    issues = issue_records()
  )
  cfa_diag_path <- NULL  # dev.264: no automatic diagnostic sidecar

  qv_desktop_progress("finalise", "Finalising the CFA evidence package.")
  write_result(
    status,
    payload = list(
      module = "cfa",
      diagnostic_report_path = cfa_diag_path,
      diagnostic_audit = cfa_diag,
      module_label = "Confirmatory factor analysis",
      workflow_scope = "NEW",
      cfa_decision = cfa_decision,
      cfa_sample_label = clean_scalar(QV$cfa_sample_label),
      cfa_sample_status = clean_scalar(QV$cfa_sample_status),
      cfa_sample_reason = clean_scalar(QV$cfa_sample_reason),
      cfa_sample_ids = if(!is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample) && "ID" %in% names(QV$cfa_sample)) as.list(as.character(QV$cfa_sample$ID)) else list(),
      response_mode = clean_scalar(QV$cfa_response_mode),
      indicator_type_ledger = safe_df_records(QV$cfa_indicator_type_ledger),
      residual_specification_status = clean_scalar(QV$cfa_residual_specification_status),
      refinement_active_model = clean_scalar(QV$cfa_refinement_active_model),
      preferred_item_reduction_scenario = clean_scalar(QV$item_reduction_preferred_scenario),
      item_reduction_decision = clean_scalar(QV$item_reduction_decision),
      item_reduction_summary = safe_df_records(QV$item_reduction_summary),
      item_reduction_scenarios = safe_df_records(QV$item_reduction_scenarios),
      summary = safe_df_records(QV$cfa_summary),
      fit_summary = safe_df_records(QV$cfa_fit_summary),
      model_admissibility = if(exists("qv307_lavaan_admissibility",mode="function")) qv307_lavaan_admissibility(QV$cfa_fit) else list(status="UNKNOWN",reason="Diagnostic helper unavailable"),
      cfa_sample_descriptives = cfa_sample_descriptives,
      loadings = safe_df_records(QV$cfa_loadings),
      factor_correlations = safe_df_records(QV$cfa_factor_correlations),
      category_checks = safe_df_records(QV$cfa_category_checks),
      residuals = safe_df_records(QV$cfa_residual_long),
      modification_indices = safe_df_records(QV$cfa_modification_indices_reporting),
      residual_covariance_diagnostics = safe_df_records(cfa_residual_covariance_diagnostics_desktop),
      residual_covariance_review = safe_df_records(cfa_residual_covariance_review_desktop),
      esem_loadings = safe_df_records(cfa_esem_loadings),
      esem_crossloading_signals = safe_df_records(cfa_esem_crossloading_signals),
      cross_loading_review = safe_df_records(cfa_cross_loading_review), esem_ran = cfa_esem_ran, esem_not_run_reason = cfa_esem_reason,
      esem_decision = clean_scalar(QV$esem_decision),
      esem_diagnostic_report_path = cfa_esem_diag_path,
      esem_diagnostic_audit = cfa_esem_diagnostic,
      cfa_precision = cfa_precision_bundle_dev332,
      cfa_reliability = safe_df_records(qv_cfa_export_na(cfa_reliability,c('Ordinal_Alpha','Standardized_Cronbach_Alpha','Cronbach_Alpha','McDonalds_Omega','Omega_Latent_Response'))),
      cfa_item_if_deleted = safe_df_records(cfa_item_if_deleted),
      cfa_ave_cr = safe_df_records(cfa_ave_cr),
      cfa_discriminant_validity = safe_df_records(qv_cfa_export_na(cfa_discriminant,c('HTMT'))),
      refinement_comparison = safe_df_records(QV$cfa_refinement_comparison),
      targeted_review = safe_df_records(QV$cfa_targeted_review),
      sensitivity_summary = safe_df_records(QV$cfa_sensitivity_summary),
      module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Confirmatory factor analysis", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}

run_adaptation_original_cfa <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal ADAPTATION workbook and try again."
      )),
      input_file = input_file
    ))
  }

  # Step 1.7C mirrors the QVal v1.14.1 confirm-first ADAPTATION path:
  # validation -> Data Quality -> Item Analysis -> original-model CFA ->
  # optional structural diagnostic review.
  #
  # It intentionally STOPS before exploratory redevelopment even when the
  # workbook authorizes redevelopment. That continuation is a later substep.
  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R",
    "18A_adaptation_diagnostic.R",
    "18B_adaptation_redevelopment.R",
    "18C_esem.R",
    "18_cfa.R", "20_final_scoring_reliability.R", "37_master_report_output.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  if (!isTRUE(qv_is_adaptation())) {
    qv_log(
      "CANNOT ANALYSE", "Adaptation workflow", "Workflow scope",
      "The selected workbook is not configured for the ADAPTATION workflow.",
      "Use the CFA module for NEW workflow projects or select an ADAPTATION workbook."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "adaptation_original_cfa",
        workflow_scope = "ADAPTATION / ORIGINAL MODEL"
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  # Modules 3-5 are deliberately not run before the established original model.
  qv_set_module(
    "Factorability", "SKIPPED",
    "ADAPTATION confirm-first workflow: routine pre-EFA factorability is not part of the supported original-model pathway.", ""
  )
  qv_set_module(
    "Exploratory factor analysis", "SKIPPED",
    "ADAPTATION confirm-first workflow: EFA is not run before the prespecified original-model CFA.", ""
  )
  qv_set_module(
    "Item reduction & refined EFA", "SKIPPED",
    "ADAPTATION confirm-first workflow: no exploratory item reduction is performed before the original-model CFA.", ""
  )

  dq_ok <- tryCatch(qv_run_data_quality(), error = function(e) {
    qv_log("CANNOT ANALYSE", "Data quality", "Module 1 technical error",
           "Module 1 encountered a technical error.",
           "Original-model CFA cannot run until Data Quality completes.",
           conditionMessage(e))
    FALSE
  })
  if (!isTRUE(dq_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(prerequisite = "data_quality"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  ia_ok <- tryCatch(qv_run_item_analysis(), error = function(e) {
    qv_log("CANNOT ANALYSE", "Item analysis", "Module 2 technical error",
           "Module 2 encountered a technical error.",
           "Original-model CFA cannot run until Item Analysis completes.",
           conditionMessage(e))
    FALSE
  })
  if (!isTRUE(ia_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(prerequisite = "item_analysis"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  QV$adaptation_cfa_phase <- "ORIGINAL"

  adaptation_cfa_pipeline_error <- NULL
  cfa_ok <- tryCatch(
    qv_run_cfa(),
    error = function(e) {
      adaptation_cfa_pipeline_error <<- conditionMessage(e)
      message("QVAL_ADAPTATION_ORIGINAL_CFA_PIPELINE_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  # D16-3: estimation and post-estimation diagnostics are separate contracts.
  # qv_run_cfa() historically wrapped both in one function; therefore an extractor
  # failure after a successfully converged lavaan fit could incorrectly relabel the
  # entire ADAPTATION CFA as CANNOT_ANALYSE. Recover the completed estimation and
  # rebuild each downstream evidence object independently.
  adaptation_cfa_estimation_ok <- !is.null(QV$cfa_fit) && inherits(QV$cfa_fit, "lavaan") &&
    isTRUE(tryCatch(lavaan::lavInspect(QV$cfa_fit, "converged"), error=function(e) FALSE))
  adaptation_stage_errors <- list()
  adaptation_capture <- function(stage, expr, fallback=NULL) {
    tryCatch(expr, error=function(e) {
      adaptation_stage_errors[[stage]] <<- conditionMessage(e)
      message(paste0("QVAL_ADAPTATION_", toupper(stage), "_ERROR: ", conditionMessage(e)))
      fallback
    })
  }

  if (isTRUE(adaptation_cfa_estimation_ok)) {
    cfa_ok <- TRUE
    retained_recover <- if(!is.null(QV$cfa_retained_items)) as.character(QV$cfa_retained_items) else character()
    if(!length(retained_recover) && !is.null(QV$items) && is.data.frame(QV$items)) {
      retained_recover <- as.character(QV$items$Item[toupper(as.character(QV$items$Include)) == "YES"])
    }
    meta_recover <- if(length(retained_recover)) QV$items[match(retained_recover,as.character(QV$items$Item)),,drop=FALSE] else data.frame()
    domain_field_recover <- if(nrow(meta_recover) && "Original_Domain" %in% names(meta_recover)) "Original_Domain" else "Domain"
    item_domain_recover <- if(nrow(meta_recover) && domain_field_recover %in% names(meta_recover)) setNames(as.character(meta_recover[[domain_field_recover]]),retained_recover) else NULL

    if(is.null(QV$cfa_fit_summary) || !is.data.frame(QV$cfa_fit_summary) || !nrow(QV$cfa_fit_summary))
      QV$cfa_fit_summary <- adaptation_capture("fit_summary", qv_cfa_extract_fit(QV$cfa_fit,"Prespecified original ADAPTATION model",length(retained_recover)), data.frame())
    if(is.null(QV$cfa_loadings) || !is.data.frame(QV$cfa_loadings) || !nrow(QV$cfa_loadings))
      QV$cfa_loadings <- adaptation_capture("loadings", qv_cfa_extract_loadings(QV$cfa_fit,item_domain_recover), data.frame())
    QV$cfa_primary_loadings <- QV$cfa_loadings
    if(is.null(QV$cfa_factor_correlations) || !is.data.frame(QV$cfa_factor_correlations) || !nrow(QV$cfa_factor_correlations))
      QV$cfa_factor_correlations <- adaptation_capture("factor_correlations", qv_cfa_extract_factor_correlations(QV$cfa_fit), data.frame())

    # Modification indices are the authoritative complete list of fixed item-item
    # residual covariances. They remain available even when standardized residual
    # correlations cannot be extracted for an ordinal WLSMV solution.
    QV$cfa_modification_indices <- adaptation_capture("modification_indices", qv_cfa_extract_mi(QV$cfa_fit,retained_recover), data.frame())
    QV$cfa_modification_indices_reporting <- QV$cfa_modification_indices
    QV$cfa_mi_reporting_source <- "Active prespecified ADAPTATION CFA model"

    rr_recover <- adaptation_capture("residual_correlations", qv_cfa_extract_residuals(QV$cfa_fit), list(matrix=matrix(numeric(),0,0),long=data.frame()))
    QV$cfa_residual_matrix <- rr_recover$matrix
    QV$cfa_residual_long <- rr_recover$long
    QV$cfa_residual_long_reporting <- rr_recover$long

    # If the canonical function stopped after estimation, complete the scientific
    # decision from the already extracted fit rather than reporting a technical failure.
    if((is.null(QV$cfa_decision) || !length(QV$cfa_decision) || is.na(qv_value(QV$cfa_decision))) && is.data.frame(QV$cfa_fit_summary) && nrow(QV$cfa_fit_summary))
      QV$cfa_decision <- qv_cfa_model_assessment(QV$cfa_fit_summary)
    QV$adaptation_original_model_status <- qv_value(QV$cfa_decision)
    QV$adaptation_original_model_supported <- qv_value(QV$cfa_decision) %in% c("SUPPORTED / STRONG DESCRIPTIVE FIT","SUPPORTED WITH REVIEW")

    if(!is.null(adaptation_cfa_pipeline_error)) {
      qv_log("REVIEW","CFA","Post-estimation diagnostic recovery",
             "The prespecified CFA was estimated and converged, but the combined canonical CFA routine encountered an error during downstream evidence extraction. QVal recovered the completed CFA and rebuilt diagnostic evidence independently.",
             "Interpret the CFA normally and review any diagnostic block that reports its own extraction error.", adaptation_cfa_pipeline_error)
    }
  } else if(!is.null(adaptation_cfa_pipeline_error)) {
    qv_log("CANNOT ANALYSE", "CFA", "Original-model CFA technical error",
           "The prespecified original-model CFA could not be completed.",
           "Do not launch exploratory redevelopment solely because of a technical failure.",
           adaptation_cfa_pipeline_error)
  }

  diag_ok <- FALSE
  if (isTRUE(cfa_ok) && !isTRUE(QV$adaptation_original_model_supported)) {
    QV$adaptation_original_model_status <- paste0(
      "NOT ADEQUATELY SUPPORTED — ", qv_value(QV$cfa_decision)
    )
    qv_set_module(
      "Confirmatory factor analysis", "REVIEW",
      "Original-model CFA completed but did not provide adequate support for direct scoring.",
      QV$adaptation_original_model_status
    )

    diag_ok <- tryCatch(
      qv_run_adaptation_diagnostic_review(),
      error = function(e) {
        qv_log(
          "CANNOT ANALYSE", "Adaptation workflow", "Structural diagnostic review technical error",
          "The original-model CFA completed, but the structural diagnostic review encountered a technical error.",
          "Do not proceed to exploratory redevelopment until the diagnostic failure is resolved.",
          conditionMessage(e)
        )
        message("QVAL_ADAPTATION_DIAGNOSTIC_TECHNICAL_ERROR: ", conditionMessage(e))
        FALSE
      }
    )
  }

  # Step 1.7C never enters redevelopment. It only reports whether QVal would
  # consider redevelopment eligible/authorized.
  redevelopment_setting <- toupper(trimws(
    as.character(qv_get_setting("Allow_Exploratory_Redevelopment", "NO"))
  ))
  redevelopment_authorized <- isTRUE(QV$adaptation_redevelopment_eligible) &&
    identical(redevelopment_setting, "YES")

  if (isTRUE(redevelopment_authorized)) {
    qv_log(
      "REVIEW", "Adaptation workflow", "Redevelopment continuation deferred",
      "The original-model diagnostic gate indicates that exploratory redevelopment is authorized.",
      "Step 1.7C intentionally stops here. Continue only through the dedicated redevelopment substep so the independent CFA subset remains protected."
    )
  }

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()

  status <- if (!isTRUE(cfa_ok) ||
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else {
    "SUPPORTED"
  }

  # 1.0.1: good fit indices do not make an inadmissible prespecified model "supported".
  if (qv368_inadmissible(QV$cfa_fit)) {
    QV$cfa_decision <- QV368_INADMISSIBLE_DECISION
    QV$adaptation_original_model_status <- QV368_INADMISSIBLE_DECISION
    QV$adaptation_original_model_supported <- FALSE
    if (is.data.frame(QV$cfa_summary) && "Metric" %in% names(QV$cfa_summary)) QV$cfa_summary$Value[QV$cfa_summary$Metric == "Primary model assessment"] <- QV368_INADMISSIBLE_DECISION
    if (identical(status, "SUPPORTED")) status <- "REVIEW_REQUIRED"
  }

  # Desktop D16: reuse the same post-CFA evidence contract as the NEW CFA workspace.
  # The model itself remains the prespecified ADAPTATION model; no EFA is run.
  enrich_adaptation_residual_factors <- function(x) {
    if (is.null(x) || !is.data.frame(x) || !nrow(x)) return(x)
    ld <- QV$cfa_loadings
    if (is.null(ld) || !is.data.frame(ld) || !nrow(ld) || !("Item" %in% names(ld)) || !("Factor" %in% names(ld))) return(x)
    factor_map <- setNames(as.character(ld$Factor), as.character(ld$Item))
    x$Factor_1 <- unname(factor_map[as.character(x$Item_1)])
    x$Factor_2 <- unname(factor_map[as.character(x$Item_2)])
    x
  }
  # ADAPTATION uses the same complete residual-covariance evidence contract as NEW.
  # Canonical confirm-first ADAPTATION does not always populate the convenience
  # review tables, although the fitted CFA, MI table and residual correlations exist.
  # Build the presentation table from those canonical objects without changing the model.
  adaptation_local_residual_review <- function(mi, residual_long, item_domain) {
    empty <- list(all=data.frame(), review=data.frame())
    if (is.null(mi) || !is.data.frame(mi) || !nrow(mi) || !("op" %in% names(mi))) return(empty)
    z <- mi[as.character(mi$op)=="~~",,drop=FALSE]
    if (!nrow(z) || !("lhs" %in% names(z)) || !("rhs" %in% names(z))) return(empty)
    pair_key <- function(a,b) { a<-as.character(a); b<-as.character(b); paste(ifelse(a<=b,a,b),ifelse(a<=b,b,a),sep="||") }
    z$Pair_ID <- pair_key(z$lhs,z$rhs)
    resid <- rep(NA_real_,nrow(z)); rr <- residual_long
    if (!is.null(rr) && is.data.frame(rr) && nrow(rr) && all(c("Item_1","Item_2","Residual_Correlation") %in% names(rr))) {
      j <- match(z$Pair_ID,pair_key(rr$Item_1,rr$Item_2)); ok <- !is.na(j); if(any(ok)) resid[ok] <- suppressWarnings(as.numeric(rr$Residual_Correlation[j[ok]]))
    }
    mi_val <- if("mi" %in% names(z)) suppressWarnings(as.numeric(z$mi)) else rep(NA_real_,nrow(z))
    std_epc <- if("sepc.all" %in% names(z)) suppressWarnings(as.numeric(z$sepc.all)) else rep(NA_real_,nrow(z))
    dom <- if(is.null(item_domain)) character() else as.character(item_domain); names(dom) <- if(is.null(item_domain)) NULL else names(item_domain)
    d1<-unname(dom[as.character(z$lhs)]); d2<-unname(dom[as.character(z$rhs)]); same<-!is.na(d1)&!is.na(d2)&d1==d2
    review <- is.finite(mi_val)&mi_val>=10&((is.finite(std_epc)&abs(std_epc)>=.10)|(is.finite(resid)&abs(resid)>=.10))
    out<-data.frame(Item_1=as.character(z$lhs),Item_2=as.character(z$rhs),MI=round(mi_val,3),Standardized_EPC=round(std_epc,3),Standardized_Residual_r=round(resid,3),Same_Factor=ifelse(same,"YES","NO"),Status=ifelse(review,"REVIEW — consider residual covariance","TECHNICAL DIAGNOSTIC ONLY"),stringsAsFactors=FALSE)
    out<-out[order(ifelse(review,0,1),-ifelse(is.finite(out$MI),out$MI,-Inf)),,drop=FALSE]; rownames(out)<-NULL
    list(all=out,review=out[grepl("^REVIEW",out$Status),,drop=FALSE])
  }
  item_domain <- if(!is.null(QV$cfa_loadings)&&is.data.frame(QV$cfa_loadings)&&nrow(QV$cfa_loadings)) setNames(as.character(QV$cfa_loadings$Factor),as.character(QV$cfa_loadings$Item)) else NULL
  local_res <- adaptation_local_residual_review(QV$cfa_modification_indices, QV$cfa_residual_long, item_domain)
  adaptation_residual_all <- enrich_adaptation_residual_factors(if(is.data.frame(QV$cfa_residual_covariance_diagnostics)&&nrow(QV$cfa_residual_covariance_diagnostics)) QV$cfa_residual_covariance_diagnostics else local_res$all)
  adaptation_residual_review <- enrich_adaptation_residual_factors(if(is.data.frame(QV$cfa_residual_covariance_review)&&nrow(QV$cfa_residual_covariance_review)) QV$cfa_residual_covariance_review else local_res$review)

  cfa_desc_items <- if (!is.null(QV$cfa_retained_items) && length(QV$cfa_retained_items)) as.character(QV$cfa_retained_items) else if (!is.null(QV$cfa_loadings) && is.data.frame(QV$cfa_loadings) && nrow(QV$cfa_loadings)) unique(as.character(QV$cfa_loadings$Item)) else character()
  adaptation_desc <- tryCatch({
    if (exists("qv_master_item_descriptives_from_sample_ms", mode="function") && !is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample) && nrow(QV$cfa_sample) && length(cfa_desc_items)) qv_master_item_descriptives_from_sample_ms(qval333_scored_sample(QV$cfa_sample), cfa_desc_items) else data.frame()
  }, error=function(e) data.frame())
  if (is.data.frame(adaptation_desc) && nrow(adaptation_desc) && !("Message" %in% names(adaptation_desc)))
    adaptation_desc <- tryCatch(qval327_add_item_rest(adaptation_desc, QV$cfa_sample, QV$cfa_loadings), error = function(e) adaptation_desc)
    adaptation_desc <- qval333_add_range_cols(adaptation_desc, QV$cfa_sample)

  # ADAPTATION ESEM sensitivity: use the prespecified CFA item-factor map as the
  # target structure. The canonical NEW ESEM eligibility gate requires EFA state,
  # which ADAPTATION intentionally does not have. We reuse the canonical ESEM
  # estimation/extraction primitives with an ADAPTATION-specific target matrix.
  adaptation_esem_ok <- FALSE; adaptation_esem_error <- NULL; adaptation_esem_loadings <- data.frame(); adaptation_esem_crossloading_signals <- data.frame(); adaptation_esem_decision <- "NOT INDICATED"
  if (isTRUE(cfa_ok) && !is.null(QV$cfa_loadings) && is.data.frame(QV$cfa_loadings) && nrow(QV$cfa_loadings) && !is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample)) {
    fmap0 <- unique(QV$cfa_loadings[,c("Factor","Item"),drop=FALSE]); facs0 <- unique(as.character(fmap0$Factor)); items0 <- unique(as.character(fmap0$Item)); k0 <- length(facs0)
    if(k0>=2L && length(items0)>=6L && !qv_has_continuous_and_categorical(items0)) {
      adaptation_esem_ok <- tryCatch({
        scored<-paste0(items0,"__SCORED"); if(any(!scored %in% names(QV$cfa_sample))) stop("Scored item columns are unavailable in the ADAPTATION CFA sample.")
        dat<-as.data.frame(QV$cfa_sample[,scored,drop=FALSE]); names(dat)<-items0; dat[]<-lapply(dat,qv_safe_numeric)
        assignments<-as.character(fmap0$Factor[match(items0,fmap0$Item)]); pnum<-match(assignments,facs0)
        target<-matrix(0,nrow=length(items0),ncol=k0,dimnames=list(items0,paste0("Factor_",seq_len(k0)))); mask<-matrix(1,nrow=length(items0),ncol=k0,dimnames=dimnames(target))
        for(ii in seq_along(items0)) if(is.finite(pnum[ii])) mask[ii,pnum[ii]]<-0
        targ<-list(target=target,mask=mask,primary_number=pnum,factors=paste0("Factor_",seq_len(k0)),factor_labels=facs0,assignments=assignments)
        model<-qv_esem_build_model(items0,k0,FALSE); cap<-qv_esem_fit_capture(dat,model,items0,target,mask,rstarts=50L); fit<-cap$fit
        QV$esem_target_info<-targ; QV$esem_target_matrix<-target; QV$esem_target_mask<-mask; QV$esem_model_syntax<-model; QV$esem_estimation_warnings<-cap$warnings
        QV$esem_eligible<-TRUE; QV$esem_eligibility_status<-"ADAPTATION PRESPECIFIED SENSITIVITY"; QV$esem_eligibility_reason<-"Prespecified ADAPTATION CFA has at least two factors and six non-mixed indicators; canonical ESEM primitives are applied to the prespecified target map."
        if(inherits(fit,"error")||!inherits(fit,"lavaan")) stop(if(inherits(fit,"error")) conditionMessage(fit) else "Unknown ESEM estimation failure.")
        fr<-qv_cfa_extract_fit(fit,paste0("Target-rotated ",k0,"-factor ADAPTATION ESEM sensitivity"),length(items0)); if(!isTRUE(fr$Converged[1])) stop("ADAPTATION ESEM did not converge.")
        QV$esem_fit<-fit; QV$esem_fit_summary<-fr; adaptation_esem_loadings<-qv_esem_extract_loadings(fit,items0,targ); adaptation_esem_crossloading_signals<-qv_esem_extract_crossloading_signals(fit,items0,targ); QV$esem_loadings<-adaptation_esem_loadings; QV$esem_crossloading_signals<-adaptation_esem_crossloading_signals
        adaptation_esem_decision <- "AVAILABLE — PRESPECIFIED-STRUCTURE SENSITIVITY"
        TRUE
      }, error=function(e){ adaptation_esem_error <<- conditionMessage(e); FALSE })
      if(!adaptation_esem_ok) adaptation_esem_decision <- "ESEM COULD NOT BE ESTIMATED"
    }
  }

  QV$esem_decision <- adaptation_esem_decision
  adaptation_esem_factor_map <- if (!is.null(QV$cfa_loadings) && is.data.frame(QV$cfa_loadings) && nrow(QV$cfa_loadings)) unique(data.frame(Item=as.character(QV$cfa_loadings$Item),Factor=as.character(QV$cfa_loadings$Factor),stringsAsFactors=FALSE)) else data.frame(Item=character(),Factor=character())
  adaptation_esem_items <- if(nrow(adaptation_esem_factor_map)) unique(as.character(adaptation_esem_factor_map$Item)) else character()
  adaptation_esem_diagnostic <- qv_desktop_esem_diagnostic(
    workflow="ADAPTATION_ORIGINAL_CFA", ok=adaptation_esem_ok, error=adaptation_esem_error, implementation="CANONICAL_ESEM_PRIMITIVES_WITH_PRESPECIFIED_TARGET",
    sample_dat=QV$cfa_sample, items=adaptation_esem_items, factor_map=adaptation_esem_factor_map,
    fit_summary=QV$esem_fit_summary, loadings=adaptation_esem_loadings, signals=adaptation_esem_crossloading_signals
  )
  adaptation_cross_loading_review <- tryCatch(qv355_cross_loading_review(QV$cfa_fit, QV$cfa_loadings, QV$cfa_modification_indices,
    if (isTRUE(adaptation_esem_ok)) QV$esem_fit else NULL, if (isTRUE(adaptation_esem_ok)) QV$esem_target_info else NULL), error=function(e) data.frame())
  adaptation_esem_reason <- if (isTRUE(adaptation_esem_ok)) "" else (adaptation_esem_error %||% "ESEM needs at least two factors and six items of one type (all ordinal or all continuous).")
  adaptation_esem_diag_path <- qv_desktop_write_esem_diagnostic(input_file,adaptation_esem_diagnostic,"ADAPTATION_CFA")

  cfa_factor_map <- if (!is.null(QV$cfa_loadings) && is.data.frame(QV$cfa_loadings) && nrow(QV$cfa_loadings)) unique(QV$cfa_loadings[,c("Factor","Item"),drop=FALSE]) else data.frame(Factor=character(),Item=character())
  cfa_reliability <- data.frame(); cfa_item_if_deleted <- data.frame(); cfa_ave_cr <- data.frame(); cfa_htmt <- data.frame()
  if (nrow(cfa_factor_map) && !is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample) && nrow(QV$cfa_sample)) {
    rel_rows<-list(); del_rows<-list(); ave_rows<-list()
    for (f in unique(as.character(cfa_factor_map$Factor))) {
      its<-as.character(cfa_factor_map$Item[cfa_factor_map$Factor==f]); cols<-paste0(its,"__SCORED"); cols<-cols[cols %in% names(QV$cfa_sample)]
      if(!length(cols)) next
      dd<-as.data.frame(QV$cfa_sample[,cols,drop=FALSE]); names(dd)<-sub("__SCORED$","",cols); dd[]<-lapply(dd,qv_safe_numeric); its2<-names(dd)
      continuous_mode<-identical(qv_response_mode(its2),"CONTINUOUS")
      rel<-qv_cfa_shared_construct_reliability(dd,ordinal=!continuous_mode,item_types=setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))[names(dd)])
      a<-qv_fs_alpha(dd); a$raw<-rel$alpha; a$item<-qv_cfa_shared_item_diagnostics(dd); oa<-list(alpha=rel$ordinal_alpha); om<-rel$omega
      rel_rows[[length(rel_rows)+1L]]<-data.frame(Factor=f,N_Items=length(its2),Cronbach_Alpha=round(a$raw,4),Standardized_Cronbach_Alpha=round(rel$standardized_alpha,4),Ordinal_Alpha=round(oa$alpha,4),McDonalds_Omega=round(om,4),Omega_Latent_Response=round(rel$omega_latent,4),Reliability_N=rel$n_complete,Omega_Method=rel$omega_method,stringsAsFactors=FALSE)
      if(is.data.frame(a$item)&&nrow(a$item)){z<-a$item;z$Factor<-f;z$Current_Cronbach_Alpha<-round(a$raw,4);z$Change_if_Deleted<-round(z$Alpha_if_Deleted-a$raw,4);del_rows[[length(del_rows)+1L]]<-z}
      ld<-QV$cfa_loadings[QV$cfa_loadings$Factor==f & QV$cfa_loadings$Item %in% its2,,drop=FALSE]; x<-suppressWarnings(as.numeric(ld$Standardized_Loading));x<-x[is.finite(x)];theta<-pmax(0,1-x^2);ave<-if(length(x))sum(x^2)/(sum(x^2)+sum(theta)) else NA_real_;cr2<-if(length(x))(sum(x)^2)/((sum(x)^2)+sum(theta)) else NA_real_
      ave_rows[[length(ave_rows)+1L]]<-data.frame(Factor=f,N_Items=length(x),Loading_Min=if(length(x))min(x) else NA_real_,Loading_Max=if(length(x))max(x) else NA_real_,AVE=round(ave,4),CR=round(cr2,4),stringsAsFactors=FALSE)
    }
    if(length(rel_rows)) cfa_reliability<-do.call(rbind,rel_rows); if(length(del_rows)) cfa_item_if_deleted<-do.call(rbind,del_rows); if(length(ave_rows)) cfa_ave_cr<-do.call(rbind,ave_rows)
    facs<-unique(as.character(cfa_factor_map$Factor))
    if(length(facs)>=2L){all_items<-unique(as.character(cfa_factor_map$Item));cols<-paste0(all_items,"__SCORED");if(all(cols %in% names(QV$cfa_sample))){dat<-as.data.frame(QV$cfa_sample[,cols,drop=FALSE]);names(dat)<-all_items;dat[]<-lapply(dat,qv_safe_numeric);R<-tryCatch(qv_cfa_shared_htmt_matrix(dat,ordinal=!identical(qv_response_mode(all_items),"CONTINUOUS"),item_types=setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))[all_items]),error=function(e){message("QVAL_MIXED_HTMT_UNAVAILABLE: ",conditionMessage(e));NULL});if(!is.null(R)){rows_ht<-list();for(i in seq_along(facs)) for(j in seq_along(facs)) if(j>i){aa<-as.character(cfa_factor_map$Item[cfa_factor_map$Factor==facs[i]]);bb<-as.character(cfa_factor_map$Item[cfa_factor_map$Factor==facs[j]]);ht<-qv_cfa_shared_htmt(R,aa,bb);rows_ht[[length(rows_ht)+1L]]<-data.frame(Factor_1=facs[i],Factor_2=facs[j],HTMT=round(ht,4),HTMT_Basis=attr(R,"qv_htmt_basis"),stringsAsFactors=FALSE)};if(length(rows_ht))cfa_htmt<-do.call(rbind,rows_ht)}}}
  }
  cfa_discriminant<-if(!is.null(QV$cfa_factor_correlations)&&is.data.frame(QV$cfa_factor_correlations)&&nrow(QV$cfa_factor_correlations))QV$cfa_factor_correlations else data.frame()
  if(nrow(cfa_discriminant)){if(nrow(cfa_htmt)){key<-paste(cfa_htmt$Factor_1,cfa_htmt$Factor_2,sep="|");keyr<-paste(cfa_discriminant$Factor_1,cfa_discriminant$Factor_2,sep="|");cfa_discriminant$HTMT<-cfa_htmt$HTMT[match(keyr,key)];cfa_discriminant$HTMT_Basis<-cfa_htmt$HTMT_Basis[match(keyr,key)]}else cfa_discriminant$HTMT<-NA_real_;if(nrow(cfa_ave_cr)){av<-setNames(cfa_ave_cr$AVE,cfa_ave_cr$Factor);cfa_discriminant$AVE_1<-unname(av[as.character(cfa_discriminant$Factor_1)]);cfa_discriminant$AVE_2<-unname(av[as.character(cfa_discriminant$Factor_2)]);cfa_discriminant$Sqrt_AVE_1<-sqrt(pmax(cfa_discriminant$AVE_1,0));cfa_discriminant$Sqrt_AVE_2<-sqrt(pmax(cfa_discriminant$AVE_2,0))}}
  cfa_discriminant <- qv292_attach_discriminant_ci(cfa_discriminant,QV$cfa_fit,cfa_factor_map,QV$cfa_sample,
    setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item)),B=200L,seed=294L)

  # D16-8: the standalone ADAPTATION diagnostic must carry the same runtime
  # provenance as the result envelope.  This is intentionally evaluated at
  # diagnostic-write time so a future runtime-routing regression cannot leave
  # a statistically successful CFA without reproducibility metadata.
  adaptation_runtime_provenance <- base_provenance(input_file)
  adaptation_runtime_required_packages <- c("readxl", "openxlsx", "ggplot2", "psych", "GPArotation", "lavaan", "semTools", "ordinal", "officer", "flextable", "jsonlite", "xml2")
  adaptation_runtime_observed_packages <- vapply(adaptation_runtime_provenance$runtime_package_versions, function(x) clean_scalar(x$package), character(1))
  adaptation_runtime_missing_packages <- setdiff(adaptation_runtime_required_packages, adaptation_runtime_observed_packages)
  adaptation_runtime_manifest_required <- identical(clean_scalar(adaptation_runtime_provenance$runtime_mode), "managed")
  adaptation_runtime_self_check_ok <- nzchar(clean_scalar(adaptation_runtime_provenance$r_version)) &&
    nzchar(clean_scalar(adaptation_runtime_provenance$runtime_mode)) &&
    length(adaptation_runtime_missing_packages) == 0L &&
    (!adaptation_runtime_manifest_required || (nzchar(clean_scalar(adaptation_runtime_provenance$runtime_manifest)) && nzchar(clean_scalar(adaptation_runtime_provenance$runtime_id))))
  adaptation_runtime_self_check <- list(
    ok = isTRUE(adaptation_runtime_self_check_ok),
    manifest_required = adaptation_runtime_manifest_required,
    required_package_count = length(adaptation_runtime_required_packages),
    observed_package_count = length(adaptation_runtime_observed_packages),
    missing_packages = as.list(adaptation_runtime_missing_packages),
    message = if (isTRUE(adaptation_runtime_self_check_ok)) {
      if (adaptation_runtime_manifest_required) "Managed runtime provenance is complete, including manifest identity and required package versions." else "Development-system runtime provenance is complete; a managed-runtime manifest is not required in this mode."
    } else {
      "Runtime provenance is incomplete. Do not treat this build as a managed-runtime verification pass until the missing provenance is resolved."
    }
  )

  adaptation_diag <- list(
    generated_at=format(Sys.time(),"%Y-%m-%dT%H:%M:%S%z"), desktop_version=desktop_version, canonical_engine_version="1.14.1",
    runtime_provenance=adaptation_runtime_provenance, runtime_provenance_self_check=adaptation_runtime_self_check,
    input_file=normalizePath(input_file,winslash="/",mustWork=FALSE), status=status, module="adaptation_original_cfa", cfa_ok=isTRUE(cfa_ok), cfa_decision=clean_scalar(QV$cfa_decision),
    sample=list(n=if(is.data.frame(QV$cfa_sample))nrow(QV$cfa_sample) else 0L,label=clean_scalar(QV$cfa_sample_label),status=clean_scalar(QV$cfa_sample_status)),
    cfa_estimation=list(ok=isTRUE(adaptation_cfa_estimation_ok),pipeline_error=adaptation_cfa_pipeline_error,decision=clean_scalar(QV$cfa_decision)),
    residual_covariance=list(
      diagnostics_ok=is.data.frame(adaptation_residual_all) && nrow(adaptation_residual_all)>0L,
      diagnostics_rows_n=if(is.data.frame(adaptation_residual_all))nrow(adaptation_residual_all) else 0L,
      review_rows_n=if(is.data.frame(adaptation_residual_review))nrow(adaptation_residual_review) else 0L,
      mi_rows_n=if(is.data.frame(QV$cfa_modification_indices))nrow(QV$cfa_modification_indices) else 0L,
      residual_correlation_rows_n=if(is.data.frame(QV$cfa_residual_long))nrow(QV$cfa_residual_long) else 0L,
      error=if(!is.null(adaptation_stage_errors$modification_indices)) adaptation_stage_errors$modification_indices else adaptation_stage_errors$residual_correlations
    ),
    esem=adaptation_esem_diagnostic,
    stage_errors=adaptation_stage_errors,
    reliability=list(rows_n=if(is.data.frame(cfa_reliability))nrow(cfa_reliability) else 0L,item_deleted_rows_n=if(is.data.frame(cfa_item_if_deleted))nrow(cfa_item_if_deleted) else 0L),
    convergent_discriminant=list(ave_cr_rows_n=if(is.data.frame(cfa_ave_cr))nrow(cfa_ave_cr) else 0L,discriminant_rows_n=if(is.data.frame(cfa_discriminant))nrow(cfa_discriminant) else 0L), issues=issue_records())
  adaptation_diag_path <- NULL  # dev.264: audit data stays in result

  write_result(
    status,
    payload = list(
      module = "adaptation_original_cfa",
      participant_quality = qv357_participant_quality_records(),
      diagnostic_report_path = adaptation_diag_path,
      diagnostic_audit = adaptation_diag,
      module_label = "ADAPTATION original-model CFA",
      workflow_scope = "ADAPTATION / ORIGINAL MODEL",
      adaptation_type = clean_scalar(qv_get_setting("Adaptation_Type", NA_character_)),
      original_model_available = clean_scalar(qv_get_setting("Original_Model_Available", NA_character_)),
      redevelopment_setting = redevelopment_setting,
      original_model_supported = isTRUE(QV$adaptation_original_model_supported),
      original_model_status = clean_scalar(QV$adaptation_original_model_status),
      cfa_decision = clean_scalar(QV$cfa_decision),
      cfa_sample_label = clean_scalar(QV$cfa_sample_label),
      cfa_sample_status = clean_scalar(QV$cfa_sample_status),
      cfa_sample_reason = clean_scalar(QV$cfa_sample_reason),
      response_mode = clean_scalar(QV$cfa_response_mode),
      indicator_type_ledger = safe_df_records(QV$cfa_indicator_type_ledger),
      cfa_sample_descriptives = safe_df_records(adaptation_desc),
      esem_ok = isTRUE(adaptation_esem_ok),
      esem_decision = adaptation_esem_decision,
      esem_diagnostic_report_path = adaptation_esem_diag_path,
      esem_diagnostic_audit = adaptation_esem_diagnostic,
      esem_loadings = safe_df_records(adaptation_esem_loadings),
      esem_crossloading_signals = safe_df_records(adaptation_esem_crossloading_signals),
      cross_loading_review = safe_df_records(adaptation_cross_loading_review), esem_ran = isTRUE(adaptation_esem_ok), esem_not_run_reason = adaptation_esem_reason,
      cfa_precision = qv292_precision_bundle(QV$cfa_fit,cfa_factor_map,QV$cfa_sample,
        setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))),
      cfa_reliability = safe_df_records(qv_cfa_export_na(cfa_reliability,c('Ordinal_Alpha','Standardized_Cronbach_Alpha','Cronbach_Alpha','McDonalds_Omega','Omega_Latent_Response'))),
      cfa_item_if_deleted = safe_df_records(cfa_item_if_deleted),
      cfa_ave_cr = safe_df_records(cfa_ave_cr),
      cfa_discriminant_validity = safe_df_records(qv_cfa_export_na(cfa_discriminant,c('HTMT'))),
      summary = safe_df_records(QV$cfa_summary),
      fit_summary = safe_df_records(QV$cfa_fit_summary),
      model_admissibility = if(exists("qv307_lavaan_admissibility",mode="function")) qv307_lavaan_admissibility(QV$cfa_fit) else list(status="UNKNOWN",reason="Diagnostic helper unavailable"),
      loadings = safe_df_records(QV$cfa_loadings),
      factor_correlations = safe_df_records(QV$cfa_factor_correlations),
      category_checks = safe_df_records(QV$cfa_category_checks),
      residuals = safe_df_records(QV$cfa_residual_long),
      modification_indices = safe_df_records(QV$cfa_modification_indices_reporting),
      residual_covariance_diagnostics = safe_df_records(adaptation_residual_all),
      residual_covariance_review = safe_df_records(adaptation_residual_review),
      diagnostic_review_ran = isTRUE(diag_ok),
      diagnostic_summary = safe_df_records(QV$adaptation_diagnostic_summary),
      diagnostic_items = safe_df_records(QV$adaptation_diagnostic_items),
      redevelopment_eligible = isTRUE(QV$adaptation_redevelopment_eligible),
      redevelopment_authorized = isTRUE(redevelopment_authorized),
      redevelopment_decision = clean_scalar(QV$adaptation_redevelopment_decision),
      diagnostic_reason = clean_scalar(QV$adaptation_diagnostic_reason),
      factorability_module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Factorability", , drop = FALSE]
      ),
      efa_module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Exploratory factor analysis", , drop = FALSE]
      ),
      item_reduction_module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Item reduction & refined EFA", , drop = FALSE]
      ),
      cfa_module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Confirmatory factor analysis", , drop = FALSE]
      ),
      diagnostic_module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Adaptation structural diagnostic review", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}

run_adaptation_redevelopment <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal ADAPTATION workbook and try again."
      )),
      input_file = input_file
    ))
  }

  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R",
    "12_factorability.R", "14_efa.R", "16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R", "18B_adaptation_redevelopment.R", "18_cfa.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  if (!isTRUE(qv_is_adaptation())) {
    qv_log(
      "CANNOT ANALYSE", "Adaptation workflow", "Workflow scope",
      "The selected workbook is not configured for the ADAPTATION workflow.",
      "Use this module only for an ADAPTATION project."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(module = "adaptation_redevelopment"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  # Confirm-first safeguard: never run structural exploration before original CFA.
  qv_set_module(
    "Factorability", "SKIPPED",
    "ADAPTATION confirm-first workflow: routine pre-EFA factorability is not part of the original-model pathway.", ""
  )
  qv_set_module(
    "Exploratory factor analysis", "SKIPPED",
    "ADAPTATION confirm-first workflow: EFA is not run before the prespecified original-model CFA.", ""
  )
  qv_set_module(
    "Item reduction & refined EFA", "SKIPPED",
    "ADAPTATION confirm-first workflow: no exploratory item reduction is performed before the original-model CFA.", ""
  )

  dq_ok <- tryCatch(qv_run_data_quality(), error = function(e) FALSE)
  ia_ok <- if (isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(), error = function(e) FALSE) else FALSE

  if (!isTRUE(ia_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(prerequisite = "data_quality_or_item_analysis"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  # Phase 1: original model on protected CFA sample.
  QV$adaptation_cfa_phase <- "ORIGINAL"

  original_cfa_ok <- tryCatch(
    qv_run_cfa(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "CFA", "Original-model CFA technical error",
        "The prespecified original-model CFA encountered a technical error.",
        "Do not enter redevelopment until original-model confirmation is technically complete.",
        conditionMessage(e)
      )
      message("QVAL_ADAPTATION_REDEVELOPMENT_ORIGINAL_CFA_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  if (!isTRUE(original_cfa_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "adaptation_redevelopment",
        phase = "ORIGINAL CFA"
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  original_snapshot <- list(
    decision = clean_scalar(QV$cfa_decision),
    supported = isTRUE(QV$adaptation_original_model_supported),
    status = clean_scalar(QV$adaptation_original_model_status),
    sample_label = clean_scalar(QV$cfa_sample_label),
    sample_status = clean_scalar(QV$cfa_sample_status),
    sample_reason = clean_scalar(QV$cfa_sample_reason),
    response_mode = clean_scalar(QV$cfa_response_mode),
      indicator_type_ledger = safe_df_records(QV$cfa_indicator_type_ledger),
    summary = safe_df_records(QV$cfa_summary),
    fit_summary = safe_df_records(QV$cfa_fit_summary),
      model_admissibility = if(exists("qv307_lavaan_admissibility",mode="function")) qv307_lavaan_admissibility(QV$cfa_fit) else list(status="UNKNOWN",reason="Diagnostic helper unavailable"),
    loadings = safe_df_records(QV$cfa_loadings),
    factor_correlations = safe_df_records(QV$cfa_factor_correlations),
    residuals = safe_df_records(QV$cfa_residual_long),
    modification_indices = safe_df_records(QV$cfa_modification_indices_reporting)
  )

  if (isTRUE(QV$adaptation_original_model_supported)) {
    qv_log(
      "REVIEW", "Adaptation workflow", "Redevelopment not eligible",
      "The prespecified original model is adequately supported.",
      "Do not redevelop a supported established model solely because exploratory tools are available."
    )
    return(write_result(
      "REVIEW_REQUIRED",
      payload = list(
        module = "adaptation_redevelopment",
        workflow_scope = "ADAPTATION / AUTHORIZED REDEVELOPMENT",
        redevelopment_started = FALSE,
        stop_reason = "ORIGINAL MODEL SUPPORTED",
        original = original_snapshot
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  QV$adaptation_original_model_status <- paste0(
    "NOT ADEQUATELY SUPPORTED — ", qv_value(QV$cfa_decision)
  )
  qv_set_module(
    "Confirmatory factor analysis", "REVIEW",
    "Original-model CFA completed but did not provide adequate support for direct scoring.",
    QV$adaptation_original_model_status
  )

  diag_ok <- tryCatch(
    qv_run_adaptation_diagnostic_review(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "Adaptation workflow", "Structural diagnostic review technical error",
        "The original-model CFA completed, but the structural diagnostic review encountered a technical error.",
        "Do not proceed to redevelopment until the diagnostic failure is resolved.",
        conditionMessage(e)
      )
      message("QVAL_ADAPTATION_REDEVELOPMENT_DIAGNOSTIC_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  if (!isTRUE(diag_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "adaptation_redevelopment",
        phase = "STRUCTURAL DIAGNOSTIC",
        original = original_snapshot
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  authorized <- qv_adaptation_redevelopment_authorized()

  if (!isTRUE(authorized)) {
    return(write_result(
      "REVIEW_REQUIRED",
      payload = list(
        module = "adaptation_redevelopment",
        workflow_scope = "ADAPTATION / AUTHORIZED REDEVELOPMENT",
        redevelopment_started = FALSE,
        stop_reason = "REDEVELOPMENT NOT AUTHORIZED",
        original = original_snapshot,
        diagnostic_summary = safe_df_records(QV$adaptation_diagnostic_summary),
        diagnostic_items = safe_df_records(QV$adaptation_diagnostic_items),
        redevelopment_eligible = isTRUE(QV$adaptation_redevelopment_eligible),
        redevelopment_authorized = FALSE,
        redevelopment_decision = clean_scalar(QV$adaptation_redevelopment_decision)
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  # Preserve the original CFA before any exploratory redevelopment.
  qv_adaptation_snapshot_original_cfa()

  # Phase 2: development subset only.
  fa_ok <- tryCatch(
    qv_run_factorability(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "Factorability", "Redevelopment factorability technical error",
        "Authorized redevelopment could not complete factorability assessment.",
        "Do not proceed to EFA until the technical/data issue is resolved.",
        conditionMessage(e)
      )
      FALSE
    }
  )

  if (!isTRUE(fa_ok) || identical(qv_value(QV$factorability_decision), "CANNOT ANALYSE")) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "adaptation_redevelopment",
        phase = "REDEVELOPMENT FACTORABILITY",
        original = original_snapshot,
        redevelopment_authorized = TRUE,
        factorability_summary = safe_df_records(QV$factorability_summary)
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  efa_ok <- tryCatch(
    qv_run_efa(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "EFA", "Redevelopment EFA technical error",
        "Authorized redevelopment EFA encountered a technical error.",
        "Resolve the redevelopment error before revised confirmation.",
        conditionMessage(e)
      )
      FALSE
    }
  )

  if (!isTRUE(efa_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "adaptation_redevelopment",
        phase = "REDEVELOPMENT EFA",
        original = original_snapshot,
        redevelopment_authorized = TRUE,
        factorability_summary = safe_df_records(QV$factorability_summary)
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  ir_ok <- tryCatch(
    qv_run_item_reduction_refined_efa(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "Item reduction", "Redevelopment sensitivity technical error",
        "Authorized redevelopment sensitivity analysis encountered a technical error.",
        "Do not proceed to revised CFA until the candidate structure is stable.",
        conditionMessage(e)
      )
      FALSE
    }
  )

  if (!isTRUE(ir_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "adaptation_redevelopment",
        phase = "REDEVELOPMENT SENSITIVITY",
        original = original_snapshot,
        redevelopment_authorized = TRUE,
        efa_summary = safe_df_records(QV$efa_summary)
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  revised_map_ok <- qv_adaptation_build_revised_item_map()

  if (!isTRUE(revised_map_ok)) {
    qv_log(
      "CANNOT ANALYSE", "Adaptation workflow", "Revised item map",
      "The exploratory redevelopment completed but a revised item-to-factor map could not be constructed.",
      "Do not run revised CFA until a valid candidate item map exists."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "adaptation_redevelopment",
        phase = "REVISED MAP",
        original = original_snapshot,
        redevelopment_authorized = TRUE
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  # Phase 3: independent revised-model CFA on protected confirmation subset.
  QV$adaptation_cfa_phase <- "REVISED"

  revised_cfa_ok <- tryCatch(
    qv_run_cfa(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "CFA", "Revised-model CFA technical error",
        "The redeveloped candidate could not be independently confirmed.",
        "Do not establish revised scoring; resolve the confirmation error or collect additional confirmation data.",
        conditionMessage(e)
      )
      message("QVAL_ADAPTATION_REDEVELOPMENT_REVISED_CFA_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  revised_snapshot <- list(
    decision = clean_scalar(QV$cfa_decision),
    supported = isTRUE(QV$adaptation_revised_model_supported),
    status = clean_scalar(QV$adaptation_revised_model_status),
    sample_label = clean_scalar(QV$cfa_sample_label),
    sample_status = clean_scalar(QV$cfa_sample_status),
    sample_reason = clean_scalar(QV$cfa_sample_reason),
    response_mode = clean_scalar(QV$cfa_response_mode),
      indicator_type_ledger = safe_df_records(QV$cfa_indicator_type_ledger),
    summary = safe_df_records(QV$cfa_summary),
    fit_summary = safe_df_records(QV$cfa_fit_summary),
      model_admissibility = if(exists("qv307_lavaan_admissibility",mode="function")) qv307_lavaan_admissibility(QV$cfa_fit) else list(status="UNKNOWN",reason="Diagnostic helper unavailable"),
    loadings = safe_df_records(QV$cfa_loadings),
    factor_correlations = safe_df_records(QV$cfa_factor_correlations),
    residuals = safe_df_records(QV$cfa_residual_long),
    modification_indices = safe_df_records(QV$cfa_modification_indices_reporting)
  )

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()

  status <- if (!isTRUE(revised_cfa_ok) ||
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else {
    "SUPPORTED"
  }

  write_result(
    status,
    payload = list(
      module = "adaptation_redevelopment",
      module_label = "ADAPTATION authorized redevelopment and revised-model CFA",
      workflow_scope = "ADAPTATION / AUTHORIZED REDEVELOPMENT",
      redevelopment_started = TRUE,
      redevelopment_eligible = isTRUE(QV$adaptation_redevelopment_eligible),
      redevelopment_authorized = TRUE,
      redevelopment_decision = clean_scalar(QV$adaptation_redevelopment_decision),
      diagnostic_summary = safe_df_records(QV$adaptation_diagnostic_summary),
      diagnostic_items = safe_df_records(QV$adaptation_diagnostic_items),
      original = original_snapshot,
      factorability_decision = clean_scalar(QV$factorability_decision),
      factorability_summary = safe_df_records(QV$factorability_summary),
      efa_decision = clean_scalar(QV$efa_decision),
      efa_summary = safe_df_records(QV$efa_summary),
      efa_candidate_solutions = safe_df_records(QV$efa_candidate_summary),
      item_reduction_decision = clean_scalar(QV$item_reduction_decision),
      preferred_item_reduction_scenario = clean_scalar(QV$item_reduction_preferred_scenario),
      item_reduction_summary = safe_df_records(QV$item_reduction_summary),
      item_reduction_scenarios = safe_df_records(QV$item_reduction_scenarios),
      revised_item_map = safe_df_records(QV$adaptation_revised_item_map),
      revised_factor_map = safe_df_records(QV$adaptation_revised_factor_map),
      revised = revised_snapshot,
      original_snapshot_preserved = !is.null(QV$adaptation_original_cfa_snapshot),
      factorability_module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Factorability", , drop = FALSE]
      ),
      efa_module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Exploratory factor analysis", , drop = FALSE]
      ),
      item_reduction_module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Item reduction & refined EFA", , drop = FALSE]
      ),
      cfa_module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Confirmatory factor analysis", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}

run_final_scoring_reliability_core <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal workbook and try again."
      )),
      input_file = input_file
    ))
  }

  # Step 1.8A starts with the NEW workflow. ADAPTATION-specific scoring behavior
  # is tested separately after the NEW scoring/reliability core is stable.
  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R", "12_factorability.R",
    "14_efa.R", "16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R", "18B_adaptation_redevelopment.R", "18_cfa.R",
    "20_final_scoring_reliability.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE

  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  if (isTRUE(qv_is_adaptation())) {
    qv_log(
      "CANNOT ANALYSE", "Final scoring & reliability", "Step 1.8A workflow scope",
      "Step 1.8A is restricted to the NEW workflow scoring core.",
      "Use the dedicated ADAPTATION scoring proof after the NEW scoring core is regression-protected."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "final_scoring_reliability",
        workflow_scope = "NEW only in Step 1.8A"
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  dq_ok <- tryCatch(qv_run_data_quality(), error = function(e) FALSE)
  ia_ok <- if (isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(), error = function(e) FALSE) else FALSE
  fa_ok <- if (isTRUE(ia_ok)) tryCatch(qv_run_factorability(), error = function(e) FALSE) else FALSE
  efa_ok <- if (isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision), "CANNOT ANALYSE")) {
    tryCatch(qv_run_efa(), error = function(e) FALSE)
  } else FALSE
  ir_ok <- if (isTRUE(efa_ok)) tryCatch(qv_run_item_reduction_refined_efa(), error = function(e) FALSE) else FALSE
  cfa_ok <- if (isTRUE(ir_ok)) tryCatch(qv_run_cfa(), error = function(e) FALSE) else FALSE

  if (!isTRUE(cfa_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "final_scoring_reliability",
        prerequisite = "independent_cfa"
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  fs_ok <- tryCatch(
    qv_run_final_scoring_reliability(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "Final scoring & reliability", "Module 7 technical error",
        "Module 7 encountered a technical error.",
        "Earlier module outputs remain available; resolve the technical issue before using final scores.",
        conditionMessage(e)
      )
      message("QVAL_FINAL_SCORING_RELIABILITY_TECHNICAL_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()

  status <- if (!isTRUE(fs_ok) ||
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else {
    "SUPPORTED"
  }

  write_result(
    status,
    payload = list(
      module = "final_scoring_reliability",
      module_label = "Final scoring structure + internal consistency",
      workflow_scope = "NEW",
      final_items = as.list(as.character(QV$final_items)),
      targeted_excluded_items = as.list(as.character(QV$final_targeted_excluded)),
      final_decision_log = safe_df_records(QV$final_decision_log),
      final_cfa_summary = safe_df_records(QV$final_cfa_summary),
      total_score_status = clean_scalar(QV$total_score_status),
      higher_order_summary = safe_df_records(QV$higher_order_summary),
      higher_order_loadings = safe_df_records(QV$higher_order_loadings),
      higher_order_reason = clean_scalar(QV$higher_order_reason),
      final_score_map = safe_df_records(QV$final_score_map),
      unidimensional_scale = isTRUE(QV$unidimensional_scale),
      conditional_scoring_design = isTRUE(QV$conditional_scoring_design),
      conditional_final_items = as.list(as.character(QV$conditional_final_items)),
      conditional_domains = as.list(as.character(QV$conditional_domains)),
      conditional_scoring_summary = safe_df_records(QV$conditional_scoring_summary),
      reliability = safe_df_records(QV$final_reliability),
      item_if_deleted = safe_df_records(QV$final_item_if_deleted),
      scoring_rules = safe_df_records(QV$final_scoring_rules),
      score_distributions = safe_df_records(QV$final_score_distributions),
      scoring_summary = safe_df_records(QV$final_scoring_summary),
      score_output_columns = as.list(names(QV$final_scores)),
      score_output_rows = if (is.data.frame(QV$final_scores)) nrow(QV$final_scores) else 0L,
      module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Final scoring & internal consistency", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}

run_adaptation_scoring_reliability <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal ADAPTATION workbook and try again."
      )),
      input_file = input_file
    ))
  }

  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R",
    "12_factorability.R", "14_efa.R", "16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R", "18B_adaptation_redevelopment.R", "18_cfa.R",
    "20_final_scoring_reliability.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE

  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  if (!isTRUE(qv_is_adaptation())) {
    qv_log(
      "CANNOT ANALYSE", "Final scoring & reliability", "Workflow scope",
      "The selected workbook is not configured for ADAPTATION.",
      "Use final_scoring_reliability for NEW workflow projects."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(module = "adaptation_scoring_reliability"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  dq_ok <- tryCatch(qv_run_data_quality(), error = function(e) FALSE)
  ia_ok <- if (isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(), error = function(e) FALSE) else FALSE

  if (!isTRUE(ia_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(prerequisite = "data_quality_or_item_analysis"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  # Confirm-first ADAPTATION boundary.
  qv_set_module(
    "Factorability", "SKIPPED",
    "ADAPTATION confirm-first workflow: structural exploration is not run before original-model CFA.", ""
  )
  qv_set_module(
    "Exploratory factor analysis", "SKIPPED",
    "ADAPTATION confirm-first workflow: EFA is not run before original-model CFA.", ""
  )
  qv_set_module(
    "Item reduction & refined EFA", "SKIPPED",
    "ADAPTATION confirm-first workflow: item reduction is not run before original-model CFA.", ""
  )

  QV$adaptation_cfa_phase <- "ORIGINAL"

  original_cfa_ok <- tryCatch(
    qv_run_cfa(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "CFA", "Original-model CFA technical error",
        "The original ADAPTATION CFA encountered a technical error.",
        "Final scoring cannot be established until the original model is evaluated.",
        conditionMessage(e)
      )
      FALSE
    }
  )

  if (!isTRUE(original_cfa_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(module = "adaptation_scoring_reliability", phase = "ORIGINAL CFA"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  original_cfa_snapshot <- list(
    supported = isTRUE(QV$adaptation_original_model_supported),
    decision = clean_scalar(QV$cfa_decision),
    status = clean_scalar(QV$adaptation_original_model_status),
    sample_label = clean_scalar(QV$cfa_sample_label),
    fit_summary = safe_df_records(QV$cfa_fit_summary),
      model_admissibility = if(exists("qv307_lavaan_admissibility",mode="function")) qv307_lavaan_admissibility(QV$cfa_fit) else list(status="UNKNOWN",reason="Diagnostic helper unavailable"),
    retained_items = as.list(as.character(QV$cfa_retained_items))
  )

  pathway <- "ORIGINAL MODEL RETAINED"

  if (!isTRUE(QV$adaptation_original_model_supported)) {
    QV$adaptation_original_model_status <- paste0(
      "NOT ADEQUATELY SUPPORTED — ", qv_value(QV$cfa_decision)
    )

    diag_ok <- tryCatch(qv_run_adaptation_diagnostic_review(), error = function(e) FALSE)

    if (!isTRUE(diag_ok)) {
      return(write_result(
        "CANNOT_ANALYSE",
        payload = list(
          module = "adaptation_scoring_reliability",
          phase = "STRUCTURAL DIAGNOSTIC",
          original = original_cfa_snapshot
        ),
        issues = issue_records(),
        input_file = input_file
      ))
    }

    if (!isTRUE(qv_adaptation_redevelopment_authorized())) {
      qv_log(
        "CANNOT ANALYSE", "Final scoring & reliability", "Unresolved adaptation structure",
        "The original model is not adequately supported and exploratory redevelopment is not authorized.",
        "Do not establish final adapted scoring until the measurement structure has been resolved by the researcher."
      )
      return(write_result(
        "CANNOT_ANALYSE",
        payload = list(
          module = "adaptation_scoring_reliability",
          pathway = "ORIGINAL MODEL FAILED — REDEVELOPMENT NOT AUTHORIZED",
          original = original_cfa_snapshot,
          redevelopment_eligible = isTRUE(QV$adaptation_redevelopment_eligible),
          redevelopment_authorized = FALSE
        ),
        issues = issue_records(),
        input_file = input_file
      ))
    }

    # Preserve original confirmation before any exploratory redevelopment.
    qv_adaptation_snapshot_original_cfa()

    fa_ok <- tryCatch(qv_run_factorability(), error = function(e) FALSE)
    efa_ok <- if (isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision), "CANNOT ANALYSE")) {
      tryCatch(qv_run_efa(), error = function(e) FALSE)
    } else FALSE
    ir_ok <- if (isTRUE(efa_ok)) {
      tryCatch(qv_run_item_reduction_refined_efa(), error = function(e) FALSE)
    } else FALSE

    if (!isTRUE(ir_ok)) {
      return(write_result(
        "CANNOT_ANALYSE",
        payload = list(
          module = "adaptation_scoring_reliability",
          phase = "AUTHORIZED REDEVELOPMENT",
          original = original_cfa_snapshot
        ),
        issues = issue_records(),
        input_file = input_file
      ))
    }

    if (!isTRUE(qv_adaptation_build_revised_item_map())) {
      return(write_result(
        "CANNOT_ANALYSE",
        payload = list(
          module = "adaptation_scoring_reliability",
          phase = "REVISED ITEM MAP",
          original = original_cfa_snapshot
        ),
        issues = issue_records(),
        input_file = input_file
      ))
    }

    QV$adaptation_cfa_phase <- "REVISED"

    revised_cfa_ok <- tryCatch(qv_run_cfa(), error = function(e) FALSE)
    if (!isTRUE(revised_cfa_ok) || !isTRUE(QV$adaptation_revised_model_supported)) {
      qv_log(
        "CANNOT ANALYSE", "Final scoring & reliability", "Revised-model confirmation",
        "The redeveloped ADAPTATION model was not independently confirmed.",
        "Do not establish revised scoring."
      )
      return(write_result(
        "CANNOT_ANALYSE",
        payload = list(
          module = "adaptation_scoring_reliability",
          phase = "REVISED CFA",
          original = original_cfa_snapshot,
          revised_decision = clean_scalar(QV$cfa_decision)
        ),
        issues = issue_records(),
        input_file = input_file
      ))
    }

    pathway <- "REVISED MODEL ESTABLISHED"
  }

  fs_ok <- tryCatch(
    qv_run_final_scoring_reliability(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "Final scoring & reliability", "ADAPTATION Module 7 technical error",
        "ADAPTATION final scoring and reliability encountered a technical error.",
        "Do not substitute a new scoring rule; preserve source/manual rules until resolved.",
        conditionMessage(e)
      )
      message("QVAL_ADAPTATION_FINAL_SCORING_TECHNICAL_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()

  status <- if (!isTRUE(fs_ok) ||
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else {
    "SUPPORTED"
  }

  write_result(
    status,
    payload = list(
      module = "adaptation_scoring_reliability",
      module_label = "ADAPTATION final scoring + internal consistency",
      workflow_scope = "ADAPTATION",
      pathway = pathway,
      original = original_cfa_snapshot,
      adaptation_phase = if (qv_adaptation_revised_phase()) "REVISED" else "ORIGINAL",
      original_scoring_method = clean_scalar(qv_get_setting("Original_Scoring_Method", NA_character_)),
      original_total_score_status_setting = clean_scalar(qv_get_setting("Original_Total_Score_Status", NA_character_)),
      adaptation_original_total_score_status = clean_scalar(QV$adaptation_original_total_score_status),
      original_scoring_retained = isTRUE(QV$adaptation_original_scoring_retained),
      revised_scoring_established = isTRUE(QV$adaptation_revised_scoring_established),
      final_items = as.list(as.character(QV$final_items)),
      final_score_map = safe_df_records(QV$final_score_map),
      total_score_status = clean_scalar(QV$total_score_status),
      higher_order_summary = safe_df_records(QV$higher_order_summary),
      higher_order_loadings = safe_df_records(QV$higher_order_loadings),
      higher_order_reason = clean_scalar(QV$higher_order_reason),
      reliability = safe_df_records(QV$final_reliability),
      item_if_deleted = safe_df_records(QV$final_item_if_deleted),
      scoring_rules = safe_df_records(QV$final_scoring_rules),
      score_distributions = safe_df_records(QV$final_score_distributions),
      scoring_summary = safe_df_records(QV$final_scoring_summary),
      score_output_columns = as.list(names(QV$final_scores)),
      score_output_rows = if (is.data.frame(QV$final_scores)) nrow(QV$final_scores) else 0L,
      revised_item_map = safe_df_records(QV$adaptation_revised_item_map),
      revised_factor_map = safe_df_records(QV$adaptation_revised_factor_map),
      module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Final scoring & internal consistency", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}

run_construct_validity_core <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal workbook and try again."
      )),
      input_file = input_file
    ))
  }

  # Step 1.9A stabilizes the NEW workflow first.
  # ADAPTATION-specific construct-validity reuse is tested separately after
  # NEW semantic regression protection is frozen.
  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R", "12_factorability.R",
    "14_efa.R", "16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R", "18B_adaptation_redevelopment.R", "18_cfa.R",
    "20_final_scoring_reliability.R", "22_construct_validity.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE

  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  if (isTRUE(qv_is_adaptation())) {
    qv_log(
      "CANNOT ANALYSE", "Construct validity", "Step 1.9A workflow scope",
      "Step 1.9A is restricted to the NEW workflow construct-validity core.",
      "Use the dedicated ADAPTATION construct-validity proof after NEW construct validity is regression-protected."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "construct_validity",
        workflow_scope = "NEW only in Step 1.9A"
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  dq_ok <- tryCatch(qv_run_data_quality(), error = function(e) FALSE)
  ia_ok <- if (isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(), error = function(e) FALSE) else FALSE
  fa_ok <- if (isTRUE(ia_ok)) tryCatch(qv_run_factorability(), error = function(e) FALSE) else FALSE
  efa_ok <- if (isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision), "CANNOT ANALYSE")) {
    tryCatch(qv_run_efa(), error = function(e) FALSE)
  } else FALSE
  ir_ok <- if (isTRUE(efa_ok)) tryCatch(qv_run_item_reduction_refined_efa(), error = function(e) FALSE) else FALSE
  cfa_ok <- if (isTRUE(ir_ok)) tryCatch(qv_run_cfa(), error = function(e) FALSE) else FALSE
  fs_ok <- if (isTRUE(cfa_ok)) tryCatch(qv_run_final_scoring_reliability(), error = function(e) FALSE) else FALSE

  if (!isTRUE(fs_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "construct_validity",
        prerequisite = "final_scoring_reliability"
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  cv_ok <- tryCatch(
    qv_run_construct_validity(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "Construct validity", "Module 8 technical error",
        "Construct-validity analysis encountered a technical error.",
        "Earlier structural/scoring outputs remain available; resolve the technical issue before interpreting construct validity.",
        conditionMessage(e)
      )
      message("QVAL_CONSTRUCT_VALIDITY_TECHNICAL_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()

  status <- if (!isTRUE(cv_ok) ||
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else {
    "SUPPORTED"
  }

  factor_cor_records <- list()
  if (!is.null(QV$construct_factor_cor) && is.matrix(QV$construct_factor_cor)) {
    fc <- as.data.frame(as.table(QV$construct_factor_cor), stringsAsFactors = FALSE)
    names(fc) <- c("Factor_1", "Factor_2", "Correlation")
    fc <- fc[fc$Factor_1 != fc$Factor_2, , drop = FALSE]
    factor_cor_records <- safe_df_records(fc)
  }

  htmt_matrix_records <- list()
  if (!is.null(QV$construct_htmt_matrix) && is.matrix(QV$construct_htmt_matrix)) {
    hm <- as.data.frame(as.table(QV$construct_htmt_matrix), stringsAsFactors = FALSE)
    names(hm) <- c("Factor_1", "Factor_2", "HTMT")
    htmt_matrix_records <- safe_df_records(hm)
  }

  fornell_matrix_records <- list()
  if (!is.null(QV$construct_fornell_matrix) && is.matrix(QV$construct_fornell_matrix)) {
    fm <- as.data.frame(as.table(QV$construct_fornell_matrix), stringsAsFactors = FALSE)
    names(fm) <- c("Factor_1", "Factor_2", "Value")
    fornell_matrix_records <- safe_df_records(fm)
  }

  write_result(
    status,
    payload = list(
      module = "construct_validity",
      module_label = "Construct validity",
      workflow_scope = "NEW",
      decision = clean_scalar(QV$construct_decision),
      summary = safe_df_records(QV$construct_summary),
      external_hypotheses = safe_df_records(QV$construct_external),
      ave_cr = safe_df_records(QV$construct_ave_cr),
      factor_correlations = factor_cor_records,
      htmt = safe_df_records(QV$construct_htmt),
      htmt_applicability = clean_scalar(QV$construct_htmt_applicability),
      htmt_matrix = htmt_matrix_records,
      fornell_larcker = safe_df_records(QV$construct_fornell),
      fornell_applicability = clean_scalar(QV$construct_fornell_applicability),
      fornell_matrix = fornell_matrix_records,
      correlation_method = clean_scalar(qv_cv_correlation_method()),
      related_measure = clean_scalar(qv_get_setting("Related_Measure_Variable", "")),
      unrelated_measure = clean_scalar(qv_get_setting("Unrelated_Measure_Variable", "")),
      convergent_expected_direction = clean_scalar(qv_get_setting("Convergent_Expected_Direction", "POSITIVE")),
      convergent_min_abs_r = suppressWarnings(as.numeric(qv_get_setting("Convergent_Min_Abs_r", ".30"))),
      discriminant_max_abs_r = suppressWarnings(as.numeric(qv_get_setting("Discriminant_Max_Abs_r", ".20"))),
      bootstrap_iterations = as.integer(qv_cv_num_setting("Construct_Validity_Bootstrap_Iterations", 1000)),
      score_columns = as.list(qv_cv_score_columns()),
      module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Construct validity", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}

run_adaptation_construct_validity <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal ADAPTATION workbook and try again."
      )),
      input_file = input_file
    ))
  }

  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R",
    "12_factorability.R", "14_efa.R", "16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R", "18B_adaptation_redevelopment.R", "18_cfa.R",
    "20_final_scoring_reliability.R", "22_construct_validity.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  if (!isTRUE(qv_is_adaptation())) {
    qv_log(
      "CANNOT ANALYSE", "Construct validity", "Workflow scope",
      "The selected workbook is not configured for ADAPTATION.",
      "Use construct_validity for NEW workflow projects."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(module = "adaptation_construct_validity"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  dq_ok <- tryCatch(qv_run_data_quality(), error=function(e) FALSE)
  ia_ok <- if (isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(), error=function(e) FALSE) else FALSE

  if (!isTRUE(ia_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload=list(prerequisite="data_quality_or_item_analysis"),
      issues=issue_records(),
      input_file=input_file
    ))
  }

  qv_set_module("Factorability","SKIPPED",
                "ADAPTATION confirm-first workflow: no structural exploration before original CFA.","")
  qv_set_module("Exploratory factor analysis","SKIPPED",
                "ADAPTATION confirm-first workflow: no EFA before original CFA.","")
  qv_set_module("Item reduction & refined EFA","SKIPPED",
                "ADAPTATION confirm-first workflow: no item reduction before original CFA.","")

  QV$adaptation_cfa_phase <- "ORIGINAL"
  original_ok <- tryCatch(qv_run_cfa(), error=function(e) FALSE)

  if (!isTRUE(original_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload=list(module="adaptation_construct_validity",phase="ORIGINAL CFA"),
      issues=issue_records(),
      input_file=input_file
    ))
  }

  pathway <- "ORIGINAL MODEL RETAINED"
  original_supported <- isTRUE(QV$adaptation_original_model_supported)

  if (!original_supported) {
    QV$adaptation_original_model_status <- paste0(
      "NOT ADEQUATELY SUPPORTED — ", qv_value(QV$cfa_decision)
    )

    diag_ok <- tryCatch(qv_run_adaptation_diagnostic_review(), error=function(e) FALSE)
    if (!isTRUE(diag_ok) || !isTRUE(qv_adaptation_redevelopment_authorized())) {
      return(write_result(
        "CANNOT_ANALYSE",
        payload=list(
          module="adaptation_construct_validity",
          phase="STRUCTURAL RESOLUTION REQUIRED",
          redevelopment_eligible=isTRUE(QV$adaptation_redevelopment_eligible),
          redevelopment_authorized=isTRUE(qv_adaptation_redevelopment_authorized())
        ),
        issues=issue_records(),
        input_file=input_file
      ))
    }

    qv_adaptation_snapshot_original_cfa()

    fa_ok <- tryCatch(qv_run_factorability(), error=function(e) FALSE)
    efa_ok <- if (isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision),"CANNOT ANALYSE")) {
      tryCatch(qv_run_efa(), error=function(e) FALSE)
    } else FALSE
    ir_ok <- if (isTRUE(efa_ok)) tryCatch(qv_run_item_reduction_refined_efa(), error=function(e) FALSE) else FALSE

    if (!isTRUE(ir_ok) || !isTRUE(qv_adaptation_build_revised_item_map())) {
      return(write_result(
        "CANNOT_ANALYSE",
        payload=list(module="adaptation_construct_validity",phase="AUTHORIZED REDEVELOPMENT"),
        issues=issue_records(),
        input_file=input_file
      ))
    }

    QV$adaptation_cfa_phase <- "REVISED"
    revised_ok <- tryCatch(qv_run_cfa(), error=function(e) FALSE)

    if (!isTRUE(revised_ok) || !isTRUE(QV$adaptation_revised_model_supported)) {
      return(write_result(
        "CANNOT_ANALYSE",
        payload=list(module="adaptation_construct_validity",phase="REVISED CFA"),
        issues=issue_records(),
        input_file=input_file
      ))
    }

    pathway <- "REVISED MODEL ESTABLISHED"
  }

  fs_ok <- tryCatch(qv_run_final_scoring_reliability(), error=function(e) FALSE)

  if (!isTRUE(fs_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload=list(module="adaptation_construct_validity",prerequisite="final_scoring_reliability"),
      issues=issue_records(),
      input_file=input_file
    ))
  }

  cv_ok <- tryCatch(
    qv_run_construct_validity(),
    error=function(e) {
      qv_log(
        "CANNOT ANALYSE","Construct validity","ADAPTATION Module 8 technical error",
        "ADAPTATION construct-validity analysis encountered a technical error.",
        "Do not substitute a generic validity conclusion; preserve the confirmed scoring structure and resolve the technical issue.",
        conditionMessage(e)
      )
      FALSE
    }
  )

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()

  status <- if (!isTRUE(cv_ok) ||
                any(severities %in% c("CANNOT ANALYSE","CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW","REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else {
    "SUPPORTED"
  }

  write_result(
    status,
    payload=list(
      module="adaptation_construct_validity",
      module_label="ADAPTATION construct validity",
      workflow_scope="ADAPTATION",
      pathway=pathway,
      adaptation_phase=if (qv_adaptation_revised_phase()) "REVISED" else "ORIGINAL",
      decision=clean_scalar(QV$construct_decision),
      summary=safe_df_records(QV$construct_summary),
      external_hypotheses=safe_df_records(QV$construct_external),
      ave_cr=safe_df_records(QV$construct_ave_cr),
      htmt=safe_df_records(QV$construct_htmt),
      htmt_applicability=clean_scalar(QV$construct_htmt_applicability),
      fornell_larcker=safe_df_records(QV$construct_fornell),
      fornell_applicability=clean_scalar(QV$construct_fornell_applicability),
      correlation_method=clean_scalar(qv_cv_correlation_method()),
      related_measure=clean_scalar(qv_get_setting("Related_Measure_Variable","")),
      unrelated_measure=clean_scalar(qv_get_setting("Unrelated_Measure_Variable","")),
      final_items=as.list(as.character(QV$final_items)),
      final_score_map=safe_df_records(QV$final_score_map),
      score_columns=as.list(qv_cv_score_columns()),
      original_scoring_retained=isTRUE(QV$adaptation_original_scoring_retained),
      revised_scoring_established=isTRUE(QV$adaptation_revised_scoring_established),
      revised_item_map=safe_df_records(QV$adaptation_revised_item_map),
      revised_factor_map=safe_df_records(QV$adaptation_revised_factor_map),
      module_state=safe_df_records(
        QV$modules[QV$modules$Module=="Construct validity",,drop=FALSE]
      )
    ),
    issues=issue_records(),
    input_file=input_file
  )
}

run_criterion_known_groups_core <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal workbook and try again."
      )),
      input_file = input_file
    ))
  }

  # Module 9 is the first Desktop module promoted to the stable canonical
  # engine. Upstream prerequisites are executed from the same canonical copy
  # so import/settings/provenance behavior is internally consistent.
  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R",
    "04_validate_items.R", "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R", "12_factorability.R",
    "14_efa.R", "16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R", "18B_adaptation_redevelopment.R", "18_cfa.R",
    "20_final_scoring_reliability.R",
    "24_criterion_known_groups.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE

  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  if (isTRUE(qv_is_adaptation())) {
    qv_log(
      "CANNOT ANALYSE", "Criterion & known-groups validity", "Desktop candidate workflow scope",
      "The current Desktop candidate integration proof is restricted to the NEW workflow.",
      "ADAPTATION Module 9 provenance will be validated in a dedicated follow-up gate."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "criterion_known_groups",
        workflow_scope = "NEW only in M9-5A"
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  dq_ok <- tryCatch(qv_run_data_quality(), error = function(e) FALSE)
  ia_ok <- if (isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(), error = function(e) FALSE) else FALSE
  fa_ok <- if (isTRUE(ia_ok)) tryCatch(qv_run_factorability(), error = function(e) FALSE) else FALSE
  efa_ok <- if (isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision), "CANNOT ANALYSE")) {
    tryCatch(qv_run_efa(), error = function(e) FALSE)
  } else FALSE
  ir_ok <- if (isTRUE(efa_ok)) tryCatch(qv_run_item_reduction_refined_efa(), error = function(e) FALSE) else FALSE
  cfa_ok <- if (isTRUE(ir_ok)) tryCatch(qv_run_cfa(), error = function(e) FALSE) else FALSE
  fs_ok <- if (isTRUE(cfa_ok)) tryCatch(qv_run_final_scoring_reliability(), error = function(e) FALSE) else FALSE

  if (!isTRUE(fs_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(
        module = "criterion_known_groups",
        prerequisite = "final_scoring_reliability"
      ),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  cg_ok <- tryCatch(
    qv_run_criterion_known_groups(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "Criterion & known-groups validity", "Module 9 technical error",
        "Criterion/known-groups validity encountered a technical error.",
        "Earlier structural/scoring outputs remain available; resolve the technical issue before interpreting Module 9.",
        conditionMessage(e)
      )
      message("QVAL_CRITERION_KNOWN_GROUPS_TECHNICAL_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()

  status <- if (!isTRUE(cg_ok) &&
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (any(severities %in% c("REVIEW", "REVIEW REQUIRED"))) {
    "REVIEW_REQUIRED"
  } else if (isTRUE(cg_ok)) {
    "SUPPORTED"
  } else {
    "SKIPPED"
  }

  write_result(
    status,
    payload = list(
      module = "criterion_known_groups",
      module_label = "Criterion validity + known-groups validity",
      workflow_scope = "NEW",
      scientific_engine = "QVal Program 1.12.0",

      criterion_decision = clean_scalar(QV$criterion_decision),
      known_groups_decision = clean_scalar(QV$known_groups_decision),
      module_synthesis = clean_scalar(QV$module9_synthesis),
      family_summary = safe_df_records(QV$module9_family_summary),
      summary = safe_df_records(QV$criterion_known_groups_summary),

      criterion_evidence = safe_df_records(QV$criterion_evidence),
      criterion_results = safe_df_records(QV$criterion_results),
      criterion_association_summary = safe_df_records(QV$criterion_association_summary),
      criterion_routing_audit = safe_df_records(QV$criterion_routing_audit),
      criterion_roc_summary = safe_df_records(QV$criterion_roc_summary),
      criterion_roc_thresholds = safe_df_records(QV$criterion_thresholds),
      criterion_ordinal_descriptives = safe_df_records(QV$criterion_ordinal_descriptives),

      known_groups_evidence = safe_df_records(QV$known_groups_evidence),
      known_groups_routing_audit = safe_df_records(QV$known_groups_routing_audit),
      known_groups_results = safe_df_records(QV$known_groups_results),
      known_groups_descriptives = safe_df_records(QV$known_groups_descriptives),

      criterion_variable = clean_scalar(qv_get_setting("Criterion_Variable", "")),
      criterion_type_setting = clean_scalar(qv_get_setting("Criterion_Type", "AUTO")),
      criterion_positive_class = clean_scalar(qv_get_setting("Criterion_Positive_Class", "")),
      criterion_score_direction = clean_scalar(qv_get_setting("Criterion_Score_Direction", "AUTO")),
      criterion_min_auc = qv_cg_num_setting("Criterion_Min_AUC", .70),
      criterion_expected_direction = clean_scalar(qv_get_setting("Criterion_Expected_Direction", "")),
      criterion_min_abs_association = qv_cg_num_setting("Criterion_Min_Abs_Correlation", .30),

      known_groups_variable = clean_scalar(qv_get_setting("Known_Groups_Variable", "")),
      known_groups_design = clean_scalar(qv_get_setting("Known_Groups_Design", "AUTO")),
      known_groups_ordered = clean_scalar(qv_get_setting("Known_Groups_Ordered", "AUTO")),
      known_groups_expected_higher_level = clean_scalar(qv_get_setting("Known_Groups_Expected_Higher_Level", "")),
      known_groups_min_abs_effect = qv_cg_num_setting("Known_Groups_Min_Abs_Effect", .20),

      hypothesis_rows = if (is.data.frame(QV$validity_hypotheses)) nrow(QV$validity_hypotheses) else 0L,
      hypothesis_provenance_trusted = isTRUE(QV$validity_hypothesis_provenance_trusted),

      bootstrap_iterations = as.integer(qv_cg_boot_B()),
      score_columns = as.list(qv_cg_score_columns()),
      module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Criterion & known-groups validity", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}


run_measurement_invariance_core <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(),
      issues = list(list(
        severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
        message = "The selected workbook could not be read.",
        recommended_action = "Select an existing QVal workbook and try again."
      )),
      input_file = input_file
    ))
  }

  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R", "12_factorability.R",
    "14_efa.R", "16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R", "18B_adaptation_redevelopment.R", "18_cfa.R",
    "20_final_scoring_reliability.R",
    "28_measurement_invariance.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(validation_completed = TRUE),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  if (isTRUE(qv_is_adaptation())) {
    qv_log(
      "CANNOT ANALYSE", "Measurement invariance", "V10 Guided workflow scope",
      "The V10 Guided measurement-invariance proof is restricted to the NEW workflow.",
      "Use Manual/Advanced mode for ADAPTATION until its dedicated Guided invariance path is regression-protected."
    )
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(module = "measurement_invariance", workflow_scope = "NEW only in V10"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  dq_ok <- tryCatch(qv_run_data_quality(), error = function(e) FALSE)
  ia_ok <- if (isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(), error = function(e) FALSE) else FALSE
  fa_ok <- if (isTRUE(ia_ok)) tryCatch(qv_run_factorability(), error = function(e) FALSE) else FALSE
  efa_ok <- if (isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision), "CANNOT ANALYSE")) {
    tryCatch(qv_run_efa(), error = function(e) FALSE)
  } else FALSE
  ir_ok <- if (isTRUE(efa_ok)) tryCatch(qv_run_item_reduction_refined_efa(), error = function(e) FALSE) else FALSE
  cfa_ok <- if (isTRUE(ir_ok)) tryCatch(qv_run_cfa(), error = function(e) FALSE) else FALSE
  fs_ok <- if (isTRUE(cfa_ok)) tryCatch(qv_run_final_scoring_reliability(), error = function(e) FALSE) else FALSE

  if (!isTRUE(fs_ok)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload = list(module = "measurement_invariance", prerequisite = "final_scoring_reliability"),
      issues = issue_records(),
      input_file = input_file
    ))
  }

  mi_ok <- tryCatch(
    qv_run_measurement_invariance(),
    error = function(e) {
      qv_log(
        "CANNOT ANALYSE", "Measurement invariance", "V10 technical error",
        "Measurement-invariance analysis encountered a technical error.",
        "Earlier structural/scoring outputs remain available; resolve the technical issue before comparing groups.",
        conditionMessage(e)
      )
      message("QVAL_MEASUREMENT_INVARIANCE_TECHNICAL_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  decision <- clean_scalar(QV$mi_decision)
  decision_upper <- toupper(decision %||% "")
  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()

  supported_level <- grepl("SUPPORTED THROUGH STRICT", decision_upper, fixed = TRUE) ||
    grepl("SUPPORTED THROUGH SCALAR", decision_upper, fixed = TRUE) ||
    grepl("SUPPORTED THROUGH SCALAR/STRONG", decision_upper, fixed = TRUE) ||
    grepl("BINARY JOINT STRONG INVARIANCE SUPPORTED", decision_upper, fixed = TRUE)

  status <- if (!isTRUE(mi_ok) || grepl("CANNOT", decision_upper, fixed = TRUE) ||
                any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (isTRUE(supported_level)) {
    "SUPPORTED"
  } else {
    "REVIEW_REQUIRED"
  }

  write_result(
    status,
    payload = list(
      module = "measurement_invariance",
      module_label = "Group equivalence / measurement invariance",
      workflow_scope = "NEW",
      decision = decision,
      binary_mode = isTRUE(QV$mi_binary_mode),
      continuous_mode = isTRUE(QV$mi_continuous_mode),
      selected_group_variables = as.list(qv_group_equivalence_selected("Measurement_Invariance")),
      category_audit = safe_df_records(QV$mi_category_audit),
      fit_sequence = safe_df_records(QV$mi_fit_sequence),
      fit_changes = safe_df_records(QV$mi_fit_changes),
      constraint_audit = safe_df_records(QV$mi_constraint_audit),
      separate_group_fit = safe_df_records(QV$mi_separate_group_fit),
      summary = safe_df_records(QV$mi_summary),
      conditional_population_n = if (is.null(QV$mi_conditional_population_n)) NULL else QV$mi_conditional_population_n,
      conditional_population_note = clean_scalar(QV$mi_conditional_population_note),
      partial_invariance_automated = FALSE,
      localization_rows = 0L,
      module_state = safe_df_records(
        QV$modules[QV$modules$Module == "Measurement invariance", , drop = FALSE]
      )
    ),
    issues = issue_records(),
    input_file = input_file
  )
}



run_dif_core <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE", payload = list(),
      issues = list(list(severity = "CANNOT ANALYSE", module = "Workbook", check = "Input file",
                         message = "The selected workbook could not be read.",
                         recommended_action = "Select an existing QVal workbook and try again.")),
      input_file = input_file
    ))
  }

  for (f in c(
    "01_utils.R", "02_import.R", "03_validate_setup.R", "04_validate_items.R",
    "05_validate_main_data.R", "06_validate_optional.R",
    "08_data_quality.R", "10_item_analysis.R", "12_factorability.R",
    "14_efa.R", "16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R", "18B_adaptation_redevelopment.R", "18_cfa.R",
    "20_final_scoring_reliability.R",
    "28_measurement_invariance.R", "30_dif.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()
  required_ok <- FALSE; items_ok <- FALSE; main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result("CANNOT_ANALYSE", payload = list(validation_completed = TRUE), issues = issue_records(), input_file = input_file))
  }

  if (isTRUE(qv_is_adaptation())) {
    qv_log("CANNOT ANALYSE", "DIF", "V11 Guided workflow scope",
           "The V11 Guided DIF proof is restricted to the NEW workflow.",
           "Use Manual/Advanced mode for ADAPTATION until its dedicated Guided DIF path is regression-protected.")
    return(write_result("CANNOT_ANALYSE", payload = list(module = "dif", workflow_scope = "NEW only in V11"), issues = issue_records(), input_file = input_file))
  }

  dq_ok <- tryCatch(qv_run_data_quality(), error=function(e) FALSE)
  ia_ok <- if (isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(), error=function(e) FALSE) else FALSE
  fa_ok <- if (isTRUE(ia_ok)) tryCatch(qv_run_factorability(), error=function(e) FALSE) else FALSE
  efa_ok <- if (isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision), "CANNOT ANALYSE")) tryCatch(qv_run_efa(), error=function(e) FALSE) else FALSE
  ir_ok <- if (isTRUE(efa_ok)) tryCatch(qv_run_item_reduction_refined_efa(), error=function(e) FALSE) else FALSE
  cfa_ok <- if (isTRUE(ir_ok)) tryCatch(qv_run_cfa(), error=function(e) FALSE) else FALSE
  fs_ok <- if (isTRUE(cfa_ok)) tryCatch(qv_run_final_scoring_reliability(), error=function(e) FALSE) else FALSE

  if (!isTRUE(fs_ok)) {
    return(write_result("CANNOT_ANALYSE", payload = list(module = "dif", prerequisite = "final_scoring_reliability"), issues = issue_records(), input_file = input_file))
  }

  # Rebuild global invariance context when MI was prespecified. DIF remains estimable
  # as a separate item-level analysis even if full invariance is not supported.
  mi_attempted <- length(qv_group_equivalence_selected("Measurement_Invariance")) > 0
  mi_ok <- if (mi_attempted) tryCatch(qv_run_measurement_invariance(), error=function(e) FALSE) else FALSE

  dif_ok <- tryCatch(
    qv_run_dif(),
    error=function(e) {
      qv_log("CANNOT ANALYSE", "DIF", "V11 technical error",
             "Differential item functioning encountered a technical error.",
             "Earlier final scoring and measurement-invariance outputs remain available; resolve the technical issue before interpreting item fairness.",
             conditionMessage(e))
      message("QVAL_DIF_TECHNICAL_ERROR: ", conditionMessage(e))
      FALSE
    }
  )

  decision <- clean_scalar(QV$dif_decision)
  du <- toupper(decision %||% "")
  severities <- if (nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()
  status <- if (!isTRUE(dif_ok) || grepl("CANNOT|SKIPPED", du) || any(severities %in% c("CANNOT ANALYSE", "CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (identical(du, "NO MATERIAL DIF DETECTED")) {
    "SUPPORTED"
  } else {
    "REVIEW_REQUIRED"
  }

  write_result(
    status,
    payload = list(
      module = "dif",
      module_label = "Differential item functioning",
      workflow_scope = "NEW",
      decision = decision,
      continuous_mode = isTRUE(QV$dif_continuous_mode),
      selected_group_variables = as.list(qv_group_equivalence_selected("DIF")),
      summary = safe_df_records(QV$dif_summary),
      final_results = safe_df_records(QV$dif_final),
      pass1_results = safe_df_records(QV$dif_pass1),
      anchor_exclusions = safe_df_records(QV$dif_anchor_exclusions),
      category_audit = safe_df_records(QV$dif_category_audit),
      invariance_context = safe_df_records(QV$dif_invariance_context),
      measurement_invariance_attempted = isTRUE(mi_attempted),
      measurement_invariance_completed = isTRUE(mi_ok),
      conditional_population_n = if (is.null(QV$dif_conditional_population_n)) NULL else QV$dif_conditional_population_n,
      conditional_population_note = clean_scalar(QV$dif_conditional_population_note),
      fdr_method = "Benjamini-Hochberg within grouping variable and DIF type",
      fdr_alpha = 0.05,
      delta_r2_review = 0.01,
      delta_r2_material = 0.02,
      anchor_purification_passes = 1L,
      automatic_item_deletion = FALSE,
      automatic_category_collapse = FALSE,
      module_state = safe_df_records(QV$modules[QV$modules$Module == "Differential item functioning", , drop=FALSE])
    ),
    issues = issue_records(),
    input_file = input_file
  )
}



run_test_retest_core <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE", payload=list(),
      issues=list(list(severity="CANNOT ANALYSE", module="Workbook", check="Input file",
                       message="The selected workbook could not be read.",
                       recommended_action="Select an existing QVal workbook and try again.")),
      input_file=input_file
    ))
  }

  for (f in c(
    "01_utils.R","02_import.R","03_validate_setup.R","04_validate_items.R",
    "05_validate_main_data.R","06_validate_optional.R",
    "08_data_quality.R","10_item_analysis.R","12_factorability.R",
    "14_efa.R","16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R","18B_adaptation_redevelopment.R","18_cfa.R",
    "20_final_scoring_reliability.R","26_test_retest_agreement.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()
  required_ok <- FALSE; items_ok <- FALSE; main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result("CANNOT_ANALYSE", payload=list(validation_completed=TRUE), issues=issue_records(), input_file=input_file))
  }

  if (isTRUE(qv_is_adaptation())) {
    qv_log("CANNOT ANALYSE","Test-retest reliability & agreement","V12 Guided workflow scope",
           "The V12 Guided test-retest proof is restricted to the NEW workflow.",
           "Use Manual/Advanced mode for ADAPTATION until its dedicated Guided temporal-stability path is regression-protected.")
    return(write_result("CANNOT_ANALYSE",payload=list(module="test_retest_agreement",workflow_scope="NEW only in V12"),issues=issue_records(),input_file=input_file))
  }

  dq_ok <- tryCatch(qv_run_data_quality(),error=function(e)FALSE)
  ia_ok <- if(isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(),error=function(e)FALSE) else FALSE
  fa_ok <- if(isTRUE(ia_ok)) tryCatch(qv_run_factorability(),error=function(e)FALSE) else FALSE
  efa_ok <- if(isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision),"CANNOT ANALYSE")) tryCatch(qv_run_efa(),error=function(e)FALSE) else FALSE
  ir_ok <- if(isTRUE(efa_ok)) tryCatch(qv_run_item_reduction_refined_efa(),error=function(e)FALSE) else FALSE
  cfa_ok <- if(isTRUE(ir_ok)) tryCatch(qv_run_cfa(),error=function(e)FALSE) else FALSE
  fs_ok <- if(isTRUE(cfa_ok)) tryCatch(qv_run_final_scoring_reliability(),error=function(e)FALSE) else FALSE

  if (!isTRUE(fs_ok)) {
    return(write_result("CANNOT_ANALYSE",payload=list(module="test_retest_agreement",prerequisite="final_scoring_reliability"),issues=issue_records(),input_file=input_file))
  }

  qv_validate_optional_modules(input_file)
  tr_ok <- tryCatch(
    qv_run_test_retest_agreement(),
    error=function(e) {
      qv_log("CANNOT ANALYSE","Test-retest reliability & agreement","V12 technical error",
             "Test-retest reliability/agreement encountered a technical error.",
             "The finalized scoring model remains unchanged; resolve the repeated-measures input or technical issue before interpreting temporal stability.",
             conditionMessage(e))
      message("QVAL_TEST_RETEST_TECHNICAL_ERROR: ",conditionMessage(e))
      FALSE
    }
  )

  decision <- clean_scalar(QV$test_retest_decision)
  du <- toupper(decision %||% "")
  severities <- if(nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()
  status <- if(!isTRUE(tr_ok) || grepl("CANNOT|SKIPPED|INVALID|DUPLICATE",du) ||
               any(severities %in% c("CANNOT ANALYSE","CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (identical(du,"SUPPORTED")) {
    "SUPPORTED"
  } else {
    "REVIEW_REQUIRED"
  }

  write_result(
    status,
    payload=list(
      module="test_retest_agreement",
      module_label="Test-retest reliability & agreement",
      workflow_scope="NEW",
      decision=decision,
      reliability=safe_df_records(QV$test_retest_reliability),
      agreement=safe_df_records(QV$test_retest_agreement),
      item_weighted_kappa=safe_df_records(QV$test_retest_item_kappa),
      summary=safe_df_records(QV$test_retest_summary),
      interval_summary=safe_df_records(QV$test_retest_interval_summary),
      icc_model="ICC(A,1) / ICC(2,1): two-way random-effects, absolute agreement, single measurement",
      bootstrap_iterations=qv_tr_boot_B(),
      icc_ci_method="F-based 95% CI (McGraw & Wong, 1996); bootstrap CI secondary",
      sem_definition="SEM(agreement) = sqrt(occasion variance + error variance), two-way ANOVA (de Vet et al., 2006); SEM(consistency) reported alongside",
      mdc95_definition="MDC95 = 1.96 × sqrt(2) × SEM(agreement)",
      mdc95_is_clinical_threshold=FALSE,
      automatic_score_modification=FALSE,
      automatic_item_modification=FALSE,
      module_state=safe_df_records(QV$modules[QV$modules$Module=="Test-retest reliability & agreement",,drop=FALSE])
    ),
    issues=issue_records(),
    input_file=input_file
  )
}



run_responsiveness_core <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE", payload=list(),
      issues=list(list(severity="CANNOT ANALYSE",module="Workbook",check="Input file",
                       message="The selected workbook could not be read.",
                       recommended_action="Select an existing QVal workbook and try again.")),
      input_file=input_file
    ))
  }

  for (f in c(
    "01_utils.R","02_import.R","03_validate_setup.R","04_validate_items.R",
    "05_validate_main_data.R","06_validate_optional.R",
    "08_data_quality.R","10_item_analysis.R","12_factorability.R",
    "14_efa.R","16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R","18B_adaptation_redevelopment.R","18_cfa.R",
    "20_final_scoring_reliability.R","26_test_retest_agreement.R","32_responsiveness.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()
  required_ok <- FALSE; items_ok <- FALSE; main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result("CANNOT_ANALYSE",payload=list(validation_completed=TRUE),issues=issue_records(),input_file=input_file))
  }

  if (isTRUE(qv_is_adaptation())) {
    qv_log("CANNOT ANALYSE","Responsiveness","V13 Guided workflow scope",
           "The V13 Guided responsiveness proof is restricted to the NEW workflow.",
           "Use Manual/Advanced mode for ADAPTATION until its dedicated Guided responsiveness path is regression-protected.")
    return(write_result("CANNOT_ANALYSE",payload=list(module="responsiveness",workflow_scope="NEW only in V13"),issues=issue_records(),input_file=input_file))
  }

  dq_ok <- tryCatch(qv_run_data_quality(),error=function(e)FALSE)
  ia_ok <- if(isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(),error=function(e)FALSE) else FALSE
  fa_ok <- if(isTRUE(ia_ok)) tryCatch(qv_run_factorability(),error=function(e)FALSE) else FALSE
  efa_ok <- if(isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision),"CANNOT ANALYSE")) tryCatch(qv_run_efa(),error=function(e)FALSE) else FALSE
  ir_ok <- if(isTRUE(efa_ok)) tryCatch(qv_run_item_reduction_refined_efa(),error=function(e)FALSE) else FALSE
  cfa_ok <- if(isTRUE(ir_ok)) tryCatch(qv_run_cfa(),error=function(e)FALSE) else FALSE
  fs_ok <- if(isTRUE(cfa_ok)) tryCatch(qv_run_final_scoring_reliability(),error=function(e)FALSE) else FALSE

  if (!isTRUE(fs_ok)) {
    return(write_result("CANNOT_ANALYSE",payload=list(module="responsiveness",prerequisite="final_scoring_reliability"),issues=issue_records(),input_file=input_file))
  }

  qv_validate_optional_modules(input_file)

  # Rebuild V12 measurement-error evidence when 09_TEST_RETEST is available,
  # so candidate MIC can be compared with the same canonical MDC95 definition.
  tr_available <- !is.null(QV$optional$test_retest) && nrow(QV$optional$test_retest)
  tr_ok <- FALSE
  if (tr_available) {
    tr_ok <- tryCatch(qv_run_test_retest_agreement(),error=function(e) {
      qv_log("REVIEW","Responsiveness","V12 measurement-error context unavailable",
             "The test-retest evidence could not be recomputed before responsiveness.",
             "Anchor/distribution-based responsiveness may still be informative, but individual MIC-versus-MDC95 interpretation will be unavailable.",
             conditionMessage(e))
      FALSE
    })
  }

  resp_ok <- tryCatch(
    qv_run_responsiveness(),
    error=function(e) {
      qv_log("CANNOT ANALYSE","Responsiveness","V13 technical error",
             "Responsiveness analysis encountered a technical error.",
             "The finalized questionnaire and V12 results remain unchanged; resolve the longitudinal/anchor input before interpreting change.",
             conditionMessage(e))
      message("QVAL_RESPONSIVENESS_TECHNICAL_ERROR: ",conditionMessage(e))
      FALSE
    }
  )

  decision <- clean_scalar(QV$responsiveness_decision)
  du <- toupper(decision %||% "")
  severities <- if(nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()
  status <- if(!isTRUE(resp_ok) || grepl("CANNOT|SKIPPED|INVALID|DUPLICATE",du) ||
               any(severities %in% c("CANNOT ANALYSE","CANNOT_ANALYSE"))) {
    "CANNOT_ANALYSE"
  } else if (identical(du,"SUPPORTED")) {
    "SUPPORTED"
  } else {
    "REVIEW_REQUIRED"
  }

  authorized_scores <- character()
  if (!is.null(QV$final_score_map) && is.data.frame(QV$final_score_map) && nrow(QV$final_score_map)) {
    authorized_scores <- paste0(
      "Score_",
      vapply(as.character(QV$final_score_map$Domain), qv_cfa_safe_name, character(1))
    )
  }
  total_score_authorized <- identical(as.character(QV$total_score_status %||% ""), "PROVISIONALLY SUPPORTED") &&
    !is.null(QV$final_scores) &&
    is.data.frame(QV$final_scores) &&
    "Score_Total" %in% names(QV$final_scores)
  if (isTRUE(total_score_authorized)) authorized_scores <- unique(c(authorized_scores, "Score_Total"))

  keep_authorized_score_rows <- function(x) {
    if (is.null(x) || !is.data.frame(x) || !nrow(x) || !"Score" %in% names(x)) return(x)
    x[as.character(x$Score) %in% authorized_scores, , drop=FALSE]
  }

  resp_overall_ui <- keep_authorized_score_rows(QV$responsiveness_overall)
  resp_anchor_groups_ui <- keep_authorized_score_rows(QV$responsiveness_anchor_groups)
  resp_mic_ui <- keep_authorized_score_rows(QV$responsiveness_mic)
  resp_summary_ui <- keep_authorized_score_rows(QV$responsiveness_summary)
  tr_reliability_ui <- keep_authorized_score_rows(QV$test_retest_reliability)

  write_result(
    status,
    payload=list(
      module="responsiveness",
      module_label="Responsiveness & meaningful change",
      workflow_scope="NEW",
      decision=decision,
      authorized_scores=as.list(authorized_scores),
      total_score_authorized=isTRUE(total_score_authorized),
      total_score_status=clean_scalar(QV$total_score_status),
      overall=safe_df_records(resp_overall_ui),
      anchor_groups=safe_df_records(resp_anchor_groups_ui),
      mic=safe_df_records(resp_mic_ui),
      summary=safe_df_records(resp_summary_ui),
      anchor_map=safe_df_records(QV$responsiveness_anchor_map),
      test_retest_context_available=isTRUE(tr_available && tr_ok),
      test_retest_reliability=safe_df_records(tr_reliability_ui),
      bootstrap_iterations=qv_resp_boot_B(),
      primary_anchor_comparison="Minimally improved versus Stable",
      minimum_auc=qv_resp_num_setting("Responsiveness_Min_AUC", .70),
      minimum_anchor_correlation=qv_resp_num_setting("Responsiveness_Min_Anchor_Correlation", .30),
      mic_is_sample_dependent_candidate=TRUE,
      mic_is_clinical_cutoff=FALSE,
      mdc95_is_meaningful_change_threshold=FALSE,
      automatic_score_modification=FALSE,
      automatic_item_modification=FALSE,
      module_state=safe_df_records(QV$modules[QV$modules$Module=="Responsiveness & change interpretation",,drop=FALSE])
    ),
    issues=issue_records(),
    input_file=input_file
  )
}



run_interpretability_core <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE", payload=list(),
      issues=list(list(severity="CANNOT ANALYSE",module="Workbook",check="Input file",
                       message="The selected workbook could not be read.",
                       recommended_action="Select an existing QVal workbook and try again.")),
      input_file=input_file
    ))
  }

  for (f in c(
    "01_utils.R","02_import.R","03_validate_setup.R","04_validate_items.R",
    "05_validate_main_data.R","06_validate_optional.R",
    "08_data_quality.R","10_item_analysis.R","12_factorability.R",
    "14_efa.R","16_item_reduction_refined_efa.R",
    "18A_adaptation_diagnostic.R","18B_adaptation_redevelopment.R","18_cfa.R",
    "20_final_scoring_reliability.R","26_test_retest_agreement.R",
    "28_measurement_invariance.R","32_responsiveness.R","34_interpretability.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()
  required_ok <- FALSE; items_ok <- FALSE; main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result("CANNOT_ANALYSE",payload=list(validation_completed=TRUE),issues=issue_records(),input_file=input_file))
  }

  if (isTRUE(qv_is_adaptation())) {
    qv_log("CANNOT ANALYSE","Score interpretability & reference values","V14 Guided workflow scope",
           "The V14 Guided interpretability proof is restricted to the NEW workflow.",
           "Use Manual/Advanced mode for ADAPTATION until its dedicated Guided interpretability path is regression-protected.")
    return(write_result("CANNOT_ANALYSE",payload=list(module="interpretability",workflow_scope="NEW only in V14"),issues=issue_records(),input_file=input_file))
  }

  dq_ok <- tryCatch(qv_run_data_quality(),error=function(e)FALSE)
  ia_ok <- if(isTRUE(dq_ok)) tryCatch(qv_run_item_analysis(),error=function(e)FALSE) else FALSE
  fa_ok <- if(isTRUE(ia_ok)) tryCatch(qv_run_factorability(),error=function(e)FALSE) else FALSE
  efa_ok <- if(isTRUE(fa_ok) && !identical(qv_value(QV$factorability_decision),"CANNOT ANALYSE")) tryCatch(qv_run_efa(),error=function(e)FALSE) else FALSE
  ir_ok <- if(isTRUE(efa_ok)) tryCatch(qv_run_item_reduction_refined_efa(),error=function(e)FALSE) else FALSE
  cfa_ok <- if(isTRUE(ir_ok)) tryCatch(qv_run_cfa(),error=function(e)FALSE) else FALSE
  fs_ok <- if(isTRUE(cfa_ok)) tryCatch(qv_run_final_scoring_reliability(),error=function(e)FALSE) else FALSE
  if (!isTRUE(fs_ok)) {
    return(write_result("CANNOT_ANALYSE",payload=list(module="interpretability",prerequisite="final_scoring_reliability"),issues=issue_records(),input_file=input_file))
  }

  qv_validate_optional_modules(input_file)

  mi_requested <- length(qv_group_equivalence_selected("Measurement_Invariance")) > 0L
  mi_ok <- FALSE
  if (mi_requested) {
    mi_ok <- tryCatch(qv_run_measurement_invariance(),error=function(e) {
      qv_log("REVIEW","Score interpretability & reference values","Measurement-invariance context unavailable",
             "Requested stratified reference values could not be supported by a completed measurement-invariance analysis.",
             "Overall study-sample reference summaries can still be reported; withhold group-specific references until invariance is resolved.",
             conditionMessage(e))
      FALSE
    })
  }

  tr_available <- !is.null(QV$optional$test_retest) && nrow(QV$optional$test_retest)
  tr_ok <- FALSE
  if (tr_available) tr_ok <- tryCatch(qv_run_test_retest_agreement(),error=function(e)FALSE)

  resp_available <- !is.null(QV$optional$longitudinal) && nrow(QV$optional$longitudinal)
  resp_ok <- FALSE
  if (resp_available) resp_ok <- tryCatch(qv_run_responsiveness(),error=function(e)FALSE)

  int_ok <- tryCatch(
    qv_run_interpretability(),
    error=function(e) {
      qv_log("CANNOT ANALYSE","Score interpretability & reference values","V14 technical error",
             "Score interpretability encountered a technical error.",
             "The finalized questionnaire remains unchanged; resolve the input or technical issue before using reference values.",
             conditionMessage(e))
      FALSE
    }
  )

  authorized_scores <- grep("^Score_", names(QV$final_scores), value=TRUE)
  authorized_scores <- authorized_scores[!grepl("_0_100$",authorized_scores)]

  keep_authorized_score_rows <- function(x) {
    if (is.null(x) || !is.data.frame(x) || !nrow(x) || !"Score" %in% names(x)) return(x)
    x[as.character(x$Score) %in% authorized_scores, , drop=FALSE]
  }

  d_ui <- keep_authorized_score_rows(QV$interpretability_distributions)
  p_ui <- keep_authorized_score_rows(QV$interpretability_percentiles)
  g_ui <- keep_authorized_score_rows(QV$interpretability_group_references)
  c_ui <- keep_authorized_score_rows(QV$interpretability_measurement_context)

  decision <- clean_scalar(QV$interpretability_decision)
  status <- if(!isTRUE(int_ok)) "CANNOT_ANALYSE" else "SUPPORTED"

  write_result(
    status,
    payload=list(
      module="interpretability",
      module_label="Score interpretability & reference values",
      workflow_scope="NEW",
      decision=decision,
      authorized_scores=as.list(authorized_scores),
      distributions=safe_df_records(d_ui),
      percentiles=safe_df_records(p_ui),
      group_references=safe_df_records(g_ui),
      reference_status=safe_df_records(QV$interpretability_reference_status),
      measurement_context=safe_df_records(c_ui),
      summary=safe_df_records(QV$interpretability_summary),
      measurement_invariance_requested=isTRUE(mi_requested),
      measurement_invariance_completed=isTRUE(mi_ok),
      test_retest_context_available=isTRUE(tr_available && tr_ok),
      responsiveness_context_available=isTRUE(resp_available && resp_ok),
      percentile_interpretation="Empirical study-sample percentile; not a clinical or normative threshold",
      floor_ceiling_review_threshold_percent=15,
      clinical_normative_cutoffs_generated=FALSE,
      automatic_qualitative_labels=FALSE,
      population_norms_claimed=FALSE,
      automatic_score_modification=FALSE,
      module_state=safe_df_records(QV$modules[QV$modules$Module=="Score interpretability & reference values",,drop=FALSE])
    ),
    issues=issue_records(),
    input_file=input_file
  )
}



run_master_report_core <- function(input_file) {
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result(
      "CANNOT_ANALYSE", payload=list(),
      issues=list(list(severity="CANNOT ANALYSE",module="Workbook",check="Input file",
                       message="The selected workbook could not be read.",
                       recommended_action="Select an existing QVal workbook and try again.")),
      input_file=input_file
    ))
  }

  required_runtime <- c("readxl","openxlsx","ggplot2","psych","GPArotation","lavaan","semTools","ordinal","officer","flextable")
  missing_runtime <- required_runtime[!vapply(required_runtime, requireNamespace, logical(1), quietly=TRUE)]
  if (length(missing_runtime)) {
    return(write_result(
      "CANNOT_ANALYSE",
      payload=list(module="master_report", missing_runtime_packages=as.list(missing_runtime)),
      issues=list(list(
        severity="CANNOT ANALYSE", module="Master final report", check="Private runtime dependencies",
        message=paste0("Required reporting package(s) are unavailable: ",paste(missing_runtime,collapse=", "),"."),
        recommended_action="Repair the QVal Desktop private runtime. QVal will not install packages automatically during an end-user report run."
      )),
      input_file=input_file
    ))
  }

  for (f in c(
    "01_utils.R","02_import.R","03_validate_setup.R","04_validate_items.R","05_validate_main_data.R","06_validate_optional.R",
    "07_report.R",
    "08_data_quality.R","09_data_quality_report.R","10_item_analysis.R","11_item_analysis_report.R",
    "12_factorability.R","13_factorability_report.R","14_efa.R","15_efa_report.R",
    "16_item_reduction_refined_efa.R","17_item_reduction_refined_efa_report.R",
    "18A_adaptation_diagnostic.R","18B_adaptation_redevelopment.R",
    "18_cfa.R","19_cfa_report.R","20_final_scoring_reliability.R","21_final_scoring_reliability_report.R",
    "22_construct_validity.R","23_construct_validity_report.R",
    "24_criterion_known_groups.R","25_criterion_known_groups_report.R",
    "26_test_retest_agreement.R","27_test_retest_agreement_report.R",
    "28_measurement_invariance.R","29_measurement_invariance_report.R",
    "30_dif.R","31_dif_report.R","32_responsiveness.R","33_responsiveness_report.R",
    "34_interpretability.R","35_interpretability_report.R","36_master_report.R","37_master_report_output.R"
  )) load_canonical_module(f)

  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()
  required_ok <- FALSE; items_ok <- FALSE; main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()
  if (isTRUE(setup_ok) && isTRUE(items_ok)) try(qv_validate_optional_modules(input_file),silent=TRUE)

  if (!isTRUE(main_ok) || qv_core_blocked()) {
    return(write_result("CANNOT_ANALYSE",payload=list(module="master_report",validation_completed=TRUE),issues=issue_records(),input_file=input_file))
  }
  if (isTRUE(qv_is_adaptation())) {
    qv_log("CANNOT ANALYSE","Master final report","V15 Guided workflow scope",
           "The V15 Guided integrated-report proof is restricted to the NEW workflow.",
           "Use the canonical/manual reporting workflow for ADAPTATION until its complete Guided export path is regression-protected.")
    return(write_result("CANNOT_ANALYSE",payload=list(module="master_report",workflow_scope="NEW only in V15"),issues=issue_records(),input_file=input_file))
  }

  safe_run <- function(expr, label) {
    tryCatch(isTRUE(force(expr)), error=function(e) {
      qv_log("REVIEW","Master final report",paste0(label," pipeline rerun"),
             paste0(label," encountered a technical error during the reproducibility rerun."),
             "The master layer will preserve completed evidence and report the limitation; no scientific decision is silently replaced.",
             conditionMessage(e))
      FALSE
    })
  }
  safe_report <- function(fun, label) {
    tryCatch({ fun(input_file); TRUE }, error=function(e) {
      qv_log("REVIEW","Master final report",paste0(label," supporting output"),
             paste0(label," calculations completed but one or more supporting output files could not be rendered."),
             "The master report will continue using the canonical in-memory results.",
             conditionMessage(e))
      FALSE
    })
  }

  dq_ok <- safe_run(qv_run_data_quality(),"Data quality")
  if (dq_ok) safe_report(qv_write_data_quality_report,"Data quality")

  ia_ok <- if(dq_ok) safe_run(qv_run_item_analysis(),"Item analysis") else FALSE
  if (ia_ok) safe_report(qv_write_item_analysis_report,"Item analysis")

  fa_ok <- if(ia_ok) safe_run(qv_run_factorability(),"Factorability") else FALSE
  if (fa_ok) safe_report(qv_write_factorability_report,"Factorability")

  efa_ok <- if(fa_ok && !identical(qv_value(QV$factorability_decision),"CANNOT ANALYSE")) safe_run(qv_run_efa(),"EFA") else FALSE
  if (efa_ok) safe_report(qv_write_efa_report,"EFA")

  ir_ok <- if(efa_ok) safe_run(qv_run_item_reduction_refined_efa(),"Item reduction") else FALSE
  if (ir_ok) safe_report(qv_write_item_reduction_report,"Item reduction")

  cfa_ok <- if(ir_ok) safe_run(qv_run_cfa(),"Independent CFA") else FALSE
  if (cfa_ok) safe_report(qv_write_cfa_report,"Independent CFA")

  fs_ok <- if(cfa_ok) safe_run(qv_run_final_scoring_reliability(),"Final scoring / reliability") else FALSE
  if (fs_ok) safe_report(qv_write_final_scoring_reliability_report,"Final scoring / reliability")
  if (!fs_ok) {
    return(write_result("CANNOT_ANALYSE",payload=list(module="master_report",prerequisite="final_scoring_reliability"),issues=issue_records(),input_file=input_file))
  }

  construct_ok <- safe_run(qv_run_construct_validity(),"Construct validity")
  if (construct_ok) safe_report(qv_write_construct_validity_report,"Construct validity")

  criterion_ok <- safe_run(qv_run_criterion_known_groups(),"Criterion / known-groups validity")
  if (criterion_ok) safe_report(qv_write_criterion_known_groups_report,"Criterion / known-groups validity")

  tr_ok <- safe_run(qv_run_test_retest_agreement(),"Test-retest reliability")
  if (tr_ok) safe_report(qv_create_test_retest_outputs,"Test-retest reliability")

  mi_ok <- safe_run(qv_run_measurement_invariance(),"Measurement invariance")
  if (mi_ok) safe_report(qv_write_measurement_invariance_report,"Measurement invariance")

  dif_ok <- safe_run(qv_run_dif(),"Differential item functioning")
  if (dif_ok) safe_report(qv_write_dif_report,"Differential item functioning")

  resp_ok <- safe_run(qv_run_responsiveness(),"Responsiveness")
  if (resp_ok) safe_report(qv_write_responsiveness_report,"Responsiveness")

  int_ok <- safe_run(qv_run_interpretability(),"Interpretability")
  if (int_ok) safe_report(qv_write_interpretability_report,"Interpretability")

  master_ok <- safe_run(qv_master_build(),"Master assembly")
  if (!master_ok) {
    fallback <- tryCatch(qv_write_master_docx_fallback(input_file,"Master assembly failed in Guided V15."),error=function(e) NA_character_)
    return(write_result(
      "REVIEW_REQUIRED",
      payload=list(
        module="master_report",
        output_directory=qv_output_dir(input_file),
        fail_soft_word_file=if(is.character(fallback)&&length(fallback)==1L&&!is.na(fallback)&&file.exists(fallback)) fallback else NULL,
        master_layer_recalculates_statistics=FALSE,
        pipeline_rerun_for_reproducibility=TRUE
      ),
      issues=issue_records(),input_file=input_file
    ))
  }

  master_output <- tryCatch(qv_write_master_report(input_file),error=function(e) {
    qv_log("REVIEW","Master final report","Master output renderer",
           "Master evidence assembly completed, but the canonical output renderer encountered a technical error.",
           "Successful formats remain valid; repair the reporting runtime and regenerate missing formats.",
           conditionMessage(e))
    list(excel_file=NA_character_,text_file=NA_character_,word_file=NA_character_,errors=conditionMessage(e),all_created=FALSE)
  })

  outdir <- qv_output_dir(input_file)
  master_paths <- c(
    word=as.character(master_output$word_file %||% NA_character_),
    excel=as.character(master_output$excel_file %||% NA_character_),
    text=as.character(master_output$text_file %||% NA_character_)
  )
  file_records <- lapply(names(master_paths), function(kind) {
    p <- master_paths[[kind]]
    created <- is.character(p)&&length(p)==1L&&!is.na(p)&&file.exists(p)&&file.info(p)$size>0
    list(
      kind=kind,
      file_name=if(created) basename(p) else NULL,
      path=if(created) normalizePath(p,winslash="/",mustWork=TRUE) else NULL,
      size_bytes=if(created) as.numeric(file.info(p)$size) else 0,
      created=isTRUE(created)
    )
  })

  support_files <- if(dir.exists(outdir)) list.files(outdir,recursive=TRUE,full.names=TRUE) else character()
  support_files <- support_files[file.exists(support_files)]
  support_files <- setdiff(normalizePath(support_files,winslash="/",mustWork=FALSE), unname(master_paths[!is.na(master_paths)]))

  status <- if(isTRUE(master_output$all_created)) "SUPPORTED" else "REVIEW_REQUIRED"

  write_result(
    status,
    payload=list(
      module="master_report",
      module_label="Integrated Validation Report & Export",
      workflow_scope="NEW",
      output_directory=normalizePath(outdir,winslash="/",mustWork=FALSE),
      master_files=file_records,
      all_master_files_created=isTRUE(master_output$all_created),
      report_errors=as.list(as.character(master_output$errors %||% character())),
      supporting_output_count=length(support_files),
      master_summary=safe_df_records(QV$master_summary),
      module_decisions=safe_df_records(QV$master_decisions),
      final_score_map=safe_df_records(QV$final_score_map),
      total_score_status=clean_scalar(QV$total_score_status),
      master_layer_recalculates_statistics=FALSE,
      pipeline_rerun_for_reproducibility=TRUE,
      manuscript_ready_methods_results_foundation=TRUE,
      literature_based_discussion_generated=FALSE,
      scientific_authorship_replaced=FALSE,
      guardrails=list(
        "No automatic item deletion",
        "No automatic category collapsing",
        "No MI-driven CFA modification",
        "Percentiles are not population norms",
        "ROC/MIC thresholds are sample-dependent",
        "Master report does not replace scientific authorship"
      ),
      module_state=safe_df_records(QV$modules[QV$modules$Module=="Master final report",,drop=FALSE])
    ),
    issues=issue_records(),input_file=input_file
  )
}


run_revised_posthoc_cfa_core <- function(input_file) {
  qv_desktop_progress("prepare", "Preparing the researcher-specified revised CFA model.")
  if (is.null(input_file) || !nzchar(input_file) || !file.exists(input_file)) {
    return(write_result("CANNOT_ANALYSE", payload=list(), issues=list(list(
      severity="CANNOT ANALYSE", module="Workbook", check="Input file",
      message="The revised post-hoc workbook could not be read.", recommended_action="Rebuild the post-hoc specification and try again."
    )), input_file=input_file))
  }
  for (f in c("01_utils.R","02_import.R","03_validate_setup.R","04_validate_items.R","05_validate_main_data.R","06_validate_optional.R",
              "08_data_quality.R","18A_adaptation_diagnostic.R","18B_adaptation_redevelopment.R","18C_esem.R","18D_revised_posthoc.R","18E_residual_structure_audit.R","18_cfa.R","20_final_scoring_reliability.R","37_master_report_output.R")) load_canonical_module(f)
  qv_reset_state()
  setup_ok <- qv_import_setup(input_file)
  if (isTRUE(setup_ok)) qv_validate_setup()
  required_ok <- FALSE; items_ok <- FALSE; main_ok <- FALSE
  if (isTRUE(setup_ok) && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (isTRUE(required_ok) && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(required_ok) && isTRUE(items_ok) && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()
  if (!isTRUE(main_ok) || qv_core_blocked() || !isTRUE(qv_is_revised_posthoc())) {
    if (!isTRUE(qv_is_revised_posthoc())) qv_log("CANNOT ANALYSE","Post-hoc CFA","Scenario","The materialized workbook is not REVISED_POST_HOC.","Return to the Post-hoc Revision screen and rebuild the model.")
    return(write_result("CANNOT_ANALYSE", payload=list(validation_completed=TRUE), issues=issue_records(), input_file=input_file))
  }
  spec_ok <- tryCatch(qv_validate_revised_posthoc_model(), error=function(e){qv_log("CANNOT ANALYSE","Post-hoc CFA","Revised specification",conditionMessage(e),"Correct the researcher-specified revision.");FALSE})
  cl_ok <- if(isTRUE(spec_ok)) tryCatch(qv_validate_targeted_cross_loadings(), error=function(e){qv_log("CANNOT ANALYSE","Post-hoc CFA","Targeted cross-loadings",conditionMessage(e),"Correct the targeted cross-loading specification.");FALSE}) else FALSE
  if (!isTRUE(spec_ok) || !isTRUE(cl_ok) || qv_core_blocked()) return(write_result("CANNOT_ANALYSE",payload=list(validation_completed=TRUE),issues=issue_records(),input_file=input_file))

  desktop_posthoc_context <- data.frame()
  if(requireNamespace("openxlsx", quietly=TRUE)) {
    desktop_posthoc_context <- tryCatch({
      sheets <- openxlsx::getSheetNames(input_file)
      if("01B_POSTHOC_DESKTOP_CONTEXT" %in% sheets) openxlsx::read.xlsx(input_file, sheet="01B_POSTHOC_DESKTOP_CONTEXT", startRow=5, check.names=FALSE) else data.frame()
    }, error=function(e)data.frame())
  }
  desktop_source_workflow <- if(nrow(desktop_posthoc_context) && "Source_Workflow" %in% names(desktop_posthoc_context)) toupper(as.character(desktop_posthoc_context$Source_Workflow[1])) else "ADAPTATION"
  desktop_run_repeated_split <- !(nrow(desktop_posthoc_context) && "Run_Repeated_Split" %in% names(desktop_posthoc_context) && toupper(as.character(desktop_posthoc_context$Run_Repeated_Split[1])) == "NO")
  desktop_sample_contract <- if(nrow(desktop_posthoc_context) && "Analysis_Sample_Contract" %in% names(desktop_posthoc_context)) as.character(desktop_posthoc_context$Analysis_Sample_Contract[1]) else "FULL_AVAILABLE_SAMPLE"

  qv_desktop_progress("score", "Preparing scored indicators for the revised model.")
  dq_ok <- tryCatch(qv_run_data_quality(), error=function(e){qv_log("CANNOT ANALYSE","Data quality","Post-hoc prerequisite",conditionMessage(e),"Review the imported item metadata and data.");FALSE})
  if(!isTRUE(dq_ok)) return(write_result("CANNOT_ANALYSE",payload=list(prerequisite="data_quality"),issues=issue_records(),input_file=input_file))

  qv_desktop_progress("estimate", "Estimating the researcher-specified post-hoc CFA.")
  cfa_error <- NULL
  cfa_ok <- tryCatch(qv_run_cfa(), error=function(e){cfa_error <<- conditionMessage(e); qv_log("CANNOT ANALYSE","Post-hoc CFA","Estimation",conditionMessage(e),"Review the revised specification and model admissibility.");FALSE})

  # Desktop scientific contract: the one-time researcher-specified revision must be
  # reported as evidence exactly as fitted. Canonical 1.14.1 may revert its internal
  # active model to the baseline revised CFA when a refinement is "not supported".
  # That automatic active-model choice is appropriate for the canonical pipeline, but
  # the Desktop Post-hoc Results screen must not silently substitute a different model.
  # Therefore the adapter exposes the fitted refined model (when available) without
  # changing any canonical estimation rule or threshold.
  researcher_specified_fit_used <- FALSE
  if (isTRUE(cfa_ok) && isTRUE(QV$cfa_posthoc_model_refinement) && !is.null(QV$cfa_refined_fit_summary) && is.data.frame(QV$cfa_refined_fit_summary) && nrow(QV$cfa_refined_fit_summary)) {
    QV$cfa_fit_summary <- QV$cfa_refined_fit_summary
    if(!is.null(QV$cfa_refined_fit) && inherits(QV$cfa_refined_fit,"lavaan")) {
      rfit <- QV$cfa_refined_fit
      retained <- as.character(QV$revised_posthoc_map$Item)
      item_domain <- setNames(as.character(QV$revised_posthoc_map$Revised_Factor),retained)
      QV$cfa_fit <- rfit
      QV$cfa_loadings <- qv_cfa_extract_loadings(rfit,item_domain)
      QV$cfa_primary_loadings <- QV$cfa_loadings
      if(nrow(QV$cfa_primary_loadings)) {
        pf <- as.character(QV$revised_posthoc_map$Revised_Factor[match(QV$cfa_primary_loadings$Item,QV$revised_posthoc_map$Item)])
        keep_primary <- QV$cfa_primary_loadings$Factor == vapply(pf,qv_cfa_safe_name,character(1))
        QV$cfa_primary_loadings <- QV$cfa_primary_loadings[keep_primary,,drop=FALSE]
      }
      QV$cfa_factor_correlations <- qv_cfa_extract_factor_correlations(rfit)
      QV$cfa_targeted_cross_loading_estimates <- qv_extract_targeted_cross_loading_estimates(rfit)
      rr <- qv_cfa_extract_residuals(rfit); QV$cfa_residual_matrix <- rr$matrix; QV$cfa_residual_long <- rr$long; QV$cfa_residual_long_reporting <- rr$long
      QV$cfa_modification_indices <- qv_cfa_extract_mi(rfit,retained); QV$cfa_modification_indices_reporting <- QV$cfa_modification_indices
      local_rc <- qv_cfa_local_residual_review(QV$cfa_modification_indices,QV$cfa_residual_long,item_domain)
      QV$cfa_residual_covariance_diagnostics <- local_rc$all; QV$cfa_residual_covariance_review <- local_rc$review
      researcher_specified_fit_used <- TRUE
    } else {
      QV$cfa_loadings <- data.frame(); QV$cfa_primary_loadings <- data.frame(); QV$cfa_factor_correlations <- data.frame(); QV$cfa_residual_covariance_diagnostics <- data.frame(); QV$cfa_residual_covariance_review <- data.frame()
    }
  }
  severities <- if(nrow(QV$issues)) toupper(as.character(QV$issues$Severity)) else character()
  status <- if(!isTRUE(cfa_ok) || any(severities %in% c("CANNOT ANALYSE","CANNOT_ANALYSE"))) "CANNOT_ANALYSE" else if(any(severities %in% c("REVIEW","REVIEW REQUIRED"))) "REVIEW_REQUIRED" else "SUPPORTED"

  # P3: derive revised-model diagnostics from the already fitted researcher-specified model.
  # These are evidence layers only; no additional model modification is selected or applied.
  posthoc_esem_ok <- FALSE; posthoc_esem_error <- NULL; posthoc_esem_fit_summary <- data.frame(); posthoc_esem_loadings <- data.frame(); posthoc_esem_crossloading_signals <- data.frame()
  if (isTRUE(cfa_ok) && !is.null(QV$cfa_loadings) && is.data.frame(QV$cfa_loadings) && nrow(QV$cfa_loadings)) {
    qv_desktop_progress("esem", "Running Post-hoc ESEM structural-sensitivity diagnostics.")
    # Use the canonical QVal 1.14.1 REVISED_POST_HOC ESEM pathway directly.
    # Do not duplicate target construction / estimator selection in the Desktop adapter.
    posthoc_esem_is_mixed <- qv_has_continuous_and_categorical(as.character(QV$revised_posthoc_map$Item))
    posthoc_esem_ok <- if(posthoc_esem_is_mixed) {
      posthoc_esem_error <- "NOT SUPPORTED: Mixed-indicator target-rotated ESEM has not been numerically validated. Revised Mixed CFA remains available."
      FALSE
    } else tryCatch(qv_run_esem(), error=function(e){ posthoc_esem_error <<- conditionMessage(e); FALSE })
    if (isTRUE(posthoc_esem_ok)) {
      posthoc_esem_fit_summary <- if(!is.null(QV$esem_fit_summary) && is.data.frame(QV$esem_fit_summary)) QV$esem_fit_summary else data.frame()
      posthoc_esem_loadings <- if(!is.null(QV$esem_loadings) && is.data.frame(QV$esem_loadings)) QV$esem_loadings else data.frame()
      posthoc_esem_crossloading_signals <- if(!is.null(QV$esem_crossloading_signals) && is.data.frame(QV$esem_crossloading_signals)) QV$esem_crossloading_signals else data.frame()
    } else if (is.null(posthoc_esem_error) || !nzchar(posthoc_esem_error)) {
      d <- clean_scalar(QV$esem_decision)
      r <- clean_scalar(QV$esem_eligibility_reason)
      posthoc_esem_error <- if(nzchar(d) && nzchar(r)) paste0(d, ": ", r) else if(nzchar(d)) d else if(nzchar(r)) r else "Post-hoc ESEM could not be estimated by the canonical engine."
    }
  }


  # dev.281: an optional ESEM error may be NULL; never pass character(0)
  # into scalar if/else diagnostic conditions.
  posthoc_esem_error_text <- clean_scalar(posthoc_esem_error)
  if(is.null(posthoc_esem_error_text) || !length(posthoc_esem_error_text) || is.na(posthoc_esem_error_text[1L])) posthoc_esem_error_text <- ""
  posthoc_esem_status <- if(isTRUE(posthoc_esem_ok)) "ESTIMATED" else if(grepl("NOT SUPPORTED",posthoc_esem_error_text,fixed=TRUE)) "NOT_SUPPORTED" else if(nzchar(posthoc_esem_error_text)) "ESTIMATION_ERROR" else "NOT_AVAILABLE"

  posthoc_esem_factor_map <- if (!is.null(QV$revised_posthoc_map) && is.data.frame(QV$revised_posthoc_map) && nrow(QV$revised_posthoc_map)) data.frame(Item=as.character(QV$revised_posthoc_map$Item),Factor=as.character(QV$revised_posthoc_map$Revised_Factor),stringsAsFactors=FALSE) else data.frame(Item=character(),Factor=character())
  posthoc_esem_items <- if(nrow(posthoc_esem_factor_map)) unique(as.character(posthoc_esem_factor_map$Item)) else character()
  posthoc_esem_diagnostic <- qv_desktop_esem_diagnostic(
    workflow="REVISED_POST_HOC", ok=posthoc_esem_ok, error=posthoc_esem_error, implementation="CANONICAL_QV_RUN_ESEM",
    sample_dat=QV$main_scored, items=posthoc_esem_items, factor_map=posthoc_esem_factor_map,
    fit_summary=posthoc_esem_fit_summary, loadings=posthoc_esem_loadings, signals=posthoc_esem_crossloading_signals
  )
  posthoc_esem_diag_path <- qv_desktop_write_esem_diagnostic(input_file,posthoc_esem_diagnostic,"POSTHOC")

  # P4: canonical repeated-split internal stability of the exact researcher-specified
  # Revised CFA. Canonical qv_run_cfa() may internally revert cfa_model_syntax to a
  # baseline model when it judges a post-hoc refinement unsupported. Desktop must
  # instead audit the fixed specification the researcher actually selected, so restore
  # the refined syntax before invoking the canonical stability routine when available.
  posthoc_stability_ok <- FALSE; posthoc_stability_error <- NULL
  if (isTRUE(desktop_run_repeated_split) && isTRUE(cfa_ok) && !is.null(QV$revised_posthoc_map) && is.data.frame(QV$revised_posthoc_map) && nrow(QV$revised_posthoc_map)) {
    if (isTRUE(researcher_specified_fit_used) && !is.null(QV$cfa_refined_model_syntax) && length(QV$cfa_refined_model_syntax) && nzchar(QV$cfa_refined_model_syntax[1])) {
      QV$cfa_model_syntax <- QV$cfa_refined_model_syntax[1]
    }
    qv_desktop_progress("stability", "Repeated splits: split 0 of 50.")
    # dev.340: progress counter for the 50 repeated 50:50 splits. The canonical loop
    # (18D_revised_posthoc.R) calls qv_revised_posthoc_capture_fit once per half; a
    # temporary counting wrapper reports progress without changing the canonical code.
    qv340_orig_capture <- get("qv_revised_posthoc_capture_fit", envir=.GlobalEnv)
    qv340_calls <- 0L
    assign("qv_revised_posthoc_capture_fit", function(...) {
      res <- qv340_orig_capture(...)
      qv340_calls <<- qv340_calls + 1L
      if (qv340_calls %% 2L == 0L) try(qv_desktop_progress("stability", paste0("Repeated splits: split ", qv340_calls %/% 2L, " of 50.")), silent=TRUE)
      res
    }, envir=.GlobalEnv)
    posthoc_stability_ok <- tryCatch(qv_run_revised_posthoc_stability(), error=function(e){ posthoc_stability_error <<- conditionMessage(e); FALSE })
    assign("qv_revised_posthoc_capture_fit", qv340_orig_capture, envir=.GlobalEnv)
  }
  posthoc_stability_feasibility <- if(!is.null(QV$revised_posthoc_stability_feasibility) && is.data.frame(QV$revised_posthoc_stability_feasibility)) QV$revised_posthoc_stability_feasibility else data.frame()
  posthoc_model_stability <- if(!is.null(QV$revised_posthoc_model_stability) && is.data.frame(QV$revised_posthoc_model_stability)) QV$revised_posthoc_model_stability else data.frame()
  posthoc_item_stability <- if(!is.null(QV$revised_posthoc_item_stability) && is.data.frame(QV$revised_posthoc_item_stability)) QV$revised_posthoc_item_stability else data.frame()
  posthoc_admissibility_summary <- if(!is.null(QV$revised_posthoc_admissibility_summary) && is.data.frame(QV$revised_posthoc_admissibility_summary)) QV$revised_posthoc_admissibility_summary else data.frame()

  posthoc_factor_map <- if (!is.null(QV$revised_posthoc_map) && is.data.frame(QV$revised_posthoc_map) && nrow(QV$revised_posthoc_map)) data.frame(Factor=as.character(QV$revised_posthoc_map$Revised_Factor),Item=as.character(QV$revised_posthoc_map$Item),stringsAsFactors=FALSE) else data.frame(Factor=character(),Item=character())
  # dev.358: a merged factor is named "F1 + F2" in the revised map, but lavaan fits it as
  # qv_cfa_safe_name("F1 + F2") = "F1_F2". Model-based statistics (AVE, CR, latent r and their
  # CIs) are looked up with the fitted name and relabelled back to the revised-map name.
  ph_safe_map <- posthoc_factor_map
  if (nrow(ph_safe_map)) ph_safe_map$Factor <- qv_cfa_safe_name(ph_safe_map$Factor)
  ph_safe_to_display <- if (nrow(posthoc_factor_map)) { u <- unique(as.character(posthoc_factor_map$Factor)); setNames(u, qv_cfa_safe_name(u)) } else character()
  ph_relabel <- function(x) { x <- as.character(x); y <- unname(ph_safe_to_display[x]); ifelse(is.na(y), x, y) }
  ph_relabel_records <- function(rec) {
    if (!is.list(rec)) return(rec)
    lapply(rec, function(r) { if (is.list(r)) for (nm in intersect(c("Factor","Factor_1","Factor_2"), names(r))) if (length(r[[nm]]) == 1L && !is.na(r[[nm]])) r[[nm]] <- ph_relabel(r[[nm]]); r })
  }
  posthoc_reliability <- data.frame(); posthoc_item_if_deleted <- data.frame(); posthoc_ave_cr <- data.frame(); posthoc_htmt <- data.frame()
  if (nrow(posthoc_factor_map) && !is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample) && nrow(QV$cfa_sample)) {
    rel_rows<-list(); del_rows<-list(); ave_rows<-list()
    for (f in unique(as.character(posthoc_factor_map$Factor))) {
      its<-as.character(posthoc_factor_map$Item[posthoc_factor_map$Factor==f]); cols<-paste0(its,"__SCORED"); cols<-cols[cols %in% names(QV$cfa_sample)]
      if(!length(cols)) next
      dd<-as.data.frame(QV$cfa_sample[,cols,drop=FALSE]); names(dd)<-sub("__SCORED$","",cols); dd[]<-lapply(dd,qv_safe_numeric); its2<-names(dd)
      continuous_mode<-identical(qv_response_mode(its2),"CONTINUOUS")
      rel<-qv_cfa_shared_construct_reliability(dd,ordinal=!continuous_mode,item_types=setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))[names(dd)])
      a<-qv_fs_alpha(dd); a$raw<-rel$alpha; a$item<-qv_cfa_shared_item_diagnostics(dd); oa<-list(alpha=rel$ordinal_alpha); om<-rel$omega
      rel_rows[[length(rel_rows)+1L]]<-data.frame(Factor=f,N_Items=length(its2),Cronbach_Alpha=round(a$raw,4),Standardized_Cronbach_Alpha=round(rel$standardized_alpha,4),Ordinal_Alpha=round(oa$alpha,4),McDonalds_Omega=round(om,4),Omega_Latent_Response=round(rel$omega_latent,4),Reliability_N=rel$n_complete,Omega_Method=rel$omega_method,stringsAsFactors=FALSE)
      if(is.data.frame(a$item)&&nrow(a$item)){z<-a$item;z$Factor<-f;z$Current_Cronbach_Alpha<-round(a$raw,4);z$Change_if_Deleted<-round(z$Alpha_if_Deleted-a$raw,4);del_rows[[length(del_rows)+1L]]<-z}
      ld<-QV$cfa_primary_loadings[QV$cfa_primary_loadings$Factor %in% c(f,qv_cfa_safe_name(f)) & QV$cfa_primary_loadings$Item %in% its2,,drop=FALSE]
      x<-suppressWarnings(as.numeric(ld$Standardized_Loading)); x<-x[is.finite(x)]
      # Shared dev.282 model-aware factor coefficients: identical to Manual.
      if(!exists('qv_model_aware_cache',inherits=FALSE)) {
        qv_model_aware_cache <- tryCatch(
          qv_cfa_shared_model_aware(QV$cfa_fit,ph_safe_map),
          error=function(e){ message('QVAL_MODEL_AWARE_UNAVAILABLE: ',conditionMessage(e)); NULL })
      }
      mr <- if(!is.null(qv_model_aware_cache)) qv_model_aware_cache[[qv_cfa_safe_name(f)]] else NULL
      metric <- function(field) if(!is.null(mr) && length(mr[[field]])==1L && is.finite(mr[[field]])) round(as.numeric(mr[[field]]),4) else NA_real_
      scope <- if(is.null(mr)) 'N/A: model-aware extraction or admissibility failed' else mr$scope
      ave_rows[[length(ave_rows)+1L]]<-data.frame(
        Factor=f,N_Items=length(its2),Loading_Min=if(length(x))min(x) else NA_real_,
        Loading_Max=if(length(x))max(x) else NA_real_,
        AVE=metric('traditional_ave'),CR=metric('traditional_cr'),
        Model_Based_Reliability=metric('model_based_reliability'),
        Unique_Target_Reliability=metric('unique_target_reliability'),
        Target_Factor_Variance_Contribution=metric('target_variance_contribution'),
        Has_Item_Crossloadings=if(is.null(mr))NA else isTRUE(mr$has_item_crossloadings),
        Coefficient_Scale='Model-implied standardized indicator / latent-response',
        Target_Attribution='Unique conditional on other latent factors',
        AVE_CR_Scope=scope,stringsAsFactors=FALSE)
    }
    if(length(rel_rows)) posthoc_reliability<-do.call(rbind,rel_rows); if(length(del_rows)) posthoc_item_if_deleted<-do.call(rbind,del_rows); if(length(ave_rows)) posthoc_ave_cr<-do.call(rbind,ave_rows)
    facs<-unique(as.character(posthoc_factor_map$Factor))
    if(length(facs)>=2L) {
      all_items <- unique(as.character(posthoc_factor_map$Item))
      cols <- paste0(all_items,"__SCORED")
      if(all(cols %in% names(QV$cfa_sample))) {
        dat <- as.data.frame(QV$cfa_sample[,cols,drop=FALSE]); names(dat) <- all_items
        dat[] <- lapply(dat,qv_safe_numeric)
        types <- setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item))[all_items]
        R <- tryCatch(qv_cfa_shared_htmt_matrix(dat,
          ordinal=!identical(qv_response_mode(all_items),"CONTINUOUS"),item_types=types),
          error=function(e) { message("QVAL_POSTHOC_HTMT_UNAVAILABLE: ",conditionMessage(e)); NULL })
        rows_ht <- list()
        for(i in seq_along(facs)) for(j in seq_along(facs)) if(j>i) {
          aa <- as.character(posthoc_factor_map$Item[posthoc_factor_map$Factor==facs[i]])
          bb <- as.character(posthoc_factor_map$Item[posthoc_factor_map$Factor==facs[j]])
          ht <- if(is.null(R)) NA_real_ else qv_cfa_shared_htmt(R,aa,bb)
          rows_ht[[length(rows_ht)+1L]] <- data.frame(Factor_1=facs[i],Factor_2=facs[j],
            HTMT=ht,HTMT_Basis=if(is.null(R)) "NOT ESTIMABLE — see HTMT diagnostics" else as.character(attr(R,"qv_htmt_basis")),stringsAsFactors=FALSE)
        }
        if(length(rows_ht)) posthoc_htmt <- do.call(rbind,rows_ht)
      }
    }
  }
  posthoc_discriminant<-if(!is.null(QV$cfa_factor_correlations)&&is.data.frame(QV$cfa_factor_correlations)&&nrow(QV$cfa_factor_correlations))QV$cfa_factor_correlations else data.frame()
  if(nrow(posthoc_discriminant)) { posthoc_discriminant$Factor_1 <- ph_relabel(posthoc_discriminant$Factor_1); posthoc_discriminant$Factor_2 <- ph_relabel(posthoc_discriminant$Factor_2) }
  if(nrow(posthoc_discriminant)){if(nrow(posthoc_htmt)){key<-paste(posthoc_htmt$Factor_1,posthoc_htmt$Factor_2,sep="|");keyr<-paste(posthoc_discriminant$Factor_1,posthoc_discriminant$Factor_2,sep="|");posthoc_discriminant$HTMT<-posthoc_htmt$HTMT[match(keyr,key)];posthoc_discriminant$HTMT_Basis<-posthoc_htmt$HTMT_Basis[match(keyr,key)]}else posthoc_discriminant$HTMT<-NA_real_;if(nrow(posthoc_ave_cr)){av<-setNames(posthoc_ave_cr$AVE,posthoc_ave_cr$Factor);posthoc_discriminant$AVE_1<-unname(av[as.character(posthoc_discriminant$Factor_1)]);posthoc_discriminant$AVE_2<-unname(av[as.character(posthoc_discriminant$Factor_2)]);posthoc_discriminant$Sqrt_AVE_1<-sqrt(pmax(posthoc_discriminant$AVE_1,0));posthoc_discriminant$Sqrt_AVE_2<-sqrt(pmax(posthoc_discriminant$AVE_2,0))}}
  # dev.332: all bootstrap 95% CIs are computed in one visible step (parallel workers).
  qv_desktop_progress("precision", "Computing bootstrap 95% confidence intervals.")
  if(nrow(posthoc_discriminant)) { posthoc_discriminant$Factor_1 <- qv_cfa_safe_name(posthoc_discriminant$Factor_1); posthoc_discriminant$Factor_2 <- qv_cfa_safe_name(posthoc_discriminant$Factor_2) }
  posthoc_discriminant <- qv292_attach_discriminant_ci(posthoc_discriminant,QV$cfa_fit,ph_safe_map,QV$cfa_sample,
    setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item)),B=200L,seed=295L)
  if(nrow(posthoc_discriminant)) { posthoc_discriminant$Factor_1 <- ph_relabel(posthoc_discriminant$Factor_1); posthoc_discriminant$Factor_2 <- ph_relabel(posthoc_discriminant$Factor_2) }
  posthoc_precision_bundle_dev332 <- qv292_precision_bundle(QV$cfa_fit,ph_safe_map,QV$cfa_sample,
    setNames(toupper(as.character(QV$items$Response_Type)),as.character(QV$items$Item)))
  posthoc_precision_bundle_dev332 <- lapply(posthoc_precision_bundle_dev332, ph_relabel_records)

  # Ensure Post-hoc residual tables retain the same explicit factor labels used elsewhere.
  # qv_cfa_local_residual_review() may return item-pair evidence without Factor_1/Factor_2
  # in the refined-model path, so reconstruct membership from the revised primary map.
  posthoc_factor_lookup <- if(nrow(posthoc_factor_map)) setNames(as.character(posthoc_factor_map$Factor),as.character(posthoc_factor_map$Item)) else character()
  enrich_posthoc_residual_factors <- function(x) {
    if(is.null(x) || !is.data.frame(x) || !nrow(x)) return(x)
    if(!"Factor_1" %in% names(x)) x$Factor_1 <- NA_character_
    if(!"Factor_2" %in% names(x)) x$Factor_2 <- NA_character_
    if("Item_1" %in% names(x)) {
      m1 <- unname(posthoc_factor_lookup[as.character(x$Item_1)])
      replace1 <- is.na(x$Factor_1) | !nzchar(as.character(x$Factor_1))
      x$Factor_1[replace1] <- m1[replace1]
    }
    if("Item_2" %in% names(x)) {
      m2 <- unname(posthoc_factor_lookup[as.character(x$Item_2)])
      replace2 <- is.na(x$Factor_2) | !nzchar(as.character(x$Factor_2))
      x$Factor_2[replace2] <- m2[replace2]
    }
    x
  }
  posthoc_residual_all <- enrich_posthoc_residual_factors(QV$cfa_residual_covariance_diagnostics)
  posthoc_residual_review <- enrich_posthoc_residual_factors(QV$cfa_residual_covariance_review)

  # dev.280 — explicit separation of numerical convergence and admissibility.
  # Retain an inadmissible fitted solution for exploratory evidence, never silently promote it.
  posthoc_admissibility <- tryCatch(qv_revised_posthoc_admissibility(QV$cfa_fit),
    error=function(e) list(Converged=FALSE,Admissible=FALSE,Warning_Text=conditionMessage(e)))
  posthoc_admissible <- isTRUE(posthoc_admissibility$Admissible)
  # The canonical refinement state has three possibilities: supported, under
  # review, or not supported. Only explicit support permits downstream use.
  posthoc_refinement_status <- clean_scalar(QV$cfa_residual_specification_status)
  if(is.null(posthoc_refinement_status) || !length(posthoc_refinement_status) || is.na(posthoc_refinement_status[1L])) posthoc_refinement_status <- ""
  posthoc_refinement_supported <- !isTRUE(QV$cfa_posthoc_model_refinement) ||
    grepl("^POST-HOC REFINEMENT SUPPORTED",posthoc_refinement_status)
  posthoc_downstream_eligible <- isTRUE(cfa_ok) && posthoc_admissible && posthoc_refinement_supported
  if(isTRUE(cfa_ok) && !posthoc_refinement_supported) {
    qv_log("REVIEW","Post-hoc CFA","Refinement decision",
      "Canonical refinement was not explicitly supported; revised model is exploratory evidence only, not a downstream working basis.",
      "Review the baseline vs refined model comparison; do not adopt an unsupported or under-review refinement automatically.")
    status <- "REVIEW_REQUIRED"
  }
  if(isTRUE(cfa_ok) && !posthoc_admissible) {
    qv_log("REVIEW","Post-hoc CFA","Model admissibility",
      "The revised CFA may have converged but is not statistically admissible; it cannot be selected as a working hypothesis-testing basis.",
      "Review factor correlations, latent covariance eigenvalues and residual variances.")
    status <- "REVIEW_REQUIRED"
  }
  # Full reproducibility ledger: deterministic checksum of the actual scored CFA analysis rows.
  posthoc_sample_hash <- NA_character_
  if(!is.null(QV$cfa_sample) && is.data.frame(QV$cfa_sample) && nrow(QV$cfa_sample)) {
    hash_file <- tempfile(fileext=".csv")
    tryCatch({
      utils::write.csv(QV$cfa_sample,hash_file,row.names=FALSE,na="<NA>")
      posthoc_sample_hash <- unname(tools::md5sum(hash_file)[1L])
    },error=function(e) message("QVAL_POSTHOC_SAMPLE_HASH_ERROR: ",conditionMessage(e)))
    unlink(hash_file)
  }
  posthoc_id_column <- qv_get_setting("ID_Variable","ID")
  posthoc_sample_ids <- if(is.data.frame(QV$cfa_sample) && posthoc_id_column %in% names(QV$cfa_sample))
    as.character(QV$cfa_sample[[posthoc_id_column]]) else character()
  posthoc_id_hash <- NA_character_
  if(length(posthoc_sample_ids)) {
    id_file <- tempfile(fileext=".txt")
    writeLines(sort(posthoc_sample_ids,na.last=TRUE),id_file,useBytes=TRUE)
    posthoc_id_hash <- unname(tools::md5sum(id_file)[1L])
    unlink(id_file)
  }
  posthoc_model_syntax <- if(isTRUE(researcher_specified_fit_used) && !is.null(QV$cfa_refined_model_syntax))
    as.character(QV$cfa_refined_model_syntax)[1L] else clean_scalar(QV$cfa_model_syntax)
  posthoc_type_ledger <- if(nrow(posthoc_factor_map)) {
    ix <- match(posthoc_factor_map$Item,as.character(QV$items$Item))
    data.frame(Item=posthoc_factor_map$Item,Factor=posthoc_factor_map$Factor,
      Response_Type=as.character(QV$items$Response_Type[ix]),
      Reverse=as.character(QV$items$Reverse[ix]),stringsAsFactors=FALSE)
  } else data.frame()
  posthoc_fit_variants <- if(inherits(QV$cfa_fit,"lavaan")) {
    tryCatch(qv_cfa_extract_fit(QV$cfa_fit,"Researcher-specified revised CFA",nrow(posthoc_factor_map)),error=function(e)data.frame())
  } else data.frame()
  posthoc_repeated_metadata <- list(requested=isTRUE(desktop_run_repeated_split),B=50L,seed=2026L,
    scope="INTERNAL repeated-split stability; not independent validation")

  qv_desktop_progress("results", "Preparing revised structural fit and diagnostic evidence.")
  fit <- if(!is.null(QV$cfa_fit_summary) && is.data.frame(QV$cfa_fit_summary)) QV$cfa_fit_summary else data.frame()
  if(nrow(fit)) {
    fit$Factors <- if(!is.null(QV$revised_posthoc_map) && is.data.frame(QV$revised_posthoc_map)) length(unique(as.character(QV$revised_posthoc_map$Revised_Factor))) else NA_integer_
  }
  write_result(status, payload=list(
    module="revised_posthoc_cfa", module_label="Post-hoc Revised CFA",
    workflow_scope="REVISED_POST_HOC — one researcher-specified revision",
    source_workflow=desktop_source_workflow, analysis_sample_contract=desktop_sample_contract, repeated_split_requested=isTRUE(desktop_run_repeated_split),
    revised_model_admissible=isTRUE(posthoc_admissible),
    model_admissibility=if(exists("qv307_lavaan_admissibility",mode="function"))qv307_lavaan_admissibility(QV$cfa_fit) else list(status="UNKNOWN",reason="Diagnostic helper unavailable"), revised_model_converged=isTRUE(posthoc_admissibility$Converged),
    revised_model_admissibility=posthoc_admissibility, revised_refinement_supported=isTRUE(posthoc_refinement_supported),
    revised_model_downstream_eligible=isTRUE(posthoc_downstream_eligible),
    revised_model_role="RESEARCHER_SPECIFIED_EXPLORATORY_POSTHOC", model_syntax=posthoc_model_syntax,
    analysis_sample_n=if(is.data.frame(QV$cfa_sample))nrow(QV$cfa_sample) else NA_integer_,
    analysis_sample_hash_md5=posthoc_sample_hash,
    analysis_sample_id_column=posthoc_id_column,
    analysis_sample_ids=posthoc_sample_ids, analysis_sample_id_set_md5=posthoc_id_hash,
    indicator_type_ledger=safe_df_records(posthoc_type_ledger),
    fit_indices_full_numerical=safe_df_records(posthoc_fit_variants), repeated_split_metadata=posthoc_repeated_metadata,
    reverse_scoring_ledger=safe_df_records(QV$reverse_scoring_log),
    statistical_software=list(R=as.character(getRversion()),
      lavaan=if(requireNamespace("lavaan",quietly=TRUE))as.character(utils::packageVersion("lavaan")) else NA_character_,
      psych=if(requireNamespace("psych",quietly=TRUE))as.character(utils::packageVersion("psych")) else NA_character_),
    model_comparison_policy="Original vs Revised descriptive fit only; no automatic nested chi-square difference test if item sets differ or robust difference test not available.",
    posthoc_interpretation_note="Post-hoc refinement is developmental evidence and requires independent validation on new observations.",
    cfa_decision=clean_scalar(QV$cfa_decision), cfa_sample_label=clean_scalar(QV$cfa_sample_label),
    response_mode=clean_scalar(QV$cfa_response_mode), summary=safe_df_records(QV$cfa_summary),
    fit_summary=safe_df_records(fit), loadings=safe_df_records(QV$cfa_loadings), factor_correlations=safe_df_records(QV$cfa_factor_correlations),
    residual_covariance_diagnostics=safe_df_records(posthoc_residual_all), residual_covariance_review=safe_df_records(posthoc_residual_review),
    modification_indices=safe_df_records(QV$cfa_modification_indices_reporting),
    esem_ok=isTRUE(posthoc_esem_ok), esem_status=posthoc_esem_status, esem_error=posthoc_esem_error, esem_fit_summary=safe_df_records(posthoc_esem_fit_summary), esem_model_admissibility=if(isTRUE(posthoc_esem_ok) && exists("qv307_lavaan_admissibility",mode="function"))qv307_lavaan_admissibility(QV$esem_fit) else list(status="NOT ASSESSED",reason="No converged post-hoc ESEM solution"), esem_loadings=safe_df_records(posthoc_esem_loadings), esem_crossloading_signals=safe_df_records(posthoc_esem_crossloading_signals),
    esem_diagnostic_report_path=posthoc_esem_diag_path, esem_diagnostic_audit=posthoc_esem_diagnostic,
    cfa_precision=posthoc_precision_bundle_dev332,
    cfa_reliability=safe_df_records(posthoc_reliability), cfa_item_if_deleted=safe_df_records(posthoc_item_if_deleted), cfa_ave_cr=safe_df_records(posthoc_ave_cr), cfa_discriminant_validity=safe_df_records(posthoc_discriminant),
    repeated_split_ok=isTRUE(posthoc_stability_ok), repeated_split_error=posthoc_stability_error, repeated_split_feasibility=safe_df_records(posthoc_stability_feasibility), repeated_split_model_stability=safe_df_records(posthoc_model_stability), repeated_split_item_stability=safe_df_records(posthoc_item_stability), repeated_split_admissibility=safe_df_records(posthoc_admissibility_summary),
    factor_map=safe_df_records(QV$cfa_factor_map), applied_residual_covariances=safe_df_records(QV$cfa_applied_residual_covariances),
    applied_targeted_cross_loadings=safe_df_records(QV$cfa_applied_targeted_cross_loadings),
    estimation_error=cfa_error, researcher_specified_fit_used=isTRUE(researcher_specified_fit_used), canonical_active_model=clean_scalar(QV$cfa_refinement_active_model), canonical_refinement_outcome=clean_scalar(QV$cfa_residual_specification_status)
  ), issues=issue_records(), input_file=input_file)
}

tryCatch({
  if (!identical(as.character(request$schema_version), "0.4.0")) stop("Unsupported request schema version.", call. = FALSE)
  if (identical(operation, "engine_info")) {
    run_engine_info()
  } else if (identical(operation, "run_module")) {
    module_id <- clean_scalar(request$module_id)
    if (identical(module_id, "data_quality")) {
      run_data_quality(clean_scalar(request$input_file))
    } else if (identical(module_id, "item_analysis")) {
      run_item_analysis(clean_scalar(request$input_file))
    } else if (identical(module_id, "factorability")) {
      run_factorability(clean_scalar(request$input_file))
    } else if (identical(module_id, "efa")) {
      run_efa(clean_scalar(request$input_file))
    } else if (identical(module_id, "cfa")) {
      run_cfa_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "revised_posthoc_cfa")) {
      run_revised_posthoc_cfa_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "adaptation_original_cfa")) {
      run_adaptation_original_cfa(clean_scalar(request$input_file))
    } else if (identical(module_id, "adaptation_redevelopment")) {
      run_adaptation_redevelopment(clean_scalar(request$input_file))
    } else if (identical(module_id, "final_scoring_reliability")) {
      run_final_scoring_reliability_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "adaptation_scoring_reliability")) {
      run_adaptation_scoring_reliability(clean_scalar(request$input_file))
    } else if (identical(module_id, "construct_validity")) {
      run_construct_validity_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "adaptation_construct_validity")) {
      run_adaptation_construct_validity(clean_scalar(request$input_file))
    } else if (identical(module_id, "criterion_known_groups")) {
      run_criterion_known_groups_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "measurement_invariance")) {
      run_measurement_invariance_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "dif")) {
      run_dif_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "test_retest_agreement")) {
      run_test_retest_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "responsiveness")) {
      run_responsiveness_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "interpretability")) {
      run_interpretability_core(clean_scalar(request$input_file))
    } else if (identical(module_id, "master_report")) {
      run_master_report_core(clean_scalar(request$input_file))
    } else {
      write_result("TECHNICAL_ERROR", payload = list(), issues = list(list(
        severity = "TECHNICAL ERROR", module = "Engine adapter", check = "Module",
        message = paste0("Unsupported module: ", module_id %||% "<missing>"),
        recommended_action = "Use a module advertised by engine_info."
      )))
    }
  } else {
    write_result("TECHNICAL_ERROR", payload = list(), issues = list(list(
      severity = "TECHNICAL ERROR", module = "Engine adapter", check = "Operation",
      message = paste0("Unsupported adapter operation: ", operation),
      recommended_action = "Update QVal Desktop or use a supported engine operation."
    )))
  }
}, error = function(e) {
  technical_detail <- conditionMessage(e)
  call_detail <- tryCatch(
    paste(deparse(conditionCall(e)), collapse = " "),
    error = function(...) ""
  )
  write_result("TECHNICAL_ERROR", payload = list(
    technical_exception = technical_detail,
    technical_call = call_detail,
    engine_path_trace = qval_path_trace()
  ), issues = list(list(
    severity = "TECHNICAL ERROR",
    module = "Engine adapter",
    check = "Unhandled adapter error",
    message = paste0(
      "The local statistical engine adapter could not complete the request. ",
      "Technical detail: ", technical_detail
    ),
    recommended_action = paste0(
      "This is usually a software/integration problem rather than a statistical decision. ",
      "Copy the technical details and retry after updating QVal Desktop."
    ),
    technical_detail = technical_detail,
    technical_call = call_detail
  )))
  message("QVAL_ADAPTER_TECHNICAL_ERROR: ", technical_detail)
  if (nzchar(call_detail)) message("QVAL_ADAPTER_CALL: ", call_detail)
  quit(status = 2L)
})
