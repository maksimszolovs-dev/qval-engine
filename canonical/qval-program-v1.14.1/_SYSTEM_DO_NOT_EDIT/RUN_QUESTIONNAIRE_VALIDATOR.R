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
# QUESTIONNAIRE VALIDATOR v1.14.1-rc5
# Input validation + Data Quality + Item Analysis + Factorability + EFA + Item Reduction/Refined EFA
# ==============================================================================
# Student workflow:
#   1) Put the program folder and Excel input in your working folder.
#   2) Run START_QVal.R from the program folder.
#   3) Select the questionnaire Excel file when asked.
#   4) Open QUESTIONNAIRE_VALIDATION_OUTPUT.
# ==============================================================================

qv_find_root <- function() {
  override <- getOption("qval.root.override", NULL)
  if (!is.null(override) && nzchar(as.character(override)[1])) {
    return(normalizePath(as.character(override)[1], winslash = "/", mustWork = TRUE))
  }
  args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", args, value = TRUE)
  if (length(file_arg) > 0L) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]), winslash = "/", mustWork = TRUE)))
  }
  frames <- sys.frames()
  ofiles <- vapply(frames, function(x) if (!is.null(x$ofile)) as.character(x$ofile) else NA_character_, character(1))
  ofiles <- ofiles[!is.na(ofiles)]
  if (length(ofiles) > 0L) return(dirname(normalizePath(tail(ofiles, 1), winslash = "/", mustWork = TRUE)))
  normalizePath(getwd(), winslash = "/", mustWork = TRUE)
}

QV_ROOT <- qv_find_root()
module_files <- c(
  "00_efa_correlation_shared.R",
  "00_efa_parallel_shared.R",
  "00_cfa_shared.R",
  "00_packages.R", "01_utils.R", "02_import.R", "03_validate_setup.R",
  "04_validate_items.R", "05_validate_main_data.R", "06_validate_optional.R",
  "06C_cognitive_pretest.R", "06D_cognitive_pretest_report.R",
  "07_report.R", "08_data_quality.R", "09_data_quality_report.R",
  "10_item_analysis.R", "11_item_analysis_report.R",
  "12_factorability.R", "13_factorability_report.R",
  "14_efa.R", "15_efa_report.R",
  "16_item_reduction_refined_efa.R", "17_item_reduction_refined_efa_report.R",
  "18_cfa.R", "19_cfa_report.R", "18C_esem.R", "19C_esem_report.R", "18D_revised_posthoc.R", "19D_revised_posthoc_report.R", "18E_residual_structure_audit.R", "19E_residual_structure_audit_report.R",
  "18A_adaptation_diagnostic.R", "19A_adaptation_diagnostic_report.R", "18B_adaptation_redevelopment.R",
  "20_final_scoring_reliability.R", "21_final_scoring_reliability_report.R",
  "22_construct_validity.R", "23_construct_validity_report.R",
  "24_criterion_known_groups.R", "25_criterion_known_groups_report.R",
  "26_test_retest_agreement.R", "27_test_retest_agreement_report.R",
  "28_measurement_invariance.R", "29_measurement_invariance_report.R",
  "30_dif.R", "31_dif_report.R",
  "32_responsiveness.R", "33_responsiveness_report.R",
  "34_interpretability.R", "35_interpretability_report.R",
  "36_master_report.R", "37_master_report_output.R"
)

for (f in module_files) {
  p <- file.path(QV_ROOT, "R", f)
  if (!file.exists(p)) stop("Program file is missing: ", p, call. = FALSE)
  source(p, local = .GlobalEnv)
}

qv_prepare_packages()
qv_reset_state()

qv_run_questionnaire_validator <- function(input_file = NULL) {
  qv_reset_state()

  cat("\n============================================================\n")
  cat(" QUESTIONNAIRE VALIDATOR v1.14.1-rc5\n")
  cat(" Workflow-aware NEW/ADAPTATION/REVISED_POST_HOC validation + Cognitive Pretest (Pilot Study) + response-type-aware psychometric core + scoring/reliability + validity + invariance/DIF + responsiveness + interpretability\n")
  cat("============================================================\n\n")

  if (is.null(input_file)) {
    args <- commandArgs(trailingOnly = TRUE)
    xlsx_arg <- args[grepl("\\.xlsx$", args, ignore.case = TRUE)]
    if (length(xlsx_arg) > 0L && file.exists(xlsx_arg[1])) {
      input_file <- xlsx_arg[1]
    } else if (interactive()) {
      cat("Choose your questionnaire Excel file in the file window.\n")
      input_file <- file.choose()
    } else {
      candidate <- file.path(QV_ROOT, "Questionnaire_Validation_Input_Template_v3.xlsx")
      if (file.exists(candidate)) input_file <- candidate
    }
  }

  if (is.null(input_file) || !file.exists(input_file)) {
    stop("No readable Excel input file was supplied.", call. = FALSE)
  }

  input_file <- normalizePath(input_file, winslash = "/", mustWork = TRUE)
  cat("Input file:\n", input_file, "\n\n", sep = "")

  # STEP 0 — input validation ---------------------------------------------------
  setup_ok <- qv_import_setup(input_file)
  if (setup_ok) qv_validate_setup()

  required_ok <- FALSE
  items_ok <- FALSE
  main_ok <- FALSE

  if (setup_ok && !qv_core_blocked()) required_ok <- qv_import_required_data(input_file)
  if (required_ok && !is.null(QV$items)) items_ok <- qv_validate_items()
  if (isTRUE(items_ok) && qv_is_revised_posthoc()) items_ok <- qv_validate_revised_posthoc_model()
  if (isTRUE(items_ok)) items_ok <- qv_validate_targeted_cross_loadings()
  if (required_ok && items_ok && !is.null(QV$main_raw)) main_ok <- qv_validate_main_data()

  if (setup_ok && items_ok) {
    tryCatch(
      qv_validate_optional_modules(input_file),
      error = function(e) qv_log(
        "REVIEW", "Optional modules", "Optional-sheet validation",
        "An optional-sheet validation step encountered a technical problem.",
        "Core validation will continue. Review the optional sheets if you need those analyses.",
        conditionMessage(e)
      )
    )
  }

  input_result <- qv_write_validation_report(input_file)
  input_overall <- input_result$summary$Result[input_result$summary$Metric == "Overall input status"]
  cat("Input validation status: ", input_overall, "\n", sep = "")
  if (qv_core_blocked()) {
    cat("Analysis blocked at input validation. Correct the blocking specification/input issue and rerun; CFA and downstream psychometric modules will not start.\n")
  }

  # PRE-STRUCTURAL OPTIONAL EVIDENCE — Cognitive Pretest (Pilot Study) -------
  cognitive_result <- NULL; cognitive_ok <- FALSE
  if (!qv_core_blocked()) {
    if (!is.null(QV$optional$cognitive) && is.data.frame(QV$optional$cognitive) && nrow(QV$optional$cognitive) > 0L) {
      cat("\nRunning Cognitive Pretest (Pilot Study) Module...\n")
      cognitive_ok <- tryCatch(qv_run_cognitive_pretest(), error=function(e){
        qv_log("REVIEW","Cognitive Pretest (Pilot Study)","Cognitive Pretest (Pilot Study) technical error",
               "Cognitive Pretest (Pilot Study) analysis encountered a technical problem.",
               "Core psychometric analysis will continue; review the pilot-study data and technical message.",conditionMessage(e)); FALSE})
      if (isTRUE(cognitive_ok)) cognitive_result <- tryCatch(qv_write_cognitive_pretest_report(input_file),error=function(e){
        qv_log("REVIEW","Cognitive Pretest (Pilot Study)","Cognitive Pretest (Pilot Study) reporting",
               "Cognitive Pretest (Pilot Study) calculations completed, but one or more output files could not be created.",
               "Review the output folder and technical message.",conditionMessage(e)); NULL})
    }
  }

  # MODULE 1 — data preparation & data quality --------------------------------
  dq_result <- NULL
  dq_ok <- FALSE
  if (main_ok && !qv_core_blocked()) {
    cat("\nRunning Module 1: Data Preparation & Data Quality...\n")
    dq_ok <- tryCatch(
      qv_run_data_quality(),
      error = function(e) {
        qv_log("CANNOT ANALYSE", "Data quality", "Module 1 technical error",
               "Module 1 encountered a technical error.",
               "Input-validation outputs remain available. Send the technical message to the instructor/developer.",
               conditionMessage(e))
        FALSE
      }
    )

    if (isTRUE(dq_ok)) {
      dq_result <- tryCatch(
        qv_write_data_quality_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "Data quality", "Module 1 reporting",
                 "Data-quality calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Data preparation & data quality", "SKIPPED",
                  "Core input data are not ready for analysis.", "")
  }

  # MODULE 2 — item analysis ----------------------------------------------------
  ia_result <- NULL
  ia_ok <- FALSE
  if (isTRUE(dq_ok)) {
    cat("Running Module 2: Item Analysis...\n")
    ia_ok <- tryCatch(
      qv_run_item_analysis(),
      error = function(e) {
        qv_log("CANNOT ANALYSE", "Item analysis", "Module 2 technical error",
               "Module 2 encountered a technical error.",
               "Module 1 outputs remain available. Send the technical message to the instructor/developer.",
               conditionMessage(e))
        FALSE
      }
    )

    if (isTRUE(ia_ok)) {
      ia_result <- tryCatch(
        qv_write_item_analysis_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "Item analysis", "Module 2 reporting",
                 "Item-analysis calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Item analysis", "SKIPPED", "Module 1 did not complete successfully.", "")
  }

  # STRUCTURAL WORKFLOW --------------------------------------------------------
  fa_result <- NULL; fa_ok <- FALSE
  efa_result <- NULL; efa_ok <- FALSE
  ir_result <- NULL; ir_ok <- FALSE
  cfa_result <- NULL; cfa_ok <- FALSE
  esem_result <- NULL; esem_ok <- FALSE
  diag_result <- NULL; diag_ok <- FALSE
  revised_cfa_result <- NULL

  if (qv_core_blocked()) {
    # rc9 hard input gate: do not enter NEW/ADAPTATION structural workflows
    # when core input validation has already declared the run non-analysable.
    qv_set_module("Factorability", "SKIPPED", "Input validation blocked psychometric analysis before structural modelling.", "")
    qv_set_module("Exploratory factor analysis", "SKIPPED", "Input validation blocked psychometric analysis before structural modelling.", "")
    qv_set_module("Item reduction & refined EFA", "SKIPPED", "Input validation blocked psychometric analysis before structural modelling.", "")
    qv_set_module("Confirmatory factor analysis", "SKIPPED", "Input validation blocked psychometric analysis before CFA.", "")
  } else if (qv_is_revised_posthoc()) {
    cat("\nScientific workflow: REVISED_POST_HOC — evaluate a researcher-specified revised candidate model as post-hoc development, not independent confirmation.\n")
    qv_set_module("Factorability", "SKIPPED", "REVISED_POST_HOC starts from a manually revised factor specification; factorability is not repeated.", "")
    qv_set_module("Exploratory factor analysis", "SKIPPED", "REVISED_POST_HOC does not repeat EFA.", "")
    qv_set_module("Item reduction & refined EFA", "SKIPPED", "Item inclusion and revised factor assignments were entered manually in 01A_REVISED_POST_HOC_MODEL.", "")
    cat("Running Structural Module: Post-hoc developmental CFA of revised candidate model...\n")
    cfa_ok <- tryCatch(qv_run_cfa(), error=function(e){qv_log("CANNOT ANALYSE","CFA","REVISED_POST_HOC CFA technical error","The revised post-hoc CFA encountered a technical error.","Review the revised specification and technical message.",conditionMessage(e));FALSE})
    if(isTRUE(cfa_ok) && !is.null(QV$cfa_summary) && nrow(QV$cfa_summary)>0L) cfa_result <- tryCatch(qv_write_cfa_report(input_file),error=function(e)NULL)
    if(isTRUE(cfa_ok)) {
      cat("Running Residual Structure Audit...\n")
      ra_ok <- tryCatch(qv_run_residual_structure_audit(),error=function(e){qv_log("REVIEW","CFA","Residual structure audit technical error","The CFA completed, but the residual-structure audit encountered a technical error.","Continue with the CFA/repeated-split evidence and review the technical message.",conditionMessage(e));FALSE})
      if(isTRUE(ra_ok)) tryCatch(qv_write_residual_structure_audit_report(input_file),error=function(e){qv_log("REVIEW","CFA","Residual structure audit reporting","Residual-structure calculations completed, but the audit workbook/heatmap could not be written.","Review the technical message.",conditionMessage(e));NULL})
      cat("Running Post-hoc ESEM Structural Representation (routine in REVISED_POST_HOC)...\n")
      esem_ok <- tryCatch(qv_run_esem(), error=function(e) {
        qv_log("REVIEW","ESEM","Technical error","Post-hoc ESEM structural representation encountered a technical error.",
               "Keep the researcher-specified revised CFA as the active provisional scoring model and review the technical message.",conditionMessage(e)); FALSE})
      if(isTRUE(esem_ok)) {
        tryCatch(qv_revised_posthoc_loading_candidates(),error=function(e){
          qv_log("REVIEW","ESEM","Candidate classification","ESEM was estimated but cross-loading/reassignment candidate classification failed.","Review the technical message; no model change was made.",conditionMessage(e));NULL})
        esem_result <- tryCatch(qv_write_esem_report(input_file),error=function(e) {
          qv_log("REVIEW","ESEM","Reporting","Post-hoc ESEM calculations completed, but the ESEM workbook could not be created.",
                 "The Master Report may still contain the available in-memory ESEM results.",conditionMessage(e)); NULL})
      } else {
        QV$revised_crossloading_candidates <- data.frame()
        QV$revised_reassignment_candidates <- data.frame()
      }
      QV$revised_residual_candidates <- tryCatch(qv_revised_posthoc_residual_candidates(),error=function(e)data.frame())
      cat("Running Repeated-Split Internal Stability Check for the revised CFA...\n")
      st_ok <- tryCatch(qv_run_revised_posthoc_stability(),error=function(e){qv_log("REVIEW","Repeated-split internal stability","Technical error","The post-hoc CFA completed, but repeated-split stability encountered a technical error.","Keep the full-sample revised CFA as post-hoc developmental evidence; independent confirmation remains required.",conditionMessage(e));FALSE})
      tryCatch(qv_write_revised_posthoc_report(input_file),error=function(e){qv_log("REVIEW","Repeated-split internal stability","Reporting","The stability analysis completed or was assessed for feasibility, but its technical workbook could not be written.","Review the technical message.",conditionMessage(e));NULL})
    }
  } else if (qv_is_adaptation()) {
    cat("\nScientific workflow: ADAPTATION — confirm the established original model before any EFA.\n")
    qv_set_module("Factorability", "SKIPPED", "ADAPTATION confirm-first workflow: routine pre-EFA factorability is not part of the supported original-model pathway.", "")
    qv_set_module("Exploratory factor analysis", "SKIPPED", "ADAPTATION confirm-first workflow: EFA is not run before the prespecified original-model CFA.", "")
    qv_set_module("Item reduction & refined EFA", "SKIPPED", "ADAPTATION confirm-first workflow: no exploratory item reduction is performed before the original-model CFA.", "")

    QV$adaptation_cfa_phase <- "ORIGINAL"
    cat("Running Structural Module: Original-model Confirmatory Factor Analysis...\n")
    cfa_ok <- tryCatch(
      qv_run_cfa(),
      error = function(e) {
        qv_log("CANNOT ANALYSE", "CFA", "Original-model CFA technical error",
               "The prespecified original-model CFA encountered a technical error.",
               "Earlier module outputs remain available. Review the technical message; do not launch exploratory redevelopment solely because of a technical failure.",
               conditionMessage(e))
        FALSE
      }
    )
    if ((isTRUE(cfa_ok) && !is.null(QV$cfa_summary) && nrow(QV$cfa_summary) > 0L)) {
      cfa_result <- tryCatch(
        qv_write_cfa_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "CFA", "Original-model CFA reporting",
                 "Original-model CFA calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    } else if (isTRUE(QV$cfa_not_feasible) && !is.null(QV$cfa_unavailable_summary) && nrow(QV$cfa_unavailable_summary) > 0L) {
      cfa_result <- tryCatch(qv_write_cfa_unavailable_report(input_file), error=function(e) NULL)
    }

    # v1.14.0 — every successfully estimated ADAPTATION CFA is followed by a
    # student-facing Structural Diagnostic Review. The review creates explicit
    # candidate tables for residual covariance/local dependence, cross-loadings
    # and possible reassignment. It never changes the model automatically.
    if (isTRUE(cfa_ok)) {
      cat("Running Structural Diagnostic Review: residual covariance, cross-loading and reassignment candidates...\n")
      diag_ok <- tryCatch(
        qv_run_adaptation_diagnostic_review(),
        error=function(e) {
          qv_log("REVIEW", "Adaptation workflow", "Structural diagnostic review technical error",
                 "The original-model CFA completed, but the structural diagnostic review encountered a technical error.",
                 "CFA and other calculable outputs remain available; no model modification was made.", conditionMessage(e))
          FALSE
        }
      )
      if (isTRUE(diag_ok) && !is.null(QV$adaptation_diagnostic_summary) && nrow(QV$adaptation_diagnostic_summary)) {
        diag_result <- tryCatch(qv_write_adaptation_diagnostic_report(input_file), error=function(e) {
          qv_log("REVIEW", "Adaptation workflow", "Structural diagnostic review reporting",
                 "The diagnostic review completed, but one or more diagnostic output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e)); NULL
        })
      }
    }

    if (isTRUE(cfa_ok) && !isTRUE(QV$adaptation_original_model_supported)) {
      QV$adaptation_original_model_status <- paste0("NOT ADEQUATELY SUPPORTED — ", qv_value(QV$cfa_decision))
      QV$adaptation_full_diagnostic_mode <- TRUE
      qv_set_module("Confirmatory factor analysis", "REVIEW",
                    "Original-model CFA completed on the full adaptation sample but the established structure was not adequately supported.",
                    QV$adaptation_original_model_status)
      qv_log("REVIEW", "Adaptation workflow", "Next scientific decision",
             "The established structure was not adequately supported. QVal has localized possible structural problems, but it has not modified the model.",
             "Review the residual covariance, cross-loading and reassignment candidate tables together with item content. Researcher-led changes should be evaluated in a separate REVISED_POST_HOC analysis; substantial redevelopment may instead justify a NEW analysis.")
      # cfa_ok means the CFA was estimated successfully, not that the structure
      # was scientifically supported. TRUE allows transparent diagnostic
      # reliability/validity outputs to continue where v1.13 semantics permit.
      cfa_ok <- TRUE
    } else if (isTRUE(cfa_ok)) {
      QV$adaptation_full_diagnostic_mode <- FALSE
    }
  } else {
    cat("\nScientific workflow: NEW — explore, refine, then independently confirm.\n")

    # MODULE 3 — factorability -------------------------------------------------
    if (isTRUE(ia_ok)) {
      cat("Running Module 3: Factorability...\n")
      fa_ok <- tryCatch(
        qv_run_factorability(),
        error = function(e) {
          qv_log("CANNOT ANALYSE", "Factorability", "Module 3 technical error",
                 "Module 3 encountered a technical error.",
                 "Earlier module outputs remain available. Send the technical message to the instructor/developer.",
                 conditionMessage(e))
          FALSE
        }
      )
      if (!is.null(QV$factorability_summary) && nrow(QV$factorability_summary) > 0L) {
        fa_result <- tryCatch(qv_write_factorability_report(input_file), error=function(e) NULL)
      }
    } else qv_set_module("Factorability", "SKIPPED", "Module 2 did not complete successfully.", "")

    # MODULE 4 — exploratory factor analysis ----------------------------------
    if (isTRUE(fa_ok) && !identical(QV$factorability_decision[1], "CANNOT ANALYSE")) {
      cat("Running Module 4: Exploratory Factor Analysis...\n")
      efa_ok <- tryCatch(qv_run_efa(), error=function(e) {
        qv_log("CANNOT ANALYSE", "EFA", "Module 4 technical error", "Module 4 encountered a technical error.",
               "Earlier module outputs remain available. Send the technical message to the instructor/developer.", conditionMessage(e)); FALSE})
      if (isTRUE(efa_ok) && !is.null(QV$efa_summary) && nrow(QV$efa_summary) > 0L) {
        efa_result <- tryCatch(qv_write_efa_report(input_file), error=function(e) NULL)
      }
    } else qv_set_module("Exploratory factor analysis", "SKIPPED", "Factorability module did not support proceeding to EFA.", "")

    # MODULE 5 — item reduction / refined EFA ---------------------------------
    if (isTRUE(efa_ok)) {
      cat("Running Module 5: Item Reduction Decision Engine + Refined EFA...\n")
      ir_ok <- tryCatch(qv_run_item_reduction_refined_efa(), error=function(e) {
        qv_log("CANNOT ANALYSE", "Item reduction", "Module 5 technical error", "Module 5 encountered a technical error.",
               "Earlier module outputs remain available. Send the technical message to the instructor/developer.", conditionMessage(e)); FALSE})
      if (isTRUE(ir_ok) && !is.null(QV$item_reduction_summary) && nrow(QV$item_reduction_summary) > 0L) {
        ir_result <- tryCatch(qv_write_item_reduction_report(input_file), error=function(e) NULL)
      }
    } else qv_set_module("Item reduction & refined EFA", "SKIPPED", "Module 4 EFA did not complete successfully.", "")

    # MODULE 6 — independent CFA ----------------------------------------------
    if (isTRUE(ir_ok)) {
      cat("Running Module 6: Independent Confirmatory Factor Analysis...\n")
      cfa_ok <- tryCatch(qv_run_cfa(), error=function(e) {
        qv_log("CANNOT ANALYSE", "CFA", "Module 6 technical error", "Module 6 encountered a technical error.",
               "Earlier module outputs remain available. Send the technical message to the instructor/developer.", conditionMessage(e)); FALSE})
      if (isTRUE(cfa_ok) && !is.null(QV$cfa_summary) && nrow(QV$cfa_summary) > 0L) {
        cfa_result <- tryCatch(qv_write_cfa_report(input_file), error=function(e) NULL)
      } else if (isTRUE(QV$cfa_not_feasible) && !is.null(QV$cfa_unavailable_summary) && nrow(QV$cfa_unavailable_summary) > 0L) {
        cfa_result <- tryCatch(qv_write_cfa_unavailable_report(input_file), error=function(e) NULL)
      }
    } else qv_set_module("Confirmatory factor analysis", "SKIPPED", "Module 5 did not complete successfully.", "")

    # ADVANCED STRUCTURAL SENSITIVITY — ESEM ---------------------------------
    # Runs only when the independent CFA requires review AND the development
    # EFA identified meaningful cross-loadings. CFA remains the primary test.
    if (isTRUE(cfa_ok)) {
      cat("Running Advanced Structural Sensitivity: ESEM eligibility review...\n")
      esem_ok <- tryCatch(qv_run_esem(), error=function(e) {
        qv_log("REVIEW","ESEM","Technical error","ESEM sensitivity encountered a technical error.",
               "Keep CFA as the primary confirmatory result; ESEM is optional sensitivity evidence.",conditionMessage(e)); FALSE})
      if (isTRUE(esem_ok) && !is.null(QV$esem_fit_summary) && nrow(QV$esem_fit_summary) > 0L) {
        esem_result <- tryCatch(qv_write_esem_report(input_file), error=function(e) {
          qv_log("REVIEW","ESEM","Reporting","ESEM calculations completed, but the ESEM workbook could not be created.",
                 "Review the technical message.",conditionMessage(e)); NULL})
      }
    } else qv_set_module("ESEM structural sensitivity","SKIPPED","Independent CFA did not complete successfully.","")
  }

  # MODULE 7 — final scoring structure + internal consistency ------------------
  fs_result <- NULL
  fs_ok <- FALSE
  if (isTRUE(cfa_ok)) {
    cat("Running Module 7: Final Scoring Structure + Internal Consistency...\n")
    fs_ok <- tryCatch(
      qv_run_final_scoring_reliability(),
      error = function(e) {
        qv_log("CANNOT ANALYSE", "Final scoring & reliability", "Module 7 technical error",
               "Module 7 encountered a technical error.",
               "Earlier module outputs remain available. Send the technical message to the instructor/developer.",
               conditionMessage(e))
        FALSE
      }
    )
    if (isTRUE(fs_ok) && !is.null(QV$final_scoring_summary) && nrow(QV$final_scoring_summary) > 0L) {
      fs_result <- tryCatch(
        qv_write_final_scoring_reliability_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "Final scoring & reliability", "Module 7 reporting",
                 "Final scoring/reliability calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Final scoring & internal consistency", "SKIPPED", "Module 6 did not complete successfully.", "")
  }

  # MODULE 8 — construct validity ---------------------------------------------
  cv_result <- NULL
  cv_ok <- FALSE
  if (isTRUE(fs_ok)) {
    cat("Running Module 8: Construct Validity...\n")
    cv_ok <- tryCatch(
      qv_run_construct_validity(),
      error = function(e) {
        qv_log("CANNOT ANALYSE", "Construct validity", "Module 8 technical error",
               "Module 8 encountered a technical error.",
               "Earlier module outputs remain available. Send the technical message to the instructor/developer.",
               conditionMessage(e))
        FALSE
      }
    )
    if (isTRUE(cv_ok) && !is.null(QV$construct_summary) && nrow(QV$construct_summary) > 0L) {
      cv_result <- tryCatch(
        qv_write_construct_validity_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "Construct validity", "Module 8 reporting",
                 "Construct-validity calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Construct validity", "SKIPPED", "Module 7 did not complete successfully.", "")
  }

  # MODULE 9 — criterion validity + known-groups validity ---------------------
  cg_result <- NULL
  cg_ok <- FALSE
  if (isTRUE(fs_ok) && !qv_is_revised_posthoc()) {
    cat("Running Module 9: Criterion Validity + Known-Groups Validity...\n")
    cg_ok <- tryCatch(
      qv_run_criterion_known_groups(),
      error = function(e) {
        msg <- conditionMessage(e)
        QV$criterion_decision <- paste0("CANNOT ANALYSE — TECHNICAL ERROR: ", msg)
        QV$known_groups_decision <- paste0("CANNOT ANALYSE — TECHNICAL ERROR: ", msg)
        qv_set_module("Criterion & known-groups validity", "CANNOT ANALYSE",
                      "Module 9 encountered a technical error.", msg)
        qv_log("CANNOT ANALYSE", "Criterion & known-groups validity", "Module 9 technical error",
               "Module 9 encountered a technical error.",
               "Earlier module outputs remain available. Send the technical message to the instructor/developer.",
               msg)
        FALSE
      }
    )
    if (!is.null(QV$criterion_known_groups_summary) && nrow(QV$criterion_known_groups_summary) > 0L) {
      cg_result <- tryCatch(
        qv_write_criterion_known_groups_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "Criterion & known-groups validity", "Module 9 reporting",
                 "Criterion/known-groups calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Criterion & known-groups validity", "SKIPPED", if(qv_is_revised_posthoc()) "REVISED_POST_HOC keeps this downstream module behind the structural-confirmation gate; provisional internal consistency and construct-validity diagnostics remain available." else "Final scoring did not complete successfully.", "")
  }

  # MODULE 10 — test-retest reliability + measurement error + agreement -------
  tr_result <- NULL
  tr_ok <- FALSE
  if (isTRUE(fs_ok) && !qv_is_revised_posthoc()) {
    cat("Running Module 10: Test-Retest Reliability + Measurement Error + Agreement...\n")
    tr_ok <- tryCatch(
      qv_run_test_retest_agreement(),
      error = function(e) {
        qv_log("CANNOT ANALYSE", "Test-retest reliability & agreement", "Module 10 technical error",
               "Module 10 encountered a technical error.",
               "Earlier module outputs remain available. Send the technical message to the instructor/developer.",
               conditionMessage(e))
        FALSE
      }
    )
    if (isTRUE(tr_ok) && !is.null(QV$test_retest_summary) && nrow(QV$test_retest_summary) > 0L) {
      tr_result <- tryCatch(
        qv_create_test_retest_outputs(input_file),
        error = function(e) {
          qv_log("REVIEW", "Test-retest reliability & agreement", "Module 10 reporting",
                 "Test-retest calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Test-retest reliability & agreement", "SKIPPED", if(qv_is_revised_posthoc()) "REVISED_POST_HOC keeps this downstream module behind the structural-confirmation gate; provisional internal consistency and construct-validity diagnostics remain available." else "Final scoring did not complete successfully.", "")
  }

  # MODULE 11 — ordinal measurement invariance --------------------------------
  mi_result <- NULL
  mi_ok <- FALSE
  if (isTRUE(fs_ok) && !qv_is_revised_posthoc()) {
    cat("Running Module 11: Measurement Invariance...\n")
    mi_ok <- tryCatch(
      qv_run_measurement_invariance(),
      error = function(e) {
        msg <- conditionMessage(e)
        QV$mi_decision <- paste0("CANNOT ANALYSE — TECHNICAL ERROR: ", msg)
        qv_set_module("Measurement invariance", "CANNOT ANALYSE",
                      "Measurement-invariance module encountered a technical error.", msg)
        qv_log("CANNOT ANALYSE", "Measurement invariance", "Module 11 technical error",
               "Measurement-invariance module encountered a technical error.",
               "Earlier outputs remain available. Review group-wise category support and send the technical message to the instructor/developer.",
               msg)
        FALSE
      }
    )
    if (isTRUE(mi_ok) && !is.null(QV$mi_summary) && nrow(QV$mi_summary) > 0L) {
      mi_result <- tryCatch(
        qv_write_measurement_invariance_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "Measurement invariance", "Module 11 reporting",
                 "Measurement-invariance calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Measurement invariance", "SKIPPED", if(qv_is_revised_posthoc()) "REVISED_POST_HOC keeps this downstream module behind the structural-confirmation gate; provisional internal consistency and construct-validity diagnostics remain available." else "Final scoring did not complete successfully.", "")
  }

  # MODULE 12 — differential item functioning -------------------------------
  dif_result <- NULL
  dif_ok <- FALSE
  if (isTRUE(fs_ok) && !qv_is_revised_posthoc()) {
    cat("Running Module 12: Differential Item Functioning...\n")
    dif_ok <- tryCatch(
      qv_run_dif(),
      error = function(e) {
        qv_log("CANNOT ANALYSE", "DIF", "Module 12 technical error",
               "The DIF module encountered a technical error.",
               "Earlier outputs remain available. Review item/group category support and send the technical message to the instructor/developer.",
               conditionMessage(e))
        FALSE
      }
    )
    if (isTRUE(dif_ok) && !is.null(QV$dif_summary) && nrow(QV$dif_summary) > 0L) {
      dif_result <- tryCatch(
        qv_write_dif_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "DIF", "Module 12 reporting",
                 "DIF calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Differential item functioning", "SKIPPED", if(qv_is_revised_posthoc()) "REVISED_POST_HOC keeps this downstream module behind the structural-confirmation gate; provisional internal consistency and construct-validity diagnostics remain available." else "Final scoring did not complete successfully.", "")
  }

  # MODULE 13 — responsiveness + change interpretation -----------------------
  resp_result <- NULL
  resp_ok <- FALSE
  if (isTRUE(fs_ok) && !qv_is_revised_posthoc()) {
    cat("Running Module 13: Longitudinal Responsiveness + Change Interpretation...\n")
    resp_ok <- tryCatch(
      qv_run_responsiveness(),
      error = function(e) {
        qv_log("CANNOT ANALYSE", "Responsiveness", "Module 13 technical error",
               "The responsiveness module encountered a technical error.",
               "Earlier outputs remain available. Review longitudinal time labels, change-anchor coding and paired records.",
               conditionMessage(e))
        FALSE
      }
    )
    if (isTRUE(resp_ok) && !is.null(QV$responsiveness_summary) && nrow(QV$responsiveness_summary) > 0L) {
      resp_result <- tryCatch(
        qv_write_responsiveness_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "Responsiveness", "Module 13 reporting",
                 "Responsiveness calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Responsiveness & change interpretation", "SKIPPED", if(qv_is_revised_posthoc()) "REVISED_POST_HOC keeps this downstream module behind the structural-confirmation gate; provisional internal consistency and construct-validity diagnostics remain available." else "Final scoring did not complete successfully.", "")
  }

  # MODULE 14 — score interpretability & reference values ----------------------
  int_result <- NULL
  int_ok <- FALSE
  if (isTRUE(fs_ok) && !qv_is_revised_posthoc()) {
    cat("Running Module 14: Score Interpretability + Reference Values...\n")
    int_ok <- tryCatch(
      qv_run_interpretability(),
      error = function(e) {
        qv_log("CANNOT ANALYSE", "Interpretability", "Module 14 technical error",
               "Interpretability calculations encountered a technical error.",
               "Earlier outputs remain available. Review final-score and measurement-invariance outputs.",
               conditionMessage(e))
        FALSE
      }
    )
    if (isTRUE(int_ok)) {
      int_result <- tryCatch(
        qv_write_interpretability_report(input_file),
        error = function(e) {
          qv_log("REVIEW", "Interpretability", "Module 14 reporting",
                 "Interpretability calculations completed, but one or more output files could not be created.",
                 "Review the output folder and technical message.", conditionMessage(e))
          NULL
        }
      )
    }
  } else {
    qv_set_module("Score interpretability & reference values", "SKIPPED", if(qv_is_revised_posthoc()) "REVISED_POST_HOC keeps this downstream module behind the structural-confirmation gate; provisional internal consistency and construct-validity diagnostics remain available." else "Final scoring did not complete successfully.", "")
  }

  # MODULE 15 — master final reporting layer -----------------------------------
  master_result <- NULL
  master_ok <- FALSE
  cat("Running Module 15: Master Final Report...\n")
  master_build_error <- ""
  master_ok <- tryCatch(
    qv_master_build(),
    error = function(e) {
      master_build_error <<- conditionMessage(e)
      qv_log("REVIEW", "Master final report", "Master assembly technical error",
             "Core psychometric analyses completed, but the master reporting layer could not be assembled.",
             "All module-level outputs remain available. A fail-soft Word report will be attempted.",
             conditionMessage(e))
      FALSE
    }
  )
  if (!isTRUE(master_ok)) {
    cat("Master assembly warning: ", master_build_error, "\n", sep = "")
    emergency_word <- tryCatch(
      qv_write_master_docx_fallback(input_file, paste0("Master assembly error: ", master_build_error)),
      error = function(e) e
    )
    if (is.character(emergency_word) && length(emergency_word) == 1L && file.exists(emergency_word) && file.info(emergency_word)$size > 0) {
      master_result <- list(excel_file=NA_character_, text_file=NA_character_, word_file=emergency_word, errors=paste0("Master assembly fallback used: ",master_build_error), all_created=FALSE)
      QV$master_output <- master_result
      cat("Fail-soft Scientific Report created: 16_Master_Scientific_Report.docx\n")
    } else {
      emergency_msg <- if(inherits(emergency_word,"error")) conditionMessage(emergency_word) else "fallback Word file was not created"
      cat("Master fail-soft Word report also failed: ", emergency_msg, "\n", sep = "")
    }
  }
  if (isTRUE(master_ok)) {
    master_result <- tryCatch(
      qv_write_master_report(input_file),
      error = function(e) {
        qv_log("REVIEW", "Master final report", "Master output technical error",
               "Master data assembly completed, but one or more master output files could not be created.",
               "Module-level Excel/TXT outputs remain valid. Check officer/flextable installation and Word-report permissions.",
               conditionMessage(e))
        NULL
      }
    )
    QV$master_output <- master_result
    if (!is.null(master_result) && length(master_result$errors)) {
      cat("
Master reporting warning(s):
")
      for (msg in master_result$errors) cat("  - ", msg, "
", sep = "")
      cat("Successful master files were kept; failed formats can be regenerated after fixing the reported issue.
")
    }
  }

  cat("\n------------------------------------------------------------\n")
  cat("RUN COMPLETE\n")
  cat("Input status: ", input_overall, "\n", sep = "")
  cat("Output folder:\n", qv_output_dir(input_file), "\n", sep = "")
  cat("\nKey files:\n")
  cat("  00_Input_Validation_Report.xlsx\n")
  if (!is.null(cognitive_result)) {
    cat("  02B_Cognitive_Pretest_Report.xlsx\n")
    cat("  02B_Cognitive_Pretest_Results_Draft.txt\n")
  }
  if (!is.null(dq_result)) {
    cat("  01_Data_Quality_Report.xlsx\n")
    cat("  01_Data_Quality_Results_Draft.txt\n")
    if (!is.na(dq_result$processed_file)) cat("  02_Processed_Data.xlsx\n")
  }
  if (!is.null(ia_result)) {
    cat("  03_Item_Analysis_Report.xlsx\n")
    cat("  03_Item_Analysis_Results_Draft.txt\n")
  }
  if (!is.null(fa_result)) {
    cat("  04_Factorability_Report.xlsx\n")
    cat("  04_Factorability_Results_Draft.txt\n")
  }
  if (!is.null(efa_result)) {
    cat("  05_EFA_Report.xlsx\n")
    cat("  05_EFA_Results_Draft.txt\n")
  }
  if (!is.null(ir_result)) {
    cat("  06_Item_Reduction_Refined_EFA_Report.xlsx\n")
    cat("  06_Item_Reduction_Refined_EFA_Results_Draft.txt\n")
  }
  if (!is.null(cfa_result)) {
    cat("  07_CFA_Report.xlsx\n")
    cat("  07_CFA_Results_Draft.txt\n")
  }
  if (!is.null(diag_result)) {
    cat("  07B_Original_CFA_Diagnostic_Review.xlsx\n")
    cat("  07B_CFA_Diagnostic_Draft.txt\n")
  }
  if (!is.null(esem_result)) {
    esem_files <- c(esem_result$report_file,esem_result$text_file)
    for (ef in esem_files) if(length(ef)&&!is.na(ef)&&file.exists(ef)) cat("  ",basename(ef),"\n",sep="")
  }
  if (qv_is_revised_posthoc()) cat("  07B_Revised_PostHoc_Stability_Report.xlsx\n")
  if (!is.null(revised_cfa_result)) {
    cat("  07C_Revised_CFA_Report.xlsx\n")
    cat("  07C_Revised_CFA_Results_Draft.txt\n")
  }
  if (!is.null(fs_result)) {
    cat("  08_Final_Scoring_Reliability_Report.xlsx\n")
    cat("  08_Final_Scoring_Reliability_Results_Draft.txt\n")
    cat("  03_Final_Scores.xlsx\n")
  }
  if (!is.null(cv_result)) {
    cat("  09_Construct_Validity_Report.xlsx\n")
    cat("  09_Construct_Validity_Results_Draft.txt\n")
  }
  if (!is.null(cg_result)) {
    cat("  10_Criterion_Known_Groups_Validity_Report.xlsx\n")
    cat("  10_Validity_Results_Draft.txt\n")
  }
  if (!is.null(tr_result)) {
    cat("  11_Test_Retest_Agreement_Report.xlsx\n")
    cat("  11_Test_Retest_Agreement_Results_Draft.txt\n")
  }
  if (!is.null(mi_result)) {
    cat("  12_Measurement_Invariance_Report.xlsx\n")
    cat("  12_Measurement_Invariance_Results_Draft.txt\n")
  }
  if (!is.null(dif_result)) {
    cat("  13_DIF_Report.xlsx\n")
    cat("  13_DIF_Results_Draft.txt\n")
  }
  if (!is.null(resp_result)) {
    cat("  14_Responsiveness_Report.xlsx\n")
    cat("  14_Responsiveness_Results_Draft.txt\n")
  }
  if (!is.null(int_result)) {
    cat("  15_Interpretability_Report.xlsx\n")
    cat("  15_Interpretability_Results_Draft.txt\n")
  }
  if (!is.null(master_result)) {
    master_files <- c(
      "16_Master_Decision_Summary.xlsx",
      "16_Master_Final_Report.txt",
      "16_Master_Scientific_Report.docx"
    )
    for (mf in master_files) {
      fp <- file.path(qv_output_dir(input_file), mf)
      if (file.exists(fp) && file.info(fp)$size > 0) cat("  ", mf, "\n", sep = "")
    }
  }
  if (!is.null(dq_result) || !is.null(ia_result) || !is.null(fa_result) || !is.null(efa_result) || !is.null(ir_result) || !is.null(cfa_result) || !is.null(fs_result) || !is.null(cv_result) || !is.null(cg_result) || !is.null(tr_result) || !is.null(mi_result) || !is.null(dif_result) || !is.null(resp_result) || !is.null(int_result)) cat("  Figures/\n")
  cat("------------------------------------------------------------\n\n")

  invisible(list(
    input_status = input_overall,
    issues = QV$issues,
    modules = QV$modules,
    input_output = input_result,
    data_quality_output = dq_result,
    item_analysis_output = ia_result,
    factorability_output = fa_result,
    efa_output = efa_result,
    data_quality_summary = QV$data_quality_summary,
    item_statistics = QV$item_statistics,
    item_recommendations = QV$item_recommendations,
    item_correlation_matrix = QV$item_cor_matrix,
    factorability_summary = QV$factorability_summary,
    factorability_msa = QV$factorability_msa,
    factorability_decision = QV$factorability_decision,
    efa_summary = QV$efa_summary,
    efa_parallel = QV$efa_parallel,
    efa_candidate_summary = QV$efa_candidate_summary,
    efa_primary_loadings = QV$efa_primary_loadings,
    efa_item_diagnostics = QV$efa_item_diagnostics,
    efa_recommendations = QV$efa_recommendations,
    efa_decision = QV$efa_decision,
    item_reduction_output = ir_result,
    item_reduction_summary = QV$item_reduction_summary,
    item_reduction_scenarios = QV$item_reduction_scenarios,
    item_reduction_item_decisions = QV$item_reduction_item_decisions,
    item_reduction_preferred_scenario = QV$item_reduction_preferred_scenario,
    item_reduction_decision = QV$item_reduction_decision,
    cfa_output = cfa_result,
    cfa_fit_summary = QV$cfa_fit_summary,
    cfa_loadings = QV$cfa_loadings,
    cfa_factor_correlations = QV$cfa_factor_correlations,
    cfa_modification_indices = QV$cfa_modification_indices,
    cfa_targeted_review = QV$cfa_targeted_review,
    cfa_sensitivity_summary = QV$cfa_sensitivity_summary,
    cfa_decision = QV$cfa_decision,
    adaptation_diagnostic_output = diag_result,
    adaptation_diagnostic_summary = QV$adaptation_diagnostic_summary,
    adaptation_structural_issues_summary = QV$adaptation_structural_issues_summary,
    adaptation_residual_candidates = QV$adaptation_residual_candidates,
    adaptation_crossloading_candidates = QV$adaptation_crossloading_candidates,
    adaptation_reassignment_candidates = QV$adaptation_reassignment_candidates,
    adaptation_diagnostic_esem_status = QV$adaptation_diagnostic_esem_status,
    adaptation_diagnostic_esem_fit_summary = QV$adaptation_diagnostic_esem_fit_summary,
    adaptation_diagnostic_esem_loadings = QV$adaptation_diagnostic_esem_loadings,
    adaptation_redevelopment_decision = QV$adaptation_redevelopment_decision,
    esem_output = esem_result,
    esem_fit_summary = QV$esem_fit_summary,
    esem_loadings = QV$esem_loadings,
    esem_factor_correlations = QV$esem_factor_correlations,
    esem_comparison = QV$esem_comparison,
    esem_decision = QV$esem_decision,
    revised_posthoc_spec = QV$revised_posthoc_spec,
    targeted_cross_loadings = QV$targeted_cross_loadings,
    cfa_targeted_cross_loading_estimates = QV$cfa_targeted_cross_loading_estimates,
    revised_posthoc_crossloading_stability = QV$revised_posthoc_crossloading_stability,
    revised_residual_candidates = QV$revised_residual_candidates,
    revised_crossloading_candidates = QV$revised_crossloading_candidates,
    revised_reassignment_candidates = QV$revised_reassignment_candidates,
    revised_posthoc_stability_feasibility = QV$revised_posthoc_stability_feasibility,
    revised_posthoc_model_stability = QV$revised_posthoc_model_stability,
    revised_posthoc_item_stability = QV$revised_posthoc_item_stability,
    revised_posthoc_status = QV$revised_posthoc_status,
    final_scoring_output = fs_result,
    final_items = QV$final_items,
    final_decision_log = QV$final_decision_log,
    final_reliability = QV$final_reliability,
    final_item_if_deleted = QV$final_item_if_deleted,
    final_score_map = QV$final_score_map,
    total_score_status = QV$total_score_status,
    higher_order_summary = QV$higher_order_summary,
    final_scores = QV$final_scores,
    cognitive_pretest_output = cognitive_result,
    construct_validity_output = cv_result,
    construct_external = QV$construct_external,
    construct_ave_cr = QV$construct_ave_cr,
    construct_htmt = QV$construct_htmt,
    construct_fornell = QV$construct_fornell,
    construct_summary = QV$construct_summary,
    construct_decision = QV$construct_decision,
    criterion_known_groups_output = cg_result,
    criterion_roc_summary = QV$criterion_roc_summary,
    criterion_decision = QV$criterion_decision,
    known_groups_results = QV$known_groups_results,
    known_groups_decision = QV$known_groups_decision,
    test_retest_output = tr_result,
    test_retest_summary = QV$test_retest_summary,
    test_retest_reliability = QV$test_retest_reliability,
    test_retest_agreement = QV$test_retest_agreement,
    test_retest_item_kappa = QV$test_retest_item_kappa,
    test_retest_decision = QV$test_retest_decision,
    measurement_invariance_output = mi_result,
    mi_category_audit = QV$mi_category_audit,
    mi_fit_sequence = QV$mi_fit_sequence,
    mi_fit_changes = QV$mi_fit_changes,
    mi_constraint_audit = QV$mi_constraint_audit,
    mi_localization = QV$mi_localization,
    mi_summary = QV$mi_summary,
    mi_decision = QV$mi_decision,
    dif_output = dif_result,
    dif_summary = QV$dif_summary,
    dif_final = QV$dif_final,
    dif_pass1 = QV$dif_pass1,
    dif_anchor_exclusions = QV$dif_anchor_exclusions,
    dif_category_audit = QV$dif_category_audit,
    dif_decision = QV$dif_decision,
    responsiveness_output = resp_result,
    responsiveness_summary = QV$responsiveness_summary,
    responsiveness_overall = QV$responsiveness_overall,
    responsiveness_anchor_groups = QV$responsiveness_anchor_groups,
    responsiveness_mic = QV$responsiveness_mic,
    responsiveness_anchor_map = QV$responsiveness_anchor_map,
    responsiveness_decision = QV$responsiveness_decision,
    interpretability_output = int_result,
    interpretability_summary = QV$interpretability_summary,
    interpretability_distributions = QV$interpretability_distributions,
    interpretability_percentiles = QV$interpretability_percentiles,
    interpretability_group_references = QV$interpretability_group_references,
    interpretability_measurement_context = QV$interpretability_measurement_context,
    interpretability_decision = QV$interpretability_decision,
    master_output = master_result,
    master_summary = QV$master_summary,
    master_decisions = QV$master_decisions
  ))
}

if (!isTRUE(getOption("qval.suppress_autorun", FALSE))) {
  QV_RESULT <- qv_run_questionnaire_validator()
}
