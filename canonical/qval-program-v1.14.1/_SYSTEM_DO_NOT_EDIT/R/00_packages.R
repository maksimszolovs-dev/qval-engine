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
# QuestionnaireValidator - package bootstrap
# ==============================================================================

qv_required_packages <- c("readxl", "openxlsx", "ggplot2", "psych", "GPArotation", "lavaan", "semTools", "ordinal", "officer", "flextable")

qv_prepare_packages <- function(packages = qv_required_packages) {
  missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]

  runtime_mode <- Sys.getenv("QVAL_RUNTIME_MODE", unset = "development_system")
  managed_mode <- identical(runtime_mode, "managed")

  if (length(missing) > 0L && managed_mode) {
    stop(
      "QVal managed runtime integrity check failed. Required package(s) are missing: ",
      paste(missing, collapse = ", "),
      ". Repair or reinstall QVal. Production managed runtime never installs packages from CRAN.",
      call. = FALSE
    )
  }

  if (length(missing) > 0L && !managed_mode) {
    message("\nDevelopment runtime: installing required R packages: ", paste(missing, collapse = ", "))
    repos <- getOption("repos")
    if (is.null(repos) || is.na(repos["CRAN"]) || repos["CRAN"] == "@CRAN@") {
      repos <- c(CRAN = "https://cloud.r-project.org")
    }

    tryCatch(
      install.packages(missing, repos = repos, dependencies = TRUE),
      error = function(e) {
        stop(
          "Development runtime could not install required packages.\n",
          "Technical message: ", conditionMessage(e),
          call. = FALSE
        )
      }
    )
  }

  still_missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(still_missing) > 0L) {
    stop(
      "These required packages are still unavailable: ",
      paste(still_missing, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(TRUE)
}
