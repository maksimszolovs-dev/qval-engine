# QVal statistical engine

The R code that performs every calculation in [QVal Desktop](https://qval.org), a program for the psychometric validation of questionnaires.

This repository contains the engine exactly as it is installed with QVal Desktop. It is free software under the **GNU General Public License, version 3** (see [LICENSE](LICENSE)). The QVal Desktop user interface is proprietary and is not part of this repository.

| | |
|---|---|
| Engine version | 1.14.1 |
| Shipped with | QVal Desktop 1.0.0 |
| R version | 4.5.2 |
| Authors | Maksims Zolovs, Alīna Zolova (see [AUTHORS](AUTHORS)) |

## What it does

Data quality and item analysis, factorability, exploratory factor analysis (parallel analysis, MAP), confirmatory factor analysis (ML, MLR, WLSMV) with one documented post-hoc revision, reliability (omega, alpha, ordinal coefficients), construct, criterion and known-groups validity, measurement invariance and DIF, test–retest reliability, responsiveness, and Word/PDF report export.

## Structure

| Folder | Contents |
|---|---|
| `canonical/qval-program-v1.14.1/_SYSTEM_DO_NOT_EDIT/R/` | Statistical modules |
| `adapter/` | Bridge between QVal Desktop and the modules (`qval_bridge.R`), longitudinal, invariance and DIF engines, table and report export |
| `intake/` | Input template |

QVal Desktop runs the engine as a separate `Rscript` process and exchanges JSON files with it. The adapter does not reimplement statistical formulas; it calls the canonical modules.

## Required R packages

readxl, openxlsx, ggplot2, psych, GPArotation, lavaan, semTools, ordinal, officer, flextable, jsonlite, xml2 (and their dependencies). The exact versions used in each release are listed in the Reproducibility section of every QVal report and in `THIRD_PARTY_NOTICES.txt` of the installation.

## How to cite

Zolovs, M., & Zolova, A. (2026). *QVal Desktop* (Version 1.0.0) [Computer software]. https://qval.org

Please also cite the R packages listed in your QVal report.

## Contact

support@qval.org · https://qval.org
