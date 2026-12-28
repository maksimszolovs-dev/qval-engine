# QVal statistical engine

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25614876.svg)](https://doi.org/10.5281/zenodo.25614876)

The R code that performs every calculation in [QVal Desktop](https://qval.org), a program for the psychometric validation of questionnaires.

This repository contains the engine exactly as it is installed with QVal Desktop. It is free software under the **GNU General Public License, version 3 or (at your option) any later version** (see [LICENSE](LICENSE)). The QVal Desktop user interface is proprietary and is not part of this repository.

QVal Desktop is not related to the R package Qval, which validates Q-matrices in cognitive diagnosis models.

| | |
|---|---|
| Engine version | 1.14.1 |
| Shipped with | QVal Desktop 1.0.1 |
| R version | 4.5.2 |
| Authors | Maksims Zolovs, Alīna Zolova (see [AUTHORS](AUTHORS)) |

## What it does

Data quality and item analysis, factorability, exploratory factor analysis (parallel analysis, MAP), confirmatory factor analysis (ML, MLR, WLSMV, ULSMV) and ESEM, one documented post-hoc revision, reliability (omega, alpha, ordinal coefficients), construct, criterion and known-groups validity, measurement invariance and DIF, test–retest reliability, responsiveness, sample size simulation, synthetic teaching data, and Word report export.

## Structure

| Folder | Contents |
|---|---|
| `canonical/qval-program-v1.14.1/_SYSTEM_DO_NOT_EDIT/R/` | Statistical modules |
| `adapter/` | Bridge between QVal Desktop and the modules (`qval_bridge.R`), external validity, longitudinal, invariance and DIF analyses, sample size simulation, teaching data generator, table and report export |
| `intake/` | Input template |

QVal Desktop runs the engine as a separate `Rscript` process and exchanges JSON files with it. Model estimation is done by established R packages (mainly lavaan and psych). Some statistics, such as ICC, SEM and SDC, Bland-Altman limits, AUC, effect sizes and bootstrap intervals, are computed by the engine's own R code, which you can read in `canonical/` and `adapter/`.

The file `V1141_STABLE_SHA256.json` is a historical record of the original engine 1.14.1 release. The modules changed after that (license headers, corrections), so their checksums differ from it.

## Required R packages

readxl, openxlsx, ggplot2, psych, GPArotation, lavaan, semTools, pbivnorm, ordinal, officer, flextable, jsonlite, xml2 (and their dependencies). The exact versions used in each release are listed in the Reproducibility section of every QVal Desktop report and in `THIRD_PARTY_NOTICES.txt` of the installation.

## How to cite

If you used QVal Desktop in your analysis:

Zolovs, M., & Zolova, A. (2026). *QVal Desktop* (Version 1.0.1) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25625845

If you refer to the source code of the engine:

Zolovs, M., & Zolova, A. (2026). *QVal statistical engine* (Version 1.0.1) [Computer software]. Zenodo. https://doi.org/10.5281/zenodo.25614876

The DOI [10.5281/zenodo.25614876](https://doi.org/10.5281/zenodo.25614876) always leads to the latest version of the engine. The Zenodo page lists the DOI of each version.

Please also cite the R packages listed in your QVal Desktop report.

## Contact

support@qval.org · https://qval.org
