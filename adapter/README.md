# QVal Desktop R adapter

This folder connects QVal Desktop to the QVal statistical engine.

QVal Desktop starts these scripts as a separate `Rscript` process and exchanges JSON files with them. Most requests go through `qval_bridge.R`, which loads the modules it needs from `canonical/qval-program-v1.14.1/_SYSTEM_DO_NOT_EDIT/R/`. Other scripts in this folder add analyses (for example external validity, longitudinal analyses, measurement invariance, sample size simulation), the teaching data generator, and table and report export.

The scripts do not install R packages. QVal Desktop ships with its own R 4.5.2 and package library.

License: GNU General Public License, version 3 or (at your option) any later version. See `LICENSE` and `AUTHORS`.
