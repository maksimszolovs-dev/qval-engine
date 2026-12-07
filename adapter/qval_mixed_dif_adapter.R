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

# dev.289 — mixed DIF category audit adapter.
# Canonical DIF selects per-item regression family using qv_response_mode(item):
# linear model for continuous and cumulative logit for ordinal/binary.
# Its global category audit assumes homogeneous categorical indicators, so
# restrict that audit to categorical items for a mixed questionnaire.
qv_install_mixed_dif_category_audit <- function(type_map) {
  categorical <- names(type_map)[toupper(type_map) %in% c('ORDINAL','BINARY','BINOMIAL')]
  existing <- qv_dif_category_audit
  replacement <- function(dat,items,group_vars) {
    eligible <- intersect(as.character(items),categorical)
    if(!length(eligible)) return(data.frame())
    existing(dat, eligible, group_vars)
  }
  assign('qv_dif_category_audit',replacement,envir=.GlobalEnv)
  invisible(TRUE)
}
qv_label_mixed_dif_results <- function(types) {
  if(is.null(QV$dif_final)||!is.data.frame(QV$dif_final)||!nrow(QV$dif_final))return(invisible(FALSE))
  continuous <- names(types)[toupper(types)=='CONTINUOUS']
  idx<-as.character(QV$dif_final$Item) %in% continuous
  if(any(idx)){
    QV$dif_final$Category_Support[idx]<-'NOT APPLICABLE — CONTINUOUS'
    QV$dif_final$DIF_Interpretability[idx]<-'CONTINUOUS LINEAR DIF — SCORE-MATCHING SCALE REVIEW'
  }
  QV$dif_final$Item_Response_Type <- unname(as.character(types[as.character(QV$dif_final$Item)]))
  QV$dif_final$DIF_Method <- ifelse(QV$dif_final$Item_Response_Type=='CONTINUOUS','Linear-regression DIF','Ordinal-logistic DIF')
  invisible(TRUE)
}
