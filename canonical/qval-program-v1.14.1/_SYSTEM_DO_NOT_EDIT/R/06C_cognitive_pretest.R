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
# QuestionnaireValidator v1.12.0 - Cognitive Pretest (Pilot Study) analysis
# ==============================================================================

qv_run_cognitive_pretest <- function() {
  dat <- QV$optional$cognitive
  if (is.null(dat) || !is.data.frame(dat) || !nrow(dat)) {
    qv_set_module("Cognitive Pretest (Pilot Study)", "SKIPPED", "Cognitive Pretest (Pilot Study) data were not supplied.", "")
    return(FALSE)
  }
  req <- c("Participant_ID","Item")
  if(length(setdiff(req,names(dat)))) {
    qv_set_module("Cognitive Pretest (Pilot Study)", "SKIPPED", "Cognitive Pretest (Pilot Study) data lack required columns.", paste(setdiff(req,names(dat)),collapse=", "))
    return(FALSE)
  }
  included <- if(!is.null(QV$items)&&nrow(QV$items)) as.character(QV$items$Item[toupper(as.character(QV$items$Include))=="YES"]) else unique(as.character(dat$Item))
  dat$Item <- as.character(dat$Item); dat$Participant_ID <- as.character(dat$Participant_ID)
  dat <- dat[dat$Item %in% included & !is.na(dat$Participant_ID) & nzchar(trimws(dat$Participant_ID)),,drop=FALSE]
  items <- intersect(included,unique(dat$Item))
  if(!length(items)) {qv_set_module("Cognitive Pretest (Pilot Study)","SKIPPED","No Cognitive Pretest (Pilot Study) rows matched included questionnaire items.",""); return(FALSE)}

  binprop <- function(d, col, positive=1) {
    if(!col %in% names(d)) return(NA_real_)
    x <- qv_safe_numeric(d[[col]]); x <- x[is.finite(x) & x %in% c(0,1)]
    if(!length(x)) return(NA_real_)
    mean(x == positive)
  }
  comment_col <- intersect(c("Participant_Comment","Comment","Comments"),names(dat))
  problem_col <- intersect(c("Problem_Type","Problem"),names(dat))
  rows <- lapply(items,function(it){
    d <- dat[dat$Item==it,,drop=FALSE]
    understood <- binprop(d,"Understood_1_0",1)
    response_problem <- binprop(d,"Response_Option_Problem_1_0",1)
    wording_problem <- binprop(d,"Wording_Problem_1_0",1)
    revision <- binprop(d,"Revision_Flag_1_0",1)
    n_comments <- if(length(comment_col)) sum(!is.na(d[[comment_col[1]]]) & nzchar(trimws(as.character(d[[comment_col[1]]])))) else 0L
    severe <- (is.finite(understood) && understood < .90) || (is.finite(response_problem) && response_problem >= .20) || (is.finite(wording_problem) && wording_problem >= .20) || (is.finite(revision) && revision >= .10)
    any_issue <- (is.finite(understood) && understood < 1) || (is.finite(response_problem) && response_problem > 0) || (is.finite(wording_problem) && wording_problem > 0) || (is.finite(revision) && revision > 0) || n_comments > 0
    data.frame(
      Item=it,N_Participants=length(unique(d$Participant_ID)),
      Understood_Percent=if(is.finite(understood))round(100*understood,1) else NA_real_,
      Response_Option_Problem_Percent=if(is.finite(response_problem))round(100*response_problem,1) else NA_real_,
      Wording_Problem_Percent=if(is.finite(wording_problem))round(100*wording_problem,1) else NA_real_,
      Revision_Flag_Percent=if(is.finite(revision))round(100*revision,1) else NA_real_,
      Nonempty_Comments=n_comments,
      Decision=if(severe)"REVIEW — COGNITIVE CONCERN" else if(any_issue)"MINOR REVIEW" else "NO CONCERN",
      stringsAsFactors=FALSE
    )
  })
  item_tab <- do.call(rbind,rows)
  total_eval <- nrow(dat)
  understood_all <- if("Understood_1_0"%in%names(dat)) {x<-qv_safe_numeric(dat$Understood_1_0); x<-x[is.finite(x)&x%in%c(0,1)]; if(length(x))mean(x==1) else NA_real_} else NA_real_
  resp_n <- if("Response_Option_Problem_1_0"%in%names(dat)) sum(qv_safe_numeric(dat$Response_Option_Problem_1_0)==1,na.rm=TRUE) else NA_integer_
  word_n <- if("Wording_Problem_1_0"%in%names(dat)) sum(qv_safe_numeric(dat$Wording_Problem_1_0)==1,na.rm=TRUE) else NA_integer_
  rev_n <- if("Revision_Flag_1_0"%in%names(dat)) sum(qv_safe_numeric(dat$Revision_Flag_1_0)==1,na.rm=TRUE) else NA_integer_
  severe_n <- sum(grepl("COGNITIVE CONCERN",item_tab$Decision),na.rm=TRUE)
  minor_n <- sum(item_tab$Decision=="MINOR REVIEW",na.rm=TRUE)
  decision <- if(severe_n>0L) "REVIEW — COGNITIVE PRETEST (PILOT STUDY)" else if(minor_n>0L) "SUPPORTED WITH MINOR REVIEW" else "SUPPORTED — NO COGNITIVE CONCERNS"
  QV$cognitive_pretest_items <- item_tab
  QV$cognitive_pretest_summary <- data.frame(
    Metric=c("Participants","Items evaluated","Participant-item evaluations","Overall comprehension percent","Response-option problems","Wording problems","Revision flags","Items with major review","Items with minor review","Decision"),
    Value=c(length(unique(dat$Participant_ID)),length(items),total_eval,if(is.finite(understood_all))round(100*understood_all,1) else NA,resp_n,word_n,rev_n,severe_n,minor_n,decision),
    stringsAsFactors=FALSE
  )
  QV$cognitive_pretest_decision <- decision
  keep <- unique(c("Participant_ID","Item",problem_col,comment_col,"Revision_Flag_1_0","Wording_Problem_1_0","Response_Option_Problem_1_0","Understood_1_0"))
  keep <- keep[keep %in% names(dat)]
  flag <- rep(FALSE,nrow(dat))
  for(cc in intersect(c("Revision_Flag_1_0","Wording_Problem_1_0","Response_Option_Problem_1_0"),names(dat))) flag <- flag | (qv_safe_numeric(dat[[cc]])==1)
  if("Understood_1_0"%in%names(dat)) flag <- flag | (qv_safe_numeric(dat$Understood_1_0)==0)
  if(length(comment_col)) flag <- flag | (!is.na(dat[[comment_col[1]]]) & nzchar(trimws(as.character(dat[[comment_col[1]]]))))
  QV$cognitive_pretest_flagged_rows <- if(any(flag,na.rm=TRUE)) dat[which(flag %in% TRUE),keep,drop=FALSE] else data.frame()
  qv_set_module("Cognitive Pretest (Pilot Study)",if(grepl("REVIEW",decision))"REVIEW" else "SUPPORTED",decision,paste0(length(unique(dat$Participant_ID))," participants; ",total_eval," item evaluations"))
  TRUE
}
