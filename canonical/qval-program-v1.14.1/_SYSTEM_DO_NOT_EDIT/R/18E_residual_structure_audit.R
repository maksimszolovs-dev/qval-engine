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
# QuestionnaireValidator v1.14.0
# Residual Structure Audit for REVISED_POST_HOC
# ==============================================================================

qv_residual_audit_primary_factor <- function(item) {
  if(qv_is_revised_posthoc() && !is.null(QV$revised_posthoc_map) && nrow(QV$revised_posthoc_map)) {
    z <- QV$revised_posthoc_map
    return(as.character(z$Revised_Factor[match(item,z$Item)]))
  }
  if(!is.null(QV$cfa_factor_map) && is.data.frame(QV$cfa_factor_map) && nrow(QV$cfa_factor_map)) {
    # cfa_factor_map is factor -> items; fall back to model map when available.
    if(!is.null(QV$cfa_model_map) && is.data.frame(QV$cfa_model_map) && nrow(QV$cfa_model_map)) {
      mm <- QV$cfa_model_map
      fcol <- intersect(c('Factor','Revised_Factor','Domain'), names(mm))
      if(length(fcol) && 'Item' %in% names(mm)) return(as.character(mm[[fcol[1]]][match(item,mm$Item)]))
    }
  }
  NA_character_
}

qv_residual_audit_components <- function(items, edges) {
  # Connected components without adding an external graph dependency.
  items <- unique(as.character(items))
  if(!length(items)) return(list())
  adj <- setNames(vector('list',length(items)),items)
  if(!is.null(edges) && is.data.frame(edges) && nrow(edges)) {
    for(i in seq_len(nrow(edges))) {
      a <- as.character(edges$Item_1[i]); b <- as.character(edges$Item_2[i])
      if(a %in% items && b %in% items) {
        adj[[a]] <- unique(c(adj[[a]],b)); adj[[b]] <- unique(c(adj[[b]],a))
      }
    }
  }
  seen <- setNames(rep(FALSE,length(items)),items); out <- list()
  for(seed in items) {
    if(seen[[seed]]) next
    q <- seed; comp <- character(); seen[[seed]] <- TRUE
    while(length(q)) {
      cur <- q[1]; q <- q[-1]; comp <- c(comp,cur)
      nb <- adj[[cur]]
      if(length(nb)) for(v in nb) if(!seen[[v]]) {seen[[v]]<-TRUE; q<-c(q,v)}
    }
    out[[length(out)+1L]] <- unique(comp)
  }
  out
}

qv_run_residual_structure_audit <- function() {
  if(!qv_is_revised_posthoc()) return(FALSE)
  rr <- QV$cfa_residual_long
  mat <- QV$cfa_residual_matrix
  if(is.null(rr) || !is.data.frame(rr) || !nrow(rr) || is.null(mat) || !length(mat)) {
    QV$residual_audit_status <- 'RESIDUAL STRUCTURE AUDIT NOT AVAILABLE'
    qv_set_module('Residual structure audit','SKIPPED','Standardized residual correlations were not available from the active CFA model.','')
    return(FALSE)
  }
  rr$Item_1 <- as.character(rr$Item_1); rr$Item_2 <- as.character(rr$Item_2)
  rr$Factor_1 <- vapply(rr$Item_1,qv_residual_audit_primary_factor,character(1))
  rr$Factor_2 <- vapply(rr$Item_2,qv_residual_audit_primary_factor,character(1))
  rr$Same_Factor <- !is.na(rr$Factor_1) & !is.na(rr$Factor_2) & rr$Factor_1==rr$Factor_2
  rr$Review_ge_10 <- abs(rr$Residual_Correlation) >= .10
  rr$Strong_ge_15 <- abs(rr$Residual_Correlation) >= .15
  rr$Very_Strong_ge_20 <- abs(rr$Residual_Correlation) >= .20
  QV$residual_audit_pairs <- rr

  items <- rownames(mat); if(is.null(items)||!length(items)) items <- unique(c(rr$Item_1,rr$Item_2))
  p <- length(items); total_pairs <- p*(p-1)/2
  review <- rr[rr$Review_ge_10 %in% TRUE,,drop=FALSE]
  strong <- rr[rr$Strong_ge_15 %in% TRUE,,drop=FALSE]
  affected <- unique(c(review$Item_1,review$Item_2))
  review_rate <- if(total_pairs>0) nrow(review)/total_pairs else NA_real_
  affected_prop <- if(p>0) length(affected)/p else NA_real_
  total_mass <- sum(review$Absolute_Residual,na.rm=TRUE)

  # Item-level residual burden.
  burden <- lapply(items,function(it){
    z <- review[review$Item_1==it | review$Item_2==it,,drop=FALSE]
    data.frame(Item=it,Primary_Factor=qv_residual_audit_primary_factor(it),
               Review_Pairs=nrow(z),Strong_Pairs=sum(z$Strong_ge_15 %in% TRUE),
               Max_Abs_Residual=if(nrow(z))max(z$Absolute_Residual,na.rm=TRUE) else 0,
               Mean_Abs_Residual=if(nrow(z))mean(z$Absolute_Residual,na.rm=TRUE) else 0,
               Residual_Burden=if(nrow(z))sum(z$Absolute_Residual,na.rm=TRUE) else 0,
               stringsAsFactors=FALSE)
  })
  burden <- do.call(rbind,burden); burden <- burden[order(-burden$Residual_Burden,-burden$Max_Abs_Residual),,drop=FALSE]
  rownames(burden)<-NULL; QV$residual_audit_item_burden <- burden

  # Components based on stronger residual edges. Isolated singletons are omitted from the cluster table.
  comps <- qv_residual_audit_components(items,strong)
  comps <- comps[vapply(comps,length,integer(1))>=2L]
  clrows <- list(); cluster_pair_keys <- character()
  if(length(comps)) for(i in seq_along(comps)) {
    its <- comps[[i]]
    zall <- rr[rr$Item_1 %in% its & rr$Item_2 %in% its,,drop=FALSE]
    zr <- zall[zall$Review_ge_10 %in% TRUE,,drop=FALSE]
    zs <- zall[zall$Strong_ge_15 %in% TRUE,,drop=FALSE]
    fac <- unique(na.omit(c(zall$Factor_1,zall$Factor_2))); fac <- fac[nzchar(fac)]
    within <- length(fac)==1L
    possible <- length(its)*(length(its)-1)/2
    density <- if(possible>0)nrow(zs)/possible else NA_real_
    interp <- if(within && length(its)>=3L) 'Possible narrow subfacet / wording-method cluster' else if(within) 'Possible redundancy / shared wording-content' else 'Cross-factor residual cluster / broader misspecification'
    clrows[[length(clrows)+1L]] <- data.frame(
      Cluster=paste0('C',i),Items=paste(its,collapse=', '),N_Items=length(its),Factors=if(length(fac))paste(fac,collapse=', ') else 'Unknown',
      Within_Factor=if(within)'YES' else 'NO',Review_Pairs=nrow(zr),Strong_Pairs=nrow(zs),Strong_Edge_Density=round(density,3),
      Mean_Abs_Residual=round(if(nrow(zr))mean(zr$Absolute_Residual,na.rm=TRUE) else NA_real_,3),
      Max_Abs_Residual=round(if(nrow(zr))max(zr$Absolute_Residual,na.rm=TRUE) else NA_real_,3),Interpretation=interp,stringsAsFactors=FALSE)
    if(nrow(zr)) cluster_pair_keys <- c(cluster_pair_keys,paste(pmin(zr$Item_1,zr$Item_2),pmax(zr$Item_1,zr$Item_2),sep='||'))
  }
  clusters <- if(length(clrows)) do.call(rbind,clrows) else data.frame()
  if(nrow(clusters)) clusters <- clusters[order(-clusters$Max_Abs_Residual,-clusters$N_Items),,drop=FALSE]
  QV$residual_audit_clusters <- clusters

  key_all <- if(nrow(review)) paste(pmin(review$Item_1,review$Item_2),pmax(review$Item_1,review$Item_2),sep='||') else character()
  in_cluster <- key_all %in% unique(cluster_pair_keys)
  cluster_mass_share <- if(total_mass>0) sum(review$Absolute_Residual[in_cluster],na.rm=TRUE)/total_mass else 0
  within_share <- if(total_mass>0) sum(review$Absolute_Residual[review$Same_Factor %in% TRUE],na.rm=TRUE)/total_mass else 0

  # Descriptive teaching-oriented pattern classification, not a universal statistical test.
  pattern <- if(nrow(review)==0L || (is.finite(review_rate)&&review_rate<.02)) {
    'LIMITED RESIDUAL MISFIT'
  } else if(cluster_mass_share>=.60 && affected_prop<.70) {
    'LOCALIZED RESIDUAL MISFIT — REVIEW SPECIFIC ITEM CLUSTERS'
  } else if(review_rate>=.08 && affected_prop>=.70 && cluster_mass_share<.60) {
    'WIDESPREAD RESIDUAL MISFIT — SIMPLE-STRUCTURE CFA MAY BE TOO RESTRICTIVE'
  } else {
    'MIXED RESIDUAL MISFIT — LOCAL CLUSTERS PLUS BROADER SIMPLE-STRUCTURE TENSION'
  }
  next_step <- if(grepl('LOCALIZED',pattern)) {
    'Review the identified clusters for redundant wording, shared stems, method effects or defensible narrow subfacets before adding parameters.'
  } else if(grepl('WIDESPREAD',pattern)) {
    'Do not continue MI-by-MI CFA tuning. Consider whether ESEM or another less restrictive multidimensional representation is scientifically more appropriate.'
  } else if(grepl('MIXED',pattern)) {
    'Review the strongest local clusters, but also consider a less restrictive structural representation if global fit remains poor after defensible local review.'
  } else {
    'Residual structure is not the dominant source of misfit; review factor specification and other diagnostics.'
  }
  QV$residual_audit_status <- pattern
  QV$residual_audit_summary <- data.frame(
    Metric=c('Retained items','All item pairs','Residual pairs |r| >= .10','Residual pairs |r| >= .15','Items involved in |r| >= .10 pairs','Review-pair rate','Affected-item proportion','Residual mass captured inside strong clusters','Residual mass from within-factor pairs','Pattern classification'),
    Value=c(p,total_pairs,nrow(review),nrow(strong),length(affected),sprintf('%.1f%%',100*review_rate),sprintf('%.1f%%',100*affected_prop),sprintf('%.1f%%',100*cluster_mass_share),sprintf('%.1f%%',100*within_share),pattern),
    stringsAsFactors=FALSE)
  QV$residual_audit_next_step <- next_step
  sev <- if(grepl('WIDESPREAD|MIXED',pattern)) 'REVIEW' else 'PASS'
  qv_log(sev,'CFA','Residual structure audit',pattern,next_step,paste0(nrow(review),' residual pair(s) >= .10 across ',length(affected),'/',p,' items.'))
  qv_set_module('Residual structure audit','COMPLETE',pattern,next_step)
  TRUE
}
