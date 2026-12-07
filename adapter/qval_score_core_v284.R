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

# QVal dev.284 — shared score-source contract. Source only; no side effects.
# Both Guided and Manual use these routines. No silent imputation or type coercion.
qv284_numeric <- function(z, label='Score') {
  v <- trimws(as.character(z)); v[is.na(z)|!nzchar(v)] <- NA_character_
  ok <- is.na(v) | grepl('^[-+]?(?:[0-9]+\\.?[0-9]*|\\.[0-9]+)(?:[eE][-+]?[0-9]+)?$',v,perl=TRUE)
  if(any(!ok)) stop(paste(label,'contains nonnumeric, nonmissing values.'),call.=FALSE)
  z <- suppressWarnings(as.numeric(v)); z[!is.finite(z)] <- NA_real_; z
}
qv284_score <- function(data, definition, metadata=list(), default_method='mean', default_min_fraction=1) {
  name <- as.character(definition$name %||% 'Score')
  source <- as.character(definition$source_column %||% '')
  if(length(source)>1L) source<-source[1]
  if(nzchar(source)) {
    if(!source %in% names(data)) stop(paste('Precomputed score column not found:',source),call.=FALSE)
    z<-qv284_numeric(data[[source]],paste('Precomputed score',source))
    return(list(values=z,source='IMPORTED_COLUMN',source_column=source,name=name,items=character(),n=sum(is.finite(z)),score_method='none',min_fraction=NA_real_))
  }
  items<-unique(as.character(unlist(definition$items %||% list(),use.names=FALSE)))
  if(!length(items)||any(!items%in%names(data))) stop(paste('Score',name,'has absent indicator columns.'),call.=FALSE)
  method<-tolower(as.character(definition$score_method %||% default_method))
  if(!method %in% c('mean','sum')) stop('Score method must be mean or sum.',call.=FALSE)
  fraction<-suppressWarnings(as.numeric(definition$min_fraction %||% default_min_fraction))
  if(length(fraction)!=1L||!is.finite(fraction)||fraction<=0||fraction>1)stop('Score minimum observed-item fraction must be in (0,1].',call.=FALSE)
  mat<-lapply(items,function(it){
    meta<-metadata[[it]]
    raw<-as.character(data[[it]])
    if(!is.null(meta)){
      codes<-as.character(unlist(meta$missing_codes %||% list(),use.names=FALSE))
      if(length(codes))raw[!is.na(raw)&trimws(raw)%in%codes]<-NA_character_
    }
    z<-qv284_numeric(raw,paste('Questionnaire item',it))
    if(!is.null(meta)){
      if(isTRUE(meta$reverse)){
        lo<-suppressWarnings(as.numeric(meta$min_value));hi<-suppressWarnings(as.numeric(meta$max_value))
        if(length(lo)!=1L||length(hi)!=1L||!is.finite(lo)||!is.finite(hi)||lo>=hi) stop(paste('Reverse scoring requires finite bounds for',it),call.=FALSE)
        z<-lo+hi-z
      }
    };z
  })
  m<-do.call(cbind,mat); colnames(m)<-items
  count<-rowSums(is.finite(m));m[!is.finite(m)]<-NA_real_
  z<-if(method=='sum')rowSums(m,na.rm=TRUE)else rowMeans(m,na.rm=TRUE)
  z[count<ceiling(fraction*length(items)-1e-10)]<-NA_real_
  list(values=z,source='CALCULATED',source_column=NULL,name=name,items=items,n=sum(is.finite(z)),score_method=method,min_fraction=fraction)
}
