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

# dev.284 — shared group regression (Guided and Manual)
# Prespecified independent groups, optional second grouping factor and adjustment variables.
# HC3 inference, empirical standardization, no data-dependent covariate selection.
qv284_group_regression <- function(df, response, group_col, group_levels=NULL,
                                   covariates=character(), second_group=NULL,
                                   interaction=FALSE, robust=TRUE, level=.95,
                                   p_adjust='holm', covariate_types=list()) {
  if(!group_col %in% names(df))stop('Primary group column is absent.')
  if(length(response)!=nrow(df))stop('Outcome and dataset row counts differ.')
  covariates<-unique(as.character(unlist(covariates,use.names=FALSE)))
  second_group<-as.character(second_group %||% '');if(!length(second_group))second_group<-''
  if(nzchar(second_group)&&!second_group%in%names(df))stop('Second group column is absent.')
  if(any(!covariates%in%names(df)))stop('Some covariate columns are absent.')
  if(anyDuplicated(c(group_col,second_group[nzchar(second_group)],covariates)))stop('Group and covariate roles must be distinct.')
  if(!p_adjust %in% c('none','holm','BH','bonferroni'))stop('Unknown multiplicity correction.')
  if(!is.finite(level)||length(level)!=1L||level<=.5||level>=1)stop('Invalid confidence level.')
  dat<-data.frame(Y=as.numeric(response),G=trimws(as.character(df[[group_col]])))
  dat$G[!nzchar(dat$G)]<-NA_character_
  if(nzchar(second_group)){dat$H<-trimws(as.character(df[[second_group]]));dat$H[!nzchar(dat$H)]<-NA_character_}
  covmap<-list()
  for(i in seq_along(covariates)){
    orig<-covariates[[i]];v<-df[[orig]];nm<-paste0('C',i)
    kind<-as.character(covariate_types[[orig]] %||% '')
    if(kind=='categorical'){
      raw<-trimws(as.character(v));raw[!nzchar(raw)]<-NA_character_
      dat[[nm]]<-factor(raw)
    }else if(kind=='numeric'){
      raw<-trimws(as.character(v));raw[!nzchar(raw)]<-NA_character_
      dat[[nm]]<-suppressWarnings(as.numeric(raw))
      if(any(!is.na(raw)&!is.finite(dat[[nm]])))stop(paste('Quantitative covariate is not numeric:',orig))
    }else if(is.numeric(v)){
      dat[[nm]]<-as.numeric(v)
    }else{
      raw<-trimws(as.character(v));raw[!nzchar(raw)]<-NA_character_
      asnum<-suppressWarnings(as.numeric(raw))
      if(all(is.finite(asnum[!is.na(raw)])))dat[[nm]]<-asnum
      else dat[[nm]]<-factor(raw)
    }
    covmap[[nm]]<-orig
  }
  ok<-complete.cases(dat)&is.finite(dat$Y)
  if(!is.null(group_levels)&&length(group_levels))ok<-ok&dat$G%in%group_levels
  dat<-dat[ok,,drop=FALSE]
  if(nrow(dat)<20L)stop('Adjusted regression requires >=20 complete observations.')
  groups<-if(!is.null(group_levels)&&length(group_levels))intersect(as.character(group_levels),unique(dat$G)) else unique(dat$G)
  if(length(groups)<2L)stop('Adjusted regression requires two or more groups.')
  dat$G<-factor(dat$G,levels=groups)
  if(any(table(dat$G)<5L))stop('At least five evaluable observations per primary group are required.')
  if(nzchar(second_group)){
    dat$H<-droplevels(factor(dat$H));if(nlevels(dat$H)<2L)stop('Second grouping factor has fewer than two observed groups.')
    if(isTRUE(interaction)&&any(table(dat$G,dat$H)<3))stop('Interaction requires >=3 observations in each group-by-group cell.')
  } else if(isTRUE(interaction))stop('Interaction requires a second grouping factor.')
  rhs<-if(nzchar(second_group))if(isTRUE(interaction))'G*H' else 'G+H' else 'G'
  if(length(covmap))rhs<-paste(rhs,paste(names(covmap),collapse='+'),sep='+')
  form<-stats::as.formula(paste('Y ~',rhs))
  fit<-stats::lm(form,data=dat,x=TRUE,y=TRUE)
  X<-stats::model.matrix(fit);res<-stats::residuals(fit);n<-nrow(X);k<-ncol(X);dfres<-stats::df.residual(fit)
  if(dfres<5L||qr(X)$rank<k)stop('Regression is rank deficient or has fewer than five residual degrees of freedom.')
  B<-solve(crossprod(X));h<-rowSums((X%*%B)*X)
  if(any(!is.finite(h))||any(h>=1-1e-8))stop('HC3 is unstable because leverage is approximately 1.')
  cov<-if(isTRUE(robust)){
    adj<-res/(1-h); B%*%crossprod(X*adj)%*%B
  }else stats::vcov(fit)
  co<-as.numeric(stats::coef(fit));se<-sqrt(diag(cov));t<-co/se
  crit<-stats::qt((1+level)/2,dfres)
  ps<-2*stats::pt(-abs(t),dfres)
  coefficients<-data.frame(term=names(stats::coef(fit)),estimate=co,se=se,df=dfres,statistic=t,p=ps,
          ci_low=co-crit*se,ci_high=co+crit*se,stringsAsFactors=FALSE)
  # Human-readable model-matrix labels, with original column names and factor levels.
  readable_term<-function(term){
    if(identical(term,'(Intercept)'))return(list(label='Intercept',role='Intercept'))
    if(startsWith(term,'G'))return(list(label=paste0(group_col,' · ',substring(term,2),' vs ',levels(dat$G)[1]),role='Grouping variable'))
    if(startsWith(term,'H')&&nzchar(second_group))return(list(label=paste0(second_group,' · ',substring(term,2)),role='Grouping variable'))
    for(nm in names(covmap)[order(nchar(names(covmap)),decreasing=TRUE)]){
      if(identical(term,nm))return(list(label=paste0(covmap[[nm]],' (per unit)'),role='Covariate'))
      if(startsWith(term,nm)){
        ref<-if(is.factor(dat[[nm]]))paste0(' vs ',levels(dat[[nm]])[1]) else ''
        return(list(label=paste0(covmap[[nm]],' · ',substring(term,nchar(nm)+1L),ref),role='Covariate'))
      }
    }
    list(label=term,role='Model term')
  }
  readable<-lapply(coefficients$term,readable_term)
  coefficients$term_label<-vapply(readable,`[[`,character(1),'label')
  coefficients$predictor_role<-vapply(readable,`[[`,character(1),'role')
  # Standardized marginal predictions: average over the same empirical covariate
  # distribution for every counterfactual primary-group value.
  mx<-function(g, second=NULL){
    nd<-dat;nd$G<-factor(rep(g,nrow(nd)),levels=levels(dat$G))
    if(!is.null(second)&&nzchar(second))nd$H<-factor(rep(second,nrow(nd)),levels=levels(dat$H))
    colMeans(stats::model.matrix(stats::delete.response(stats::terms(fit)),data=nd,
                        contrasts.arg=fit$contrasts)[,colnames(X),drop=FALSE])
  }
  contexts<-if(nzchar(second_group)&&isTRUE(interaction))c('OVERALL',levels(dat$H))else 'OVERALL'
  estimates<-list(); contrasts<-list();ii<-jj<-0L
  for(ctx in contexts){
    second<-if(identical(ctx,'OVERALL'))NULL else ctx
    vecs<-lapply(groups,function(g)mx(g,second));names(vecs)<-groups
    for(g in groups){w<-vecs[[g]];mu<-sum(w*co);ss<-sqrt(as.numeric(t(w)%*%cov%*%w));ii<-ii+1L
      estimates[[ii]]<-data.frame(group=g,second_group=ctx,adjusted_mean=mu,se=ss,ci_low=mu-crit*ss,ci_high=mu+crit*ss,stringsAsFactors=FALSE)
    }
    for(comb in combn(groups,2,simplify=FALSE)){
      w<-vecs[[comb[1]]]-vecs[[comb[2]]];delta<-sum(w*co);ss<-sqrt(as.numeric(t(w)%*%cov%*%w))
      pp<-2*stats::pt(-abs(delta/ss),dfres);jj<-jj+1L
      contrasts[[jj]]<-data.frame(group1=comb[1],group2=comb[2],second_group=ctx,
               adjusted_difference=delta,se=ss,ci_low=delta-crit*ss,ci_high=delta+crit*ss,
               df=dfres,p=pp,stringsAsFactors=FALSE)
    }
  }
  cd<-do.call(rbind,contrasts);cd$p_adjusted<-cd$p
  for(ctx in unique(cd$second_group)){
    idx<-which(cd$second_group==ctx)
    cd$p_adjusted[idx]<-if(p_adjust=='none')cd$p[idx] else stats::p.adjust(cd$p[idx],method=p_adjust)
  }
  lm_sum<-summary(fit)
  list(status='ESTIMATED',n=n,groups=groups,group_column=group_col,
       second_group_column=if(nzchar(second_group))second_group else NULL,
       interaction=isTRUE(interaction),covariates=covariates,formula=paste(deparse(form),collapse=''),
       se_method=if(isTRUE(robust))'HC3' else 'OLS',coefficient_table=coefficients,
       adjusted_means=do.call(rbind,estimates),adjusted_contrasts=cd,
       r_squared=lm_sum$r.squared,adjusted_r_squared=lm_sum$adj.r.squared,
       residual_df=dfres,max_leverage=max(h),condition_number=kappa(X),
       sample_policy='Complete cases on score, groups and prespecified covariates; no imputation',
       contrast_policy='Same empirical covariate distribution in every counterfactual group; robust t CI')
}
