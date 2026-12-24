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

# QVal dev.258 — independent Manual Longitudinal Change & Responsiveness.
# Requires core helpers fail() and qv_stage(), and prevalidated numeric x.
qv_run_manual_longitudinal <- function(cfg,df,x,vars,base) {
  opt<-cfg$longitudinal
  if(is.null(opt))fail('Manual longitudinal settings are missing.')
  val<-function(v,default='')if(is.null(v)||length(v)==0L)default else as.character(v[[1]])
  safe<-function(v)if(length(v)==1L&&is.finite(v))as.numeric(v) else NULL
  id<-val(opt$id_column);tc<-val(opt$time_column);t1<-val(opt$t1,'T1');t2<-val(opt$t2,'T2')
  if(!all(c(id,tc)%in%names(df))||id==tc||id%in%vars||tc%in%vars||t1==t2||!nzchar(t1)||!nzchar(t2))fail('Choose separate ID and time columns with distinct T1/T2 labels, outside selected items.')
  ids<-trimws(as.character(df[[id]]));times<-trimws(as.character(df[[tc]]))
  if(anyNA(ids)||any(!nzchar(ids))||anyNA(times)||any(!nzchar(times)))fail('Missing IDs or occasion values: correct the dataset.')
  ix<-which(times%in%c(t1,t2));if(!length(ix)||anyDuplicated(paste(ids[ix],times[ix],sep='\034')))fail('Missing occasions or duplicate participant–occasion rows.')
  ia<-ix[times[ix]==t1];ib<-ix[times[ix]==t2];matched<-sort(intersect(ids[ia],ids[ib]));if(length(matched)<3L)fail('At least three matched participants are required.')
  ia<-ia[match(matched,ids[ia])];ib<-ib[match(matched,ids[ib])]
  fmap<-opt$factor_map;scores<-unlist(opt$scores,use.names=FALSE);if(!length(scores))fail('Select at least one score.')
  agg<-val(opt$aggregation,'mean');if(!agg%in%c('mean','sum','prorated_sum'))fail('Unsupported aggregation.')
  minprop<-as.numeric(opt$min_proportion %||% 0.8);if(length(minprop)!=1L||!is.finite(minprop)||minprop<=0||minprop>1)fail('Minimum valid item proportion must be in (0,1].')
  B<-as.integer(opt$bootstrap_replicates %||% 1000L);seed<-as.integer(opt$seed %||% 2026L)
  if(length(B)!=1L||!is.finite(B)||B<200||B>5000||!is.finite(seed))fail('Use 200–5000 bootstrap replications and integer random seed.')
  choice<-val(opt$test,'wilcoxon');if(!choice%in%c('t','wilcoxon'))fail('Unsupported paired test selection.')
  direction<-val(opt$direction,'higher');if(!direction%in%c('higher','lower'))fail('Direction must be higher or lower.')
  anchor<-val(opt$anchor_column);stable<-val(opt$stable_class);changed<-val(opt$changed_class)
  anchor_mode<-val(opt$anchor_mode,'improvement');if(!anchor_mode%in%c('improvement','worsening'))fail('Invalid anchor comparison direction.')
  if(nzchar(anchor)&&(!anchor%in%names(df)||anchor%in%vars||anchor%in%c(id,tc)||!nzchar(stable)||!nzchar(changed)||stable==changed))fail('Anchor needs a separate available column and distinct stable and change categories.')
  # Shared numerical implementation — same definitions as Guided dev.294.
  boot<-function(u,v,fun,offset,stratified=FALSE) qv_lg_boot(u,v,fun,B,seed+offset,stratified)
  scorevec<-function(index,it) qv_lg_score(x[index,it,drop=FALSE],agg,minprop)
  auc<-qv_lg_auc
  youden<-qv_lg_youden
  desc<-list();change<-list();responsive<-list();anchorrows<-list();microws<-list();points<-list();warnings<-list();rcirows<-list()
  # dev.351: Jacobson-Truax reliable change index. Reliability = Cronbach alpha of the score's items at T1
  # (complete cases) unless the user gives one value (for example, a test-retest ICC).
  rci_rel_user<-suppressWarnings(as.numeric(opt$rci_reliability %||% NA_real_))
  if(length(rci_rel_user)!=1L) rci_rel_user<-NA_real_
  if(is.finite(rci_rel_user)&&(rci_rel_user<=0||rci_rel_user>=1)) fail('Reliability for the reliable change index must be between 0 and 1.')
  rci_alpha<-function(it){z<-x[ia,it,drop=FALSE];z<-z[stats::complete.cases(z),,drop=FALSE];k<-ncol(z)
    if(k<2L||nrow(z)<3L)return(NA_real_);S<-stats::cov(z);if(sum(S)<=0)return(NA_real_);k/(k-1)*(1-sum(diag(S))/sum(S))}
  qv_stage('longitudinal.start',list(n_matched=length(matched),scores=as.list(scores)))
  for(si in seq_along(scores)) {
    s<-scores[[si]]
    if(startsWith(s,'RAW:')){nm<-substring(s,5);if(!nm%in%vars)fail(paste('Unknown raw score:',nm));u0<-x[ia,nm];v0<-x[ib,nm]}
    else {it<-if(s=='TOTAL')vars else vars[vapply(vars,function(i)identical(val(fmap[[i]]),s),logical(1))];if(!length(it))fail(paste('Selected score has no items:',s));u0<-scorevec(ia,it);v0<-scorevec(ib,it)}
    good<-is.finite(u0)&is.finite(v0);u<-u0[good];v<-v0[good];n<-length(u);d<-v-u
    if(n<3L){warnings[[length(warnings)+1L]]<-paste(s,'has fewer than 3 complete pairs.');next}
    mean1<-mean(u);mean2<-mean(v);sd1<-sd(u);sd2<-sd(v)
    core<-qv_lg_change(u,v,B,seed+si*100L,choice)
    md<-core$mean_change;sdd<-sd(d);ci<-core$change_ci;es<-core$es;srm<-core$srm
    t_p<-core$t_p;w_p<-core$wilcoxon_p;test_stat<-if(choice=='t')tryCatch(unname(t.test(d)$statistic),error=function(e)NA_real_) else tryCatch(unname(suppressWarnings(wilcox.test(d,mu=0,exact=FALSE)$statistic)),error=function(e)NA_real_)
    beci<-core$es_bootstrap;bsci<-core$srm_bootstrap
    if(n<30L)warnings[[length(warnings)+1L]]<-paste(s,'has fewer than 30 paired scores; interpret precision cautiously.')
    desc[[length(desc)+1L]]<-list(score=s,n=n,n_excluded=length(matched)-n,precision_flag=if(n<30)'SMALL N — REVIEW' else 'OK',t1_mean=mean1,t1_sd=sd1,t1_median=median(u),t1_q1=unname(quantile(u,.25)),t1_q3=unname(quantile(u,.75)),t2_mean=mean2,t2_sd=sd2,t2_median=median(v),t2_q1=unname(quantile(v,.25)),t2_q3=unname(quantile(v,.75)))
    change[[length(change)+1L]]<-list(score=s,n=n,mean_change=md,change_ci=list(lower=ci[1],upper=ci[2]),median_paired_difference=median(d),paired_test=choice,paired_test_statistic=safe(test_stat),paired_test_p=safe(if(choice=='t')t_p else w_p),paired_t_p=safe(t_p),wilcoxon_p=safe(w_p))
    responsive[[length(responsive)+1L]]<-list(score=s,n=n,es=safe(es),es_ci=if(is.null(beci))NULL else beci$ci,es_bootstrap=beci,srm=safe(srm),srm_ci=if(is.null(bsci))NULL else bsci$ci,srm_bootstrap=bsci)
    rel_src<-if(is.finite(rci_rel_user))'User-specified reliability' else 'Cronbach alpha at T1'
    rel<-if(is.finite(rci_rel_user)) rci_rel_user else if(startsWith(s,'RAW:')) NA_real_ else rci_alpha(it)
    if(is.finite(rel)&&rel>0&&rel<1&&is.finite(sd1)&&sd1>0){
      sem<-sd1*sqrt(1-rel);sdiff<-sqrt(2)*sem;rc<-d/sdiff;orc<-if(direction=='higher')rc else -rc
      rcirows[[length(rcirows)+1L]]<-list(score=s,n=n,reliability=rel,reliability_source=rel_src,sd_t1=sd1,sem=sem,s_diff=sdiff,
        reliable_change_threshold=1.96*sdiff,n_improved=sum(orc>1.96),n_no_change=sum(abs(orc)<=1.96),n_deteriorated=sum(orc< -1.96),
        pct_improved=100*mean(orc>1.96),pct_no_change=100*mean(abs(orc)<=1.96),pct_deteriorated=100*mean(orc< -1.96))
    } else rcirows[[length(rcirows)+1L]]<-list(score=s,n=n,reliability=if(is.finite(rel))rel else NULL,reliability_source=rel_src,
        reason=if(startsWith(s,'RAW:')&&!is.finite(rci_rel_user))'A single raw variable has no internal consistency; enter a reliability value (for example, a test-retest ICC).' else 'Reliability or baseline SD is not usable for the reliable change index.')
    points[[s]]<-list(individual=lapply(seq_len(n),function(i)list(t1=u[i],t2=v[i])),baseline_change=lapply(seq_len(n),function(i)list(baseline=u[i],change=d[i])))
    if(!nzchar(anchor))next
    av<-trimws(as.character(df[[anchor]][ib[good]]));ok<-!is.na(av)&av%in%c(stable,changed);z<-if(direction=='higher')d[ok] else -d[ok];grp<-as.integer(av[ok]==changed);n0<-sum(grp==0);n1<-sum(grp==1);nn<-length(z)
    if(n0<3L||n1<3L){warnings[[length(warnings)+1L]]<-paste(s,'anchor comparison requires at least 3 observations per category; no AUC/MIC produced.');next}
    # Shared stratified participant bootstrap and the same candidate-MIC convention as Guided.
    oriented<-if(anchor_mode=='worsening')-z else z
    reference<-qv_lg_anchor(oriented,grp,B,seed+si*1000L)
    auc_value<-reference$auc;ci_auc<-reference$auc_ci
    rho<-reference$rho;p_rho<-reference$rho_p;ci_rho<-reference$rho_ci
    anchorrows[[length(anchorrows)+1L]]<-list(score=s,anchor=anchor,stable_class=stable,change_class=changed,comparison=anchor_mode,n=nn,n_stable=n0,n_changed=n1,spearman_rho=safe(rho),spearman_p=safe(p_rho),rho_ci=ci_rho$ci,auc=safe(auc_value),auc_ci=ci_auc$ci,auc_bootstrap=ci_auc,rho_bootstrap=ci_rho,
      decision='EXPLORATORY',caution=reference$caution,
      # dev.351: Guyatt responsiveness ratio = mean oriented change in the changed group / SD of change in the stable group.
      changed_mean_change=safe(mean(oriented[grp==1])),stable_sd_change=safe(stats::sd(oriented[grp==0])),
      guyatt_ratio=safe({sds<-stats::sd(oriented[grp==0]);if(is.finite(sds)&&sds>0)mean(oriented[grp==1])/sds else NA_real_}))
    ym<-reference$mic
    if(!is.null(ym)){
      signed_factor<-if(direction=='higher')1 else -1
      if(anchor_mode=='worsening')signed_factor <- -signed_factor
      microws[[length(microws)+1L]]<-list(score=s,n=nn,candidate_mic=ym$threshold,mic_ci=reference$mic_ci$ci,sensitivity=ym$sensitivity,specificity=ym$specificity,
        sensitivity_ci=reference$sensitivity_ci$ci,specificity_ci=reference$specificity_ci$ci,
        candidate_mic_signed=ym$threshold*signed_factor,mic_ci_signed=if(is.null(reference$mic_ci$ci))NULL else list(lower=min(unlist(reference$mic_ci$ci)*signed_factor),upper=max(unlist(reference$mic_ci$ci)*signed_factor)),
        youden_j=ym$J,bootstrap_valid=reference$mic_ci$valid,bootstrap_requested=B,
        orientation=if(anchor_mode=='worsening')'greater worsening' else 'greater improvement',status='Exploratory; derived and assessed in the same sample',
        proportion_changed=reference$proportion_changed,prevalence_warning=if(nzchar(reference$mic_prevalence_warning))reference$mic_prevalence_warning else NULL)
      if(nzchar(reference$mic_prevalence_warning))warnings[[length(warnings)+1L]]<-paste(s,reference$mic_prevalence_warning)
    }
    if(n0<10L||n1<10L)warnings[[length(warnings)+1L]]<-paste(s,'anchor group has <10 participants: unstable candidate MIC and AUC CI.')
    # Rounded ROC vertices for plotting (no participant-level identifiers).
    thresholds<-c(Inf,sort(unique(oriented),decreasing=TRUE),-Inf)
    if(length(thresholds)>500L) thresholds<-unique(c(Inf,as.numeric(quantile(oriented,seq(0,1,length.out=250))),-Inf))
    rocpoints<-lapply(thresholds,function(cut){pred<-oriented>=cut;list(fpr=sum(pred&grp==0)/n0,tpr=sum(pred&grp==1)/n1)})
    points[[s]]$roc<-rocpoints
  }
  base$longitudinal<-list(engine_version='shared-v294',n_matched=length(matched),n_t1=length(ia),n_t2=length(ib),time_labels=list(t1=t1,t2=t2),descriptives=desc,change=change,responsiveness=responsive,reliable_change=rcirows,anchor=anchorrows,mic=microws,plot_data=points,warnings=warnings,options=list(test=choice,aggregation=agg,min_proportion=minprop,bootstrap_replicates=B,seed=seed,anchor_mode=anchor_mode,direction=direction,ci_level=.95))
  if(!length(desc))base$status<-'REVIEW_REQUIRED'
  qv_stage('longitudinal.complete',list(n_matched=length(matched),scores=length(desc),anchors=length(anchorrows)))
  base
}
