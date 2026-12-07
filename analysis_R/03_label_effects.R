# RNF 25-28-03166 | Study B | 03: displayed authorship labels
# RStudio: open in the November project, then Source. Base R only.
# Same sample as 02_detection_attention.R. No age exclusions.
# Analyze positions 3-6 only. No prompt effects or new research directions.
# All exported data are aggregate. No modification of source RDS.

args <- commandArgs(trailingOnly = TRUE)
input <- if (length(args)) args[1L] else file.path('01_prepared','prepared_all.rds')
if (!file.exists(input)) input <- file.choose()
input <- normalizePath(input, mustWork = TRUE)
z <- readRDS(input)
stopifnot(is.list(z), all(c('participants','ratings','key') %in% names(z)))
out <- file.path(dirname(dirname(input)), '03_label_effects')
dir.create(out, recursive = TRUE, showWarnings = FALSE)
p0 <- z$participants; r0 <- z$ratings
stopifnot(!anyDuplicated(p0$respondent_id), !anyNA(p0$respondent_id),
          all(p0$consent == 'Согласен(на)'), !anyNA(p0$attention_ok),
          all(table(r0$respondent_id) == 6L),
          setequal(p0$respondent_id, r0$respondent_id))
p <- p0[p0$attention_ok, , drop = FALSE]
r <- r0[r0$respondent_id %in% p$respondent_id, , drop = FALSE]
d <- r[r$block == 'LABELED', , drop = FALSE]
stopifnot(nrow(p)==303L, nrow(r)==1818L, nrow(d)==1212L,
          all(table(d$respondent_id)==4L),
          !anyDuplicated(d[c('respondent_id','position')]),
          all(d$position %in% 3:6), all(d$attention_ok),
          all(d$actual_origin %in% c('HUMAN','AI')),
          all(d$presented_label %in% c('HUMAN','AI')),
          all(table(d$respondent_id,d$actual_origin)==2L),
          all(table(d$respondent_id,d$presented_label)==2L),
          all(d$arm %in% c('TRUTHFUL','REVERSED')),
          all(d$label_truthful == (d$presented_label==d$actual_origin)),
          all(d$label_truthful == (d$arm=='TRUTHFUL')))
forms <- LETTERS[1:6]
truth <- c('A','C','E'); rev <- c('B','D','F')
expected <- c(A=52L,B=49L,C=52L,D=50L,E=51L,F=49L)
stopifnot(all(table(factor(p$form, levels=forms))==expected),
          all(d$form == p$form[match(d$respondent_id,p$respondent_id)]))
# Verify paired forms really have identical stimuli/positions and reversed labels.
for (i in seq_along(truth)) {
  cols <- c('position','stimulus_id','actual_origin','presented_label')
  a <- unique(d[d$form==truth[i], cols]); b <- unique(d[d$form==rev[i], cols])
  a <- a[order(a$position),]; b <- b[order(b$position),]
  stopifnot(nrow(a)==4L,nrow(b)==4L,all(a$position==b$position),
            all(a$stimulus_id==b$stimulus_id),all(a$actual_origin==b$actual_origin),
            all(a$presented_label!=b$presented_label),
            all(a$presented_label==a$actual_origin),
            all(b$presented_label!=b$actual_origin))
}
# The agreement item has a non-ordinal indifference category. Primary contrast:
# positive agreement (Да / Скорее да) vs all other responses. Keep every category
# in the descriptive table; indifference is NOT treated as disagreement.
ag_levels <- c('Да','Скорее да','Мне все равно','Скорее нет','Нет')
stopifnot(all(d$agreement %in% ag_levels),
          all(d$invented_facts %in% c('Да','Нет')),
          all(d$rely_on_text %in% c('Да','Нет')),
          all(d$share_text %in% c('Да','Нет')),
          all(d$label_match %in% c('Да','Нет','Затрудняюсь ответить')))
d$agree_positive <- as.integer(d$agreement %in% c('Да','Скорее да'))
d$perceived_invention <- as.integer(d$invented_facts=='Да')
d$rely_yes <- as.integer(d$rely_on_text=='Да')
d$share_yes <- as.integer(d$share_text=='Да')
endpoints <- c('agree_positive','perceived_invention','rely_yes','share_yes')
# Each form has 2 human and 2 AI stimuli per respondent. Use per-participant
# means within actual origin. Keep the within-respondent covariance, because
# the displayed labels of the two origins are opposite in each form.
h <- aggregate(d[endpoints], list(respondent_id=d$respondent_id,
                                  form=d$form, actual_origin=d$actual_origin), mean)
# The two means per participant are aligned before computing contrasts.
H <- h[h$actual_origin=='HUMAN',]; I <- h[h$actual_origin=='AI',]
H <- H[match(p$respondent_id,H$respondent_id),]; I <- I[match(p$respondent_id,I$respondent_id),]
stopifnot(nrow(H)==nrow(p),nrow(I)==nrow(p),all(H$respondent_id==p$respondent_id),
          all(I$respondent_id==p$respondent_id),all(H$form==p$form),all(I$form==p$form))
# Equal weights for the three form pairs and the two origins: same stimulus
# composition on both sides of every contrast regardless of small n imbalances.
# Difference is always AI label minus HUMAN label, in percentage points.
# CI and p: linear contrast of six independent form-specific sample means;
# respondent is the unit, Welch-Satterthwaite approximation. Conditional on
# the fixed stimuli and implemented form groups, not a randomized causal claim.
contrast <- function(nm, scope) {
  M <- matrix(NA_real_,nrow=6,ncol=4,dimnames=list(forms,c('human_label','ai_label','component','variance')))
  n <- as.integer(table(factor(p$form,levels=forms)))
  for (j in seq_along(forms)) {
    f <- forms[j]; take <- p$form==f; t <- f %in% truth
    hv <- H[[nm]][take]; iv <- I[[nm]][take]
    if (scope=='ALL') {
      # Each cell contributes 1/6; in truthful forms H has human label and I AI.
      v <- if(t) iv-hv else hv-iv
      M[j,'human_label'] <- mean(if(t) hv else iv)/6
      M[j,'ai_label'] <- mean(if(t) iv else hv)/6
    } else if(scope=='HUMAN') {
      v <- if(t) -hv else hv
      M[j,'human_label'] <- if(t) mean(hv)/3 else 0
      M[j,'ai_label'] <- if(t) 0 else mean(hv)/3
    } else {
      v <- if(t) iv else -iv
      M[j,'human_label'] <- if(t) 0 else mean(iv)/3
      M[j,'ai_label'] <- if(t) mean(iv)/3 else 0
    }
    w <- if(scope=='ALL') 1/6 else 1/3
    M[j,'component'] <- w*mean(v)
    M[j,'variance'] <- w^2*var(v)/length(v)
  }
  delta <- sum(M[,'component']); varpart <- M[,'variance']; se <- sqrt(sum(varpart))
  df <- if(se>0) sum(varpart)^2/sum(varpart^2/(n-1)) else Inf
  critical <- qt(.975,df)
  pval <- if(se>0) 2*pt(-abs(delta/se),df) else if(delta==0) 1 else NA_real_
  stopifnot(abs(delta-(sum(M[,'ai_label'])-sum(M[,'human_label'])))<1e-10)
  data.frame(scope=scope,endpoint=nm,human_label_pct=100*sum(M[,'human_label']),
             ai_label_pct=100*sum(M[,'ai_label']),difference_pp=100*delta,
             lower_95_pp=100*(delta-critical*se),upper_95_pp=100*(delta+critical*se),
             se_pp=100*se,df=df,p=pval)
}
res <- do.call(rbind,lapply(c('ALL','HUMAN','AI'),function(s)
  do.call(rbind,lapply(endpoints,contrast,scope=s))))
# BH: four primary overall contrasts and eight secondary origin-specific ones.
res$q <- NA_real_
res$q[res$scope=='ALL'] <- p.adjust(res$p[res$scope=='ALL'],method='BH')
res$q[res$scope!='ALL'] <- p.adjust(res$p[res$scope!='ALL'],method='BH')

# Preserve interpretable raw counts/rates alongside standardized contrasts.
cell <- do.call(rbind,lapply(split(d,list(d$pair,d$actual_origin,d$presented_label),drop=TRUE),function(x){
  data.frame(pair=x$pair[1],actual_origin=x$actual_origin[1],
             presented_label=x$presented_label[1],form=x$form[1],
             n_participants=length(unique(x$respondent_id)),n_ratings=nrow(x),
             as.list(100*colMeans(x[endpoints])))
}))
row.names(cell)<-NULL
# Full agreement distribution, and agreement with the displayed label. The latter
# is a post-label self-report; it is not independent detection or a filter.
distribution <- function(variable,levels){
  do.call(rbind,lapply(split(d,list(d$actual_origin,d$presented_label),drop=TRUE),function(x){
    t <- table(factor(x[[variable]],levels=levels));
    data.frame(actual_origin=x$actual_origin[1],presented_label=x$presented_label[1],
               arm=x$arm[1],answer=levels,n=as.integer(t),denominator=nrow(x),
               percent=100*as.numeric(t)/nrow(x))
  }))
}
ag <- distribution('agreement',ag_levels)
lm <- distribution('label_match',c('Да','Нет','Затрудняюсь ответить'))
# Collapsed descriptives for truthful and reversed conditions, not causal effects.
lm_arm <- do.call(rbind,lapply(split(d,d$arm),function(x){
  lev <- c('Да','Нет','Затрудняюсь ответить'); t <- table(factor(x$label_match,levels=lev))
  data.frame(arm=x$arm[1],answer=lev,n=as.integer(t),denominator=nrow(x),percent=100*as.numeric(t)/nrow(x))
}))
write_tab <- function(x,nm) write.csv(x,file.path(out,nm),row.names=FALSE,na='',fileEncoding='UTF-8')
write_tab(res,'03_label_contrasts.csv')
write_tab(cell,'03_cells.csv')
write_tab(ag,'03_agreement_distribution.csv')
write_tab(lm,'03_label_match_by_origin.csv')
write_tab(lm_arm,'03_label_match_by_arm.csv')
show <- function(x) capture.output(print(x,row.names=FALSE,digits=5))
report <- c('STUDY B: DISPLAYED AUTHORSHIP LABELS',
            paste('Input MD5:',unname(tools::md5sum(input))),
            'Sample: consent and attention check pass; no age exclusions (same as step 02).',
            paste('Participants:',nrow(p)),paste('Labeled profiles:',nrow(d)),
            paste('Unique labeled stimuli:',length(unique(d$stimulus_id))),
            'Only positions 3-6. Identical stimuli and positions verified within form pairs AB/CD/EF.',
            'Agreement: yes or rather yes vs all other answers; indifference is not called disagreement.',
            'Other endpoints are binary yes: perceived invention, reliance, sharing.',
            'All contrasts: displayed AI label minus displayed HUMAN label, percentage points.',
            'Equal weights for form pairs and origins; participant-level means preserve dependence.',
            '95% CIs and p: Welch-Satterthwaite linear contrasts of form-specific participant means.',
            'BH q: 4 primary overall contrasts; 8 secondary origin-specific contrasts as separate family.',
            'Conditional on the fixed stimuli and implemented form groups; no documented random allocation.',
            'No comparison of label presence vs absence or prompt effects.',
            '', 'PRIMARY STANDARDIZED LABEL CONTRASTS',show(res[res$scope=='ALL',]),
            '', 'SECONDARY CONTRASTS BY ACTUAL ORIGIN',show(res[res$scope!='ALL',]),
            '', 'RAW CELL RATES (PERCENT)',show(cell),
            '', 'FULL AGREEMENT RESPONSE DISTRIBUTIONS',show(ag),
            '', 'SELF-REPORTED LABEL MATCH BY ACTUAL ORIGIN AND DISPLAYED LABEL',show(lm),
            '', 'SELF-REPORTED LABEL MATCH BY ARM',show(lm_arm),
            '', 'Label match is post-exposure self-report, not independent source detection.',
            '', capture.output(sessionInfo()))
writeLines(report,file.path(out,'03_LABEL_REPORT.txt'),useBytes=TRUE)
cat(paste(report,collapse='\n'),'\n\nSaved to: ',out,'\n',sep='')
