# RNF 25-28-03166 | Study B | 04: BASIC vs AUTHOR prompts
# Run with Source in RStudio (November project). Base R only.
# Primary analysis: six marked AI stimuli; one BASIC and one AUTHOR
# per respondent, with the same displayed label. The three RP series
# (RP01, RP05, RP06) are balanced across forms. No source RDS is modified.

args <- commandArgs(trailingOnly = TRUE)
input <- if (length(args)) args[1L] else file.path('01_prepared', 'prepared_all.rds')
if (!file.exists(input)) input <- file.choose()
input <- normalizePath(input, mustWork = TRUE)
z <- readRDS(input)
stopifnot(is.list(z), all(c('participants', 'ratings', 'key') %in% names(z)))
out <- file.path(dirname(dirname(input)), '04_prompt_effects')
dir.create(out, recursive = TRUE, showWarnings = FALSE)

p0 <- z$participants; r0 <- z$ratings
stopifnot(!anyNA(p0$respondent_id), !anyDuplicated(p0$respondent_id),
          all(p0$consent == 'Согласен(на)'), !anyNA(p0$attention_ok),
          setequal(p0$respondent_id, r0$respondent_id),
          all(table(r0$respondent_id) == 6L))
p <- p0[p0$attention_ok, , drop = FALSE]
r <- r0[r0$respondent_id %in% p$respondent_id, , drop = FALSE]
forms <- LETTERS[1:6]
expected <- c(A=52L, B=49L, C=52L, D=50L, E=51L, F=49L)
stopifnot(nrow(p) == 303L, nrow(r) == 1818L, all(r$attention_ok),
          all(table(factor(p$form, levels=forms)) == expected),
          !anyDuplicated(r[c('respondent_id','position')]),
          all(r$form == p$form[match(r$respondent_id,p$respondent_id)]))

# The prompt comparison concerns actual AI origin only, not the label.
d <- r[r$block == 'LABELED' & r$actual_origin == 'AI', , drop = FALSE]
stopifnot(nrow(d) == 606L, length(unique(d$stimulus_id)) == 6L,
          all(d$position %in% 3:6),
          all(d$presented_label %in% c('HUMAN','AI')),
          all(d$prompt_variant %in% c('BASIC','AUTHOR')),
          all(table(d$respondent_id, d$prompt_variant) == 1L))
B <- d[d$prompt_variant == 'BASIC', , drop = FALSE]
A <- d[d$prompt_variant == 'AUTHOR', , drop = FALSE]
B <- B[match(p$respondent_id,B$respondent_id), , drop=FALSE]
A <- A[match(p$respondent_id,A$respondent_id), , drop=FALSE]
stopifnot(nrow(B) == nrow(p), nrow(A) == nrow(p),
          all(B$respondent_id == p$respondent_id), all(A$respondent_id == p$respondent_id),
          all(B$form == p$form), all(A$form == p$form),
          all(B$presented_label == A$presented_label),
          all(B$presented_label == ifelse(p$form %in% c('A','C','E'),'AI','HUMAN')))
expected_B <- c(A='RP06-B',B='RP06-B',C='RP01-B',D='RP01-B',E='RP05-B',F='RP05-B')
expected_A <- c(A='RP05-A',B='RP05-A',C='RP06-A',D='RP06-A',E='RP01-A',F='RP01-A')
stopifnot(all(B$stimulus_id == unname(expected_B[p$form])),
          all(A$stimulus_id == unname(expected_A[p$form])),
          setequal(sub('-B$','',B$stimulus_id),sub('-A$','',A$stimulus_id)))

ag_levels <- c('Да','Скорее да','Мне все равно','Скорее нет','Нет')
encode <- function(x) {
  stopifnot(all(x$agreement %in% ag_levels),
            all(x$invented_facts %in% c('Да','Нет')),
            all(x$rely_on_text %in% c('Да','Нет')),
            all(x$share_text %in% c('Да','Нет')))
  x$agree_positive <- as.integer(x$agreement %in% c('Да','Скорее да'))
  x$perceived_invention <- as.integer(x$invented_facts == 'Да')
  x$rely_yes <- as.integer(x$rely_on_text == 'Да')
  x$share_yes <- as.integer(x$share_text == 'Да')
  x
}
A <- encode(A); B <- encode(B); d <- encode(d)
endpoints <- c('agree_positive','perceived_invention','rely_yes','share_yes')

# Each respondent contributes a paired difference AUTHOR minus BASIC.
# Equal form weights balance the three series and the two displayed labels.
# Differences are in percentage points. Inference is conditional on the six
# fixed stimuli and the implemented groups, not generalization over prompts.
contrast <- function(nm) {
  vals <- lapply(forms,function(f) {
    keep <- p$form == f
    b <- B[[nm]][keep]; a <- A[[nm]][keep]; v <- a-b
    c(n=length(v), basic=mean(b), author=mean(a), delta=mean(v), variance=var(v)/length(v))
  })
  M <- do.call(rbind,vals)
  w <- rep(1/length(forms),length(forms))
  delta <- sum(w*M[,'delta']); parts <- w^2*M[,'variance']; se <- sqrt(sum(parts))
  if (se > 0) {
    df <- sum(parts)^2 / sum(parts^2/(M[,'n']-1))
    crit <- qt(.975,df); pval <- 2*pt(-abs(delta/se),df)
  } else {
    df <- Inf; crit <- qnorm(.975); pval <- if(delta==0) 1 else NA_real_
  }
  stopifnot(abs(delta-(sum(w*M[,'author'])-sum(w*M[,'basic'])))<1e-10)
  data.frame(endpoint=nm,basic_pct=100*sum(w*M[,'basic']),
             author_pct=100*sum(w*M[,'author']),difference_pp=100*delta,
             lower_95_pp=100*(delta-crit*se),upper_95_pp=100*(delta+crit*se),
             se_pp=100*se,df=df,p=pval)
}
res <- do.call(rbind,lapply(endpoints,contrast))
res$q <- p.adjust(res$p,method='BH')

# Supporting tables are descriptive; no new hypothesis tests.
# Equal-weight summaries separately for each label: diagnostic of direction,
# not an interaction test. Each form contributes its paired comparison.
by_label <- do.call(rbind,lapply(c('AI','HUMAN'),function(lbl) {
  ff <- forms[vapply(forms,function(f) all(A$presented_label[p$form==f]==lbl),logical(1))]
  stopifnot(length(ff)==3L)
  do.call(rbind,lapply(endpoints,function(nm) {
    b <- vapply(ff,function(f) mean(B[[nm]][p$form==f]),numeric(1))
    a <- vapply(ff,function(f) mean(A[[nm]][p$form==f]),numeric(1))
    data.frame(presented_label=lbl,endpoint=nm,n_participants=sum(p$form %in% ff),
               basic_pct=100*mean(b),author_pct=100*mean(a),difference_pp=100*mean(a-b))
  }))
}))
by_form <- do.call(rbind,lapply(forms,function(f){
  keep <- p$form==f
  do.call(rbind,lapply(endpoints,function(nm) {
    data.frame(form=f,n_participants=sum(keep),presented_label=unique(A$presented_label[keep]),
               basic_stimulus=unique(B$stimulus_id[keep]),author_stimulus=unique(A$stimulus_id[keep]),
               basic_position=unique(B$position[keep]),author_position=unique(A$position[keep]),
               endpoint=nm,basic_pct=100*mean(B[[nm]][keep]),author_pct=100*mean(A[[nm]][keep]),
               difference_pp=100*mean(A[[nm]][keep]-B[[nm]][keep]))
  }))
}))

# Full agreement distribution, retaining indifference, for the two prompt types.
full_agreement <- do.call(rbind,lapply(c('BASIC','AUTHOR'),function(v){
  dd <- d[d$prompt_variant==v, , drop=FALSE]
  tab <- table(factor(dd$agreement,levels=ag_levels))
  data.frame(prompt_variant=v,answer=ag_levels,n=as.integer(tab),denominator=nrow(dd),
             percent=100*as.numeric(tab)/nrow(dd))
}))

# Without a label there are only three AI stimuli: one BASIC and two AUTHOR.
# These are different text series and groups, so report by stimulus only.
blind <- r[r$block=='NO_LABEL' & r$actual_origin=='AI', , drop=FALSE]
stopifnot(nrow(blind)==303L,all(table(blind$respondent_id)==1L),
          length(unique(blind$stimulus_id))==3L,
          all(blind$judged_origin %in% c('HUMAN','AI')),all(blind$confidence %in% 1:7))
blind_desc <- do.call(rbind,lapply(split(blind,blind$stimulus_id),function(x){
  data.frame(stimulus_id=x$stimulus_id[1],prompt_variant=x$prompt_variant[1],n=nrow(x),
             n_judged_AI=sum(x$judged_origin=='AI'),pct_judged_AI=100*mean(x$judged_origin=='AI'),
             mean_confidence=mean(x$confidence))
}))
row.names(blind_desc)<-NULL

write_tab <- function(x,nm) write.csv(x,file.path(out,nm),row.names=FALSE,na='',fileEncoding='UTF-8')
write_tab(res,'04_prompt_contrasts.csv')
write_tab(by_label,'04_prompt_by_label_descriptive.csv')
write_tab(by_form,'04_prompt_by_form_descriptive.csv')
write_tab(full_agreement,'04_agreement_distribution.csv')
write_tab(blind_desc,'04_unlabeled_AI_by_stimulus.csv')
show <- function(x) capture.output(print(x,row.names=FALSE,digits=6))
report <- c('STUDY B: BASIC VS AUTHOR PROMPTS — READER PERCEPTION',
            paste('Input MD5:',unname(tools::md5sum(input))),
            'Sample: consent and attention check pass; no age exclusions (same as steps 02 and 03).',
            paste('Participants:',nrow(p)),paste('AI labeled profiles:',nrow(d)),
            paste('Unique AI labeled stimuli:',length(unique(d$stimulus_id))),
            'Each respondent rated one BASIC and one AUTHOR AI text under the same displayed label.',
            'BASIC / AUTHOR series RP01, RP05 and RP06 are balanced across forms; equal form weights.',
            'Difference: AUTHOR minus BASIC, percentage points. Positive agreement: yes or rather yes.',
            'CI and p: Welch-Satterthwaite contrast of six form-specific mean paired differences.',
            'BH adjustment over the four primary endpoints only.',
            'Inference is conditional on the six fixed stimuli and implemented participant groups.',
            'Different texts were evaluated, not matched RP series within each respondent; order is not fully counterbalanced.',
            'No independent generalization over generated texts; no equivalence claim if q is not significant.',
            '', 'PRIMARY PAIRED PROMPT CONTRASTS',show(res),
            '', 'DESCRIPTIVE PROMPT DIFFERENCES BY DISPLAYED LABEL (NO INTERACTION TEST)',show(by_label),
            '', 'DESCRIPTIVE PROMPT DIFFERENCES BY FORM',show(by_form),
            '', 'FULL AGREEMENT RESPONSE DISTRIBUTION (RAW COUNTS)',show(full_agreement),
            '', 'UNLABELED AI TEXTS: DESCRIPTIVE DETECTION BY STIMULUS ONLY',show(blind_desc),
            'One BASIC and two AUTHOR stimuli, different series and groups; no independent prompt-effect test.',
            'Objective linguistic characteristics require the fixed stimulus texts, not survey responses.',
            '',capture.output(sessionInfo()))
writeLines(report,file.path(out,'04_PROMPT_REPORT.txt'),useBytes=TRUE)
cat(paste(c(report[1:14],'',show(res)),collapse='\n'),'\n\nSaved to: ',out,'\n',sep='')
