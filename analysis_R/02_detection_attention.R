# RNF 25-28-03166 | Study B | 02: source detection and subjective cues
# Run with Source in RStudio, from the November project.
# Input: 01_prepared/prepared_all.rds produced by 01_prepare_data.R.
# Base R only. No changes to original data; no new experimental analyses.
# All outputs are aggregated. The marked-text block is not analysed here.

args <- commandArgs(trailingOnly = TRUE)
input <- if (length(args)) args[1L] else file.path("01_prepared", "prepared_all.rds")
if (!file.exists(input)) input <- file.choose()
input <- normalizePath(input, mustWork = TRUE)
z <- readRDS(input)
stopifnot(is.list(z), all(c("participants", "ratings", "key") %in% names(z)))
out <- file.path(dirname(dirname(input)), "02_detection")
dir.create(out, recursive = TRUE, showWarnings = FALSE)

p_all <- z$participants
r_all <- z$ratings
# Final analytic sample: all consenting respondents who passed the attention
# check. No age-based exclusions. Exclude all six ratings of failed respondents.
stopifnot(!anyNA(p_all$respondent_id), !anyDuplicated(p_all$respondent_id),
          all(p_all$consent == "Согласен(на)"), !anyNA(p_all$attention_ok),
          is.logical(p_all$attention_ok), !anyNA(r_all$block),
          !anyNA(r_all$respondent_id),
          setequal(p_all$respondent_id, r_all$respondent_id),
          all(table(r_all$respondent_id) == 6L))
p <- p_all[p_all$attention_ok, , drop = FALSE]
r <- r_all[r_all$respondent_id %in% p$respondent_id, , drop = FALSE]
stopifnot(nrow(r) == 6L * nrow(p), all(r$attention_ok),
          setequal(p$respondent_id, r$respondent_id))
d <- r[r$block == "NO_LABEL", , drop = FALSE]
stopifnot(nrow(p) > 1L, nrow(d) == 2L * nrow(p),
          setequal(p$respondent_id, d$respondent_id),
          all(table(d$respondent_id) == 2L),
          !anyDuplicated(d[c("respondent_id", "position")]),
          all(d$position %in% 1:2),
          all(d$actual_origin %in% c("HUMAN", "AI")),
          all(d$judged_origin %in% c("HUMAN", "AI")),
          all(d$correct_detection %in% 0:1),
          all(d$correct_detection == as.integer(d$judged_origin == d$actual_origin)),
          all(d$confidence %in% 1:7),
          all(d$cue_basis %in% c("INTUITION", "BOTH", "CUES")),
          all(table(d$respondent_id, d$actual_origin) == 1L),
          all(is.na(d$presented_label)))

# ---- 1. Actual versus perceived origin ---------------------------------------
origin_levels <- c("HUMAN", "AI")
cm <- table(factor(d$actual_origin, levels = origin_levels),
            factor(d$judged_origin, levels = origin_levels))
confusion <- data.frame(actual_origin = origin_levels,
                        judged_HUMAN = as.integer(cm[, "HUMAN"]),
                        judged_AI = as.integer(cm[, "AI"]),
                        n = as.integer(rowSums(cm)))

# One human and one AI text per participant. Estimate the uncertainty by
# bootstrapping respondents, not the 2 ratings as if independent. Stratify by
# form to keep the implemented allocation fixed. The intervals are conditional
# on this sample of stimuli and allocation, not a population of arbitrary texts.
h <- d[d$actual_origin == "HUMAN", , drop = FALSE]
a <- d[d$actual_origin == "AI", , drop = FALSE]
h <- h[match(p$respondent_id, h$respondent_id), , drop = FALSE]
a <- a[match(p$respondent_id, a$respondent_id), , drop = FALSE]
stopifnot(identical(as.character(h$respondent_id), as.character(p$respondent_id)),
          identical(as.character(a$respondent_id), as.character(p$respondent_id)))
m <- cbind(accuracy = (h$correct_detection + a$correct_detection) / 2,
           human_specificity = h$correct_detection,
           ai_sensitivity = a$correct_detection,
           ai_attribution = (as.integer(h$judged_origin == "AI") +
                               as.integer(a$judged_origin == "AI")) / 2)
groups <- split(seq_len(nrow(p)), p$form, drop = TRUE)
set.seed(20261204)
boot <- replicate(5000L, {
  ii <- unlist(lapply(groups, function(g) g[sample.int(length(g), length(g), replace = TRUE)]),
               use.names = FALSE)
  colMeans(m[ii, , drop = FALSE])
})
ci <- t(apply(boot, 1, quantile, probs = c(.025, .975), names = FALSE))
overall <- data.frame(metric = colnames(m),
                      estimate = unname(colMeans(m)),
                      lower_95 = ci[, 1], upper_95 = ci[, 2],
                      n_participants = nrow(p), row.names = NULL)

# Descriptive statistics: independent stimulus is the unit of text identity.
summary_group <- function(x) {
  data.frame(n = nrow(x), n_correct = sum(x$correct_detection),
             accuracy = mean(x$correct_detection),
             n_judged_AI = sum(x$judged_origin == "AI"),
             ai_attribution = mean(x$judged_origin == "AI"),
             mean_confidence = mean(x$confidence),
             median_confidence = median(x$confidence))
}
by_text <- do.call(rbind, lapply(split(d, d$stimulus_id, drop = TRUE), function(x) {
  stopifnot(length(unique(x$actual_origin)) == 1L)
  cbind(data.frame(stimulus_id = x$stimulus_id[1L],
                   actual_origin = x$actual_origin[1L],
                   prompt_variant = x$prompt_variant[1L]), summary_group(x))
}))
row.names(by_text) <- NULL
by_text <- by_text[order(by_text$actual_origin, by_text$stimulus_id), ]
confidence <- do.call(rbind, lapply(0:1, function(k) {
  x <- d$confidence[d$correct_detection == k]
  data.frame(correct = k, n = length(x),
             mean = if (length(x)) mean(x) else NA_real_,
             median = if (length(x)) median(x) else NA_real_)
}))

# ---- 2. Self-reported attribution strategies -------------------------------
# These are reports of the reasons for judgments, NOT experimentally identified
# cognitive processes. Results stratified by correctness are descriptive.
basis_levels <- c("INTUITION", "BOTH", "CUES")
basis <- do.call(rbind, lapply(basis_levels, function(k) {
  x <- d[d$cue_basis == k, , drop = FALSE]
  data.frame(basis = k, n = nrow(x), proportion = nrow(x) / nrow(d),
             n_correct = sum(x$correct_detection),
             accuracy = if (nrow(x)) mean(x$correct_detection) else NA_real_,
             mean_confidence = if (nrow(x)) mean(x$confidence) else NA_real_)
}))

# ---- 3. Subjective cues: multi-select answers, valid branch only -------------
# An NA for INTUITION is structural, not a non-selection. Denominators below
# include only BOTH and CUES answers for the relevant judged-origin category.
# Percentages need not sum to 100. Do not equate frequency with diagnostic value.
cue_names <- c("cue_neutral_tone", "cue_structure", "cue_linkers",
               "cue_generalities", "cue_repetition", "cue_little_experience",
               "cue_factual_errors", "cue_unnatural_wording", "cue_individual_voice")
stopifnot(all(c(cue_names, "cue_other") %in% names(d)))
int <- d$cue_basis == "INTUITION"
for (nm in cue_names) {
  stopifnot(all(is.na(d[[nm]][int])), all(d[[nm]][!int] %in% 0:1))
}
e <- d[!int, , drop = FALSE]
e$cue_other_reported <- as.integer(!is.na(e$cue_other) & nzchar(trimws(e$cue_other)))
cue_labels <- c("Слишком ровный или нейтральный тон", "Слишком правильная структура",
                "Шаблонные связки между мыслями", "Обобщённость или банальность",
                "Повторение одной и той же мысли", "Мало конкретного личного опыта",
                "Фактические неточности", "Неестественные слова или обороты",
                "Живые детали или индивидуальный голос", "Другой признак (наличие ответа)")
cue_vars <- c(cue_names, "cue_other_reported")
cues <- do.call(rbind, lapply(c("ALL", origin_levels), function(g) {
  q <- if (g == "ALL") e else e[e$judged_origin == g, , drop = FALSE]
  den <- nrow(q)
  counts <- vapply(q[cue_vars], sum, numeric(1))
  tab <- data.frame(judged_origin = g, cue = cue_vars, label_ru = cue_labels,
                    n_selected = unname(counts), denominator = den,
                    proportion = if (den) unname(counts) / den else rep(NA_real_, length(counts)))
  tab[order(-tab$n_selected, tab$cue), , drop = FALSE]
}))
row.names(cues) <- NULL

# ---- 4. Aggregate results for the report ------------------------------------
write_tab <- function(x, name) {
  write.csv(x, file.path(out, name), row.names = FALSE, na = "", fileEncoding = "UTF-8")
}
write_tab(confusion, "02_confusion.csv")
write_tab(overall, "02_detection_overall.csv")
write_tab(by_text, "02_detection_by_text.csv")
write_tab(confidence, "02_confidence.csv")
write_tab(basis, "02_attribution_basis.csv")
write_tab(cues, "02_subjective_cues.csv")

show <- function(x) capture.output(print(x, row.names = FALSE, digits = 5))
report <- c("STUDY B: DETECTION WITHOUT LABELS AND SUBJECTIVE CUES",
            paste("Input:", basename(input)),
            paste("Input MD5:", unname(tools::md5sum(input))),
            "Sample: completed consenting responses passing the attention check; no age-based exclusions.",
            "The age-inclusive analysis differs from the initial 18+ recruitment protocol; QC flags are retained.",
            paste("Original respondents:", nrow(p_all)),
            paste("Attention check failures (excluded):", sum(!p_all$attention_ok)),
            paste("Participants:", nrow(p)),
            paste("All retained profiles:", nrow(r)),
            paste("Unlabeled profiles:", nrow(d)),
            paste("Labeled profiles:", sum(r$block == "LABELED")),
            paste("Unique unlabeled stimuli:", length(unique(d$stimulus_id))),
            paste("Correct decisions:", sum(d$correct_detection), "/", nrow(d)),
            "", "CONFUSION MATRIX (rows actual origin; columns judged origin)", show(confusion),
            "", "DETECTION METRICS (proportions, not percentages)", show(overall),
            "95% percentile bootstrap CIs: 5000 resamples of respondents within each form; fixed stimuli.",
            "", "PER-STIMULUS DESCRIPTIVE STATISTICS", show(by_text),
            "", "CONFIDENCE BY CORRECTNESS (1-7)", show(confidence),
            "", "SELF-REPORTED ATTRIBUTION BASIS", show(basis),
            "", "SUBJECTIVE CUES (multiple selection, only BOTH/CUES branches)",
            paste("Valid branch decisions:", nrow(e), "/", nrow(d)),
            show(cues[c("judged_origin", "cue", "n_selected", "denominator", "proportion")]),
            "", "Cue groups use judged origin, not actual origin. Other: count only, no individual free text exported.",
            "This analysis does not estimate label or prompt effects, nor infer actual cognitive strategies.",
            "Descriptive cue and confidence comparisons only; no significance tests across cue subgroups.",
            "", capture.output(sessionInfo()))
writeLines(report, file.path(out, "02_DETECTION_REPORT.txt"), useBytes = TRUE)
cat(paste(report, collapse = "\n"), "\n\nSaved to: ", out, "\n", sep = "")
