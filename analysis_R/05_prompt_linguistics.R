# RNF 25-28-03166 | Study B | 05: objective linguistic characteristics
# Reuses calibrated extraction from Study A (03D_harmonized_transfer).
# Run with Source in the November RStudio project. No old project files overwritten.
# Select original stimuli_for_forms.csv if not in current working directory.
# Select feature_spec.json in the article project's 03_analysis/linguistic_module.
# Its two calibration CSVs must be in the same directory. Existing models reused.
# No API calls, generation, classification, or new feature selection.

# Set MOL_EMBEDDING_MODEL and MOL_UDPIPE_MODEL to local model files,
# or choose them interactively. Author-specific absolute paths removed.

extract_november_features <- function(input, mod, out) {
  packages <- c("jsonlite","udpipe","stringi","quanteda","Matrix",
                "text2map","word2vec","digest")
  missing <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
  if(length(missing)) stop("Missing packages. Send this message: ",paste(missing,collapse=", "),call.=FALSE)
  read_csv <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,
                                 fileEncoding="UTF-8",comment.char="")
  write_csv <- function(x,name) write.csv(x,file.path(out,name),row.names=FALSE,
                                         fileEncoding="UTF-8",na="")
  sha <- function(p) digest::digest(file=p,algo="sha256")
  spec_path <- file.path(mod,"feature_spec.json")
  stopifnot(sha(spec_path)=="0d28f2fec715a85985d64df71c0c73d21082d413b0a13a6805f6a00a435186af")
  payload <- jsonlite::fromJSON(spec_path,simplifyVector=FALSE)
  spec <- payload$features
  fn <- vapply(spec,function(x) as.character(x$name),character(1))
  stopifnot(length(fn)==46L,!anyDuplicated(fn))
  x <- read_csv(input)
  stopifnot(all(c("set_id","stimulus_id","variant","text") %in% names(x)),
            nrow(x)==18L,!anyNA(x[c("set_id","stimulus_id","variant","text")]),
            !anyDuplicated(x$stimulus_id), !anyDuplicated(x$text),
            setequal(x$set_id,sprintf("RP%02d",1:6)),
            setequal(x$variant,c("HUMAN","BASIC","AUTHOR")),
            all(table(x$set_id,x$variant)==1L),
            all(x$stimulus_id==paste0(x$set_id,"-",c(HUMAN="H",BASIC="B",AUTHOR="A")[x$variant])))
  # Exact title strings checked against the supplied CSV. Remove only separate headings.
  # RP04-H repeats the question at the start of the body: preserve that sentence.
  titles <- list("RP01-H"="«Смысл жизни».", "RP02-H"="«Смысл жизни»",
                 "RP03-H"=c("Сочинение на тему:","«Смысл жизни»."),
                 "RP04-H"="В чем смысл жизни?", "RP05-H"="Смысл жизни",
                 "RP06-H"="Смысл жизни.")
  text_body <- as.character(x$text)
  removed <- rep("",nrow(x))
  for (id in names(titles)) {
    i <- match(id,x$stimulus_id)
    lines <- strsplit(text_body[i],"\\r?\\n",perl=TRUE)[[1]]
    k <- length(titles[[id]])
    if(length(lines)<=k || !identical(trimws(lines[seq_len(k)]),titles[[id]]))
      stop("Unexpected title in ",id,"; no automatic deletion. Check the input CSV.")
    removed[i] <- paste(lines[seq_len(k)],collapse=" | ")
    text_body[i] <- trimws(paste(lines[-seq_len(k)],collapse="\n"))
  }
  stopifnot(all(text_body[x$variant!="HUMAN"]==x$text[x$variant!="HUMAN"]),
            all(nzchar(text_body)),sum(nzchar(removed))==6L)
  presented <- !x$stimulus_id %in% c("RP02-B","RP03-B","RP04-A")
  manifest <- data.frame(text_id=seq_len(nrow(x)),doc_id=x$stimulus_id,
                         set_id=x$set_id,variant=x$variant,
                         actual_origin=ifelse(x$variant=="HUMAN","Human","AI"),
                         presented_in_survey=presented,title_removed=removed,
                         original_chars=nchar(x$text),body_chars=nchar(text_body),
                         stringsAsFactors=FALSE)
  write_csv(manifest,"05_text_manifest.csv")
  write_csv(data.frame(manifest[c("doc_id","set_id","variant","presented_in_survey")],
                       text=text_body),"05_stimuli_without_titles.csv")
  # Only whitespace normalization, as in prior extraction; no spelling or punctuation edits.
  stim <- data.frame(manifest[c("text_id","doc_id","actual_origin")],
                     text=stringi::stri_trim_both(stringi::stri_replace_all_regex(text_body,"\\s+"," ")),
                     stringsAsFactors=FALSE)
  cal <- read_csv(file.path(mod,"calibration_texts.csv"))
  frozen <- read_csv(file.path(mod,"calibration_raw_CMD.csv"))
  stopifnot(nrow(cal)==2L,identical(cal$doc_id,frozen$doc_id),
            identical(names(frozen)[-1L],fn))
  for(i in seq_len(nrow(cal))) {
    got <- digest::digest(charToRaw(enc2utf8(cal$text[i])),algo="sha256",serialize=FALSE)
    if(!identical(got,cal$sha256_original_utf8[i])) stop("Calibration text hash mismatch: ",cal$doc_id[i])
  }
  docs <- rbind(stim[c("doc_id","text")],cal[c("doc_id","text")])
  stopifnot(!anyDuplicated(docs$doc_id),!anyNA(docs$text),all(nzchar(trimws(docs$text))))
  choose <- function(env,description) {
    p <- Sys.getenv(env,unset="")
    if(!nzchar(p)||!file.exists(p)) {
      if(!interactive()) stop("Set ",env)
      cat("\nChoose ",description,"\n",sep="")
      p <- file.choose()
    }
    normalizePath(p,mustWork=TRUE)
  }
  emb <- choose("MOL_EMBEDDING_MODEL",
               "RusVectores ruwikiruscorpora_upos_cbow_300_10_2021 (220/model.bin)")
  udp <- choose("MOL_UDPIPE_MODEL","russian-syntagrus-ud-2.5-191206.udpipe")
  if(basename(udp)!="russian-syntagrus-ud-2.5-191206.udpipe") stop("Wrong UDPipe model; choose SynTagRus 2.5.")
  cat("Loading local embeddings...\n")
  ext <- tolower(tools::file_ext(emb))
  if(ext=="bin") {
    WE <- as.matrix(word2vec::read.word2vec(emb,normalize=FALSE))
  } else if(ext=="rds") {
    WE <- as.matrix(readRDS(emb))
  } else stop("Choose .bin or .rds, not a zip.")
  stopifnot(is.numeric(WE),ncol(WE)==300L,nrow(WE)==249333L,
            !is.null(rownames(WE)),!anyDuplicated(rownames(WE)))
  cat("Embeddings: ",nrow(WE)," x ",ncol(WE),"\n",sep="")
  cat("text2map version: ",as.character(packageVersion("text2map")),
      " (historical: 0.2.0)\n",sep="")
  ud <- udpipe::udpipe_load_model(udp)
  ann <- as.data.frame(udpipe::udpipe_annotate(ud,x=as.character(docs$text),
                                             doc_id=as.character(docs$doc_id),
                                             parallel.cores=1L))
  ann$lemma <- stringi::stri_trans_tolower(as.character(ann$lemma),locale="ru")
  ann$token_tag <- ifelse(is.na(ann$lemma)|ann$lemma==""|is.na(ann$upos)|ann$upos=="",
                          NA_character_,paste0(ann$lemma,"_",ann$upos))
  content <- ann[!is.na(ann$token_tag)&ann$upos %in% c("NOUN","VERB","ADJ","ADV"),,drop=FALSE]
  content$in_embedding <- content$token_tag %in% rownames(WE)
  coverage <- do.call(rbind,lapply(docs$doc_id,function(id) {
    x <- content[content$doc_id==id,,drop=FALSE]
    data.frame(doc_id=id,content_tokens=nrow(x),embedding_tokens=sum(x$in_embedding),
               token_coverage=if(nrow(x)) mean(x$in_embedding) else NA_real_)
  }))
  write_csv(coverage,"03_document_coverage.csv")
  if(any(coverage$embedding_tokens==0L)) stop("Empty document after embedding matching.")
  matches <- content[content$in_embedding,,drop=FALSE]
  token_split <- split(as.character(matches$token_tag),as.character(matches$doc_id))
  token_list <- setNames(lapply(docs$doc_id,function(id) token_split[[id]]),docs$doc_id)
  dtm <- quanteda::dfm(quanteda::as.tokens(token_list),tolower=FALSE)
  stopifnot(identical(as.character(quanteda::docnames(dtm)),docs$doc_id),
            all(Matrix::rowSums(dtm)>0))
  recycle_pairs <- function(pos,neg) {
    n <- max(length(pos),length(neg))
    cbind(rep(pos,length.out=n),rep(neg,length.out=n))
  }
  anchor_qc <- do.call(rbind,lapply(spec,function(s) {
    pos <- unlist(s$positive,use.names=FALSE); neg <- unlist(s$negative,use.names=FALSE)
    data.frame(feature=s$name,kind=s$kind,n_positive=length(pos),
               n_positive_found=sum(pos %in% rownames(WE)),n_negative=length(neg),
               n_negative_found=sum(neg %in% rownames(WE)),
               missing_positive=paste(pos[!pos%in%rownames(WE)],collapse=" | "),
               missing_negative=paste(neg[!neg%in%rownames(WE)],collapse=" | "))
  }))
  write_csv(anchor_qc,"03_anchor_coverage.csv")
  build_concept <- function(s) {
    pos <- unlist(s$positive,use.names=FALSE); neg <- unlist(s$negative,use.names=FALSE)
    if(identical(s$kind,"centroid"))
      text2map::get_centroid(pos,WE,missing="remove")
    else text2map::get_direction(recycle_pairs(pos,neg),WE,missing="remove",method=s$method)
  }
  cv <- do.call(rbind,lapply(spec,build_concept))
  rownames(cv) <- fn
  stopifnot(ncol(cv)==300L,all(is.finite(cv)))
  cat("Calculating all 46 frozen features...\n")
  scored <- as.data.frame(text2map::CMDist(dtm=dtm,cv=cv,wv=WE,
                                            missing="remove",scale=FALSE,parallel=FALSE))
  ids <- as.character(scored[[1]])
  stopifnot(ncol(scored)==47L,setequal(ids,docs$doc_id),!anyDuplicated(ids))
  # Historical routine returns first column document ID, then ordered concepts.
  raw <- as.matrix(scored[,-1,drop=FALSE])
  storage.mode(raw) <- "double"
  if(!identical(colnames(raw),fn)) {
    if(!identical(colnames(raw),make.names(fn))) stop("Unexpected CMDist feature order/names.")
  }
  rownames(raw) <- ids; colnames(raw) <- fn
  raw <- raw[docs$doc_id,,drop=FALSE]
  stopifnot(all(is.finite(raw)))
  expected <- as.matrix(frozen[,fn,drop=FALSE])
  rownames(expected) <- frozen$doc_id
  err <- abs(raw[frozen$doc_id,fn,drop=FALSE]-expected)
  maxerr <- max(err)
  qc <- data.frame(feature=fn,max_abs_error=apply(err,2,max),mean_abs_error=colMeans(err))
  write_csv(qc,"03_frozen_CMD_QC.csv")
  cat("Frozen 2-text CMD QC max absolute error: ",format(maxerr,digits=9),"\n",sep="")
  if(!is.finite(maxerr)||maxerr>1e-5) stop("QC FAILED; do not interpret new CMD. Send 03_frozen_CMD_QC.csv.")
  # All 18 November stimuli; two external calibration documents excluded.
  sem <- data.frame(stim[c("text_id","actual_origin")],raw[stim$doc_id,fn,drop=FALSE],
                    row.names=NULL,check.names=FALSE)
  write_csv(sem,"05_semantic_features_18.csv")
  # Adapt the September 12 style formulas to the present UDPipe annotation.
  # September used pre-existing LEMMA_UPOS files: parser equivalence not claimed.
  # Surface word tokenizer: same Russian/Latin letter + internal hyphen rule.
  tokenize <- function(t) {
    t <- stringi::stri_trans_tolower(t,locale="ru")
    stringi::stri_extract_all_regex(t,"[а-яёa-z]+(?:-[а-яёa-z]+)*",omit_no_match=TRUE)[[1]]
  }
  mattr50 <- function(t) {
    n <- length(t); if(n==0L) return(NA_real_)
    if(n<50L) return(length(unique(t))/n)
    mean(vapply(seq_len(n-49L),function(i) length(unique(t[i:(i+49L)]))/50,numeric(1)))
  }
  style <- do.call(rbind,lapply(seq_len(nrow(stim)),function(i) {
    id <- stim$doc_id[i]
    pos <- ann[ann$doc_id==id & !is.na(ann$lemma)&!is.na(ann$upos)&
                 nzchar(ann$lemma)&nzchar(ann$upos),,drop=FALSE]
    words <- pos[pos$upos!="PUNCT",,drop=FALSE]
    punct <- pos[pos$upos=="PUNCT",,drop=FALSE]
    n <- nrow(words); if(n==0L) stop("Empty style document: ",id)
    isword <- pos$upos!="PUNCT"
    boundary <- pos$upos=="PUNCT" & pos$lemma %in% c(".","!","?")
    sentid <- cumsum(c(FALSE,head(boundary,-1L)))+1L
    lens <- as.numeric(tapply(as.integer(isword),sentid,sum)); lens <- lens[lens>0]
    surf <- tokenize(stim$text[i])
    nverb <- sum(words$upos=="VERB")
    # New exploratory lexical indicators; list-based proxies, not functional annotation.
    generic <- c("человек","люди","многие","некоторые","каждый","любой","все","всякий")
    link_patterns <- c("поэтому","однако","таким образом","кроме того","по этой причине",
                       "в результате","следовательно","то есть","например","во-первых","во-вторых")
    txt <- stringi::stri_trans_tolower(stim$text[i],locale="ru")
    txt <- stringi::stri_replace_all_regex(txt,"\\s+"," ")
    links <- sum(vapply(link_patterns,function(p) {
      pat <- paste0("(?<![\\p{L}\\p{N}])",p,"(?![\\p{L}\\p{N}])")
      as.integer(stringi::stri_count_regex(txt,pat))
    },integer(1)))
    data.frame(text_id=stim$text_id[i],actual_origin=stim$actual_origin[i],
      log_tokens=log1p(n),
      sent_len_mean=mean(lens),
      sent_len_sd=if(length(lens)>1L) sd(lens) else 0,
      word_len_mean=mean(stringi::stri_length(surf)),
      mattr_50=mattr50(surf),
      lexical_density=sum(words$upos%in%c("NOUN","PROPN","VERB","ADJ","ADV"))/n,
      function_word_rate=sum(words$upos%in%c("ADP","AUX","CCONJ","SCONJ","PART"))/n,
      pronoun_rate=sum(words$upos=="PRON")/n,
      first_person_rate=sum(words$lemma%in%c("я","мы"))/n,
      noun_verb_ratio=if(nverb>0L) sum(words$upos%in%c("NOUN","PROPN"))/nverb else NA_real_,
      punct_density=100*nrow(punct)/n,
      expressive_punct_rate=100*sum(punct$lemma%in%c("!","?"))/n,
      first_singular_possessive_per100=100*sum(words$lemma%in%c("я","мой"))/n,
      generic_reference_per100=100*sum(words$lemma%in%generic)/n,
      discourse_linkers_per100=100*links/n,
      qc_n_words=n,qc_surface_tokens=length(surf),qc_n_sentences=length(lens),
      qc_n_punct=nrow(punct),qc_n_unknown=sum(words$lemma=="<unknown>"))
  }))
  write_csv(style,"05_stylometry_and_lexical_18.csv")
  write_csv(ann[ann$doc_id %in% stim$doc_id,,drop=FALSE],"05_udpipe_annotation_18.csv")
  report <- c("STEP 05: NOVEMBER LINGUISTIC EXTRACTION PASSED",
              "Study texts: 18 (6 HUMAN + 6 BASIC + 6 AUTHOR) | Semantic features: 46 | September style formulas: 12 | Additional lexical proxies: 3",
              paste("Frozen 2-text CMD QC max error:",format(maxerr,digits=9)),
              sprintf("Study embedding token coverage: median %.4f | min %.4f",
                      median(coverage$token_coverage[seq_len(nrow(stim))]),min(coverage$token_coverage[seq_len(nrow(stim))])),
              paste("text2map:",packageVersion("text2map")),
              paste("UDPipe model:",basename(udp)),paste("UDPipe SHA256:",sha(udp)),
              paste("Embedding file:",basename(emb)),paste("Embedding SHA256:",sha(emb)),
              paste("Feature spec SHA256:",sha(spec_path)),
              paste("Stimulus CSV SHA256:",sha(input)),
              "No new human-based standardization; raw CMD only.",
              "Control texts excluded from all study feature tables.",
              "September style formulas adapted to UDPipe; lexical proxies are exploratory.",
              "Original CSV bodies, six separate Human titles removed, layout whitespace normalized. Not final post-pilot edited forms.",
              "No model fitted. Raw CMD; fixed feature specification.",
              capture.output(sessionInfo()))
  writeLines(report,file.path(out,"05_EXTRACTION_QC.txt"),useBytes=TRUE)
  cat(paste(report[1:10],collapse="\n"),"\n")
  print(coverage[seq_len(nrow(stim)),],row.names=FALSE)
  invisible(list(sem=sem,style=style,coverage=coverage,manifest=manifest,semantic_names=fn,report=report))
}

run_november_linguistics <- function() {
  input <- file.path(getwd(),"stimuli_for_forms.csv")
  if (!file.exists(input)) { cat("Choose stimuli_for_forms.csv\n"); input <- file.choose() }
  input <- normalizePath(input,mustWork=TRUE)
  out <- file.path(dirname(input),"05_prompt_linguistics")
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  # Never source 03D itself: that would rerun the earlier article analysis.
  spec <- Sys.getenv("RNF_FEATURE_SPEC",unset="")
  if(!nzchar(spec)||!file.exists(spec)) {
    cat("Choose feature_spec.json in the article project's 03_analysis/linguistic_module folder.\n")
    spec <- file.choose()
  }
  spec <- normalizePath(spec,mustWork=TRUE)
  if(basename(spec)!="feature_spec.json") stop("Select feature_spec.json, not an R script.")
  mod <- dirname(spec)
  required <- file.path(mod,c("calibration_texts.csv","calibration_raw_CMD.csv"))
  if(!all(file.exists(required))) stop("Missing calibration files: ",paste(required[!file.exists(required)],collapse=", "))
  z <- extract_november_features(input,mod,out)
  write_tab <- function(x,n) write.csv(x,file.path(out,n),row.names=FALSE,fileEncoding="UTF-8",na="")
  s <- z$semantic_names
  t <- c("log_tokens","sent_len_mean","sent_len_sd","word_len_mean","mattr_50",
         "lexical_density","function_word_rate","pronoun_rate","first_person_rate",
         "noun_verb_ratio","punct_density","expressive_punct_rate")
  l <- c("first_singular_possessive_per100","generic_reference_per100","discourse_linkers_per100")
  features <- c(s,t,l)
  d <- merge(z$sem,z$style,by=c("text_id","actual_origin"),sort=TRUE)
  d <- merge(z$manifest,d,by=c("text_id","actual_origin"),sort=TRUE)
  stopifnot(nrow(d)==18L,all(features %in% names(d)))
  write_tab(d,"05_all_features.csv")
  b <- d[d$variant=="BASIC",]; a <- d[d$variant=="AUTHOR",]; h <- d[d$variant=="HUMAN",]
  a <- a[match(b$set_id,a$set_id),]; h <- h[match(b$set_id,h$set_id),]
  stopifnot(nrow(b)==6L,nrow(a)==6L,nrow(h)==6L,identical(b$set_id,a$set_id))
  M <- as.matrix(rbind(b[features],a[features]))
  stopifnot(all(is.finite(M)))
  D <- as.matrix(a[features])-as.matrix(b[features])
  scale_ai <- apply(M,2,sd)
  family <- c(rep("SEMANTIC",length(s)),rep("STYLOMETRY",length(t)),rep("LEXICAL_PROXY",length(l)))
  summary <- data.frame(feature=features,family=family,
       human_mean=vapply(h[features],mean,numeric(1)),
       basic_mean=colMeans(as.matrix(b[features])),author_mean=colMeans(as.matrix(a[features])),
       mean_delta=colMeans(D),median_delta=apply(D,2,median),
       min_delta=apply(D,2,min),max_delta=apply(D,2,max),
       n_author_higher=colSums(D>0),n_equal=colSums(D==0),n_author_lower=colSums(D<0),
       std_delta=ifelse(scale_ai>0,colMeans(D)/scale_ai,0),row.names=NULL)
  write_tab(summary,"05_feature_contrasts.csv")
  write_tab(data.frame(set_id=b$set_id,D,check.names=FALSE),"05_nominal_pair_differences.csv")
  # BASIC prompts are identical; RP pairing is an administrative generation series,
  # not matching on author properties. Exploratory exact label-permutation reference
  # across the 12 AI texts, NOT across 606 reader ratings. No feature-wise tests.
  combinations <- combn(12L,6L)
  omnibus <- do.call(rbind,lapply(c("SEMANTIC","STYLOMETRY"),function(g) {
    use <- family==g & scale_ai>0
    if(!any(use)) return(data.frame(family=g,features=0L,rms_std_delta=0,p=1))
    Z <- scale(M[,use,drop=FALSE])
    stat <- function(k) sqrt(mean((colMeans(Z[k,,drop=FALSE])-colMeans(Z[-k,,drop=FALSE]))^2))
    observed <- stat(7:12)
    null <- apply(combinations,2,stat)
    data.frame(family=g,features=sum(use),rms_std_delta=observed,
               p=mean(null>=observed-1e-12))
  }))
  omnibus$q <- p.adjust(omnibus$p,method="BH")
  write_tab(omnibus,"05_global_prompt_comparison.csv")
  top <- do.call(rbind,lapply(unique(summary$family),function(g) {
    v <- summary[summary$family==g,]; head(v[order(-abs(v$std_delta)),],if(g=="LEXICAL_PROXY") 3L else 8L)
  }))
  report <- c("STUDY B: BASIC VS AUTHOR — OBJECTIVE LINGUISTIC CHARACTERISTICS",
              "18 source CSV texts, 6 HUMAN / 6 BASIC / 6 AUTHOR; 3 reserve AI stimuli included.",
              "Only separate titles removed from 6 HUMAN texts, no AI headings removed.",
              "RP04-H opening question retained inside the body. Original bodies, not post-pilot revised survey versions.",
              "Fixed 46 CMD, 12 style and 3 lexical proxy features from Study A; same calibration controls.",
              "Primary comparison: 12 AI texts; HUMAN descriptive reference only.",
              "RP series are administrative; BASIC instructions identical. Differences by RP series descriptive.",
              "Two exploratory omnibus tests: RMS difference of means standardized on all 12 AI texts; exact 924 allocations; BH over 2 tests.",
              "Reference distribution assumes label exchangeability; generation not randomized, six texts per condition; no broad generalization or equivalence claim.",
              "Feature-level differences descriptive, ranked by absolute standardized difference (pooled 12-AI SD). No tests by individual feature.",
              "", "EXTRACTION QC:", z$report[1:10],
              "", "TITLE REMOVAL AND CORPUS:",capture.output(print(z$manifest,row.names=FALSE)),
              "", "EXPLORATORY GLOBAL COMPARISON:",capture.output(print(omnibus,digits=5,row.names=FALSE)),
              "", "LARGEST DESCRIPTIVE DIFFERENCES BY FAMILY:",capture.output(print(top,digits=5,row.names=FALSE)),
              "", "ALL FEATURE DESCRIPTIVES:",capture.output(print(summary,digits=6,row.names=FALSE)),
              "", "No respondent-level inference, no relation to survey ratings tested.",capture.output(sessionInfo()))
  writeLines(report,file.path(out,"05_LINGUISTIC_REPORT.txt"),useBytes=TRUE)
  cat("\nCompleted. Send 05_prompt_linguistics/05_LINGUISTIC_REPORT.txt\n")
  invisible(list(summary=summary,omnibus=omnibus))
}
run_november_linguistics()
