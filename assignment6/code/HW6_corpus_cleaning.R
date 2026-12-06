# HW6 Task A (Person A): build the corpus and run the cleaning pipeline.
# Run from the assignment6 root or code/:  Rscript code/HW6_corpus_cleaning.R
# Input : data/sentiment_labelled_sentences/{amazon_cells,imdb,yelp}_labelled.txt
# Output: data/processed_corpus/corpus_raw.csv            (doc_id, source, label, text_raw)
#         data/processed_corpus/corpus_clean.csv          (lemmatized, stopwords removed)      -> Task B
#         data/processed_corpus/corpus_clean_keep_neg.csv  (same, but negation words kept)      -> Task C
#         data/processed_corpus/vocabulary_steps.csv
#         output/fig_01_corpus_overview.png, fig_02_cleaning_steps.png
#         output/table_01_corpus_summary.csv, table_02_cleaning_effects.csv
#         output/handoff_A_corpus.txt, session_info_A.txt, output_manifest_A.csv
run_hw6_task_a <- function() {
  root_candidates <- c(".", "..")
  root <- root_candidates[file.exists(file.path(root_candidates, "data",
    "sentiment_labelled_sentences", "yelp_labelled.txt"))][1]
  if (is.na(root)) stop("Run this script from the assignment6 root or code/.")
  root <- normalizePath(root)
  input <- file.path(root, "data", "sentiment_labelled_sentences")
  out <- file.path(root, "output")
  processed <- file.path(root, "data", "processed_corpus")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  dir.create(processed, recursive = TRUE, showWarnings = FALSE)
  set.seed(671)  # course convention (HW2/HW4); no random step needs it, kept for reproducibility

  suppressPackageStartupMessages({
    library(tm); library(textstem); library(ggplot2); library(patchwork)
  })

  ## 1. Read the three UCI files. Split on the LAST tab: some IMDb sentences
  ## contain embedded tabs, so readLines + a greedy regex is safer than read.csv.
  files <- c(amazon = "amazon_cells_labelled.txt", imdb = "imdb_labelled.txt",
            yelp = "yelp_labelled.txt")
  raw_docs <- do.call(rbind, lapply(names(files), function(src) {
    lines <- readLines(file.path(input, files[[src]]), encoding = "UTF-8")
    lines <- trimws(lines)
    lines <- lines[nzchar(lines)]
    m <- regmatches(lines, regexec("^(.*)\\t([01])$", lines))
    bad <- !vapply(m, length, integer(1)) == 3L
    if (any(bad)) stop("Unparsable lines in ", src, ": ", sum(bad))
    text_raw <- trimws(vapply(m, function(r) r[2], character(1)))
    label <- as.integer(vapply(m, function(r) r[3], character(1)))
    data.frame(doc_id = paste0(toupper(src), sprintf("_%04d", seq_along(text_raw))),
               source = src, label = label, text_raw = text_raw,
               stringsAsFactors = FALSE)
  }))
  rownames(raw_docs) <- NULL
  cat(sprintf("Parsed %d entries: %s\n", nrow(raw_docs),
              paste(names(files), as.integer(table(raw_docs$source)), collapse = " / ")))

  ## 2. Cleaning pipeline. Both stopword variants share every step except the stoplist.
  ##    Contractions are expanded BEFORE punctuation removal so negation ("isn't" -> "is not")
  ##    survives as the word "not" for the sentiment-oriented variant.
  tm_stop <- tm::stopwords("en")
  NEGATION_WORDS <- c("not", "no", "nor", "never", "none", "neither", "cannot", "without",
                      "hardly", "barely", "scarcely", "lack", "lacks", "lacked", "lacking")
  neg_in_stoplist <- sort(intersect(NEGATION_WORDS, tm_stop))
  stop_clean <- tm_stop                                # full list (Task B, word clouds)
  stop_keep_neg <- setdiff(tm_stop, neg_in_stoplist)   # negation preserved (Task C, sentiment)
  cat("Negation words protected from stopword removal:",
      paste(neg_in_stoplist, collapse = ", "), "\n")

  tokenize <- function(x) {
    toks <- strsplit(x, "\\s+")
    lapply(toks, function(v) v[nzchar(v)])
  }
  count_step <- function(texts, step, description) {
    toks <- unlist(tokenize(texts), use.names = FALSE)
    data.frame(step = step, description = description,
               total_tokens = length(toks),
               unique_terms = length(unique(toks)), stringsAsFactors = FALSE)
  }
  remove_stop_tokens <- function(texts, stopset) {
    vapply(tokenize(texts), function(v) {
      paste(setdiff(v, stopset), collapse = " ")
    }, character(1))
  }
  drop_short_tokens <- function(texts) {
    vapply(tokenize(texts), function(v) {
      paste(v[nchar(v) >= 2], collapse = " ")
    }, character(1))
  }

  steps <- list(); i <- 0L
  add_step <- function(texts, description) {
    i <<- i + 1L
    steps[[i]] <<- count_step(texts, paste0("s", i), description)
    invisible(texts)
  }

  s1 <- add_step(raw_docs$text_raw, "Raw sentences (as downloaded)")
  s2 <- add_step(tolower(s1), "Lowercase + contraction expansion (isn't -> is not)")
  s2 <- gsub("won't", "will not", s2); s2 <- gsub("can't", "can not", s2)
  s2 <- gsub("n't", " not", s2); s2 <- gsub("\\s+", " ", trimws(s2))
  # recount after the contraction substitutions (types shift: isn't -> is + not)
  i <- i - 1L; add_step(s2, "Lowercase + contraction expansion (isn't -> is not)")
  s3 <- add_step(gsub("[[:punct:]]", " ", s2), "Punctuation/special characters removed")
  s4 <- add_step(gsub("[[:digit:]]+", " ", s3), "Numbers removed")
  s4 <- gsub("\\s+", " ", trimws(s4))
  # stopword stage is variant-specific, so count it per variant below
  s5_clean  <- remove_stop_tokens(s4, stop_clean)
  s5_keep   <- remove_stop_tokens(s4, stop_keep_neg)
  s6_clean  <- add_step_drop <- textstem::lemmatize_strings(s5_clean)
  s6_keep   <- textstem::lemmatize_strings(s5_keep)
  s7_clean  <- drop_short_tokens(gsub("\\s+", " ", trimws(s6_clean)))
  s7_keep   <- drop_short_tokens(gsub("\\s+", " ", trimws(s6_keep)))

  vocab_steps <- do.call(rbind, c(steps, list(
    count_step(s5_clean, "s5", "Stopwords removed (full list)"),
    count_step(s6_clean, "s6", "Lemmatized (textstem)"),
    count_step(s7_clean, "s7", "1-character tokens removed  == final 'clean' (Task B)"),
    count_step(s5_keep, "s5n", "Stopwords removed (negation kept)"),
    count_step(s6_keep, "s6n", "Lemmatized (negation kept)"),
    count_step(s7_keep, "s7n", "1-char removed  == final 'clean_keep_neg' (Task C)")
  )))

  ## 3. Write the processed corpora that B and C start from.
  corpus_raw <- raw_docs
  corpus_clean <- data.frame(doc_id = raw_docs$doc_id, source = raw_docs$source,
    label = raw_docs$label, text = s7_clean, stringsAsFactors = FALSE)
  corpus_clean_keep_neg <- data.frame(doc_id = raw_docs$doc_id, source = raw_docs$source,
    label = raw_docs$label, text = s7_keep, stringsAsFactors = FALSE)
  write.csv(corpus_raw, file.path(processed, "corpus_raw.csv"), row.names = FALSE)
  write.csv(corpus_clean, file.path(processed, "corpus_clean.csv"), row.names = FALSE)
  write.csv(corpus_clean_keep_neg, file.path(processed, "corpus_clean_keep_neg.csv"),
            row.names = FALSE)
  write.csv(vocab_steps, file.path(processed, "vocabulary_steps.csv"), row.names = FALSE)

  ## 4. Document-term matrix on the Task-B corpus (word cloud context).
  vcorp <- tm::VCorpus(tm::DataframeSource(
    data.frame(doc_id = corpus_clean$doc_id, text = corpus_clean$text,
               stringsAsFactors = FALSE)))
  dtm <- tm::DocumentTermMatrix(vcorp)
  dtm_terms <- tm::nTerms(dtm)
  # simple_triplet_matrix: dtm$v holds the nonzero cell values
  dtm_sparsity <- 1 - length(dtm$v) / (tm::nDocs(dtm) * dtm_terms)

  ## 5. Figures -------------------------------------------------------------
  # Shared HW6 palette: Okabe-Ito colorblind-safe colors. Sources and lexicons
  # share the same three hues (never mixed within one figure); polarity uses
  # the vermillion/sky-blue diverging pair; sequential figures use the
  # matching Blues ramp.
  src_cols <- c(imdb = "#0072B2", amazon = "#E69F00", yelp = "#009E73")
  png(file.path(out, "fig_01_corpus_overview.png"), width = 1200, height = 900, res = 140)
  sent_lab <- factor(ifelse(raw_docs$label == 1, "Positive (1)", "Negative (0)"),
                     levels = c("Negative (0)", "Positive (1)"))
  src_lab <- factor(raw_docs$source, levels = c("imdb", "amazon", "yelp"))
  p1 <- ggplot(data.frame(source = src_lab, label = sent_lab)) +
    geom_bar(aes(source, fill = label), width = 0.65, position = position_dodge(0.75)) +
    geom_text(stat = "count", aes(source, label = after_stat(count),
                group = label, vjust = -0.4), position = position_dodge(0.75), size = 3.4) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    scale_fill_manual(values = c("Negative (0)" = "grey35", "Positive (1)" = "grey70")) +
    labs(title = "Corpus composition: 3,000 labelled sentences",
         subtitle = "Source x human sentiment label (500 positive + 500 negative per source)",
         x = "Review platform", y = "Entries", fill = "Human label") +
    theme_minimal(base_size = 12)
  len_df <- data.frame(source = src_lab,
                       n_words = lengths(tokenize(raw_docs$text_raw)))
  p2 <- ggplot(len_df) +
    geom_histogram(aes(n_words, fill = source), binwidth = 2, boundary = 0,
                   alpha = 0.45, color = "white", linewidth = 0.15) +
    geom_vline(xintercept = median(len_df$n_words), linetype = "dashed") +
    coord_cartesian(xlim = c(0, 40)) +
    scale_fill_manual(values = src_cols) +
    labs(title = "Sentence length (raw word counts)",
         subtitle = paste0("Median ", median(len_df$n_words),
                           " words; dashed line = median; x-axis truncated at 40 words"),
         x = "Words per sentence", y = "Entries", fill = "Source") +
    theme_minimal(base_size = 12)
  print(p1 + p2 + plot_layout(ncol = 1))
  dev.off()

  png(file.path(out, "fig_02_cleaning_steps.png"), width = 1200, height = 900, res = 140)
  main_steps <- vocab_steps[match(paste0("s", 1:5), vocab_steps$step), ]
  main_steps <- rbind(main_steps, vocab_steps[vocab_steps$step == "s7", ])
  main_steps$step <- factor(main_steps$step, levels = main_steps$step,
    labels = c("Raw", "Lowercase +\ncontractions", "Punctuation\nremoved",
               "Numbers\nremoved", "Stopwords\nremoved", "Lemmatized +\n1-char removed"))
  molten <- rbind(
    transform(main_steps, measure = "Total tokens", value = total_tokens),
    transform(main_steps, measure = "Unique terms", value = unique_terms))
  molten$step <- factor(as.character(molten$step), levels = levels(main_steps$step))
  print(ggplot(molten) +
    geom_col(aes(step, value, fill = step), show.legend = FALSE,
             color = "grey45", linewidth = 0.25) +
    geom_text(aes(step, value, label = format(value, big.mark = ",")),
              vjust = -0.4, size = 3.2) +
    facet_wrap(~measure, scales = "free_y") +
    scale_fill_brewer(palette = "Blues") +
    labs(title = "Effect of each cleaning step on the vocabulary",
         subtitle = "3,000 sentences; counts after each pipeline stage (full stopword list)",
         x = NULL, y = "Count") +
    theme_minimal(base_size = 12) +
    theme(axis.text.x = element_text(size = 9, angle = 30, hjust = 1, vjust = 1)))
  dev.off()

  ## 6. Tables --------------------------------------------------------------
  write_table <- function(d, name) write.csv(d, file.path(out, name), row.names = FALSE)
  word_counts <- lengths(tokenize(raw_docs$text_raw))
  table_01 <- data.frame(
    metric = c(
      "Entries (total)", paste0("Entries - ", names(files)),
      "Human label = 1 (positive)", "Human label = 0 (negative)",
      "Mean sentence length (raw words)", "Median sentence length (raw words)",
      "SD sentence length", "Min sentence length", "Max sentence length",
      "Total tokens (raw)", "Unique terms (raw)",
      "DTM terms (after cleaning)", "DTM sparsity",
      "Unique terms - final clean (Task B corpus)",
      "Unique terms - final clean_keep_neg (Task C corpus)"),
    value = c(
      nrow(raw_docs), as.integer(table(raw_docs$source)[names(files)]),
      sum(raw_docs$label == 1), sum(raw_docs$label == 0),
      round(mean(word_counts), 2), as.integer(median(word_counts)),
      round(sd(word_counts), 2), min(word_counts), max(word_counts),
      vocab_steps$total_tokens[vocab_steps$step == "s1"],
      vocab_steps$unique_terms[vocab_steps$step == "s1"],
      dtm_terms, paste0(round(dtm_sparsity * 100, 2), "%"),
      vocab_steps$unique_terms[vocab_steps$step == "s7"],
      vocab_steps$unique_terms[vocab_steps$step == "s7n"]),
    stringsAsFactors = FALSE)
  write_table(table_01, "table_01_corpus_summary.csv")
  write_table(vocab_steps, "table_02_cleaning_effects.csv")

  ## 7. Handoff, session info, manifest ------------------------------------
  ex_idx <- which(nchar(raw_docs$text_raw) > 40)[1]
  handoff <- c(
    "HW6 Task A handoff: corpus construction and cleaning (Person A -> B, C)",
    "================================================================",
    sprintf("Generated: %s", format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
    sprintf("R %s; packages: tm %s, textstem %s",
            getRversion(), packageVersion("tm"), packageVersion("textstem")),
    "",
    "DATA (read raw):",
    "  data/sentiment_labelled_sentences/  UCI ID 331, Kotzias et al. KDD 2015.",
    sprintf("  %d entries = imdb/amazon/yelp x (500 pos + 500 neg); label 1 = positive.",
            nrow(raw_docs)),
    "  Lines split on the LAST tab (IMDb has embedded tabs). doc_id = SOURCE_0001.",
    "",
    "PRODUCTS (write these, read only these):",
    "  data/processed_corpus/corpus_raw.csv           doc_id, source, label, text_raw",
    "  data/processed_corpus/corpus_clean.csv         doc_id, source, label, text   (Task B)",
    "  data/processed_corpus/corpus_clean_keep_neg.csv  same columns               (Task C)",
    "  data/processed_corpus/vocabulary_steps.csv    per-step token/type counts",
    "",
    "PIPELINE (order matters, contraction expansion BEFORE punctuation removal):",
    "  lowercase -> won't/can't/n't expanded to 'not' forms -> punctuation -> numbers",
    "  -> stopwords (tm::stopwords('en')) -> lemmatize (textstem) -> drop 1-char tokens.",
    sprintf("  Negation words kept in the Task-C variant: %s",
            paste(neg_in_stoplist, collapse = ", ")),
    sprintf("  Vocabulary: %d raw types -> %d (clean) / %d (keep_neg) after cleaning.",
            vocab_steps$unique_terms[vocab_steps$step == "s1"],
            vocab_steps$unique_terms[vocab_steps$step == "s7"],
            vocab_steps$unique_terms[vocab_steps$step == "s7n"]),
    sprintf("  DTM (clean corpus): %d docs x %d terms, sparsity %.2f%%.",
            nrow(corpus_clean), dtm_terms, 100 * dtm_sparsity),
    "",
    "NOTES FOR B:",
    "  Use corpus_clean.csv (negation words are gone there, as is standard for word clouds).",
    "  tf-idf by source: expect movie vs phone vs restaurant vocabularies to separate.",
    "NOTES FOR C:",
    "  Use corpus_clean_keep_neg.csv for lexicon scoring (negation words preserved),",
    "  corpus_raw.csv if you want a robustness check on un-lemmatized text.",
    "  The dataset is balanced: 50% accuracy = chance level for any classifier.",
    sprintf("Example transformation (doc %s):", raw_docs$doc_id[ex_idx]),
    sprintf("  raw : %s", raw_docs$text_raw[ex_idx]),
    sprintf("  B    : %s", corpus_clean$text[ex_idx]),
    sprintf("  C    : %s", corpus_clean_keep_neg$text[ex_idx])
  )
  writeLines(handoff, file.path(out, "handoff_A_corpus.txt"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info_A.txt"))

  manifest_files <- list.files(c(out, processed), full.names = TRUE)
  manifest <- data.frame(
    file = manifest_files,
    bytes = file.info(manifest_files)$size,
    description = ifelse(basename(manifest_files) %in% c("handoff_A_corpus.txt"),
      "Task A handoff notes", "Task A output (see handoff_A_corpus.txt)"),
    stringsAsFactors = FALSE)
  write_table(manifest, "output_manifest_A.csv")
  cat("Task A done. Handoff -> output/handoff_A_corpus.txt\n")
  invisible(NULL)
}

run_hw6_task_a()
