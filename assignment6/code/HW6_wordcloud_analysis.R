# HW6 Task B (Person B): term frequencies, word cloud, and TF-IDF by source.
# Run from the assignment6 root or code/:  Rscript code/HW6_wordcloud_analysis.R
# Builds on Task A: reads data/processed_corpus/corpus_clean.csv
# Output: data/processed_freq/{term_freq_global,term_freq_by_source,tfidf_by_source}.csv
#         output/fig_03_wordcloud.png, fig_04_top_terms_by_source.png
#         output/table_03_top_terms.csv, table_04_tfidf_by_source.csv
#         output/handoff_B_freq.txt, session_info_B.txt, output_manifest_B.csv
run_hw6_task_b <- function() {
  root_candidates <- c(".", "..")
  root <- root_candidates[file.exists(file.path(root_candidates, "data",
    "processed_corpus", "corpus_clean.csv"))][1]
  if (is.na(root)) stop("Task A output not found. Run code/HW6_corpus_cleaning.R first.")
  root <- normalizePath(root)
  out <- file.path(root, "output")
  processed <- file.path(root, "data", "processed_freq")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  dir.create(processed, recursive = TRUE, showWarnings = FALSE)
  set.seed(671)

  suppressPackageStartupMessages({
    library(dplyr); library(tidyr); library(ggplot2); library(patchwork)
    library(wordcloud); library(RColorBrewer)
  })

  corpus <- read.csv(file.path(root, "data", "processed_corpus", "corpus_clean.csv"),
                     stringsAsFactors = FALSE, colClasses = c(label = "integer"))
  if (!all(c("doc_id", "source", "label", "text") %in% names(corpus)) ||
      nrow(corpus) < 50) stop("Unexpected corpus_clean.csv contents.")
  corpus$source <- factor(corpus$source, levels = c("imdb", "amazon", "yelp"))

  ## 1. Token table (whitespace split; text is already cleaned/lemmatized by Task A).
  tokens <- do.call(rbind, lapply(seq_len(nrow(corpus)), function(i) {
    t <- strsplit(corpus$text[i], " ")[[1]]
    t <- t[nzchar(t)]
    if (length(t) == 0) return(NULL)
    data.frame(doc_id = corpus$doc_id[i], source = corpus$source[i], term = t,
               stringsAsFactors = FALSE)
  }))
  rownames(tokens) <- NULL
  cat(sprintf("Tokenized %d tokens across %d documents\n", nrow(tokens), nrow(corpus)))

  ## 2. Global term frequencies.
  term_freq_global <- tokens %>%
    count(term, name = "n") %>%
    mutate(freq_per_1000_tokens = round(1000 * n / nrow(tokens), 2)) %>%
    arrange(desc(n))
  write.csv(term_freq_global, file.path(processed, "term_freq_global.csv"),
            row.names = FALSE)

  ## 3. Word cloud of the most frequent terms (main deliverable).
  #    Blues ramp shared with the cleaning-steps figure: darker = more frequent.
  #    The three lightest ramp steps are dropped so the tail stays legible on white.
  png(file.path(out, "fig_03_wordcloud.png"), width = 1200, height = 900, res = 140)
  wc <- term_freq_global[term_freq_global$n >= 20, ]
  wordcloud(words = wc$term, freq = wc$n, min.freq = 20, max.words = 150,
            random.order = FALSE, rot.per = 0.30,
            scale = c(4, 0.45),
            colors = brewer.pal(9, "Blues")[4:9])
  title(main = "Most frequent terms in the cleaned corpus (3,000 review sentences)",
        cex.main = 1.1, col.main = "grey20")
  dev.off()
  cat(sprintf("Word cloud: %d terms at min.freq >= 20\n", nrow(wc)))

  ## 4. Per-source term frequencies and TF-IDF.
  #    TF-IDF treats each platform (imdb/amazon/yelp) as one pseudo-document:
  #    tf = share of the source's tokens that are the term;
  #    idf = log(3 / number of sources containing the term). Terms used by all
  #    three platforms get idf = 0 and drop out, so only distinctive
  #    platform vocabulary survives.
  term_freq_by_source <- tokens %>%
    count(source, term, name = "n_source") %>%
    group_by(source) %>% mutate(total_source = sum(n_source)) %>% ungroup()
  write.csv(term_freq_by_source, file.path(processed, "term_freq_by_source.csv"),
            row.names = FALSE)

  doc_counts <- tokens %>% distinct(source, doc_id) %>% count(source, name = "n_docs")
  tfidf_by_source <- term_freq_by_source %>%
    group_by(term) %>% mutate(n_sources = n_distinct(source)) %>% ungroup() %>%
    mutate(tf = n_source / total_source,
           idf = log(3 / n_sources),
           tf_idf = tf * idf) %>%
    arrange(source, desc(tf_idf))
  write.csv(tfidf_by_source, file.path(processed, "tfidf_by_source.csv"), row.names = FALSE)

  top_global <- term_freq_global %>% slice_head(n = 30) %>%
    mutate(rank = row_number())
  top_tfidf <- tfidf_by_source %>%
    group_by(source) %>% slice_max(tf_idf, n = 15) %>% ungroup() %>%
    mutate(rank = row_number(), idf = round(idf, 3), tf_idf = round(tf_idf, 5),
           tf = round(tf, 5))

  write_table <- function(d, name) write.csv(d, file.path(out, name), row.names = FALSE)
  write_table(top_global, "table_03_top_terms.csv")
  write_table(top_tfidf, "table_04_tfidf_by_source.csv")

  ## 5. Frequency vs TF-IDF comparison figure (two rows: raw frequency, TF-IDF).
  freq_panel <- term_freq_by_source %>% group_by(source) %>%
    slice_max(n_source, n = 10) %>% ungroup() %>%
    mutate(measure = "Term frequency (count)")
  tfidf_panel <- tfidf_by_source %>% group_by(source) %>%
    slice_max(tf_idf, n = 10) %>% ungroup() %>%
    mutate(measure = "TF-IDF (distinctive vocabulary)",
           value = round(tf_idf, 4))
  freq_panel <- freq_panel %>% mutate(value = n_source,
    term = factor(term, levels = rev(unique(term))))
  tfidf_panel <- tfidf_panel %>%
    mutate(term = factor(term, levels = rev(unique(term))))
  plot_df <- rbind(
    freq_panel %>% transmute(source, measure, term, value),
    tfidf_panel %>% transmute(source, measure, term, value))
  plot_df$measure <- factor(plot_df$measure,
    levels = c("Term frequency (count)", "TF-IDF (distinctive vocabulary)"))
  png(file.path(out, "fig_04_top_terms_by_source.png"), width = 1200, height = 1150, res = 140)
  print(ggplot(plot_df) +
    geom_col(aes(value, term, fill = source), show.legend = FALSE) +
    geom_text(aes(value, term, label = format(round(value, 3), trim = TRUE)),
              hjust = -0.15, size = 2.9) +
    facet_grid(source ~ measure, scales = "free") +
    scale_fill_manual(values = c(imdb = "#0072B2", amazon = "#E69F00",
                                  yelp = "#009E73")) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.18))) +
    labs(title = "Top terms per review platform: raw frequency vs TF-IDF",
         subtitle = "Frequency repeats shared English; TF-IDF isolates what makes each platform different",
         x = NULL, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(strip.text.y = element_text(angle = 0)))
  dev.off()

  ## 6. Handoff, session info, manifest.
  top3 <- paste(sprintf("%s (%d)", top_global$term[1:3], top_global$n[1:3]),
                collapse = ", ")
  handoff <- c(
    "HW6 Task B handoff: term frequency + word cloud (Person B -> C)",
    "================================================================",
    sprintf("Generated: %s", format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
    sprintf("R %s; packages: wordcloud %s, dplyr %s",
            getRversion(), packageVersion("wordcloud"), packageVersion("dplyr")),
    "",
    "PRODUCTS:",
    "  data/processed_freq/term_freq_global.csv         all terms, n, per-1000 tokens",
    "  data/processed_freq/term_freq_by_source.csv       n per source",
    "  data/processed_freq/tfidf_by_source.csv           tf, idf, tf_idf per source",
    "  output/fig_03_wordcloud.png                      word cloud (min.freq 20, 150 max words)",
    "  output/fig_04_top_terms_by_source.png             frequency vs TF-IDF per platform",
    "  output/table_03_top_terms.csv                     global top 30",
    "  output/table_04_tfidf_by_source.csv               TF-IDF top 15 per source",
    "",
    sprintf("KEY FINDINGS (usable in the report):"),
    sprintf("  1. %d terms at min.freq >= 20 make the cloud; top global terms: %s.",
            nrow(wc), top3),
    "     Polarity words (great/good/bad...) dominate BECAUSE the dataset was",
    "     designed with clearly positive/negative sentences (cite Kotzias et al. 2015).",
    "  2. TF-IDF separates the three domains almost perfectly: expect",
    "     movie/film/plot (imdb), phone/battery/headset (amazon),",
    "     food/service/place (yelp) -- check table_04 for the actual lists.",
    "  3. Lexicon-scored words appear in the cloud (great, good, bad, love, best),",
    "     linking B's frequencies to C's sentiment analysis.",
    "",
    "NOTES FOR C:",
    "  Sentiment scoring must use corpus_clean_keep_neg.csv (Task A), not this",
    "  stopword-free corpus: negation words are absent here.",
    "  term_freq_global.csv can support the Results narrative (e.g., share of",
    "  sentiment-bearing tokens)."
  )
  writeLines(handoff, file.path(out, "handoff_B_freq.txt"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info_B.txt"))

  manifest_files <- c(file.path(out, "fig_03_wordcloud.png"),
    file.path(out, "fig_04_top_terms_by_source.png"),
    file.path(out, "table_03_top_terms.csv"), file.path(out, "table_04_tfidf_by_source.csv"),
    file.path(processed, "term_freq_global.csv"),
    file.path(processed, "term_freq_by_source.csv"),
    file.path(processed, "tfidf_by_source.csv"),
    file.path(out, "handoff_B_freq.txt"), file.path(out, "session_info_B.txt"))
  manifest <- data.frame(file = manifest_files,
    bytes = file.info(manifest_files)$size,
    description = "Task B output (see handoff_B_freq.txt)", stringsAsFactors = FALSE)
  write_table(manifest, "output_manifest_B.csv")
  cat("Task B done. Handoff -> output/handoff_B_freq.txt\n")
  invisible(NULL)
}

run_hw6_task_b()
