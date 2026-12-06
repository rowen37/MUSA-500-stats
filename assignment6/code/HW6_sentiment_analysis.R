# HW6 Task C (Person C): lexicon-based sentiment analysis + validation against
# the human labels + NRC emotion profile + integration handoff.
# Run from the assignment6 root or code/:  Rscript code/HW6_sentiment_analysis.R
# Reads Task A:  data/processed_corpus/corpus_clean_keep_neg.csv (main scoring text)
#               data/processed_corpus/corpus_raw.csv              (robustness check)
# Output: data/processed_sentiment/{sentiment_scores,misclassified_examples,nrc_emotions_by_source}.csv
#         output/fig_05_sentiment_by_source.png, fig_06_nrc_emotions.png
#         output/table_05_lexicon_accuracy.csv, table_06_sentiment_summary.csv
#         output/handoff_C_sentiment.txt, session_info_C.txt, output_manifest_C.csv
run_hw6_task_c <- function() {
  root_candidates <- c(".", "..")
  root <- root_candidates[file.exists(file.path(root_candidates, "data",
    "processed_corpus", "corpus_clean_keep_neg.csv"))][1]
  if (is.na(root)) stop("Task A output not found. Run code/HW6_corpus_cleaning.R first.")
  root <- normalizePath(root)
  out <- file.path(root, "output")
  processed <- file.path(root, "data", "processed_sentiment")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  dir.create(processed, recursive = TRUE, showWarnings = FALSE)
  set.seed(671)

  suppressPackageStartupMessages({
    library(dplyr); library(tidyr); library(ggplot2); library(patchwork); library(syuzhet)
  })

  corpus <- read.csv(file.path(root, "data", "processed_corpus", "corpus_clean_keep_neg.csv"),
                     stringsAsFactors = FALSE, colClasses = c(label = "integer"))
  corpus_raw <- read.csv(file.path(root, "data", "processed_corpus", "corpus_raw.csv"),
                         stringsAsFactors = FALSE, colClasses = c(label = "integer"))
  corpus$source <- factor(corpus$source, levels = c("imdb", "amazon", "yelp"))
  corpus_raw$source <- factor(corpus_raw$source, levels = c("imdb", "amazon", "yelp"))
  lexicons <- c("nrc", "bing", "afinn")

  ## 1. Score every sentence with each lexicon (syuzhet bundles all three).
  scores <- corpus
  for (lx in lexicons) {
    scores[[paste0("score_", lx)]] <- syuzhet::get_sentiment(corpus$text, method = lx)
  }
  # Robustness check: same Bing lexicon on the raw (un-lemmatized) sentences.
  scores$score_bing_raw <- syuzhet::get_sentiment(corpus_raw$text_raw, method = "bing")

  ## 2. Validate against the human labels.
  #    score > 0 -> predicted positive; score < 0 -> predicted negative;
  #    score == 0 -> the lexicon has no opinion (sentence has no lexicon words).
  #    Because the dataset contains no neutral sentences (Kotzias et al. 2015),
  #    zero scores are lexicon misses: report coverage and accuracy separately
  #    instead of forcing a arbitrary tie-break.
  classify <- function(s) ifelse(s > 0, 1, ifelse(s < 0, 0, NA))
  for (lx in lexicons) scores[[paste0("pred_", lx)]] <- classify(scores[[paste0("score_", lx)]])
  scores$pred_bing_raw <- classify(scores$score_bing_raw)

  acc_by_group <- function(pred_col, group_col = "source") {
    scores %>%
      group_by(.data[[group_col]], lexicon = pred_col) %>%
      summarise(n_scored = sum(!is.na(.data[[pred_col]])),
                coverage = round(mean(!is.na(.data[[pred_col]])), 4),
                accuracy_scored = ifelse(sum(!is.na(.data[[pred_col]])) > 0,
                  round(mean(.data[[pred_col]] == label, na.rm = TRUE), 4), NA_real_),
                n_correct = sum(.data[[pred_col]] == label, na.rm = TRUE),
                tp = sum(.data[[pred_col]] == 1 & label == 1, na.rm = TRUE),
                fp = sum(.data[[pred_col]] == 1 & label == 0, na.rm = TRUE),
                tn = sum(.data[[pred_col]] == 0 & label == 0, na.rm = TRUE),
                fn = sum(.data[[pred_col]] == 0 & label == 1, na.rm = TRUE),
                .groups = "drop")
  }
  accuracy_all <- bind_rows(
    lapply(c(lexicons, "bing_raw"), function(p) {
      acc_by_group(paste0("pred_", p)) %>% mutate(lexicon = p)
    })) %>% mutate(lexicon = ifelse(lexicon == "bing_raw", "bing (raw text)", lexicon))

  accuracy_total <- scores %>%
    summarise(across(all_of(paste0("pred_", c(lexicons, "bing_raw"))),
      list(scored = ~ sum(!is.na(.x)), accuracy = ~ mean(.x == label, na.rm = TRUE)),
      .names = "{fn}__{.col}")) %>%
    pivot_longer(everything(), names_to = c("stat", "pred"), names_sep = "__") %>%
    mutate(lexicon = gsub("pred_", "", pred), lexicon = ifelse(lexicon == "bing_raw",
      "bing (raw text)", lexicon), stat = ifelse(stat == "scored", "n_scored",
      "accuracy_scored")) %>% select(lexicon, stat, value)
  table_05 <- full_join(
    accuracy_all %>% filter(lexicon != "bing (raw text)") %>% rename(group = source),
    accuracy_total %>% mutate(group = "ALL SOURCES") %>% rename(metric = stat) %>%
      pivot_wider(names_from = metric, values_from = value) %>%
      mutate(coverage = round(n_scored / nrow(scores), 4),
             accuracy_scored = round(accuracy_scored, 4)),
    by = c("group", "lexicon")) %>%
    mutate(accuracy_scored = coalesce(accuracy_scored.x, accuracy_scored.y),
           n_scored = coalesce(n_scored.x, n_scored.y),
           coverage = coalesce(coverage.x, coverage.y)) %>%
    select(group, lexicon, n_scored, coverage, accuracy_scored, n_correct, tp, fp, tn, fn) %>%
    mutate(group = factor(group, levels = c("imdb", "amazon", "yelp", "ALL SOURCES")))
  write_table <- function(d, name) write.csv(d, file.path(out, name), row.names = FALSE)
  write_table(table_05, "table_05_lexicon_accuracy.csv")

  ## 3. Sentiment score summaries per source and lexicon.
  score_cols <- paste0("score_", c(lexicons, "bing_raw"))
  table_06 <- scores %>%
    pivot_longer(all_of(score_cols), names_to = "lexicon",
                 values_to = "score") %>%
    mutate(lexicon = sub("score_", "", lexicon),
           lexicon = ifelse(lexicon == "bing_raw", "bing_raw", lexicon)) %>%
    group_by(source, lexicon) %>%
    summarise(mean_score = round(mean(score), 3), sd_score = round(sd(score), 3),
              share_positive = round(mean(score > 0), 4),
              share_zero = round(mean(score == 0), 4),
              share_negative = round(mean(score < 0), 4), .groups = "drop")
  write_table(table_06, "table_06_sentiment_summary.csv")

  ## 4. NRC emotion profile (8 emotions, counts per source).
  nrc_em <- syuzhet::get_nrc_sentiment(corpus$text)
  em_cols <- c("anger", "anticipation", "disgust", "fear", "joy", "sadness",
               "surprise", "trust")
  emotions_long <- nrc_em[, em_cols] %>%
    mutate(source = corpus$source, doc_id = corpus$doc_id) %>%
    pivot_longer(all_of(em_cols), names_to = "emotion", values_to = "count")
  # per-1000-token normalization: use each source's own token count
  src_tok <- sapply(levels(corpus$source), function(s) {
    sum(lengths(strsplit(corpus$text[corpus$source == s], " ")))
  })
  nrc_by_source <- emotions_long %>%
    group_by(source, emotion) %>%
    summarise(count = sum(count), .groups = "drop") %>%
    mutate(per_1000_tokens = round(1000 * count / src_tok[as.character(source)], 2))
  write.csv(nrc_by_source, file.path(processed, "nrc_emotions_by_source.csv"),
            row.names = FALSE)

  ## 5. Misclassified examples for the report discussion.
  examples <- scores %>%
    filter(pred_bing != label) %>%
    mutate(abs_score = abs(score_bing)) %>%
    group_by(source) %>%
    slice_max(abs_score, n = 8) %>% ungroup() %>%
    select(doc_id, source, label, score_bing, text) %>%
    mutate(label = ifelse(label == 1, "positive", "negative"))
  write.csv(examples, file.path(processed, "misclassified_examples.csv"), row.names = FALSE)
  scores_out <- scores %>% select(doc_id, source, label, starts_with("score_"))
  write.csv(scores_out, file.path(processed, "sentiment_scores.csv"), row.names = FALSE)

  ## 6. Figures. Shared HW6 palette: Okabe-Ito colorblind-safe colors; the
  #    three lexicon hues mirror the three platform hues used elsewhere.
  lex_lab <- c(nrc = "NRC", bing = "Bing", afinn = "AFINN", "bing (raw text)" = "Bing (raw text)")
  lex_levels <- c("NRC", "Bing", "AFINN")
  lex_cols <- c(NRC = "#0072B2", Bing = "#E69F00", AFINN = "#009E73")
  png(file.path(out, "fig_05_sentiment_by_source.png"), width = 1200, height = 900, res = 140)
  p_scores <- table_06 %>% filter(lexicon %in% c("nrc", "bing", "afinn")) %>%
    mutate(lexicon = factor(lex_lab[lexicon], levels = lex_levels)) %>%
    ggplot() +
    geom_col(aes(source, mean_score, fill = lexicon),
             position = position_dodge(0.8), width = 0.7) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    scale_fill_manual(values = lex_cols) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
    labs(title = "Mean lexicon score per sentence", x = NULL, y = "Mean score",
         fill = "Lexicon") +
    theme_minimal(base_size = 12)
  p_acc <- accuracy_all %>%
    filter(lexicon != "bing (raw text)") %>%
    mutate(lexicon = factor(lex_lab[lexicon], levels = lex_levels)) %>%
    ggplot() +
    geom_col(aes(source, accuracy_scored, fill = lexicon),
             position = position_dodge(0.8), width = 0.7) +
    geom_hline(yintercept = 0.5, linetype = "dotted") +
    geom_text(aes(source, accuracy_scored, group = lexicon,
                  label = paste0(round(100 * accuracy_scored, 1), "%")),
              position = position_dodge(0.8), angle = 90, vjust = -0.25, size = 3) +
    scale_fill_manual(values = lex_cols) +
    scale_y_continuous(limits = c(0, 1.12), labels = scales::percent,
                        expand = expansion(mult = c(0, 0.05))) +
    labs(title = "Accuracy vs human labels",
         subtitle = "Scored sentences only; dotted line = 50% chance level",
         x = NULL, y = "Accuracy", fill = "Lexicon") +
    theme_minimal(base_size = 12)
  print(p_scores + p_acc + plot_layout(ncol = 2))
  dev.off()

  png(file.path(out, "fig_06_nrc_emotions.png"), width = 1200, height = 800, res = 140)
  em_levels <- c("trust", "joy", "anticipation", "surprise", "anger", "sadness",
                 "disgust", "fear")
  print(ggplot(mutate(nrc_by_source,
                      emotion = factor(emotion, levels = em_levels))) +
    geom_col(aes(emotion, per_1000_tokens, fill = source),
             position = position_dodge(0.85), width = 0.75) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
    scale_fill_manual(values = c(imdb = "#0072B2", amazon = "#E69F00",
                                  yelp = "#009E73")) +
    labs(title = "NRC emotion profile of the corpus, by review platform",
         subtitle = "Emotion-word associations per 1,000 tokens (NRC lexicon)",
         x = "NRC emotion category", y = "Associations per 1,000 tokens", fill = "Source") +
    theme_minimal(base_size = 12))
  dev.off()

  ## 7. Handoff, session info, manifest.
  bing_all <- accuracy_total %>% filter(lexicon == "bing", stat == "accuracy_scored")
  bing_raw_all <- accuracy_total %>% filter(lexicon == "bing (raw text)",
                                            stat == "accuracy_scored")
  handoff <- c(
    "HW6 Task C handoff: sentiment analysis (Person C -> report integration)",
    "================================================================",
    sprintf("Generated: %s", format(Sys.time(), "%Y-%m-%d %H:%M %Z")),
    sprintf("R %s; syuzhet %s (NRC/Bing/AFINN bundled, no runtime downloads)",
            getRversion(), packageVersion("syuzhet")),
    "",
    "PRODUCTS:",
    "  data/processed_sentiment/sentiment_scores.csv     per-sentence scores, 4 columns",
    "  data/processed_sentiment/misclassified_examples.csv  extreme Bing errors by source",
    "  data/processed_sentiment/nrc_emotions_by_source.csv  8-emotion counts per source",
    "  output/fig_05_sentiment_by_source.png / fig_06_nrc_emotions.png",
    "  output/table_05_lexicon_accuracy.csv / table_06_sentiment_summary.csv",
    "",
    "PROTOCOL (state verbatim in Methods):",
    "  - Scored corpus_clean_keep_neg (Task A: lemmatized, negation words kept).",
    "  - score > 0 -> positive, score < 0 -> negative, score = 0 -> unscored.",
    "    Zero scores are reported as coverage, NOT forced into a class: the dataset",
    "    has no neutral sentences, so an unscored sentence is a lexicon miss.",
    "",
    sprintf("KEY RESULTS (see table_05):"),
    sprintf("  Overall accuracy vs human labels: %s",
            paste(lex_lab[lexicons], sapply(lexicons, function(l)
              paste0(round(100 * (accuracy_total %>%
                filter(lexicon == l, stat == "accuracy_scored") %>% pull(value)), 1), "%")),
              collapse = ", ")),
    sprintf("  Bing robustness check on raw (un-lemmatized) text: %s",
            paste0(round(100 * bing_raw_all$value, 1), "% vs ",
                   round(100 * bing_all$value, 1), "% on cleaned")),
    "  Expect Bing/AFINN > NRC; amazon (plain product language) > imdb (sarcasm,",
    "  litotes like 'wonderfully bad'). Misclassified examples in",
    "  misclassified_examples.csv showcase negation ('not good') and intensity.",
    "",
    "INTEGRATION (next):",
    "  HW6_analysis.Rmd reads output/*.csv + figs; README.txt after rendering."
  )
  writeLines(handoff, file.path(out, "handoff_C_sentiment.txt"))
  writeLines(capture.output(sessionInfo()), file.path(out, "session_info_C.txt"))

  manifest_files <- c(file.path(out, "fig_05_sentiment_by_source.png"),
    file.path(out, "fig_06_nrc_emotions.png"),
    file.path(out, "table_05_lexicon_accuracy.csv"),
    file.path(out, "table_06_sentiment_summary.csv"),
    file.path(processed, "sentiment_scores.csv"),
    file.path(processed, "misclassified_examples.csv"),
    file.path(processed, "nrc_emotions_by_source.csv"),
    file.path(out, "handoff_C_sentiment.txt"), file.path(out, "session_info_C.txt"))
  manifest <- data.frame(file = manifest_files,
    bytes = file.info(manifest_files)$size,
    description = "Task C output (see handoff_C_sentiment.txt)", stringsAsFactors = FALSE)
  write_table(manifest, "output_manifest_C.csv")
  cat("Task C done. Handoff -> output/handoff_C_sentiment.txt\n")
  invisible(NULL)
}

run_hw6_task_c()
