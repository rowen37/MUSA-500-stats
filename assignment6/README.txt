Homework 6 — Text Mining of Online Review Sentences
Corpus construction, cleaning, word clouds, and lexicon-based sentiment analysis
on 3,000 sentiment-labelled sentences from IMDb, Amazon, and Yelp

Authors: Qiwen Bian, Manching Ho, and Fujia Zheng.

Reading the results
-------------------
HW6_report.pdf is the final report. HW6_LaTeX.zip contains its LaTeX
source and all six figures. The output/ folder holds the R tables, figures,
per-task handoff notes, and manifests used to check the results. The three
tasks were run sequentially (corpus -> word cloud -> sentiment); each task's
notes for the next are in output/handoff_[ABC]_*.txt.

Data
----
data/sentiment_labelled_sentences/ is the "Sentiment Labelled Sentences Data
Set" (UCI Machine Learning Repository ID 331): 3,000 English review sentences
from IMDb (movies), Amazon (cell-phone products), and Yelp (restaurants),
1,000 per platform with 500 human-labelled positive and 500 negative
sentences each (Kotzias, Denil, De Bie & Buntine, KDD 2015; cite when
reusing). The snapshot is committed with MD5 checksums and PROVENANCE.txt so
the analysis runs offline. Sentiment lexicons (NRC, Bing, AFINN) are bundled
inside the syuzhet package, so no downloads happen at runtime.

Main results
------------
The corpus needs no missing-value handling: 3,000 sentences parse cleanly.
Cleaning shrinks the vocabulary from 35,494 tokens / 8,017 unique terms to
18,034 tokens / 3,997 terms (stop words alone remove half of all tokens;
lemmatization merges about 1,000 inflectional variants). Two cleaned corpora
are produced: one that removes negation words for the word cloud and one that
keeps them for sentiment scoring.

The word cloud is dominated by polarity words (good 436, great 206, movie 201,
film 182, phone 169), reflecting the corpus design of clearly polar sentences.
TF-IDF separates the three domains almost perfectly: IMDb shows film-craft
language (film, character, plot, script), Amazon product hardware (phone,
battery, headset, charger), Yelp restaurant service (food, restaurant,
delicious, pizza).

All three lexicons recover sentiment far above the 50% chance level. Among
scored sentences, agreement with the human labels is 84.4% for Bing (coverage
75.8%), 82.6% for AFINN (75.9%), and 76.3% for NRC (66.3%). Scoring the raw
un-lemmatized sentences with Bing gives 84.9%, so the cleaning pipeline is
not driving the conclusion. The NRC emotion profile shows trust and joy
leading on every platform (highest for Yelp) and IMDb carrying the heaviest
negative loadings. Errors are systematic rather than random: negation
("absolutely no warmth... charm" scores +2) and dark topical vocabulary in
positive reviews (a wartime-drama plot summary scores -4 through "wart",
"jealousy", "cowardice").

Files and sources
-----------------
code/HW6_corpus_cleaning.R (Task A) parses the three tab-separated files
(splitting on the last tab, since IMDb sentences contain embedded tabs),
builds a VCorpus of 3,000 documents, and cleans: lowercase, contraction
expansion before punctuation removal ("isn't" -> "is not"), punctuation and
numbers, stop words (tm English list), lemmatization (textstem), one-character
fragments. It writes data/processed_corpus/corpus_raw.csv, corpus_clean.csv
(negation removed; used by Task B), and corpus_clean_keep_neg.csv (negation
kept; used by Task C).

code/HW6_wordcloud_analysis.R (Task B) computes term frequencies and the
word cloud (155 terms occurring at least 20 times) and per-platform TF-IDF
(each platform treated as one pseudo-document). Results are in
data/processed_freq/.

code/HW6_sentiment_analysis.R (Task C) scores every sentence with the three
bundled lexicons. Scores above zero read as positive, below zero as negative,
and zero scores are reported as coverage rather than forced into a class: the
corpus contains no neutral sentences, so an unscored sentence is a lexicon
miss. Accuracy against the human labels is computed per lexicon and per
platform, plus a Bing robustness check on raw text and the NRC eight-emotion
profile. Results are in data/processed_sentiment/.

code/HW6_analysis.Rmd assembles the three tasks into the report;
code/render_report.R reruns any missing task and renders the HTML and PDF
(with Tectonic), then packages HW6_LaTeX.zip.

Reproducing the analysis
------------------------
Run the following command from this directory (the one containing README.txt),
keeping the code/, data/ and output/ folders together:

    Rscript code/render_report.R

--all reruns Tasks A/B/C even if their outputs exist. The analysis requires
R 4.5.3 with tm, textstem, wordcloud, RColorBrewer, syuzhet, dplyr, tidyr,
ggplot2, patchwork, rmarkdown and knitr, plus Tectonic (or another LaTeX
engine) for the PDF. After installing any missing dependencies, the committed
data snapshot allows the analysis to run offline. R and package versions are
recorded in output/session_info_hw6.txt, with per-task logs in
output/session_info_[ABC].txt.
