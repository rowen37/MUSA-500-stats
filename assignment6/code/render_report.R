# From repository root: Rscript assignment6/code/render_report.R
# From assignment6/:    Rscript code/render_report.R
# --all  reruns Tasks A/B/C even if their outputs exist; default reruns only missing ones.
args <- commandArgs(trailingOnly = TRUE)
file_arg <- grep('^--file=', commandArgs(), value = TRUE)
if (!length(file_arg)) stop('Run with Rscript.')
root <- normalizePath(file.path(dirname(sub('^--file=', '', file_arg[1])), '..'))
setwd(root)
required <- c('tm', 'textstem', 'dplyr', 'tidyr', 'ggplot2', 'patchwork', 'wordcloud',
              'RColorBrewer', 'syuzhet', 'rmarkdown', 'knitr')
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop('Install packages first: install.packages(c(',
  paste(sprintf('"%s"', missing), collapse = ','), '))')
# RStudio bundles Pandoc; this does not require a separate installation on macOS.
if (!rmarkdown::pandoc_available()) {
  candidates <- c('/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64',
    '/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/x86_64')
  pd <- candidates[file.exists(file.path(candidates, 'pandoc'))]
  if (length(pd)) Sys.setenv(RSTUDIO_PANDOC = pd[1])
}
task_outputs <- c(
  A = file.path('data', 'processed_corpus', 'corpus_clean.csv'),
  B = file.path('output', 'fig_03_wordcloud.png'),
  C = file.path('output', 'table_05_lexicon_accuracy.csv'))
rerun <- names(task_outputs)[!file.exists(task_outputs)]
if ('--all' %in% args) rerun <- names(task_outputs)
for (t in rerun) {
  cat('Running Task', t, '...\n')
  # Each task script defines and immediately executes run_hw6_task_*(),
  # so source() alone runs it exactly once.
  if (t == 'A') source('code/HW6_corpus_cleaning.R')
  if (t == 'B') source('code/HW6_wordcloud_analysis.R')
  if (t == 'C') source('code/HW6_sentiment_analysis.R')
}
stopifnot(
  file.exists(file.path('output', 'table_05_lexicon_accuracy.csv')),
  file.exists(file.path('output', 'fig_03_wordcloud.png')),
  file.exists(file.path('data', 'processed_corpus', 'corpus_clean.csv')))
rmarkdown::render('code/HW6_analysis.Rmd', output_format = 'html_document',
  output_file = 'HW6_report.html', output_dir = file.path(root, 'output'),
  quiet = TRUE, envir = new.env(parent = globalenv()))
if (!('--html-only' %in% args)) {
  engine <- if (nzchar(Sys.which('tectonic'))) 'tectonic' else 'pdflatex'
  if (!nzchar(Sys.which(engine))) stop('HTML completed. For PDF, install TinyTeX with tinytex::install_tinytex(), or install Tectonic; then rerun.')
  if (engine == 'tectonic') {
    rmarkdown::render('code/HW6_analysis.Rmd', output_format = rmarkdown::latex_document(),
      output_file = 'HW6_report.tex', output_dir = file.path(root, 'output'),
      quiet = TRUE, envir = new.env(parent = globalenv()))
    status <- system2(Sys.which('tectonic'),
      c('-k', shQuote(file.path(root, 'output', 'HW6_report.tex'))))
    if (status != 0L) stop('Tectonic failed; inspect the compiler output.')
  } else {
    rmarkdown::render('code/HW6_analysis.Rmd',
      output_format = rmarkdown::pdf_document(latex_engine = engine,
        keep_tex = TRUE, number_sections = FALSE),
      output_file = 'HW6_report.pdf', output_dir = file.path(root, 'output'),
      quiet = TRUE, envir = new.env(parent = globalenv()))
  }
  # Package the generated LaTeX and referenced figures with portable paths.
  bundle <- tempfile('HW6_LaTeX_'); dir.create(bundle)
  dir.create(file.path(bundle, 'figures'))
  tex_path <- 'output/HW6_report.tex'
  tex <- readLines(tex_path, warn = FALSE)
  figs <- c('fig_01_corpus_overview.png', 'fig_02_cleaning_steps.png',
            'fig_03_wordcloud.png', 'fig_04_top_terms_by_source.png',
            'fig_05_sentiment_by_source.png', 'fig_06_nrc_emotions.png')
  for (f in figs) {
    file.copy(file.path('output', f), file.path(bundle, 'figures', f))
    tex <- gsub(paste0('../output/', tools::file_path_sans_ext(f)),
      paste0('figures/', tools::file_path_sans_ext(f)), tex, fixed = TRUE)
    tex <- gsub(paste0(root, '/output/', tools::file_path_sans_ext(f)),
      paste0('figures/', tools::file_path_sans_ext(f)), tex, fixed = TRUE)
  }
  writeLines(tex, file.path(bundle, 'HW6_report.tex'))
  writeLines('Compile HW6_report.tex with Tectonic or pdfLaTeX (two passes). Figures are included.',
    file.path(bundle, 'README.txt'))
  old <- getwd(); setwd(bundle)
  archive <- file.path(root, 'output', 'HW6_LaTeX.zip')
  if (file.exists(archive)) unlink(archive)
  utils::zip(archive, list.files('.', recursive = TRUE), flags = '-q')
  setwd(old)
}
# HW2 submission layout: the report PDF and the LaTeX zip sit at the
# assignment root; output/ holds only figures, tables and working notes.
for (f in c('HW6_report.pdf', 'HW6_LaTeX.zip')) {
  if (file.exists(file.path('output', f))) {
    file.copy(file.path('output', f), file.path(root, f), overwrite = TRUE)
    unlink(file.path('output', f))
  }
}
unlink(file.path('output', 'HW6_report.aux'))
writeLines(capture.output(sessionInfo()), 'output/session_info_hw6.txt')
cat('Report complete: HW6_report.pdf and HW6_LaTeX.zip at the assignment root.\n')
