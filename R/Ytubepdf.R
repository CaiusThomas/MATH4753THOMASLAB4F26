#' Combine transcript text files into PDFs for NotebookLM
#'
#' Takes the `.txt` files made by [Ytubetxt()] and joins them, in order,
#' into as few PDF files as possible, so they can be uploaded to Google
#' NotebookLM. A new PDF is started whenever adding the next transcript
#' would push the current PDF over **either** the word limit **or** the
#' size limit.
#'
#' @details
#' A free NotebookLM account allows at most 50 sources, each smaller than
#' 200 MB and with fewer than 500,000 words. The defaults here (150 MB and
#' 300,000 words) stay well under those limits. If more than 50 PDFs would
#' be made you get a warning, because NotebookLM would not accept them all.
#'
#' The transcripts are taken in file name order. Because [Ytubevtt()] puts
#' the upload date at the start of each file name, this is oldest video
#' first. Each transcript starts on a new page with its title in bold.
#'
#' The PDFs are drawn with R's own [grDevices::pdf()] device, so no LaTeX
#' or other software is needed. The text in the PDFs can be selected and
#' searched, which is what NotebookLM needs. Characters that the standard
#' PDF fonts cannot show (such as emoji or a musical note) are left out.
#'
#' Any PDFs from an earlier run of this function for the same folder are
#' deleted first, so the `pdfs` folder always matches the current
#' transcripts.
#'
#' @param directory The folder that holds the `.vtt` files. The
#'   transcripts are read from its `textfiles` subfolder, and the PDFs are
#'   written to a `pdfs` subfolder.
#' @param file.size The largest size of each PDF, in MB. Default 150.
#' @param word.count The largest number of words in each PDF. Default
#'   300,000.
#'
#' @return Invisibly, a data frame with one row per PDF and the columns
#'   `pdf` (file name), `transcripts` (how many transcripts it holds),
#'   `words` and `size.MB`.
#'
#' @seealso [Ytubetxt()] which makes the text files this function reads.
#'
#' @importFrom grDevices pdf dev.off dev.cur
#' @importFrom graphics par plot.new plot.window text
#' @importFrom utils txtProgressBar setTxtProgressBar
#' @export
#'
#' @examples
#' # set up the example files (see ?Ytubetxt)
#' demo.dir = file.path(tempdir(), "ytube_demo")
#' dir.create(demo.dir, showWarnings = FALSE)
#' vtts = list.files(system.file("extdata", "vtt", package = "MATH4753THOMASF26"),
#'                   full.names = TRUE)
#' file.copy(vtts, demo.dir)
#' Ytubetxt(demo.dir)
#'
#' # all three transcripts fit in one PDF
#' Ytubepdf(demo.dir)
#'
#' # a tiny word limit forces one PDF per transcript
#' pdfs = Ytubepdf(demo.dir, word.count = 200)
#' pdfs
Ytubepdf = function(directory, file.size = 150, word.count = 300000) {

  # ---------------------------------------------------------------
  # Block 1: check the inputs and find the text files
  # ---------------------------------------------------------------
  if (missing(directory) || !is.character(directory) ||
      length(directory) != 1 || !dir.exists(directory)) {
    stop("directory must be the name of a folder that exists")
  }
  if (!is.numeric(file.size) || length(file.size) != 1 || file.size <= 0) {
    stop("file.size must be a single number of MB greater than 0")
  }
  if (!is.numeric(word.count) || length(word.count) != 1 || word.count < 1) {
    stop("word.count must be a single number of 1 or more")
  }

  text.dir = file.path(directory, "textfiles")
  txt.files = sort(list.files(text.dir, pattern = "\\.txt$", full.names = TRUE))
  if (length(txt.files) == 0) {
    stop("No .txt files found in ", text.dir, ". Run Ytubetxt() first.")
  }

  # ---------------------------------------------------------------
  # Block 2: read the files and count words and bytes
  # ---------------------------------------------------------------
  n = length(txt.files)
  docs = vector("list", n)
  words = numeric(n)
  for (i in seq_len(n)) {
    docs[[i]] = readLines(txt.files[i], warn = FALSE, encoding = "UTF-8")
    words[i] = count_words(docs[[i]])
  }

  # A PDF page of text takes more room than the plain text, because of the
  # drawing commands around each line. Doubling the text size plus 20 KB
  # per transcript is a safe over-estimate.
  est.MB = (2 * file.info(txt.files)$size + 20000) / 1024^2

  too.big = basename(txt.files)[words > word.count]
  if (length(too.big) > 0) {
    warning("These transcripts are over word.count on their own and each ",
            "get a PDF by themselves: ", paste(too.big, collapse = ", "))
  }

  # ---------------------------------------------------------------
  # Block 3: put the transcripts into groups, one group per PDF
  # ---------------------------------------------------------------
  # Go through the files in order. Start a new group when adding the next
  # file would go over either limit.
  group = integer(n)
  g = 1
  group.words = 0
  group.MB = 0
  for (i in seq_len(n)) {
    over.words = group.words + words[i] > word.count
    over.size = group.MB + est.MB[i] > file.size
    if (group.words > 0 && (over.words || over.size)) {
      g = g + 1
      group.words = 0
      group.MB = 0
    }
    group[i] = g
    group.words = group.words + words[i]
    group.MB = group.MB + est.MB[i]
  }
  n.pdf = max(group)

  if (n.pdf > 50) {
    warning(n.pdf, " PDFs will be made, but a free NotebookLM notebook ",
            "only takes 50 sources. Think about a larger word.count ",
            "(NotebookLM allows up to 500,000 words per file).")
  }

  # ---------------------------------------------------------------
  # Block 4: write the PDFs, with a progress bar
  # ---------------------------------------------------------------
  pdf.dir = file.path(directory, "pdfs")
  if (!dir.exists(pdf.dir)) {
    dir.create(pdf.dir)
  }

  # PDFs are named after the folder: StatsGregMartin_part01.pdf, ...
  stem = basename(normalizePath(directory))
  old = list.files(pdf.dir, full.names = TRUE,
                   pattern = paste0("^", stem, "_part[0-9]+\\.pdf$"))
  file.remove(old)
  pdf.names = sprintf("%s_part%02d.pdf", stem, seq_len(n.pdf))

  bar = txtProgressBar(min = 0, max = n, style = 3, file = bar_file())
  done = 0
  for (k in seq_len(n.pdf)) {
    in.group = which(group == k)
    write_text_pdf(docs[in.group], file.path(pdf.dir, pdf.names[k]))
    done = done + length(in.group)
    setTxtProgressBar(bar, done)
  }
  close(bar)

  # ---------------------------------------------------------------
  # Block 5: check the real sizes and report
  # ---------------------------------------------------------------
  sizes = file.info(file.path(pdf.dir, pdf.names))$size / 1024^2
  results = data.frame(
    pdf = pdf.names,
    transcripts = as.vector(table(group)),
    words = as.vector(tapply(words, group, sum)),
    size.MB = round(sizes, 3)
  )

  if (any(sizes > file.size)) {
    warning("Some PDFs are bigger than file.size: ",
            paste(pdf.names[sizes > file.size], collapse = ", "))
  }

  message("\nCompleted.\nCreated ", n.pdf, " PDF file(s) in:\n",
          normalizePath(pdf.dir))
  invisible(results)
}


# ---------------------------------------------------------------
# Helper used by Ytubepdf() (not exported)
# ---------------------------------------------------------------

# Writes a list of transcripts (each a character vector of lines) into one
# PDF file. Each transcript starts on a new page; the first line (the
# title) is printed in bold.
write_text_pdf = function(docs, file, lines.per.page = 60) {
  pdf(file, width = 8.5, height = 11, title = basename(file))
  this.dev = dev.cur()
  on.exit(dev.off(this.dev))
  par(mar = c(0, 0, 0, 0))

  for (doc in docs) {
    # swap curly quotes, long dashes and "..." for plain versions
    doc = gsub("[\u2018\u2019]", "'", doc)
    doc = gsub("[\u201c\u201d]", "\"", doc)
    doc = gsub("[\u2013\u2014]", "-", doc)
    doc = gsub("\u2026", "...", doc)
    # the standard PDF fonts only have Western European letters, so drop
    # anything else (emoji etc.) instead of getting warnings
    doc = iconv(doc, from = "UTF-8", to = "latin1", sub = "")
    doc[is.na(doc)] = ""
    # make sure no line is too wide for the page
    doc = unlist(lapply(doc, function(line) {
      if (line == "") "" else strwrap(line, width = 95)
    }))

    # split the lines into pages
    page.of.line = ceiling(seq_along(doc) / lines.per.page)
    for (p in unique(page.of.line)) {
      page.lines = doc[page.of.line == p]
      plot.new()
      plot.window(xlim = c(0, 1), ylim = c(0, 1))
      y = 0.97 - (seq_along(page.lines) - 1) * (0.94 / lines.per.page)
      # bold (font 2) for the title line on the first page only
      fonts = rep(1, length(page.lines))
      if (p == 1) {
        fonts[1] = 2
      }
      text(0.06, y, page.lines, adj = c(0, 1), cex = 0.8, font = fonts)
    }
  }
}
