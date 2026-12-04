#' Turn YouTube .vtt subtitle files into clean text files
#'
#' Reads every `.vtt` file in `directory`, strips out everything except
#' what is said in the video, and writes one `.txt` file per video into a
#' subfolder called `textfiles`. Each text file starts with the video's
#' title and upload date.
#'
#' @details
#' A `.vtt` file holds a lot more than the words that were spoken. This
#' function removes:
#'
#' * the header lines (`WEBVTT`, `Kind:`, `Language:`)
#' * cue numbers and timestamps such as `00:00:01.000 --> 00:00:03.000`
#' * the word timing tags YouTube adds, such as `<00:00:01.520><c> word</c>`
#' * sound labels such as `[Music]` and `[Applause]`, and `>>` speaker marks
#' * HTML codes such as `&amp;`, which are changed back to `&`
#' * **repeated lines**. YouTube's automatic captions show each line two
#'   or three times as the captions scroll up the screen, for example
#'   `"so today we talk"` and then `"so today we talk about regression"`.
#'   Repeats are removed so that each sentence appears once. Without this
#'   step the word counts used by [Ytubepdf()] and [YtubePlot()] would be
#'   about three times too big.
#'
#' The title and date come from the file name made by [Ytubevtt()], for
#' example `20190514_Intro_to_Regression_[dQw4w9WgXcQ].en.vtt` gives the
#' title "Intro to Regression" and the date 2019-05-14. If the file name
#' has no date the date is written as "unknown".
#'
#' @param directory The folder that holds the `.vtt` files.
#' @param overwrite If `FALSE` (the default), `.vtt` files that already
#'   have a matching `.txt` file are skipped, so re-running after
#'   [Ytubevtt()] has added new videos only converts the new ones. Use
#'   `TRUE` to redo them all.
#'
#' @return Invisibly, a data frame with one row per `.vtt` file and the
#'   columns `file` (the `.txt` file name), `title`, `date`, `words` (the
#'   number of words in the transcript) and `status` (`"converted"` or
#'   `"skipped"`).
#'
#' @seealso [Ytubevtt()] to download the `.vtt` files, [Ytubepdf()] to
#'   combine the text files into PDFs.
#'
#' @importFrom utils txtProgressBar setTxtProgressBar
#' @export
#'
#' @examples
#' # copy the example .vtt files that come with the package to a temp folder
#' demo.dir = file.path(tempdir(), "ytube_demo")
#' dir.create(demo.dir, showWarnings = FALSE)
#' vtts = list.files(system.file("extdata", "vtt", package = "MATH4753THOMASF26"),
#'                   full.names = TRUE)
#' file.copy(vtts, demo.dir)
#'
#' # make the text files
#' txt = Ytubetxt(demo.dir)
#' txt
#'
#' # look at the start of the first one
#' first = list.files(file.path(demo.dir, "textfiles"), full.names = TRUE)[1]
#' cat(readLines(first), sep = "\n")
Ytubetxt = function(directory, overwrite = FALSE) {

  # ---------------------------------------------------------------
  # Block 1: check the inputs and find the .vtt files
  # ---------------------------------------------------------------
  if (missing(directory) || !is.character(directory) ||
      length(directory) != 1 || !dir.exists(directory)) {
    stop("directory must be the name of a folder that exists")
  }
  vtt.files = list.files(directory, pattern = "\\.vtt$", full.names = TRUE)
  if (length(vtt.files) == 0) {
    stop("No .vtt files were found in ", directory)
  }

  # make the textfiles subfolder
  out.dir = file.path(directory, "textfiles")
  if (!dir.exists(out.dir)) {
    dir.create(out.dir)
  }

  # ---------------------------------------------------------------
  # Block 2: convert each file, with a progress bar
  # ---------------------------------------------------------------
  n = length(vtt.files)
  results = data.frame(file = character(n), title = character(n),
                       date = character(n), words = integer(n),
                       status = character(n))

  bar = txtProgressBar(min = 0, max = n, style = 3, file = bar_file())
  for (i in seq_len(n)) {
    # title, date and output name all come from the file name
    info = vtt_name_info(basename(vtt.files[i]))
    out.file = file.path(out.dir, info$txt.name)
    results$file[i] = info$txt.name
    results$title[i] = info$title
    results$date[i] = info$date

    if (file.exists(out.file) && !overwrite) {
      # already done in an earlier run: just count its words
      old = readLines(out.file, warn = FALSE, encoding = "UTF-8")
      body = old[-(1:3)]   # skip the Title, Date and blank lines
      results$words[i] = count_words(body)
      results$status[i] = "skipped"
    } else {
      lines = readLines(vtt.files[i], warn = FALSE, encoding = "UTF-8")
      speech = vtt_to_text(lines)

      # title and date at the top, then the speech in lines of 80 characters
      body = strwrap(speech, width = 80)
      txt = c(paste("Title:", info$title),
              paste("Date:", info$date),
              "",
              body)

      # write as UTF-8 so accented letters survive on Windows too
      con = file(out.file, open = "w", encoding = "UTF-8")
      writeLines(txt, con)
      close(con)

      results$words[i] = count_words(body)
      results$status[i] = "converted"
    }
    setTxtProgressBar(bar, i)
  }
  close(bar)

  # ---------------------------------------------------------------
  # Block 3: report
  # ---------------------------------------------------------------
  n.new = sum(results$status == "converted")
  message(n.new, " transcript file(s) converted, ",
          n - n.new, " already done and skipped.")
  empty = results$file[results$words == 0]
  if (length(empty) > 0) {
    warning("These transcripts have no words in them: ",
            paste(empty, collapse = ", "))
  }
  message("Text files are in: ", normalizePath(out.dir))

  invisible(results)
}


# ---------------------------------------------------------------
# Helper functions used by Ytubetxt() (not exported)
# ---------------------------------------------------------------

# Takes the lines of a .vtt file and returns the speech as one string.
vtt_to_text = function(lines) {
  x = lines

  # remove the header, timestamp lines and cue numbers
  x = x[!grepl("^WEBVTT", x)]
  x = x[!grepl("^(Kind|Language|NOTE|STYLE):?", x)]
  x = x[!grepl("-->", x, fixed = TRUE)]
  x = x[!grepl("^[0-9]+$", trimws(x))]

  # remove timing tags like <00:00:01.520> and <c> </c>
  x = gsub("<[^>]*>", "", x)

  # turn HTML codes back into characters
  x = gsub("&nbsp;", " ", x, fixed = TRUE)
  x = gsub("&lt;", "<", x, fixed = TRUE)
  x = gsub("&gt;", ">", x, fixed = TRUE)
  x = gsub("&quot;", "\"", x, fixed = TRUE)
  x = gsub("&#39;", "'", x, fixed = TRUE)
  x = gsub("&amp;", "&", x, fixed = TRUE)

  # remove sound labels like [Music] and speaker marks >>
  x = gsub("\\[[^]]*\\]", "", x)
  x = gsub(">>", "", x, fixed = TRUE)

  # tidy spaces and drop empty lines
  x = gsub("\\s+", " ", x)
  x = trimws(x)
  x = x[x != ""]
  if (length(x) == 0) {
    return("")
  }

  # drop a line if it is the same as the line before it
  # (this removes the scrolling repeats in automatic captions)
  keep = c(TRUE, x[-1] != x[-length(x)])
  x = x[keep]

  paste(x, collapse = " ")
}

# Gets the title, date and .txt name from a file name made by Ytubevtt(),
# e.g. "20190514_Intro_to_Regression_[dQw4w9WgXcQ].en.vtt"
vtt_name_info = function(name) {
  core = sub("\\.vtt$", "", name)

  # drop the language part (".en") that comes after the [id]
  core = sub("^(.*\\])\\.[^]]*$", "\\1", core)
  txt.name = paste0(core, ".txt")

  # remove the [id] from the end
  title = sub("_?\\[[A-Za-z0-9_-]{11}\\]$", "", core)

  # the date is the first 8 digits, if they are there
  date = "unknown"
  if (grepl("^[0-9]{8}_", title)) {
    date = format(as.Date(substr(title, 1, 8), format = "%Y%m%d"))
    title = substring(title, 10)
  } else if (grepl("^NA_", title)) {
    title = substring(title, 4)
  }

  title = trimws(gsub("_", " ", title))
  list(title = title, date = date, txt.name = txt.name)
}

# Counts the words in a character vector.
count_words = function(x) {
  words = unlist(strsplit(x, "\\s+"))
  sum(words != "")
}
