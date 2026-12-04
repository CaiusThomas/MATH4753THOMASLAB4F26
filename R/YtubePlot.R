#' Plot the words used in the video transcripts
#'
#' Reads the transcripts made by [Ytubetxt()], removes common filler
#' words, and draws a bar chart of the most important words. There are two
#' kinds of plot:
#'
#' * `type = "frequency"` (the default) shows the words used most often
#'   across all the videos. Each bar is coloured by the percentage of
#'   videos that use the word, so you can tell a word that runs through the
#'   whole channel (dark bar) from one that is used a lot in just one video
#'   (light bar).
#' * `type = "tfidf"` shows the words that are most **distinctive** of a
#'   single video, using tf-idf (term frequency times inverse document
#'   frequency). A word scores highly if it is used a lot in one video but
#'   rarely in the others. Each bar is coloured by the video the word
#'   belongs to. This is a quick way to see what each video is about.
#'
#' @details
#' Both plots follow the approach in Silge and Robinson's
#' *Text Mining with R* (<https://www.tidytextmining.com/>): break the text
#' into single words, make them lower case, remove "stop words", then count.
#' Stop words are very common words such as "the", "and" and "is", plus
#' filler words common in speech such as "um", "okay" and "gonna". Without
#' removing them the top of every chart would be "the", "and", "to".
#' Words shorter than 3 letters and numbers are also dropped.
#'
#' tf-idf for a word in one video is
#' \deqn{\textrm{tf-idf} = \frac{\textrm{times used in the video}}
#' {\textrm{words in the video}} \times
#' \log\left(\frac{\textrm{number of videos}}
#' {\textrm{number of videos using the word}}\right)}{tf-idf = (times used
#' in the video / words in the video) * log(number of videos / number of
#' videos using the word)}
#' A word that is in every video gets a tf-idf of 0. Each word is shown
#' with its highest tf-idf over all the videos. At least 2 videos are needed.
#'
#' @param directory The folder that holds the `.vtt` files. The
#'   transcripts are read from its `textfiles` subfolder.
#' @param top.n How many words to show. Default 20.
#' @param type `"frequency"` (default) or `"tfidf"`. See above.
#' @param extra.stop.words A character vector of extra words to leave out,
#'   for example a presenter's name that is said in every video.
#'
#' @return A ggplot object, which is drawn when printed. The word counts
#'   behind the plot are in its `data` part, for example `p$data`, so you
#'   can look at them or change the plot with ggplot2 functions.
#'
#' @references Silge, J. and Robinson, D. (2017). *Text Mining with R: A
#'   Tidy Approach*. O'Reilly. <https://www.tidytextmining.com/>
#'
#' @seealso [Ytubetxt()] which makes the text files this function reads.
#'
#' @importFrom ggplot2 ggplot aes geom_col coord_flip labs theme_minimal
#'   scale_fill_gradient theme element_text .data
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
#' # most used words
#' YtubePlot(demo.dir, top.n = 15)
#'
#' # words that set each video apart
#' p = YtubePlot(demo.dir, top.n = 15, type = "tfidf")
#' p
#' head(p$data)
YtubePlot = function(directory, top.n = 20, type = "frequency",
                     extra.stop.words = NULL) {

  # ---------------------------------------------------------------
  # Block 1: check the inputs and find the text files
  # ---------------------------------------------------------------
  if (missing(directory) || !is.character(directory) ||
      length(directory) != 1 || !dir.exists(directory)) {
    stop("directory must be the name of a folder that exists")
  }
  if (!type %in% c("frequency", "tfidf")) {
    stop("type must be \"frequency\" or \"tfidf\"")
  }
  if (!is.numeric(top.n) || length(top.n) != 1 || top.n < 1) {
    stop("top.n must be a whole number of 1 or more")
  }

  txt.files = list.files(file.path(directory, "textfiles"),
                         pattern = "\\.txt$", full.names = TRUE)
  if (length(txt.files) == 0) {
    stop("No .txt files found in ", file.path(directory, "textfiles"),
         ". Run Ytubetxt() first.")
  }
  if (type == "tfidf" && length(txt.files) < 2) {
    stop("type = \"tfidf\" compares videos, so it needs at least 2 transcripts")
  }

  stop.words = c(ytube_stopwords, tolower(extra.stop.words))

  # ---------------------------------------------------------------
  # Block 2: split each transcript into words and count them
  # ---------------------------------------------------------------
  # one small data frame per video: video, word, n
  counts = list()
  video.words = numeric(length(txt.files))
  for (i in seq_along(txt.files)) {
    lines = readLines(txt.files[i], warn = FALSE, encoding = "UTF-8")
    title = sub("^Title: ", "", lines[1])
    speech = lines[-(1:3)]   # drop the Title, Date and blank lines

    words = tolower(paste(speech, collapse = " "))
    words = gsub("['\u2019]", "", words)              # don't -> dont
    words = unlist(strsplit(words, "[^[:alpha:]]+"))  # split on non-letters
    words = words[nchar(words) >= 3 & !(words %in% stop.words)]
    video.words[i] = length(words)

    if (length(words) > 0) {
      tab = table(words)
      counts[[i]] = data.frame(video = title, word = names(tab),
                               n = as.vector(tab))
    }
  }
  counts = do.call(rbind, counts)
  if (is.null(counts) || nrow(counts) == 0) {
    stop("No words were left after removing stop words")
  }
  n.videos = length(txt.files)

  # ---------------------------------------------------------------
  # Block 3a: the frequency plot
  # ---------------------------------------------------------------
  if (type == "frequency") {
    total = tapply(counts$n, counts$word, sum)            # times used
    in.videos = tapply(counts$video, counts$word, length) # videos using it
    words.df = data.frame(word = names(total),
                          n = as.vector(total),
                          pct.videos = as.vector(100 * in.videos / n.videos))
    words.df = words.df[order(-words.df$n, words.df$word), ]
    words.df = utils::head(words.df, top.n)

    # factor levels in reverse so the biggest bar is at the top
    words.df$word = factor(words.df$word, levels = rev(words.df$word))

    p = ggplot(words.df, aes(x = .data$word, y = .data$n,
                             fill = .data$pct.videos)) +
      geom_col() +
      coord_flip() +
      scale_fill_gradient(low = "#c6dbef", high = "#08306b",
                          limits = c(0, 100),
                          name = "% of videos\nusing the word") +
      labs(title = paste("The", nrow(words.df), "most used words"),
           subtitle = paste0(n.videos, " video(s), ",
                             format(sum(counts$n), big.mark = ","),
                             " words after removing common filler words"),
           x = NULL, y = "Number of times used") +
      theme_minimal()
  }

  # ---------------------------------------------------------------
  # Block 3b: the tf-idf plot
  # ---------------------------------------------------------------
  if (type == "tfidf") {
    # tf: share of a video's words that are this word
    video.total = tapply(counts$n, counts$video, sum)
    counts$tf = counts$n / video.total[counts$video]
    # idf: log(number of videos / number of videos using the word)
    in.videos = tapply(counts$video, counts$word, length)
    counts$idf = log(n.videos / in.videos[counts$word])
    counts$tfidf = counts$tf * counts$idf

    # keep each word once, with the video where its tf-idf is highest
    counts = counts[order(-counts$tfidf, counts$word), ]
    words.df = counts[!duplicated(counts$word), ]
    words.df = words.df[words.df$tfidf > 0, ]
    words.df = utils::head(words.df, top.n)
    if (nrow(words.df) == 0) {
      stop("Every word is used in every video, so no word is distinctive")
    }

    words.df$word = factor(words.df$word, levels = rev(words.df$word))
    # shorten long titles for the legend
    words.df$video = ifelse(nchar(words.df$video) > 40,
                            paste0(substr(words.df$video, 1, 37), "..."),
                            words.df$video)

    p = ggplot(words.df, aes(x = .data$word, y = .data$tfidf,
                             fill = .data$video)) +
      geom_col() +
      coord_flip() +
      labs(title = paste("The", nrow(words.df),
                         "most distinctive words (tf-idf)"),
           subtitle = "High scores: used a lot in one video, rarely in others",
           x = NULL, y = "tf-idf", fill = "Video") +
      theme_minimal() +
      theme(legend.position = "bottom", legend.direction = "vertical",
            legend.text = element_text(size = 8))
  }

  p
}
