# Makes a fresh temp folder holding the example .vtt files from the package
setup_demo = function() {
  demo.dir = tempfile("ytube_test_")
  dir.create(demo.dir)
  vtts = list.files(system.file("extdata", "vtt", package = "MATH4753THOMASF26"),
                    full.names = TRUE)
  file.copy(vtts, demo.dir)
  demo.dir
}

# ---------------- Ytubevtt ----------------

test_that("Ytubevtt stops with a clear message if yt-dlp is missing", {
  expect_error(
    Ytubevtt("https://www.youtube.com/@x/videos", tempfile(),
             yt.dlp = "not-a-real-program-xyz"),
    "Could not find yt-dlp"
  )
})

test_that("Ytubevtt checks its inputs", {
  expect_error(Ytubevtt("not a url", tempfile()), "playlist.url")
  expect_error(Ytubevtt("https://www.youtube.com/@x", tempfile(), max.file = 0),
               "max.file")
})

test_that("video IDs are read from file names", {
  ids = vtt_ids(c("20200101_A_[aB3dE5gH7jK].en.vtt", "no_id_here.vtt",
                  "B_[Zx9_yW8-vU7].en.vtt"))
  expect_equal(ids, c("aB3dE5gH7jK", "Zx9_yW8-vU7"))
})

# ---------------- Ytubetxt ----------------

test_that("Ytubetxt makes one text file per vtt file", {
  d = setup_demo()
  res = suppressMessages(Ytubetxt(d))
  expect_equal(nrow(res), 3)
  expect_length(list.files(file.path(d, "textfiles"), pattern = "\\.txt$"), 3)
})

test_that("text files start with the title and date", {
  d = setup_demo()
  res = suppressMessages(Ytubetxt(d))
  first = readLines(file.path(d, "textfiles", res$file[1]))
  expect_equal(first[1], "Title: Mean Median and Mode")
  expect_equal(first[2], "Date: 2020-01-10")
})

test_that("timestamps, tags, [Music] and repeated lines are removed", {
  d = setup_demo()
  res = suppressMessages(Ytubetxt(d))
  body = paste(readLines(file.path(d, "textfiles", res$file[1]))[-(1:3)],
               collapse = " ")
  expect_false(grepl("-->", body))
  expect_false(grepl("<c>", body, fixed = TRUE))
  expect_false(grepl("[Music]", body, fixed = TRUE))
  # each phrase appears once, not three times
  expect_equal(lengths(regmatches(body, gregexpr("hello everyone", body))), 1)
})

test_that("vtt_to_text cleans a small made-up vtt", {
  vtt = c("WEBVTT", "Kind: captions", "Language: en", "",
          "00:00:00.000 --> 00:00:02.000 align:start position:0%",
          "so<00:00:00.500><c> today</c>", "",
          "00:00:02.000 --> 00:00:02.010 align:start position:0%",
          "so today", " ", "",
          "00:00:02.010 --> 00:00:04.000 align:start position:0%",
          "so today", "we talk &amp; learn")
  expect_equal(vtt_to_text(vtt), "so today we talk & learn")
})

test_that("Ytubetxt skips files already converted", {
  d = setup_demo()
  suppressMessages(Ytubetxt(d))
  res = suppressMessages(Ytubetxt(d))
  expect_true(all(res$status == "skipped"))
})

test_that("Ytubetxt gives an error for a folder with no vtt files", {
  expect_error(Ytubetxt(tempdir()), "No .vtt files")
})

# ---------------- Ytubepdf ----------------

test_that("Ytubepdf puts all transcripts in one PDF by default", {
  d = setup_demo()
  suppressMessages(Ytubetxt(d))
  res = suppressMessages(Ytubepdf(d))
  expect_equal(nrow(res), 1)
  expect_equal(res$transcripts, 3)
  expect_true(file.exists(file.path(d, "pdfs", res$pdf)))
})

test_that("Ytubepdf starts a new PDF when the word limit is reached", {
  d = setup_demo()
  suppressMessages(Ytubetxt(d))
  res = suppressMessages(Ytubepdf(d, word.count = 200))
  expect_equal(nrow(res), 3)
  expect_true(all(res$words <= 200))
  # running again replaces the old PDFs instead of adding to them
  res2 = suppressMessages(Ytubepdf(d))
  expect_length(list.files(file.path(d, "pdfs")), 1)
})

test_that("Ytubepdf starts a new PDF when the size limit is reached", {
  d = setup_demo()
  suppressMessages(Ytubetxt(d))
  res = suppressMessages(Ytubepdf(d, file.size = 0.025))
  expect_equal(nrow(res), 3)
})

test_that("Ytubepdf needs the text files first", {
  d = setup_demo()
  expect_error(Ytubepdf(d), "Run Ytubetxt")
})

# ---------------- YtubePlot ----------------

test_that("YtubePlot returns a ggplot with top.n words", {
  d = setup_demo()
  suppressMessages(Ytubetxt(d))
  p = YtubePlot(d, top.n = 10)
  expect_s3_class(p, "ggplot")
  expect_equal(nrow(p$data), 10)
  expect_false(any(c("the", "and", "um") %in% p$data$word))
})

test_that("YtubePlot tfidf picks words that belong to one video", {
  d = setup_demo()
  suppressMessages(Ytubetxt(d))
  p = YtubePlot(d, top.n = 5, type = "tfidf")
  expect_s3_class(p, "ggplot")
  expect_true("median" %in% p$data$word)
  expect_true(all(p$data$tfidf > 0))
})

test_that("extra.stop.words are removed", {
  d = setup_demo()
  suppressMessages(Ytubetxt(d))
  p = YtubePlot(d, top.n = 10, extra.stop.words = "Mean")
  expect_false("mean" %in% p$data$word)
})

test_that("YtubePlot checks type", {
  d = setup_demo()
  suppressMessages(Ytubetxt(d))
  expect_error(YtubePlot(d, type = "pie"), "type must be")
})
