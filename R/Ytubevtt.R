#' Download YouTube subtitle (.vtt) files with yt-dlp
#'
#' Downloads the English subtitle file (`.vtt`) for each video in a YouTube
#' playlist or channel, working from the **oldest video to the newest**.
#' No video or audio is downloaded, only the subtitles.
#'
#' The first time you run it on a new folder it downloads the oldest
#' `max.file` videos. Every time you run it again on the same folder it
#' carries on from where it stopped, downloading the next `max.file` videos
#' it has not got yet.
#'
#' @details
#' The function needs the free program
#' [yt-dlp](https://github.com/yt-dlp/yt-dlp) to be installed. It works in
#' these steps:
#'
#' 1. Finds or creates the folder `dir.name`.
#' 2. Reads `archivelog.txt` in that folder, which lists every video already
#'    downloaded. If the log is missing but `.vtt` files are already in the
#'    folder, the log is rebuilt from their file names.
#' 3. Asks yt-dlp for the list of video IDs in the playlist, oldest first.
#' 4. Removes the videos that are already in the log (and, unless
#'    `retry.failed = TRUE`, the videos listed in `failedlog.txt`), and
#'    keeps the first `max.file` of what is left.
#' 5. Downloads the subtitles one video at a time, with a progress bar.
#'    A video is only added to `archivelog.txt` if its `.vtt` file really
#'    appeared in the folder. If it did not, the video is added to
#'    `failedlog.txt` with the reason, and you are told about it.
#' 6. If YouTube starts blocking requests (HTTP error 429, or "Sign in to
#'    confirm you're not a bot"), the function stops early instead of
#'    marking the rest of the videos as failed. Run it again later to
#'    carry on.
#'
#' Files are named `uploaddate_title_[videoID].lang.vtt`, for example
#' `20190514_Intro_to_Regression_[dQw4w9WgXcQ].en.vtt`. The upload date in
#' the name is what [Ytubetxt()] uses to put a date at the top of each
#' transcript.
#'
#' @param playlist.url The URL of a YouTube playlist or channel videos page,
#'   for example `"https://www.youtube.com/@gregmartin/videos"`.
#' @param dir.name The folder to save the `.vtt` files in. It is created if
#'   it does not exist.
#' @param max.file The largest number of new subtitle files to download in
#'   this run. `NULL` (the default) downloads every video not already
#'   downloaded.
#' @param lang The subtitle language code. Default `"en"` (English).
#' @param pause Seconds to wait between videos. A short wait makes it less
#'   likely that YouTube blocks the downloads. Default 2.
#' @param retry.failed If `TRUE`, videos that failed in an earlier run
#'   (listed in `failedlog.txt`) are tried again. Default `FALSE`.
#' @param extra.args Extra options passed straight to yt-dlp, as a
#'   character vector. For example
#'   `extra.args = c("--cookies-from-browser", "firefox")` if YouTube asks
#'   you to sign in.
#' @param yt.dlp The name of, or full path to, the yt-dlp program. Only
#'   change this if yt-dlp is not on your system PATH, for example
#'   `yt.dlp = "C:/tools/yt-dlp.exe"`.
#'
#' @return Invisibly, a data frame with one row per video tried in this run
#'   and the columns `id`, `result` (`"downloaded"`, `"failed"` or
#'   `"not tried"`), `file` (the `.vtt` file name) and `reason` (why it
#'   failed). A summary is also printed.
#'
#' @seealso [Ytubetxt()] to turn the `.vtt` files into clean text.
#'
#' @importFrom utils txtProgressBar setTxtProgressBar
#' @export
#'
#' @examples
#' \dontrun{
#' # First run: makes the folder and gets the 10 oldest videos
#' Ytubevtt(
#'   playlist.url = "https://www.youtube.com/@gregmartin/videos",
#'   dir.name = "StatsGregMartin",
#'   max.file = 10
#' )
#'
#' # Second run: gets videos 11 to 20, not the same 10 again
#' Ytubevtt(
#'   playlist.url = "https://www.youtube.com/@gregmartin/videos",
#'   dir.name = "StatsGregMartin",
#'   max.file = 10
#' )
#' }
Ytubevtt = function(playlist.url,
                    dir.name = "YouTubeVTT",
                    max.file = NULL,
                    lang = "en",
                    pause = 2,
                    retry.failed = FALSE,
                    extra.args = NULL,
                    yt.dlp = "yt-dlp") {

  # ---------------------------------------------------------------
  # Block 1: check the inputs
  # ---------------------------------------------------------------
  if (missing(playlist.url) || !is.character(playlist.url) ||
      length(playlist.url) != 1 || !grepl("^https?://", playlist.url)) {
    stop("playlist.url must be a single web address starting with http")
  }
  if (!is.character(dir.name) || length(dir.name) != 1 || dir.name == "") {
    stop("dir.name must be a single folder name")
  }
  if (!is.null(max.file)) {
    if (!is.numeric(max.file) || length(max.file) != 1 || max.file < 1) {
      stop("max.file must be NULL or a whole number of 1 or more")
    }
    max.file = as.integer(max.file)
  }

  # find the yt-dlp program
  ytdlp.path = Sys.which(yt.dlp)
  if (ytdlp.path == "" && file.exists(yt.dlp)) {
    ytdlp.path = yt.dlp
  }
  if (ytdlp.path == "") {
    stop("Could not find yt-dlp. Install it from ",
         "https://github.com/yt-dlp/yt-dlp and make sure it is on your ",
         "PATH, or give its full path with the yt.dlp argument.")
  }

  # ---------------------------------------------------------------
  # Block 2: find or create the folder
  # ---------------------------------------------------------------
  if (!dir.exists(dir.name)) {
    dir.create(dir.name, recursive = TRUE)
    message("Created directory: ", normalizePath(dir.name))
  }
  dir.name = normalizePath(dir.name)

  archive.file = file.path(dir.name, "archivelog.txt")
  failed.file = file.path(dir.name, "failedlog.txt")

  # ---------------------------------------------------------------
  # Block 3: read the archive log (or rebuild it from the .vtt files)
  # ---------------------------------------------------------------
  # IDs of videos whose .vtt file is already in the folder
  ids.on.disk = vtt_ids(list.files(dir.name, pattern = "\\.vtt$"))

  done.ids = character(0)
  if (file.exists(archive.file)) {
    # each line looks like "youtube dQw4w9WgXcQ"; keep the ID part
    log.lines = readLines(archive.file, warn = FALSE)
    done.ids = sub("^youtube ", "", trimws(log.lines))
    done.ids = done.ids[done.ids != ""]
  } else if (length(ids.on.disk) > 0) {
    message("archivelog.txt was missing, so it was rebuilt from the ",
            length(ids.on.disk), " .vtt files in the folder.")
  }

  # anything on disk counts as done, even if the log forgot it
  done.ids = unique(c(done.ids, ids.on.disk))
  if (length(done.ids) > 0) {
    writeLines(paste("youtube", done.ids), archive.file)
  }

  # videos that failed last time (first column of failedlog.txt)
  failed.ids = character(0)
  if (file.exists(failed.file)) {
    failed.lines = readLines(failed.file, warn = FALSE)
    failed.ids = sub("\t.*$", "", failed.lines)
  }

  # ---------------------------------------------------------------
  # Block 4: get the list of videos, oldest first
  # ---------------------------------------------------------------
  message("Finding videos in playlist...")
  list.args = c("--flat-playlist", "--playlist-reverse",
                "--print", "id", "--quiet", "--no-warnings",
                extra.args, playlist.url)
  all.ids = run_ytdlp(ytdlp.path, list.args)

  # keep only lines that look like an 11 character YouTube ID
  all.ids = all.ids[grepl("^[A-Za-z0-9_-]{11}$", all.ids)]
  if (length(all.ids) == 0) {
    stop("yt-dlp did not return any videos for this URL. ",
         "Check the URL in a web browser.")
  }

  # remove videos already done, and old failures unless retrying
  todo.ids = setdiff(all.ids, done.ids)
  if (!retry.failed) {
    skipped.failures = intersect(todo.ids, failed.ids)
    todo.ids = setdiff(todo.ids, failed.ids)
    if (length(skipped.failures) > 0) {
      message(length(skipped.failures), " video(s) failed in an earlier run",
              " and were skipped. Use retry.failed = TRUE to try them again.")
    }
  }

  # only take max.file of them
  if (!is.null(max.file) && length(todo.ids) > max.file) {
    todo.ids = todo.ids[1:max.file]
  }

  message("Videos in playlist: ", length(all.ids),
          "  |  already downloaded: ", length(intersect(all.ids, done.ids)))

  if (length(todo.ids) == 0) {
    message("Nothing new to download. The folder is up to date.")
    return(invisible(data.frame(id = character(0), result = character(0),
                                file = character(0), reason = character(0))))
  }

  # ---------------------------------------------------------------
  # Block 5: download the subtitles one video at a time
  # ---------------------------------------------------------------
  # one row per video, filled in as we go
  results = data.frame(id = todo.ids, result = "not tried",
                       file = NA_character_, reason = NA_character_)

  # the file name pattern: 20190514_Title_[id].en.vtt
  name.template = "%(upload_date)s_%(title).80B_[%(id)s].%(ext)s"

  message("Videos queued: ", length(todo.ids))
  bar = txtProgressBar(min = 0, max = length(todo.ids), style = 3,
                       file = bar_file())
  rate.limited = FALSE

  for (i in seq_along(todo.ids)) {
    id = todo.ids[i]

    dl.args = c("--skip-download",           # subtitles only, no video
                "--write-subs",              # subtitles made by the uploader
                "--write-auto-subs",         # YouTube's automatic subtitles
                "--sub-langs", lang,
                "--sub-format", "vtt",
                "--restrict-filenames",      # safe file names on Windows
                "--no-overwrites",
                "--quiet", "--no-warnings", "--no-progress",
                "--paths", dir.name,
                "--output", name.template,
                extra.args,
                paste0("https://www.youtube.com/watch?v=", id))
    out = run_ytdlp(ytdlp.path, dl.args, fail.ok = TRUE)

    # did a .vtt file for this video appear?
    vtt.files = list.files(dir.name, pattern = "\\.vtt$")
    new.file = vtt.files[grepl(paste0("[", id, "]"), vtt.files, fixed = TRUE)]

    if (length(new.file) > 0) {
      # success: record it in the archive log straight away, so the log is
      # right even if R is stopped part way through
      results$result[i] = "downloaded"
      results$file[i] = new.file[1]
      cat("youtube ", id, "\n", file = archive.file, append = TRUE, sep = "")
    } else {
      # failure: work out why
      error.lines = grep("ERROR", out, value = TRUE)
      if (any(grepl("429|Sign in to confirm", out))) {
        rate.limited = TRUE
        break
      } else if (length(error.lines) > 0) {
        reason = error.lines[length(error.lines)]
      } else {
        reason = paste0("No '", lang, "' subtitles available for this video")
      }
      results$result[i] = "failed"
      results$reason[i] = reason
      cat(id, "\t", reason, "\t", format(Sys.time(), "%Y-%m-%d %H:%M"), "\n",
          file = failed.file, append = TRUE, sep = "")
    }

    setTxtProgressBar(bar, i)
    if (i < length(todo.ids) && pause > 0) {
      Sys.sleep(pause)
    }
  }
  close(bar)

  # tidy failedlog.txt: drop videos that have now downloaded, and keep
  # only the newest line for a video that failed more than once
  if (file.exists(failed.file)) {
    failed.lines = readLines(failed.file, warn = FALSE)
    failed.ids = sub("\t.*$", "", failed.lines)
    now.ok = results$id[results$result == "downloaded"]
    keep = !(failed.ids %in% now.ok) & !duplicated(failed.ids, fromLast = TRUE)
    if (any(keep)) {
      writeLines(failed.lines[keep], failed.file)
    } else {
      file.remove(failed.file)
    }
  }

  # ---------------------------------------------------------------
  # Block 6: report what happened
  # ---------------------------------------------------------------
  n.ok = sum(results$result == "downloaded")
  n.bad = sum(results$result == "failed")
  n.left = sum(results$result == "not tried")

  message("\n", n.ok, " transcript file(s) successfully downloaded.")

  if (n.bad > 0) {
    message(n.bad, " video(s) FAILED (details saved in failedlog.txt):")
    bad = results[results$result == "failed", ]
    for (j in seq_len(nrow(bad))) {
      message("  ", bad$id[j], ": ", bad$reason[j])
    }
  }
  if (rate.limited) {
    message("YouTube started blocking requests, so ", n.left,
            " video(s) were not tried. Wait a while and run the function",
            " again, try a bigger pause, or add",
            " extra.args = c(\"--cookies-from-browser\", \"firefox\").")
  }

  invisible(results)
}


# ---------------------------------------------------------------
# Helper functions used by Ytubevtt() (not exported)
# ---------------------------------------------------------------

# Runs yt-dlp with a vector of arguments and returns its printed output.
# Each argument is quoted so that spaces and brackets are passed safely.
run_ytdlp = function(path, args, fail.ok = FALSE) {
  out = suppressWarnings(
    system2(path, shQuote(args), stdout = TRUE, stderr = TRUE)
  )
  status = attr(out, "status")
  if (!fail.ok && !is.null(status) && status != 0) {
    stop("yt-dlp failed:\n", paste(utils::tail(out, 5), collapse = "\n"))
  }
  out
}

# Pulls the 11 character video IDs out of file names such as
# "20190514_Title_[dQw4w9WgXcQ].en.vtt"
vtt_ids = function(file.names) {
  has.id = grepl("\\[[A-Za-z0-9_-]{11}\\]", file.names)
  ids = sub(".*\\[([A-Za-z0-9_-]{11})\\].*", "\\1", file.names[has.id])
  unique(ids)
}

# Where the progress bars are printed. In the R console they print as
# normal. When R is not interactive (knitting a vignette, R CMD check,
# Rscript) they go to stderr, so they still show in a terminal but do not
# clutter knitted documents.
bar_file = function() {
  if (interactive()) "" else stderr()
}
