# Download the supplementary files of the BES corpus that can hold data or
# code (Wiley's "supporting information")
#
# Produces:
#   SUPP_DIR/<doi with / . - as _>/<file>   the files, in a folder per paper
#                                           (10.1111/1365-2435.12897 ->
#                                           10_1111_1365_2435_12897/)
#   SUPP_DIR/supp_files.csv                 every supplementary file the XML
#                                           files name, and whether it is
#                                           one this script downloads
#   SUPP_DIR/supp_log.csv                   one row per download attempt
#   (copies of both lists: data/supp_files_data.csv and data/supp_log_data.csv)
#
# Which files: the XML files (papers_private, bes/build_xml.R) name 3,618 supplementary
# files. Word and PDF appendices, images, video and slides are left out; the
# files that can hold data or code are downloaded (KINDS below: 295 files).
#
# Why this route: Wiley's text-mining API serves only the PDF of an article,
# CrossRef has no records for these files, and PubMed Central has them for
# about 4% of the papers. The files are on Wiley Online Library only, which
# refuses requests that do not come from a browser. So a real browser opens
# each download address in a new tab, as a click on the article's page does.
# Wiley sends the file inside a zip named after the DOI; the tab closes when
# the download starts. The script moves the zip out of the browser's download
# folder and takes the file out of it.
#
# Requirements:
#   - The XML files in XML_DIR (papers_private, bes/build_xml.R).
#   - Vivaldi (any Chromium-based browser works: change BROWSER), with
#     "start downloads automatically" switched on in PROFILE (the script
#     stops when it is off), saving into SAVED_IN.
#   - R packages: jsonlite, httr
#
# Usage (from the repository root):
#   Rscript code/build_supp.R 10    # try the first 10 files not yet saved
#   Rscript code/build_supp.R       # all of them
#
# Files already downloaded are skipped, so the script can be run again after
# a stop.

# --- Configuration ----------------------------------------------------------

MANIFEST <- "data/papers_data.csv"
XML_DIR  <- "E:/bes_xml"
SUPP_DIR <- "E:/bes_supp"
INBOX    <- file.path(SUPP_DIR, "_inbox")   # what the browser saved
SAVED_IN <- "C:/Users/dlakens/Downloads"    # where the browser profile saves
# Seconds between requests; all TU/e users share one address. Wiley asks for
# 10 seconds between requests on its text-mining API.
WAIT     <- 10
START    <- 60    # seconds to wait for a download to start
ARRIVE   <- 900   # seconds to wait for a started download to finish
MIN_FREE <- 5     # stop when a disk has fewer GB free than this

# the kinds of file that can hold data or code
KINDS <- c("xlsx", "xls", "xlsm", "ods", "csv", "txt", "zip", "tar", "7z",
           "r", "rmd", "rdata", "nlogo", "nex", "ino")

BROWSER  <- file.path(Sys.getenv("LOCALAPPDATA"), "Vivaldi/Application/vivaldi.exe")
PROFILE  <- "C:/Users/dlakens/Downloads/wiley_browser_profile"  # separate profile
PORT     <- 9223
HOST     <- "https://besjournals.onlinelibrary.wiley.com"

args  <- commandArgs(trailingOnly = TRUE)
N_MAX <- if (length(args)) as.integer(args[1]) else Inf

dir.create(INBOX, showWarnings = FALSE, recursive = TRUE)
log_file <- file.path(SUPP_DIR, "supp_log.csv")

# --- The supplementary files the XML files name -----------------------------

manifest <- read.csv(MANIFEST, colClasses = "character")
list_file <- file.path(SUPP_DIR, "supp_files.csv")
if (!file.exists(list_file)) {
  rows <- lapply(manifest$doi, function(doi) {
    # as the XML files are named: "/", "." and "-" become "_"
    xml <- file.path(XML_DIR, paste0(gsub("[/.-]", "_", doi), ".xml"))
    if (!file.exists(xml)) return(NULL)
    x <- paste(readLines(xml, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    block <- regmatches(x, gregexpr("(?s)<supportingInformation.*?</supportingInformation>", x, perl = TRUE))[[1]]
    href <- unlist(regmatches(block, gregexpr("<mediaResource[^>]*href=\"[^\"]+\"", block, perl = TRUE)))
    href <- unique(basename(sub("^.*href=\"([^\"]+)\"$", "\\1", href)))
    if (!length(href)) return(NULL)
    data.frame(doi = doi, file = href)
  })
  files <- do.call(rbind, rows)
  files$kind <- tolower(sub("^.*[.]", "", files$file))
  files$download <- files$kind %in% KINDS
  write.csv(files, list_file, row.names = FALSE)
}
files <- read.csv(list_file, colClasses = c("character", "character", "character", "logical"))
message(nrow(files), " supplementary files in ", length(unique(files$doi)), " papers; ",
        sum(files$download), " can hold data or code")
files <- files[files$download, ]
files$path <- file.path(SUPP_DIR, gsub("[/.-]", "_", files$doi), files$file)
files$url <- paste0(HOST, "/action/downloadSupplement?doi=",
                    vapply(files$doi, utils::URLencode, "", reserved = TRUE), "&file=",
                    vapply(files$file, utils::URLencode, "", reserved = TRUE))

# --- Browser ----------------------------------------------------------------

tab_list <- function() {
  tryCatch(jsonlite::fromJSON(sprintf("http://127.0.0.1:%d/json/list", PORT)),
           error = function(e) NULL)
}

# Without this setting the browser asks for a confirmation of every download
# and no file arrives.
prefs <- file.path(PROFILE, "Default", "Preferences")
if (file.exists(prefs)) {
  auto <- jsonlite::fromJSON(prefs, simplifyVector = FALSE)$vivaldi$downloads$start_automatically
  if (!isTRUE(auto)) {
    stop("Switch on 'start downloads automatically' in the browser's settings (profile ", PROFILE, ")")
  }
}

start_browser <- function(url = paste0(HOST, "/doi/", files$doi[1])) {
  if (!is.null(tab_list())) return(invisible(FALSE))
  message("Starting a separate Vivaldi window")
  dir.create(PROFILE, showWarnings = FALSE, recursive = TRUE)
  system2(BROWSER, c(shQuote(paste0("--user-data-dir=", PROFILE)),
                     paste0("--remote-debugging-port=", PORT),
                     "--no-first-run", "--no-default-browser-check", url),
          wait = FALSE)
  for (i in 1:30) {
    Sys.sleep(1)
    if (!is.null(tab_list())) break
  }
  Sys.sleep(20)
  invisible(TRUE)
}
start_browser()

# The browser opens the address in a new tab. Returns the file it saved (moved
# into `box`), or a description of what happened instead.
saved <- function() {
  f <- list.files(SAVED_IN, full.names = TRUE)
  # only Wiley's wrapper or the file itself: other downloads are not ours
  f[grepl("Supplement", basename(f), fixed = TRUE)]
}
fetch_in_browser <- function(url, box) {
  before <- saved()
  tab <- tryCatch(httr::content(httr::PUT(sprintf("http://127.0.0.1:%d/json/new?%s", PORT, url), httr::timeout(30))),
                  error = function(e) NULL)
  if (is.null(tab) || is.null(tab$id)) return(list(file = NA, state = "no answer from the browser"))
  t0 <- Sys.time()
  started <- FALSE
  repeat {
    Sys.sleep(1)
    new <- setdiff(saved(), before)
    partial <- grepl("[.](crdownload|tmp|part)$", new)
    if (length(new)) started <- TRUE
    if (length(new) && !any(partial)) break
    waited <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if ((!started && waited > START) || waited > ARRIVE) { new <- character(0); break }
  }
  if (!length(new)) {
    left <- tab_list()
    title <- if (!is.null(left)) left$title[left$id == tab$id] else character(0)
    try(httr::GET(sprintf("http://127.0.0.1:%d/json/close/%s", PORT, tab$id), httr::timeout(10)), silent = TRUE)
    return(list(file = NA, state = paste0("not arrived; the tab shows: ", if (length(title)) title else "(closed)")))
  }
  Sys.sleep(1)  # let the browser release the file
  dir.create(box, showWarnings = FALSE, recursive = TRUE)
  moved <- file.path(box, basename(new[1]))
  if (!file.rename(new[1], moved)) {
    file.copy(new[1], moved)
    unlink(new[1])
  }
  list(file = moved, state = "arrived")
}

# --- Helpers ----------------------------------------------------------------

write_log <- function(row) {
  write.table(row, log_file, sep = ",", row.names = FALSE,
              col.names = !file.exists(log_file), append = file.exists(log_file))
}

free_gb <- function(path) {
  out <- suppressWarnings(system2("powershell", c("-NoProfile", "-Command", shQuote(sprintf(
    "(Get-PSDrive %s).Free / 1GB", substr(path, 1, 1)))), stdout = TRUE))
  suppressWarnings(as.numeric(sub(",", ".", out[1])))
}

# --- Main loop with resume support ------------------------------------------

todo <- which(!file.exists(files$path))
message(nrow(files) - length(todo), " of ", nrow(files), " already downloaded")
todo <- head(todo, N_MAX)
missed <- 0

for (k in seq_along(todo)) {
  i <- todo[k]
  box <- file.path(INBOX, paste0(gsub("[/.-]", "_", files$doi[i]), "__", i))
  res <- fetch_in_browser(files$url[i], box)
  if (identical(res$state, "no answer from the browser")) {
    message("No answer from the browser; starting it again")
    start_browser()
    res <- fetch_in_browser(files$url[i], box)
  }

  result <- res$state
  received <- NA_character_
  if (!is.na(res$file)) {
    received <- basename(res$file)
    dir.create(dirname(files$path[i]), showWarnings = FALSE, recursive = TRUE)
    inside <- if (grepl("[.]zip$", res$file, ignore.case = TRUE)) {
      tryCatch(utils::unzip(res$file, list = TRUE)$Name, error = function(e) character(0))
    } else character(0)
    # Wiley's wrapper holds the file, sometimes with other capitals in its name
    hit <- inside[tolower(basename(inside)) == tolower(files$file[i])]
    if (length(hit) == 1 && grepl("Supplement", received, fixed = TRUE)) {
      utils::unzip(res$file, files = hit, exdir = box, junkpaths = TRUE)
      tmp <- paste0(files$path[i], ".part")
      file.copy(file.path(box, basename(hit)), tmp, overwrite = TRUE)
      file.rename(tmp, files$path[i])
      unlink(file.path(box, basename(hit)))
      unlink(res$file)   # the wrapper, now that the file is out of it
      unlink(box, recursive = TRUE)
      result <- "ok"
    } else {
      result <- paste0("arrived, but not the file asked for: ", paste(inside, collapse = "; "))
    }
  }

  ok <- identical(result, "ok")
  write_log(data.frame(doi = files$doi[i], file = files$file[i], result = result,
                       bytes = if (ok) file.size(files$path[i]) else NA,
                       received = received, time = format(Sys.time())))
  message(sprintf("[%d/%d] %s: %s", k, length(todo), files$file[i], result))

  # Stop when Wiley shows a check or a refusal, or when several files in a row
  # do not arrive: a block would hit every TU/e user. A single file that Wiley
  # does not have is logged, and the run goes on.
  missed <- if (ok) 0 else missed + 1
  if (grepl("Just a moment|Access Denied|Attention Required|Too Many|Forbidden|no answer", result) || missed >= 3) {
    stop("Stopped at ", files$file[i], ": ", result, ". Look at the browser window, then run again.")
  }
  free <- c(free_gb(SUPP_DIR), free_gb(SAVED_IN))
  if (any(!is.na(free) & free < MIN_FREE)) stop("Less than ", MIN_FREE, " GB free on a disk")

  if (k < length(todo)) Sys.sleep(WAIT)
}

have <- file.exists(files$path)
message(sum(have), " of ", nrow(files), " files present in ", SUPP_DIR)
