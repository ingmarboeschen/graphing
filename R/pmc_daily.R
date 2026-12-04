#' Download PMC articles added or updated on a given day
#'
#' Saves every article that PubMed Central added or updated on a given day,
#' or within a date range, as its own JATS XML file. Data are read from PMC's
#' OAI-PMH endpoint, which serves one record per article and pages the feed
#' with a resumption token. Each `article` element is written to
#' `folder/YYYY-MM-DD/PMCID.xml`, one directory per collection day.
#'
#' A finished day receives a `.complete` marker. Later calls skip days whose
#' marker exists without contacting PMC; use `overwrite = TRUE` to force a
#' fresh download. If a run stops before the resumption token is exhausted no
#' marker is written, so the day can be completed by calling again.
#'
#' The OAI datestamp is PMC's ingest or update date, not the journal's
#' publication date. A day's feed therefore contains newly released articles
#' as well as revisions of older ones.
#'
#' @param fromDate A `Date` object or a `"YYYY-MM-DD"` string. Defaults to
#'   yesterday in UTC.
#' @param toDate A `Date` object or a `"YYYY-MM-DD"` string. Defaults to
#'   `fromDate`.
#' @param folder Root output directory. Defaults to `"pmc_daily"`. Articles are
#'   written to `folder/YYYY-MM-DD/PMCID.xml`.
#' @param ... Named options:
#'   * `open_only` - restrict to the `pmc-open` set (default `FALSE`).
#'   * `overwrite` - re-download files that already exist (default `FALSE`).
#'   * `max_pages` - stop after this many pages, `0` means all (default `0`).
#'   * `delay` - seconds between page requests (default `1`).
#'   * `tries` - attempts per request before giving up (default `4`).
#'   * `quiet` - suppress progress messages (default `FALSE`).
#'
#' @return Invisibly, a data frame with one row per day and the columns
#'   `date`, `new`, `skipped`, `bad`, `complete`, and `already_complete`.
#'   The `"total"` attribute holds a named integer vector with the overall
#'   `new`, `skipped`, and `bad` counts; the `"folder"` attribute holds the
#'   output directory.
#'
#' @examples
#' \dontrun{
#' # One day
#' pmc_daily("2026-11-26", "2026-11-26", "pmc/xml")
#'
#' # A date range
#' pmc_daily("2026-11-20", "2026-11-26", "pmc/xml")
#'
#' # Only the pmc-open set
#' pmc_daily("2026-11-26", folder = "pmc/xml", open_only = TRUE)
#'
#' # Rewrite existing files
#' pmc_daily("2026-11-26", folder = "pmc/xml", overwrite = TRUE)
#'
#' # Preview a few pages
#' pmc_daily("2026-11-26", folder = "pmc/xml", max_pages = 2)
#'
#' # Yesterday (UTC)
#' pmc_daily()
#' }
#'
#' @export
#' @md
pmc_daily <- function(fromDate = NULL, toDate = NULL, folder = "pmc_daily", ...) {
  ## -------------------------------------------------------------- packages
  if (!requireNamespace("xml2", quietly = TRUE) ||
      !requireNamespace("httr2", quietly = TRUE)) {
    stop("Please install the required packages: install.packages(c(\"xml2\", \"httr2\"))",
         call. = FALSE)
  }

  ## --------------------------------------------------------------- options
  dots <- list(...)
  allowed <- c("open_only", "overwrite", "max_pages", "delay", "tries", "quiet")

  if (length(dots)) {
    nms <- names(dots)
    if (is.null(nms) || any(!nzchar(nms))) {
      stop("all options in ... must be named", call. = FALSE)
    }
    unknown <- setdiff(nms, allowed)
    if (length(unknown)) {
      stop("unknown option(s): ", paste(unknown, collapse = ", "),
           " (allowed: ", paste(allowed, collapse = ", "), ")", call. = FALSE)
    }
  }
  opt <- function(name, default) {
    if (name %in% names(dots)) dots[[name]] else default
  }
  check_flag <- function(x, name) {
    if (!is.logical(x) || length(x) != 1L || is.na(x)) {
      stop(name, " must be TRUE or FALSE", call. = FALSE)
    }
    x
  }

  open_only <- check_flag(opt("open_only", FALSE), "open_only")
  overwrite <- check_flag(opt("overwrite", FALSE), "overwrite")
  quiet     <- check_flag(opt("quiet", FALSE), "quiet")

  max_pages <- opt("max_pages", 0L)
  if (!is.numeric(max_pages) || length(max_pages) != 1L ||
      is.na(max_pages) || max_pages < 0) {
    stop("max_pages must be a single non-negative number", call. = FALSE)
  }
  max_pages <- as.integer(max_pages)

  delay <- opt("delay", 1)
  if (!is.numeric(delay) || length(delay) != 1L || is.na(delay) || delay < 0) {
    stop("delay must be a single non-negative number", call. = FALSE)
  }

  tries <- opt("tries", 4L)
  if (!is.numeric(tries) || length(tries) != 1L || is.na(tries) || tries < 1) {
    stop("tries must be a single positive number", call. = FALSE)
  }
  tries <- as.integer(tries)

  ## ----------------------------------------------------------------- dates
  norm_date <- function(x, name) {
    if (is.null(x)) return(NULL)
    if (inherits(x, "POSIXt")) {
      d <- as.Date(x, tz = "UTC")
    } else if (inherits(x, "Date")) {
      d <- x
    } else if (is.character(x) && length(x) == 1L &&
               grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) {
      d <- as.Date(x, format = "%Y-%m-%d")
    } else {
      stop(name, " must be a Date or a YYYY-MM-DD string", call. = FALSE)
    }
    if (length(d) != 1L || is.na(d)) {
      stop(name, " is not a valid date", call. = FALSE)
    }
    d
  }

  from <- norm_date(fromDate, "fromDate")
  if (is.null(from)) {
    from <- as.Date(format(Sys.time(), tz = "UTC")) - 1L
  }
  until <- norm_date(toDate, "toDate")
  if (is.null(until)) until <- from

  if (from > until) {
    stop("fromDate must not be after toDate", call. = FALSE)
  }

  ## --------------------------------------------------------------- folder
  if (!is.character(folder) || length(folder) != 1L ||
      is.na(folder) || !nzchar(folder)) {
    stop("folder must be a single non-empty path", call. = FALSE)
  }
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(folder)) {
    stop("could not create output folder: ", folder, call. = FALSE)
  }

  ## -------------------------------------------------------------- helpers
  oai_base <- "https://pmc.ncbi.nlm.nih.gov/api/oai/v1/mh/"

  say <- function(...) {
    if (!quiet) message(...)
  }

  # Fetch one page and parse it. Retries transient failures with a growing pause.
  get_page <- function(url) {
    status <- NULL
    for (k in seq_len(tries)) {
      resp <- tryCatch(
        httr2::request(url) |>
          httr2::req_user_agent("pmc_daily (OAI-PMH client)") |>
          httr2::req_timeout(120) |>
          httr2::req_perform(),
        error = function(e) e
      )
      if (!inherits(resp, "error") &&
          identical(httr2::resp_status(resp), 200L)) {
        return(xml2::read_xml(httr2::resp_body_raw(resp)))
      }
      status <- if (inherits(resp, "error")) {
        conditionMessage(resp)
      } else {
        sprintf("HTTP %d", httr2::resp_status(resp))
      }
      if (k < tries) Sys.sleep(5 * k)
    }
    stop("request failed after ", tries, " attempts (", status, "): ", url,
         call. = FALSE)
  }

  # Return list(code, msg) for an OAI <error>, or NULL when the page is fine.
  oai_error <- function(doc) {
    e <- xml2::xml_find_first(
      doc, "/*[local-name()='OAI-PMH']/*[local-name()='error']")
    if (inherits(e, "xml_missing")) return(NULL)
    list(code = xml2::xml_attr(e, "code"),
         msg  = trimws(xml2::xml_text(e)))
  }

  # Write every <article> on the page to its own file. Returns a count vector.
  save_records <- function(doc, outdir) {
    recs <- xml2::xml_find_all(doc, "//*[local-name()='record']")
    n_new <- n_skip <- n_bad <- 0L

    for (r in recs) {
      art <- xml2::xml_find_first(
        r, ".//*[local-name()='metadata']/*[local-name()='article']")
      if (inherits(art, "xml_missing")) {
        n_bad <- n_bad + 1L
        next
      }

      # Prefer the article-id; fall back to the OAI identifier (…:12345).
      pmcid <- xml2::xml_text(xml2::xml_find_first(
        art, ".//*[local-name()='article-id'][@pub-id-type='pmcid']"))
      if (is.na(pmcid) || !nzchar(pmcid)) {
        pmcid <- sub("^.*:", "", xml2::xml_text(xml2::xml_find_first(
          r, ".//*[local-name()='identifier']")))
      }
      pmcid <- paste0("PMC", sub("^PMC", "", pmcid))
      path  <- file.path(outdir, paste0(pmcid, ".xml"))

      if (file.exists(path) && !overwrite) {
        n_skip <- n_skip + 1L
        next
      }

      ok <- tryCatch(
        { xml2::write_xml(art, path, encoding = "UTF-8"); TRUE },
        error = function(e) {
          warning(sprintf("%s: %s", pmcid, conditionMessage(e)),
                  call. = FALSE)
          FALSE
        }
      )
      if (ok) n_new <- n_new + 1L else n_bad <- n_bad + 1L
    }

    c(new = n_new, skipped = n_skip, bad = n_bad)
  }

  # Fetch one collection day into folder/<date>/ and mark it complete once the
  # whole feed has been consumed.
  fetch_day <- function(date) {
    day_dir <- file.path(folder, format(date))
    marker  <- file.path(day_dir, ".complete")

    if (file.exists(marker) && !overwrite) {
      say(format(date), ": already downloaded, skipping")
      return(list(counts = c(new = 0L, skipped = 0L, bad = 0L),
                  complete = TRUE, already_complete = TRUE))
    }

    dir.create(day_dir, recursive = TRUE, showWarnings = FALSE)

    date_str <- format(date)
    url <- paste0(
      oai_base, "?verb=ListRecords&metadataPrefix=pmc",
      "&from=", date_str, "&until=", date_str,
      if (open_only) "&set=pmc-open" else ""
    )

    say(sprintf("Fetching PMC records for %s", date_str))
    say(sprintf("Saving to %s/", normalizePath(day_dir, mustWork = FALSE)))

    page <- 0L
    total <- c(new = 0L, skipped = 0L, bad = 0L)
    complete <- FALSE

    repeat {
      page <- page + 1L
      doc  <- get_page(url)

      err <- oai_error(doc)
      if (!is.null(err)) {
        if (identical(err$code, "noRecordsMatch")) {
          say(sprintf("%s: no records in this range.", date_str))
          complete <- TRUE
          break
        }
        stop("OAI-PMH error [", err$code, "]: ", err$msg, call. = FALSE)
      }

      counts <- save_records(doc, day_dir)
      total  <- total + counts

      say(sprintf("%s: page %d | %d written | %d already present | %d unparsable",
                  date_str, page, total[["new"]], total[["skipped"]],
                  total[["bad"]]))

      token <- xml2::xml_text(xml2::xml_find_first(
        doc, "//*[local-name()='resumptionToken']"))
      token <- trimws(if (is.na(token)) "" else token)
      if (!nzchar(token)) {
        complete <- TRUE
        break
      }
      if (max_pages > 0L && page >= max_pages) {
        say("Stopped after max_pages; more records remain.")
        break
      }

      Sys.sleep(delay)
      url <- paste0(oai_base, "?verb=ListRecords&resumptionToken=",
                    utils::URLencode(token, reserved = TRUE))
    }

    if (complete) {
      writeLines(
        c(sprintf("date: %s", date_str),
          sprintf("finished: %s",
                  format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")),
          sprintf("articles: %d", total[["new"]] + total[["skipped"]])),
        marker
      )
      say(sprintf("%s: complete (%d article(s) on disk)", date_str,
                  total[["new"]] + total[["skipped"]]))
    } else {
      say(sprintf("%s: incomplete, not marked; rerun to finish", date_str))
    }

    list(counts = total, complete = complete, already_complete = FALSE)
  }

  ## ------------------------------------------------------------------ main
  dates <- seq(from, until, by = "day")
  rows  <- vector("list", length(dates))

  for (i in seq_along(dates)) {
    res <- fetch_day(dates[[i]])
    rows[[i]] <- data.frame(
      date             = dates[[i]],
      new              = unname(res$counts[["new"]]),
      skipped          = unname(res$counts[["skipped"]]),
      bad              = unname(res$counts[["bad"]]),
      complete         = res$complete,
      already_complete = res$already_complete,
      stringsAsFactors = FALSE
    )
  }

  result <- do.call(rbind, rows)
  rownames(result) <- NULL

  total <- c(new     = sum(result$new),
             skipped = sum(result$skipped),
             bad     = sum(result$bad))
  attr(result, "total")  <- total
  attr(result, "folder") <- folder

  say(sprintf("Done: %d XML file(s) written, %d skipped, %d unparsable%s",
              total[["new"]], total[["skipped"]], total[["bad"]],
              if (max_pages > 0L) " (partial run)" else ""))
  n_days <- sum(result$already_complete)
  if (n_days > 0L) {
    say(sprintf("%d day(s) already downloaded and skipped.", n_days))
  }

  invisible(result)
}
