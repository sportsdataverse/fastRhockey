# Internal ESPN hockey host-helper layer. All helpers are league-generic;
# public espn_nhl_*() wrappers fix league = "nhl".

#' @noRd
.espn_hockey_hosts <- function() {
  list(
    site_v2     = "https://site.api.espn.com/apis/site/v2/sports/hockey",
    site_v2_alt = "https://site.api.espn.com/apis/v2/sports/hockey",
    core_v2     = "https://sports.core.api.espn.com/v2/sports/hockey/leagues",
    web_v3      = "https://site.web.api.espn.com/apis/common/v3/sports/hockey"
  )
}

#' Build an ESPN hockey endpoint URL.
#' @noRd
.espn_hockey_url <- function(host, path = "", league = "nhl") {
  base <- .espn_hockey_hosts()[[host]]
  if (is.null(base)) stop(sprintf("Unknown ESPN host '%s'", host), call. = FALSE)
  url <- paste0(base, "/", league)
  if (nzchar(path)) url <- paste0(url, "/", path)
  url
}

#' The exported name behind a league-generic helper, for messages:
#' `.espn_fn("mens-college-hockey", "game")` is `"espn_mch_game"`.
#' @noRd
.espn_fn <- function(league, suffix) {
  prefix <- c(nhl = "nhl", "mens-college-hockey" = "mch", "womens-college-hockey" = "wch")
  p <- unname(prefix[league[1]])
  paste0("espn_", if (is.na(p)) league[1] else p, "_", suffix)
}

#' The name of the function that called the calling helper (past any other
#' `.espn_hockey_*()` helper), for a helper shared by exports with different
#' names (`.espn_hockey_items()`); `fallback` when that caller has no plain
#' name (a `do.call()` of a function object). Call it directly in the helper's
#' body, not inside a promise.
#' @noRd
.espn_caller <- function(fallback) {
  k <- 2L
  while (sys.nframe() > k) {
    f <- sys.call(-k)[[1L]]
    if (is.call(f) && as.character(f[[1L]])[1] %in% c("::", ":::")) f <- f[[3L]]
    if (!is.name(f)) return(fallback)
    nm <- as.character(f)
    if (!startsWith(nm, ".espn_hockey_")) return(nm)
    k <- k + 1L
  }
  fallback
}

#' Abort unless `id` is a single, non-missing, non-empty id.
#'
#' `x$id[1]` of an empty listing is `NULL`; pasted into a path it requests the
#' parent collection and fails later on a 1-row frame built from a 0-length id.
#' Call it inside the wrapper's `tryCatch()` so the message is reported the
#' usual way, before any request.
#' @noRd
.espn_check_id <- function(id, arg = rlang::caller_arg(id)) {
  if (length(id) != 1L || is.na(id) || !nzchar(as.character(id))) {
    cli::cli_abort("{.arg {arg}} must be a single, non-missing ESPN id.", call = NULL)
  }
  invisible(id)
}

#' Fetch + parse an ESPN hockey endpoint (returns parsed JSON list).
#' @noRd
.espn_hockey_request <- function(host, path = "", query = list(), league = "nhl",
                                 simplifyVector = TRUE, ...) {
  url  <- .espn_hockey_url(host, path, league)
  resp <- .retry_request(url, params = query, ...)
  check_status(resp)
  .resp_json(resp, simplifyVector = simplifyVector)
}

# ESPN's current season year per league slug, filled by
# .espn_hockey_current_season(): list(year = , date = <day it was read>).
# An entry is used only on the day it was read, so a session that crosses
# ESPN's season rollover reads the new year the next day.
.espn_season_cache <- new.env(parent = emptyenv())

#' ESPN's current season year for a hockey league, from core-v2
#' `leagues/{league}/season` (its `year`, the season end year).
#'
#' ESPN rolls over before `most_recent_nhl_season()` does: its 2027 season
#' starts 2026-09-15 for the NHL and 2026-09-01 for both college leagues,
#' while `most_recent_nhl_season()` turns in October. A year read from ESPN
#' is cached per league (`.espn_season_cache`) for the rest of that calendar
#' day, so only the first call of the day makes the request. When the request fails or has no `year`,
#' says so and falls back to `most_recent_nhl_season()` (not cached, so the
#' next call tries again). Of `...`, only the arguments `.retry_request()`
#' takes (`headers`, `timeout`, `proxy`, `max_tries`) are passed on.
#' @noRd
.espn_hockey_current_season <- function(league = "nhl", ...) {
  cached <- .espn_season_cache[[league]]
  if (!is.null(cached) && identical(cached$date, Sys.Date())) return(cached$year)

  dots <- list(...)
  dots <- dots[intersect(names(dots), c("headers", "timeout", "proxy", "max_tries"))]
  cause <- NULL
  year <- tryCatch(
    do.call(.espn_hockey_request,
            c(list("core_v2", path = "season", league = league,
                   simplifyVector = FALSE), dots))[["year"]],
    error = function(e) {
      cause <<- conditionMessage(e)
      NULL
    }
  )
  year <- suppressWarnings(as.integer(year %||% NA_integer_))
  if (length(year) != 1L || is.na(year)) {
    fallback <- as.integer(most_recent_nhl_season())
    cli::cli_alert_info(paste0(
      "Could not read ESPN's current {league} season",
      if (is.null(cause)) " (no {.field year} in the reply)" else ": {cause}",
      "; using most_recent_nhl_season() = {fallback}."
    ))
    return(fallback)
  }
  assign(league, list(year = year, date = Sys.Date()), envir = .espn_season_cache)
  year
}

#' Follow a core-v2 $ref URL and return the parsed JSON it points to.
#' @noRd
.espn_follow_ref <- function(ref, simplifyVector = TRUE, ...) {
  if (is.null(ref) || !nzchar(ref)) return(NULL)
  resp <- .retry_request(ref, ...)
  check_status(resp)
  .resp_json(resp, simplifyVector = simplifyVector)
}

#' Parse the trailing path-segment id from a core-v2 \code{\$ref} URL.
#'
#' Strips the query string, splits on \code{/}, and returns the last segment.
#' Works for any core-v2 collection ref, e.g.
#' \code{".../seasons/2026"} -> \code{"2026"},
#' \code{".../groups/7?lang=en"} -> \code{"7"}.
#'
#' @param ref A \code{\$ref} URL string.
#' @return Character scalar (the trailing id segment), or \code{NA_character_}
#'   if \code{ref} is \code{NULL}/empty.
#' @noRd
.espn_ref_id <- function(ref) {
  if (is.null(ref) || is.na(ref) || !nzchar(ref)) return(NA_character_)
  no_qs <- sub("[?].*$", "", ref)
  parts  <- strsplit(no_qs, "/")[[1]]
  tail(parts[nzchar(parts)], 1)
}

#' An athlete's id from the links to the player's ESPN pages
#' (`.../nhl/player/_/id/3942905`), for payloads that leave out `id`.
#' @noRd
.espn_card_id <- function(athlete) {
  for (link in athlete[["links"]]) {
    id <- regmatches(link[["href"]] %||% "", regexec("/id/([0-9]+)", link[["href"]] %||% ""))[[1]]
    if (length(id) == 2L) return(id[2])
  }
  NA_character_
}

#' Convert a core-v2 collection response's \code{items} field to a tibble.
#'
#' Core-v2 collections (\code{seasons}, \code{types}, \code{groups}, etc.)
#' return \code{{ count, pageIndex, pageSize, pageCount, items: [{$ref}] }}.
#' This helper turns the \code{items} data.frame (one column: \code{$ref}) into
#' a tibble with a clean \code{ref} column plus a derived \code{<id_col>}
#' column containing the trailing path-segment id.
#'
#' @param items A data.frame with a \code{$ref} column (as returned by
#'   \code{jsonlite::fromJSON(..., simplifyVector=TRUE)}).
#' @param id_col Name to give the derived id column (default \code{"id"}).
#' @return A \link[dplyr]{tibble} with columns \code{ref} and \code{<id_col>},
#'   or an empty \code{data.frame()} if \code{items} is \code{NULL}/empty.
#' @noRd
.espn_core_collection <- function(items, id_col = "id") {
  if (is.null(items) || (is.data.frame(items) && nrow(items) == 0) ||
      (is.list(items) && length(items) == 0)) {
    return(data.frame())
  }
  refs <- if (is.data.frame(items) && "$ref" %in% colnames(items)) {
    as.character(items[["$ref"]])
  } else if (is.list(items)) {
    vapply(items, function(x) x[["$ref"]] %||% NA_character_, character(1))
  } else {
    return(data.frame())
  }
  ids <- vapply(refs, .espn_ref_id, character(1), USE.NAMES = FALSE)
  out <- data.frame(ref = refs, stringsAsFactors = FALSE)
  out[[id_col]] <- ids
  out
}

# The records behind a list of links ---------------------------------------
#
# ESPN's core-v2 lists hold `$ref` links and nothing else: names and other
# details are in the record behind each link. The list wrappers return the link
# and the id parsed from it, and read the records with `follow_links = TRUE`.

#' Perform requests ten at a time and return the responses in order. A request
#' that gets no answer comes back as its error. One that fails in passing (no
#' connection, 429 or a 5xx) is tried again, three times in all: httr2's
#' parallel requests do not follow `req_retry(max_tries = )`.
#' @noRd
.espn_perform_parallel <- function(reqs, max_tries = 3L) {
  answers <- vector("list", length(reqs))
  todo <- seq_along(reqs)
  for (try in seq_len(max_tries)) {
    answers[todo] <- httr2::req_perform_parallel(
      reqs[todo], on_error = "continue", max_active = 10, progress = FALSE
    )
    passing <- vapply(answers[todo], function(answer) {
      inherits(answer, "error") || httr2::resp_status(answer) == 429L ||
        httr2::resp_status(answer) >= 500L
    }, logical(1))
    todo <- todo[passing]
    if (length(todo) == 0L || try == max_tries) break
    .espn_wait(try, answers[todo])
  }
  answers
}

#' Wait before another try: about 2, then 4 seconds, or as long as ESPN asks
#' (a minute at most).
#' @noRd
.espn_wait <- function(try, answers) {
  asked <- vapply(answers, function(answer) {
    if (inherits(answer, "error")) NA_real_ else as.numeric(httr2::resp_retry_after(answer))
  }, numeric(1))
  Sys.sleep(min(60, max(stats::runif(1, 0.5, 1.5) * 2^try, asked, na.rm = TRUE)))
}

#' Fetch each distinct link once, ten at a time, and return the parsed records,
#' named by link. A link that fails is `NULL`, and the failures are reported
#' once, with their causes. Of `...`, the arguments `.build_request()` takes
#' (`headers`, `timeout`, `proxy`) are passed on.
#' @noRd
.espn_fetch_refs <- function(refs, ...) {
  refs <- unique(refs[!is.na(refs)])
  if (length(refs) == 0L) return(list())
  dots <- list(...)
  dots <- dots[intersect(names(dots), c("headers", "timeout", "proxy"))]
  reqs <- lapply(sub("^http://", "https://", refs), function(ref) {
    httr2::req_error(do.call(.build_request, c(list(ref), dots)), is_error = function(resp) FALSE)
  })
  causes <- character(0)
  found <- lapply(.espn_perform_parallel(reqs), function(answer) {
    tryCatch(
      {
        if (inherits(answer, "error")) stop(answer)
        check_status(answer)
        .resp_json(answer, simplifyVector = FALSE)
      },
      error = function(e) {
        causes <<- c(causes, conditionMessage(e))
        NULL
      }
    )
  })
  if (length(causes) > 0L) {
    shown <- paste(utils::head(unique(causes), 3L), collapse = "; ")
    cli::cli_alert_warning(
      "{Sys.time()}: {length(causes)} of {length(refs)} linked records failed, so their details are NA: {shown}"
    )
  }
  stats::setNames(found, refs)
}

#' One record as a flat list: a nested object's fields get its name in front,
#' a nested link becomes `<name>_ref`. Arrays and nested lists (`items` with
#' their page counts) are left out.
#' @noRd
.espn_flat_record <- function(record, prefix = NULL) {
  out <- list()
  for (nm in names(record)) {
    value <- record[[nm]]
    if (is.null(value)) next
    name <- paste(c(prefix, if (nm == "$ref") "ref" else nm), collapse = "_")
    if (!is.list(value)) {
      out[[name]] <- value
    } else if (!is.null(names(value)) && !"items" %in% names(value)) {
      out <- c(out, .espn_flat_record(value, name))
    }
  }
  out
}

#' Read the record behind each row's `ref` and add its fields as columns.
#'
#' The list's own columns come first and are unchanged. The record's `id` and
#' its own link repeat them and are left out. A field that shares the name of
#' one of the list's columns gets the kind of record in front: `active` of
#' `espn_nhl_athletes_index()` is the argument, `athlete_active` the player's.
#' @noRd
.espn_follow_links <- function(tbl, follow_links, fn, ...) {
  if (!isTRUE(follow_links) || !is.data.frame(tbl) || nrow(tbl) == 0L ||
      !"ref" %in% colnames(tbl)) {
    return(tbl)
  }
  tryCatch(
    expr = .fastRhockey_with_warnings(fn, {
      found <- .espn_fetch_refs(tbl[["ref"]], ...)
      records <- lapply(found, function(record) {
        record <- .espn_flat_record(record[setdiff(names(record), c("$ref", "id"))])
        names(record) <- janitor::make_clean_names(names(record))
        record
      })
      rows <- match(tbl[["ref"]], names(records))
      fields <- unique(unlist(lapply(records, names), use.names = FALSE))
      kind <- sub("_id$", "", setdiff(colnames(tbl), "ref")[1])
      for (field in fields) {
        values <- lapply(records[rows], function(record) record[[field]] %||% NA)
        name <- if (field %in% colnames(tbl)) paste0(kind, "_", field) else field
        values <- unlist(values, use.names = FALSE)
        # sent as 75.0, but a half inch or pound must not change the type
        if (field %in% c("height", "weight")) values <- as.numeric(values)
        tbl[[name]] <- values
      }
      tbl
    }),
    error = function(e) {
      .report_api_error(e, hint = "The records behind the links could not be read!")
      tbl
    }
  )
}

#' Read the player and the team behind each leader's links, and add their ids
#' and names. A list without teams (`espn_nhl_leaders_core()`) gets the player's
#' columns only.
#' @noRd
.espn_follow_leaders <- function(tbl, follow_links, fn, ...) {
  if (!isTRUE(follow_links) || !is.data.frame(tbl) || nrow(tbl) == 0L ||
      !"athlete_ref" %in% colnames(tbl)) {
    return(tbl)
  }
  tryCatch(
    expr = .fastRhockey_with_warnings(fn, {
      links <- unlist(tbl[intersect(c("athlete_ref", "team_ref"), colnames(tbl))], use.names = FALSE)
      found <- .espn_fetch_refs(links, ...)
      field <- function(refs, name) {
        vapply(found[match(refs, names(found))], function(record) {
          as.character(record[[name]] %||% NA_character_)
        }, character(1), USE.NAMES = FALSE)
      }
      tbl[["athlete_id"]] <- vapply(tbl[["athlete_ref"]], .espn_ref_id, character(1), USE.NAMES = FALSE)
      tbl[["athlete_name"]] <- field(tbl[["athlete_ref"]], "displayName")
      if ("team_ref" %in% colnames(tbl)) {
        tbl[["team_id"]] <- vapply(tbl[["team_ref"]], .espn_ref_id, character(1), USE.NAMES = FALSE)
        tbl[["team_name"]] <- field(tbl[["team_ref"]], "displayName")
        tbl[["team_abbreviation"]] <- field(tbl[["team_ref"]], "abbreviation")
      }
      tbl
    }),
    error = function(e) {
      .report_api_error(e, hint = "The players behind the links could not be read!")
      tbl
    }
  )
}
