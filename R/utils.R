.datatable.aware <- TRUE

# Evaluate a wrapper's body, re-raising each warning as a classed
# `fastRhockey_warning` that names the wrapper, and carry on. A
# `tryCatch(warning =)` handler would instead stop the body at the first
# warning and return the empty or half-built frame, reported or not.
# `expr` is a promise, so its assignments and `return()` act in the caller.
.fastRhockey_with_warnings <- function(fn, expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (inherits(w, "fastRhockey_warning")) return() # already named by an inner wrapper
      msg <- conditionMessage(w)
      # keep the original classes (simpleWarning too), so
      # suppressWarnings(classes = <original>) still matches
      orig <- setdiff(class(w), c("warning", "condition"))
      cli::cli_warn(c("!" = "{fn}(): {msg}"), class = c("fastRhockey_warning", orig), call = NULL)
      invokeRestart("muffleWarning")
    }
  )
}

# Get data from another wrapper (`nhl_conferences()` reads `nhl_standings()`),
# or raise the cause that wrapper reported. The inner wrapper reports a failed
# request and returns NULL or an empty frame, so the outer one would otherwise
# only see "no data". Messages from `expr` are held: an empty result raises an
# error carrying them, for the outer wrapper's own handler to report; any
# other result is returned and the held messages are shown as they were.
# `allow_empty = TRUE` passes an empty result through when the inner wrapper
# reported nothing (a game with no shifts keeps its typed empty frame).
.fastRhockey_lookup <- function(expr, what, allow_empty = FALSE) {
  held <- list()
  out <- withCallingHandlers(expr, message = function(m) {
    held[[length(held) + 1L]] <<- m
    invokeRestart("muffleMessage")
  })
  if (NROW(out) == 0L && (!allow_empty || length(held) > 0L)) {
    reported <- trimws(vapply(held, conditionMessage, character(1)))
    stop(paste(c(paste0("No ", what, " came back."), reported), collapse = " "), call. = FALSE)
  }
  for (m in held) {
    # rlang::inform() / cli_inform() text has no trailing newline
    if (!endsWith(conditionMessage(m), "\n")) m$message <- paste0(conditionMessage(m), "\n")
    message(m)
  }
  out
}

#' **Progressively**
#'
#' This function helps add progress-reporting to any function - given function `f()` and progressr `p()`, it will return a new function that calls `f()` and then (on-exiting) will call `p()` after every iteration.
#'
#' This is inspired by purrr's `safely`, `quietly`, and `possibly` function decorators.
#'
#' @param f a function to add progressr functionality to.
#' @param p a progressr function as created by `progressr::progressor()`
#'
#' @return a function that does the same as `f` but it calls `p()` after iteration.
#' @keywords Internal
#'
progressively <- function(f, p = NULL) {
  if (!is.null(p) && !inherits(p, "progressor")) {
    stop("`p` must be a progressor function!")
  }
  if (is.null(p)) {
    p <- function(...) NULL
  }
  force(f)

  function(...) {
    on.exit(p("loading..."))
    f(...)
  }
}


#' @title
#' **Load .csv / .csv.gz file from a remote connection**
#' @description
#' This is a thin wrapper on data.table::fread
#' @param ... passed to data.table::fread
#' @keywords Internal
#' @importFrom data.table fread
#' @return a dataframe as created by [`data.table::fread()`]
csv_from_url <- function(...) {
  data.table::fread(...)
}

# Read a sportsdataverse release / data-repo csv through `.read_release_asset()`
# (150 s timeout floor, two retries, a warning naming the url), raising the last
# error when every try fails.
#
# The file is downloaded with libcurl first and fread() reads the local copy:
# fread(url) under `download.file.method = "curl"` shells out to curl, which
# ignores R's `timeout` and saves an HTTP 503 error page as if it were the csv.
# With `strict = TRUE` a fread() warning (it stops early on a malformed row and
# returns the rows before it) is an error, so a partial table never passes; the
# file is the same on every try, so that error is not retried.
.release_csv_from_url <- function(url, ..., strict = FALSE) {
  read <- function(u) {
    tmp <- tempfile(fileext = if (grepl("\\.gz$", u)) ".csv.gz" else ".csv")
    on.exit(unlink(tmp), add = TRUE)
    .download_url(u, tmp, method = "libcurl")
    if (!strict) return(csv_from_url(file = tmp, ...))
    # Collect the warnings and raise after fread() returns: stopping inside
    # its handler skips fread()'s cleanup, and the next fread() call warns.
    warned <- character()
    out <- withCallingHandlers(
      csv_from_url(file = tmp, ...),
      warning = function(w) {
        warned <<- c(warned, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    if (length(warned)) {
      # classed, so .read_release_asset() does not retry it: the file is the same on every try
      stop(errorCondition(
        paste0("fread() warned, so the table may be partial: ", paste(warned, collapse = "; ")),
        class = "release_csv_partial", call = NULL
      ))
    }
    out
  }
  load <- .read_release_asset(url, read)
  if (inherits(load, "try-error")) stop(attr(load, "condition"))
  load
}

# Read the games index for build_*_db() before anything is dropped. A failed or
# empty read aborts, naming the index url, so the existing table is untouched;
# a partial index would otherwise rebuild only the seasons it lists.
.db_games_index <- function(games, url, tblname) {
  games <- tryCatch(games, error = function(e) e)
  if (inherits(games, "error") || NROW(games) == 0L) {
    why <- if (inherits(games, "error")) conditionMessage(games) else "The index has no rows."
    cli::cli_abort(c(
      "Could not read the games index {.url {url}}.",
      "i" = "The data table {.val {tblname}} was left untouched.",
      "x" = "{why}"
    ), call = NULL)
  }
  games
}

# After update_*_db() reloads the seasons of its missing games, say which are
# still absent (listed in the index but not in the season's play-by-play file).
.warn_still_missing <- function(missing) {
  if (length(missing) > 0) {
    cli::cli_warn(c(
      "{length(missing)} game{?s} in the games index {?is/are} still missing after the reload.",
      "i" = "{cli::qty(length(missing))}The play-by-play release may not include {?it/them} yet: {.val {utils::head(missing, 5)}}"
    ))
  }
  invisible(missing)
}

# Replace `seasons` in the table, one season at a time. Each season is read
# first, into memory; a read that returns no rows (a failed release read) leaves
# that season's rows as they were, and the seasons that failed are named in one
# warning. A season that was read is swapped in one transaction: delete its old
# rows, append the new ones. `key(season, data)` returns the column and values
# that pick a season's rows out of the table (`list(column = , values = )`),
# because the leagues' play-by-play files mark the season differently: NHL rows
# carry `season` ("20242025"), while PWHL rows carry only a calendar-year
# `game_season`, so those are matched on the season's game ids.
.replace_seasons <- function(db_conn, tblname, seasons, load, key) {
  failed <- c()
  for (s in seasons) {
    data <- load(s)
    if (NROW(data) == 0L) {
      failed <- c(failed, s)
      next
    }
    class(data) <- "data.frame"
    k <- key(s, data)
    col <- k$column
    DBI::dbWithTransaction(db_conn, {
      DBI::dbExecute(db_conn, glue::glue_sql(
        "DELETE FROM {`tblname`} WHERE {`col`} IN ({vals*})",
        vals = unique(k$values), .con = db_conn
      ))
      DBI::dbWriteTable(db_conn, tblname, data, append = TRUE)
    })
  }
  if (length(failed) > 0) {
    cli::cli_warn(c(
      "Reloading {cli::qty(length(failed))}season{?s} {.val {failed}} returned no rows.",
      "i" = "{cli::qty(length(failed))}The rows {?that season/those seasons} had in the data table {.val {tblname}} were kept."
    ))
  }
  invisible(failed)
}

#' @title
#' **Load .rds file from a remote connection**
#' @param url a character url
#' @return a dataframe as created by [`readRDS()`]
#' @keywords Internal
#' @importFrom data.table data.table setDT
#' @import rvest
rds_from_url <- function(url) {
  load <- .read_release_asset(url, .read_rds_url)
  if (inherits(load, "try-error")) return(data.table::data.table())

  data.table::setDT(load)
  return(load)
}

# The Parquet twin of rds_from_url(), for releases that have no .rds file. The
# caller checks that 'arrow' is installed.
parquet_from_url <- function(url) {
  load <- .read_release_asset(url, .read_parquet_url)
  if (inherits(load, "try-error")) return(data.table::data.table())

  data.table::setDT(load)
  return(load)
}

.read_parquet_url <- function(url) {
  dest <- tempfile(fileext = ".parquet")
  on.exit(unlink(dest))
  .download_url(url, dest)
  # mmap = FALSE: Windows cannot delete a file that is still mapped
  as.data.frame(arrow::read_parquet(dest, mmap = FALSE))
}

# Read one release asset with `read(url)`, retrying a failed read.
#
# A slow asset used to hit R's default 60 s `timeout`, and the loader dropped
# that season from a multi-season load with a vague warning. The timeout is
# raised to at least 150 s for the read (a larger user setting is kept), and a
# failed read is tried again after 1 s and 2 s. A 404 and a partial strict csv
# read are not retried. Warnings from a read that then succeeds are passed on.
# When every try fails, it warns that the file is missing from the result and
# returns the `try-error`.
.read_release_asset <- function(url, read, tries = 3L) {
  old <- options(timeout = max(150, getOption("timeout", 60)))
  on.exit(options(old), add = TRUE)
  for (i in seq_len(tries)) {
    warns <- list()
    out <- withCallingHandlers(
      try(read(url), silent = TRUE),
      warning = function(w) {
        warns[[length(warns) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    if (!inherits(out, "try-error")) {
      for (w in warns) warning(w)
      return(out)
    }
    why <- unique(c(conditionMessage(attr(out, "condition")),
                    vapply(warns, conditionMessage, character(1))))
    if (i == tries || inherits(attr(out, "condition"), "release_csv_partial") ||
        any(grepl("HTTP status was '404", why, fixed = TRUE))) break
    Sys.sleep(i)
  }
  why <- paste(why, collapse = "; ")
  cli::cli_warn(c(
    "Failed to read {.url {url}} after {i} attempt{?s}.",
    "!" = "The result is incomplete: it is missing this file.",
    "x" = "{why}"
  ))
  out
}

.read_rds_url <- function(url) {
  con <- url(url)
  on.exit(close(con))
  readRDS(con)
}

# `...` goes to download.file(), e.g. `method = "libcurl"`.
.download_url <- function(url, dest, ...) {
  status <- utils::download.file(url, dest, mode = "wb", quiet = TRUE, ...)
  if (status != 0L || !file.exists(dest) || file.size(dest) == 0) {
    stop("Download failed (status ", status, ") or the file is empty.", call. = FALSE)
  }
  invisible(dest)
}


# TRUE unless the release asset answers 404 (a network failure counts as TRUE,
# so the loader goes on and reports the failed read as before).
.release_asset_exists <- function(url) {
  status <- tryCatch(
    httr2::request(url) |>
      httr2::req_method("HEAD") |>
      httr2::req_timeout(15) |>
      httr2::req_error(is_error = function(resp) FALSE) |>
      httr2::req_perform() |>
      httr2::resp_status(),
    error = function(e) NA_integer_
  )
  !identical(as.integer(status), 404L)
}

# Validate `seasons` for a release loader (`first`..`last`; `TRUE` = all).
#
# The newest season's file appears only once its first games are published
# (NHL: October; PWHL: December). When the loader was called with its default
# season (`default = missing(seasons)`) and `url_for(last)` answers 404, the
# loader falls back to the season before it with a message. An explicit
# request for that season is kept as asked, so the read warns and returns an
# empty frame.
.loader_seasons <- function(seasons, first, last, what, url_for = NULL,
                            default = FALSE) {
  force(default)
  first <- as.integer(first)
  last <- as.integer(last)
  avail <- first:last
  newest_missing <- local({
    ans <- NULL
    function() {
      if (is.null(ans)) ans <<- !is.null(url_for) && !.release_asset_exists(url_for(last))
      ans
    }
  })
  if (isTRUE(seasons)) {
    if (newest_missing()) avail <- setdiff(avail, last)
    return(avail)
  }
  if (!is.numeric(seasons) || length(seasons) == 0 || anyNA(seasons) ||
      !all(seasons %in% avail)) {
    cli::cli_abort(c(
      "{what}: {.arg seasons} must be whole seasons from {first} to {last}.",
      "x" = "You requested: {paste(seasons, collapse = ', ')}."
    ))
  }
  if (isTRUE(default) && length(seasons) == 1 && seasons == last &&
      last > first && newest_missing()) {
    cli::cli_inform(c("i" = "{what}: season {last} is not published yet; loading {last - 1L} instead."))
    seasons <- last - 1L
  }
  seasons
}

# check if a package is installed
is_installed <- function(pkg) requireNamespace(pkg, quietly = TRUE)
# custom mode function from https://stackoverflow.com/questions/2547402/is-there-a-built-in-function-for-finding-the-mode/8189441
custom_mode <- function(x, na.rm = TRUE) {
  if (na.rm) {
    x <- x[!is.na(x)]
  }
  ux <- unique(x)
  return(ux[which.max(tabulate(match(x, ux)))])
}

#' @title
#' **Most Recent NHL Season**
#' @description Returns the concluding year for the most recent NHL season. The NHL season typically runs from October to June, so a game played in November 2024 belongs to the 2025 season.
#' @return Value for most recent NHL season
#' @examples
#' most_recent_nhl_season()
#' @export
most_recent_nhl_season <- function() {
  dplyr::if_else(
    as.double(substr(Sys.Date(), 6, 7)) >= 10,
    as.double(substr(Sys.Date(), 1, 4)) + 1,
    as.double(substr(Sys.Date(), 1, 4))
  )
}
#' @title
#' **Most Recent NHL Season for NHL API**
#' @description Returns the most recent NHL season in the format required by the NHL API (e.g., "20242025"). The NHL season typically runs from October to June, so a game played in November 2024 belongs to the 2025 season, which is represented as "20242025" in the NHL API.
#' @return Value for most recent NHL season in the format of the NHL API
#' @examples
#' most_recent_nhl_season_api_param()
#' @export
most_recent_nhl_season_api_param <- function() {
  season <- dplyr::if_else(
    as.double(substr(Sys.Date(), 6, 7)) >= 10,
    as.double(substr(Sys.Date(), 1, 4)) + 1,
    as.double(substr(Sys.Date(), 1, 4))
  )
  return(glue::glue("{season-1}{season}"))
}

#' @title
#' **Most Recent PHF Season**
#' @description Most Recent PHF Season
#'
#' `r lifecycle::badge("deprecated")`
#'
#' The PHF has ceased operations. This function is deprecated and
#' will be removed in a future release.
#' @return Value for most recent PHF season
#' @export
most_recent_phf_season <- function() {
  lifecycle::deprecate_stop("1.0.0", "most_recent_phf_season()", details = "The PHF has ceased operations.")
  dplyr::if_else(
    as.double(substr(Sys.Date(), 6, 7)) >= 10,
    as.double(substr(Sys.Date(), 1, 4)) + 1,
    as.double(substr(Sys.Date(), 1, 4))
  )
}

#' @title
#' **Most Recent PWHL Season**
#' @description Returns the concluding year for the most recent PWHL season.
#'   The PWHL season typically runs from January to May, so a game played
#'   in March 2025 belongs to the 2025 season.
#' @return Numeric value for the most recent PWHL season year (e.g., 2025).
#' @examples
#' most_recent_pwhl_season()
#' @export
most_recent_pwhl_season <- function() {
  current_month <- as.double(substr(Sys.Date(), 6, 7))
  current_year <- as.double(substr(Sys.Date(), 1, 4))
  # PWHL season spans roughly Nov-May; if we're in the off-season (Jun-Oct),

  # the most recent completed season is the current year.
  # If we're in Nov/Dec, the upcoming season concludes next year.
  dplyr::if_else(
    current_month >= 11,
    current_year + 1,
    current_year
  )
}

year_to_season <- function(year) {
  first_year <- substr(year, 3, 4)
  next_year <- as.numeric(first_year) + 1
  next_year <- dplyr::case_when(
    next_year < 10 & first_year > 0 ~ glue::glue("0{next_year}"),
    first_year == 99 ~ "00",
    TRUE ~ as.character(next_year)
  )
  return(glue::glue("{year}-{next_year}"))
}


# The function `message_completed` to create the green "...completed" message
# only exists to hide the option `in_builder` in dots
message_completed <- function(x, in_builder = FALSE) {
  if (isFALSE(in_builder)) {
    str <- paste0(my_time(), " | ", x)
    cli::cli_alert_success("{{.field {str}}}")
  } else if (in_builder) {
    cli::cli_alert_success("{my_time()} | {x}")
  }
}

user_message <- function(x, type) {
  if (type == "done") {
    cli::cli_alert_success("{my_time()} | {x}")
  } else if (type == "todo") {
    cli::cli_ul("{my_time()} | {x}")
  } else if (type == "info") {
    cli::cli_alert_info("{my_time()} | {x}")
  } else if (type == "oops") {
    cli::cli_alert_danger("{my_time()} | {x}")
  }
}

my_time <- function() strftime(Sys.time(), format = "%H:%M:%S")

rule_header <- function(x) {
  rlang::inform(
    cli::rule(
      left = ifelse(
        is_installed("crayon"),
        crayon::bold(x),
        glue::glue("\033[1m{x}\033[22m")
      ),
      right = paste0(
        "fastRhockey version ",
        utils::packageVersion("fastRhockey")
      ),
      width = getOption("width")
    )
  )
}

rule_footer <- function(x) {
  rlang::inform(
    cli::rule(
      left = ifelse(
        is_installed("crayon"),
        crayon::bold(x),
        glue::glue("\033[1m{x}\033[22m")
      ),
      width = getOption("width")
    )
  )
}

# ---------------------------------------------------------------------------
# httr2 helper layer
# ---------------------------------------------------------------------------

#' Resolve the proxy to use for a request.
#'
#' Resolution order: explicit `proxy` arg, then `getOption("fastRhockey.proxy")`,
#' else `NULL` (libcurl then reads `http_proxy`/`https_proxy`/`no_proxy`).
#' @param proxy `NULL`, a URL string, or a named list for [httr2::req_proxy()].
#' @return The resolved proxy value, or `NULL`.
#' @keywords internal
.resolve_proxy <- function(proxy = NULL) {
  if (is.null(proxy)) proxy <- getOption("fastRhockey.proxy", default = NULL)
  proxy
}

#' Perform an HTTP GET with retries (httr2).
#'
#' Replacement for the legacy httr RETRY-based GET. Non-2xx responses do NOT throw
#' (`req_error(is_error = ~ FALSE)`) so callers inspect status via
#' `check_status()`. Proxy resolved via [.resolve_proxy()]; accepts a URL string
#' or a named list spread into [httr2::req_proxy()].
#'
#' @param url Request URL.
#' @param params Named list of query parameters.
#' @param headers Named character vector / list of request headers.
#' @param timeout Seconds before timeout (default 60).
#' @param proxy `NULL`, URL string, or named list (see [.resolve_proxy()]).
#' @param max_tries Maximum attempts (default 3).
#' @return An httr2 response object.
#' @keywords internal
.retry_request <- function(url, params = list(), headers = NULL,
                           timeout = 60, proxy = NULL, max_tries = 3) {
  .build_request(url, params, headers, timeout, proxy) |>
    httr2::req_retry(max_tries = max_tries) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()
}

#' Build (not perform) the package's standard httr2 GET request.
#'
#' The query, headers, proxy and timeout half of [.retry_request()], for
#' callers that perform the request their own way (the European hockey
#' families add a POST body, a cookie jar or `req_options(resolve = ...)` and
#' perform through `.polite_perform()`).
#'
#' @inheritParams .retry_request
#' @return An httr2 request.
#' @keywords internal
.build_request <- function(url, params = list(), headers = NULL,
                           timeout = 60, proxy = NULL) {
  req <- httr2::request(url)
  if (length(params) > 0) {
    req <- httr2::req_url_query(req, !!!params)
  }
  if (!is.null(headers)) {
    req <- httr2::req_headers(req, !!!as.list(headers))
  }
  proxy <- .resolve_proxy(proxy)
  if (!is.null(proxy)) {
    req <- if (is.list(proxy)) {
      do.call(httr2::req_proxy, c(list(req = req), proxy))
    } else {
      httr2::req_proxy(req, url = proxy)
    }
  }
  httr2::req_timeout(req, timeout)
}

#' Response body as UTF-8 text (replaces the legacy httr content text reader).
#' @param resp An httr2 response.
#' @return Character scalar.
#' @keywords internal
.resp_text <- function(resp) {
  httr2::resp_body_string(resp, encoding = "UTF-8")
}

#' Response body parsed from JSON.
#' @param resp An httr2 response.
#' @param ... Passed to [jsonlite::fromJSON()].
#' @return Parsed R object.
#' @keywords internal
.resp_json <- function(resp, ...) {
  jsonlite::fromJSON(.resp_text(resp), ...)
}

#' GET a JSON URL through [.retry_request()] and parse it like
#' `jsonlite::read_json(url, simplifyVector = TRUE)`, but with the package's
#' retry, proxy and timeout handling. A non-200 answer is an error.
#' @param url Request URL.
#' @return Parsed R object.
#' @keywords internal
.read_json_url <- function(url) {
  res <- .retry_request(url)
  check_status(res)
  .resp_json(res, simplifyVector = TRUE)
}

#' Capture the calling function's bound formals (excluding `...`).
#'
#' @details Must be called **directly** from the function whose arguments you
#'   want to capture. It reads `sys.function(sys.parent())` and
#'   `parent.frame()` exactly one level up; wrapping it inside another helper
#'   would return the wrong call frame.
#' @return Named list (empty if the caller has no non-... formals).
#' @keywords internal
.capture_args <- function() {
  parent_fn <- sys.function(sys.parent())
  if (is.null(parent_fn)) return(list())
  fmls <- formals(parent_fn)
  if (length(fmls) == 0L) return(list())
  nms <- setdiff(names(fmls), "...")
  nms <- nms[!startsWith(nms, ".")] # internal plumbing (.id_arg), not a user argument
  if (length(nms) == 0L) return(list())
  mget(nms, envir = parent.frame(), ifnotfound = list(NULL))
}

#' Report an API error via cli (optional brace-interpolated hint + args).
#' @param e Captured condition.
#' @param hint Optional glue-style template evaluated against `args`.
#' @param args Named list of caller args (see [.capture_args()]).
#' @return invisible(NULL)
#' @keywords internal
.report_api_error <- function(e, hint = NULL, args = list()) {
  hint_text <- if (!is.null(hint)) {
    # .null: a NULL argument reads "NULL", rather than emptying the whole hint
    tryCatch(glue::glue_data(args, hint, .null = "NULL"), error = function(...) hint)
  } else "Request failed"
  cli::cli_alert_danger("{Sys.time()}: {hint_text}")
  if (length(args) > 0) {
    args_str <- paste0(
      names(args), " = ",
      vapply(args, function(a) {
        s <- tryCatch(deparse(a, width.cutoff = 60)[1], error = function(...) "<?>")
        if (nchar(s) > 60) paste0(substr(s, 1, 60), "...") else s
      }, character(1)),
      collapse = ", "
    )
    cli::cli_alert_danger("Args: {args_str}")
  }
  cli::cli_alert_danger("Error: {conditionMessage(e)}")
  invisible(NULL)
}

#' Report an API warning via cli.
#' @param w Captured condition.
#' @param hint Optional glue-style template evaluated against `args`.
#' @param args Named list of caller args.
#' @return invisible(NULL)
#' @keywords internal
.report_api_warning <- function(w, hint = NULL, args = list()) {
  hint_text <- if (!is.null(hint)) {
    tryCatch(glue::glue_data(args, hint, .null = "NULL"), error = function(...) hint)
  } else "Request warning"
  cli::cli_alert_warning("{Sys.time()}: {hint_text}")
  cli::cli_alert_warning("Warning: {conditionMessage(w)}")
  invisible(NULL)
}

#' Raise unless a response is 2xx
#'
#' The status check most wrappers run between `.retry_request()` and the
#' parse. It is `.fastRhockey_stop_for_http_status()`: a 2xx response passes,
#' anything else raises a `fastRhockey_http_error` naming the status and the
#' URL (without its query string).
#' The error carries no call, as before: an uncaught one would otherwise name
#' an internal helper rather than the function the user called.
#' @param res An httr2 response.
#' @return `res`, invisibly, when its status is 2xx.
#' @keywords internal
#' @noRd
check_status <- function(res) {
  .fastRhockey_stop_for_http_status(res, call = NULL)
}

#' Raise a classed error for a non-2xx response
#'
#' [.retry_request()] turns off httr2's status errors, so a helper that parses
#' the body straight away reads a 404, 429 or 500 error body as data. Shared
#' request helpers call this between the request and the parse: a 2xx response
#' is returned unchanged; anything else raises a `fastRhockey_http_error` whose
#' message names the status, the host and path, and the `message` (or `error`)
#' field of a JSON error body, and which carries `status` and `url` fields. It
#' also carries the vocabulary class for the status (`fastRhockey_no_data` for
#' 404, `fastRhockey_bad_request` for 400/422, `fastRhockey_asset_fetch`
#' otherwise) and `fastRhockey_error`. A wrapper's `error =` handler then
#' reports it with its cause.
#' @param resp An httr2 response.
#' @return `resp`, invisibly, when its status is 2xx.
#' @keywords internal
#' @noRd
.fastRhockey_stop_for_http_status <- function(resp, call = rlang::caller_env()) {
  status <- httr2::resp_status(resp)
  if (status >= 200L && status < 300L) return(invisible(resp))
  detail <- tryCatch({
    body <- jsonlite::fromJSON(httr2::resp_body_string(resp), simplifyVector = TRUE)
    if (is.list(body)) body$message %||% body$error else NULL
  }, error = function(e) NULL)
  detail <- if (is.character(detail) && length(detail) == 1L && nzchar(detail)) detail else NULL
  desc <- httr2::resp_status_desc(resp)
  url <- sub("\\?.*$", "", resp$url) # the query holds the API key, and is not the cause
  kind <- if (status == 404L) "fastRhockey_no_data" else if (status %in% c(400L, 422L)) {
    "fastRhockey_bad_request"
  } else "fastRhockey_asset_fetch"
  rlang::abort(
    paste0(
      "HTTP ", status, if (!is.na(desc)) paste0(" ", desc), " from ", url,
      if (!is.null(detail)) paste0(": ", detail)
    ),
    class = c("fastRhockey_http_error", kind, "fastRhockey_error"),
    status = status, url = url, call = call
  )
}

# ---------------------------------------------------------------------------
# Classed conditions (the sportsdataverse-py error vocabulary)
# ---------------------------------------------------------------------------
# Every class also carries "fastRhockey_error", so a caller can catch the whole
# family or one kind:
#   tryCatch(x, fastRhockey_no_data = function(e) NULL)
#
# * fastRhockey_no_data       = sportsdataverse-py NoDataError: the host answered "nothing
#   here" (HTTP 404, a 200 with no rows, a season the provider does not hold).
# * fastRhockey_asset_fetch   = sportsdataverse-py AssetFetchError: the answer is unknown
#   (a 403/429/5xx after retries, a connection failure, an empty or non-JSON
#   body, an error envelope, a body for another season or game).
# * fastRhockey_bad_request   = sportsdataverse-py ValueError: the request itself is wrong
#   (HTTP 400/422, an unknown route or argument value); retrying cannot help.
# `message` is a cli format string, interpolated in the caller's frame.

#' @keywords internal
#' @noRd
.abort_no_data <- function(message, ..., call = rlang::caller_env(), .envir = parent.frame()) {
  cli::cli_abort(message, ..., class = c("fastRhockey_no_data", "fastRhockey_error"),
                 call = call, .envir = .envir)
}

#' @keywords internal
#' @noRd
.abort_asset_fetch <- function(message, ..., call = rlang::caller_env(), .envir = parent.frame()) {
  cli::cli_abort(message, ..., class = c("fastRhockey_asset_fetch", "fastRhockey_error"),
                 call = call, .envir = .envir)
}

#' @keywords internal
#' @noRd
.abort_bad_request <- function(message, ..., call = rlang::caller_env(), .envir = parent.frame()) {
  cli::cli_abort(message, ..., class = c("fastRhockey_bad_request", "fastRhockey_error"),
                 call = call, .envir = .envir)
}

#' Zero-row tibble with the documented columns and types.
#'
#' What a parser returns for an empty payload, so callers can chain without a
#' null check (sportsdataverse-py's `_PARSER_COLUMNS` contract).
#'
#' @param cols Named character vector, column name -> type: one of
#'   `"character"`, `"integer"`, `"double"`, `"numeric"`, `"logical"`,
#'   `"Date"`, `"POSIXct"` (UTC).
#' @return A zero-row tibble.
#' @keywords internal
#' @noRd
.empty_tibble <- function(cols) {
  proto <- list(
    character = character(), integer = integer(), double = double(),
    numeric = double(), logical = logical(), Date = as.Date(character()),
    POSIXct = as.POSIXct(character(), tz = "UTC")
  )
  bad <- setdiff(unname(cols), names(proto))
  if (length(bad)) .abort_bad_request("Unknown column type{?s}: {.val {bad}}.")
  out <- proto[unname(cols)]
  names(out) <- names(cols)
  tibble::as_tibble(out)
}

#' @importFrom magrittr %>%
#' @usage lhs \%>\% rhs
NULL

#' @import utils
NULL

`%c%` <- function(x, y) {
  ifelse(!is.na(x), x, y)
}


# Functions for custom class
# turn a data.frame into a tibble/fastRhockey_data
make_fastRhockey_data <- function(df, type, timestamp) {
  out <- df %>%
    tidyr::as_tibble()

  class(out) <- c(
    "fastRhockey_data",
    "tbl_df",
    "tbl",
    "data.frame"
  )
  attr(out, "fastRhockey_timestamp") <- timestamp
  attr(out, "fastRhockey_type") <- type
  return(out)
}

#' @export
#' @noRd
print.fastRhockey_data <- function(x, ...) {
  cli::cli_rule(
    left = "{attr(x,'fastRhockey_type')}",
    right = "{.emph fastRhockey {utils::packageVersion('fastRhockey')}}"
  )

  if (!is.null(attr(x, 'fastRhockey_timestamp'))) {
    cli::cli_alert_info(
      "Data updated: {.field {format(attr(x,'fastRhockey_timestamp'), tz = Sys.timezone(), usetz = TRUE)}}"
    )
  }

  NextMethod(print, x)
  invisible(x)
}


# rbindlist but maintain attributes of last file
rbindlist_with_attrs <- function(dflist) {
  fastRhockey_timestamp <- attr(
    dflist[[length(dflist)]],
    "fastRhockey_timestamp"
  )
  fastRhockey_type <- attr(dflist[[length(dflist)]], "fastRhockey_type")
  out <- data.table::rbindlist(dflist, use.names = TRUE, fill = TRUE)
  attr(out, "fastRhockey_timestamp") <- fastRhockey_timestamp
  attr(out, "fastRhockey_type") <- fastRhockey_type
  out
}
