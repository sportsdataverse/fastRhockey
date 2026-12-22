#' Build a HockeyTech feed URL for any league.
#'
#' The `gc` feed uses a `tab` parameter (not `view`); all other feeds use
#' `view`. This matches a real HockeyTech quirk -- gc with `view=` returns
#' "Undefined Tab".
#'
#' @param league   League key, e.g. `"pwhl"`, `"ahl"`, `"ohl"`.
#' @param feed     Feed name, e.g. `"modulekit"`, `"gc"`, `"statviewfeed"`.
#' @param view     View/tab name, e.g. `"seasons"`, `"gamesummary"`.
#' @param params   Named list of additional query parameters.
#' @return Full URL string.
#' @noRd
#' @keywords internal
.hockeytech_url <- function(league, feed, view, params = list()) {
  cfg <- .hockeytech_leagues()[[league]]
  base_params <- list(
    feed        = feed,
    key         = .hockeytech_resolve_key(league, view = view),
    client_code = cfg$client_code,
    site_id     = cfg$site_id,
    lang        = "en",
    callback    = "angular.callbacks._0"
  )
  if (identical(feed, "gc")) {
    base_params$tab <- view
  } else {
    base_params$view <- view
  }
  all_params <- c(params, base_params)
  query <- paste(names(all_params), all_params, sep = "=", collapse = "&")
  paste0(cfg$base_url, "?", query)
}

#' Fetch a HockeyTech URL and strip the JSONP callback wrapper.
#'
#' Strips a leading `angular.callbacks._N(` (or any valid JS identifier
#' followed by `(`) and a trailing `)`, then parses the remaining JSON. A
#' non-2xx reply raises a `fastRhockey_http_error` instead of being parsed.
#' This is the one place HockeyTech JSONP is stripped; wrappers call it (or
#' `.pwhl_api()`) rather than matching the callback tail themselves.
#'
#' @param url Full URL string including callback parameter.
#' @return Parsed JSON as an R list.
#' @noRd
#' @keywords internal
.hockeytech_api <- function(url) {
  res <- .retry_request(url)
  .fastRhockey_stop_for_http_status(res)
  res <- .resp_text(res)
  res <- sub("^[A-Za-z_$][A-Za-z0-9_.$]*\\(", "", res)
  res <- sub("\\)\\s*$", "", res)
  jsonlite::parse_json(res)
}


# ---------------------------------------------------------------------------
# Ids
# ---------------------------------------------------------------------------

#' The HockeyTech ids of a result as integers.
#'
#' The feeds send one id as a string on one view and a number on the next, so
#' `player_id` from `pwhl_leaders()` (character) could not join `pwhl_pbp()`
#' (integer). Every `id` / `*_id` column becomes integer, as sportsdataverse-py
#' and the `load_pwhl_*()` releases have them. A column holding a value that is
#' not a whole number within integer range is left alone. `player_id_2` is an id
#' too: the CHL / AHL rosters send `player_id` and `playerId`, and
#' `clean_names()` numbers the second.
#'
#' @param x A data frame, a list of them, or `NULL`.
#' @return `x` with its attributes, the ids integer.
#' @noRd
#' @keywords internal
.hockeytech_ids <- function(x) {
  if (!is.data.frame(x)) {
    if (is.list(x)) x[] <- lapply(x, .hockeytech_ids)
    return(x)
  }
  for (col in grep("(^|_)id(_[0-9]+)?$", names(x), value = TRUE)) {
    v <- x[[col]]
    if (is.integer(v) || !is.atomic(v)) next
    if (is.factor(v)) v <- as.character(v)
    if (is.character(v)) v[!nzchar(trimws(v))] <- NA
    int <- suppressWarnings(as.integer(v))
    whole <- is.na(v) | (!is.na(int) & suppressWarnings(as.numeric(v)) == int)
    if (all(whole)) x[[col]] <- int
  }
  x
}

#' `make_fastRhockey_data()` for a HockeyTech result: its ids as integers.
#' @noRd
#' @keywords internal
.make_hockeytech_data <- function(df, type, timestamp) {
  make_fastRhockey_data(.hockeytech_ids(df), type, timestamp)
}
