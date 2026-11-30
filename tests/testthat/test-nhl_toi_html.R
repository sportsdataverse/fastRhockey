# The legacy HTML TOI reports are nhl_game_shifts()' fallback when the shiftcharts API is empty.
# Before 78290f6f2 they were parsed with rvest::read_html(url), which left the charset to libxml2:
# on the Linux runners a UTF-8 report was decoded as latin-1, and every accented name was
# double-encoded ("MontrÃ©al Canadiens", "SlafkovskÃ½") in the 2025-26 raw captures.
# The fixture is the real visitor report of game 2025020004 (TOR-MTL, 2025-10-08), captured
# 2026-11-30 from nhl.com/scores/htmlreports/20252026/TV020004.HTM.

toi_fixture <- function(strip_charset = FALSE) {
  con <- gzfile(test_path("fixtures", "nhl", "toi_TV020004.HTM.gz"), "rb")
  on.exit(close(con))
  raw <- readBin(con, "raw", 1e7)
  if (strip_charset) {
    # the same bytes with no declared charset, where libxml2 would guess
    txt <- rawToChar(raw)
    raw <- charToRaw(sub("<META[^>]*charset[^>]*>", "", txt, ignore.case = TRUE, useBytes = TRUE))
  }
  raw
}

local_toi_report <- function(body, env = parent.frame()) {
  local_mocked_bindings(
    .retry_request = function(url, ...) {
      if (!grepl("/TV020004\\.HTM$", url)) stop("HTTP 404")
      httr2::response(status_code = 200L, url = url,
                      headers = list(`Content-Type` = "text/html"), body = body)
    },
    nhl_game_boxscore = function(game_id, ...) {
      list(skater_stats = data.frame(
        home_away = "away", sweater_number = 1:99, player_id = 8400000L + 1:99,
        team_id = 8L, team_abbrev = "MTL"
      ))
    },
    .env = env
  )
}

for (strip in c(FALSE, TRUE)) {
  test_that(paste0("TOI-report shifts keep UTF-8 names", if (strip) " when the page declares no charset"), {
    skip_if_not_installed("rvest")
    local_toi_report(toi_fixture(strip_charset = strip))
    sh <- .parse_toi_html(2025020004)
    expect_s3_class(sh, "data.frame")
    expect_gt(nrow(sh), 0)
    txt <- unlist(lapply(sh[vapply(sh, is.character, logical(1))], unique))
    expect_false(any(grepl("Ã|Â|â€", txt)), info = "mojibake in the parsed report")
    expect_true("Montréal Canadiens" %in% txt)
    expect_true(any(grepl("Slafkovský", txt, fixed = TRUE)))
  })
}
