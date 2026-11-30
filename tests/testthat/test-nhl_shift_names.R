# The NHL shiftcharts endpoint serves some names double-encoded: UTF-8 read as latin-1 and encoded
# again, so "Montréal Canadiens" arrives as "MontrÃ©al Canadiens" and "Slafkovský" as "SlafkovskÃ½".
# nhl_game_shifts() repairs them at ingestion with .fix_mojibake(), which leaves every string it
# cannot round-trip cleanly untouched. The fixture is the real shiftcharts response for game
# 2025020004 (TOR-MTL, 2025-10-08), captured 2026-11-30.

shiftcharts_fixture <- function() {
  con <- gzfile(test_path("fixtures", "nhl", "shiftcharts_2025020004.json.gz"), "rb")
  on.exit(close(con))
  readBin(con, "raw", 5e6)
}

# What the endpoint does: a string's UTF-8 bytes read back as cp1252 (latin-1 where cp1252 has no
# character), then encoded as UTF-8 again.
double_encode <- function(x) {
  vapply(enc2utf8(x), function(v) {
    b <- as.integer(charToRaw(v))
    cp <- ifelse(b %in% .cp1252_bytes, .cp1252_points[match(b, .cp1252_bytes)], b)
    intToUtf8(cp)
  }, character(1), USE.NAMES = FALSE)
}

test_that("the recorded shiftcharts response really is double-encoded", {
  txt <- rawToChar(shiftcharts_fixture())
  Encoding(txt) <- "UTF-8"
  expect_true(grepl("MontrÃ©al Canadiens", txt, fixed = TRUE))
  expect_false(grepl("Montréal Canadiens", txt, fixed = TRUE))
})

test_that(".fix_mojibake() repairs double-encoded text and leaves everything else alone", {
  expect_identical(
    .fix_mojibake(c("MontrÃ©al Canadiens", "SlafkovskÃ½", "BÃ¤ck", "Itâ€™s")),
    c("Montréal Canadiens", "Slafkovský", "Bäck", "It’s")
  )
  # every accent family, not only the ones whose lead byte reads as A-tilde / A-circumflex:
  # Czech / Slovak / Polish (Å, Ä), Cyrillic (Ð, Ñ), Finnish, and three-byte characters
  names <- c("Šimon Nemec", "Nečas", "Pastrňák", "Jiří Kulich", "Łukasz", "Демидов",
             "Leevi Meriläinen", "Tim Stützle", "O’Reilly", "Montréal Canadiens")
  expect_identical(.fix_mojibake(double_encode(names)), names)
  # encoded three times: repaired by repeating
  expect_identical(.fix_mojibake(double_encode(double_encode(names))), names)
  # correctly encoded names are fixed points
  expect_identical(.fix_mojibake(names), names)
  # correctly encoded names, plain ASCII, NA and strings that do not round-trip are unchanged
  keep <- c("Montréal Canadiens", "Slafkovský", "Bäck", "São Paulo", "Toronto", NA,
            "Ã alone", "Ãx", "MontrÃ©al ✓")
  expect_identical(.fix_mojibake(keep), keep)
  # correct strings that do round-trip, but only to IPA / Hebrew / N'Ko: left alone
  odd <- c("CAF\u00c9\u2019S", "\u00d6\u2019Brien", "Stra\u00df\u2013Weg")
  expect_identical(.fix_mojibake(odd), odd)
  expect_identical(.fix_mojibake(1:3), 1:3)
  # repairing twice changes nothing more
  once <- .fix_mojibake("MontrÃ©al Canadiens")
  expect_identical(.fix_mojibake(once), once)
  expect_identical(Encoding(once), "UTF-8")
})

test_that("nhl_game_shifts() returns repaired names for a real Montreal game", {
  body <- shiftcharts_fixture()
  local_mocked_bindings(
    .retry_request = function(url, ...) {
      if (!grepl("shiftcharts", url, fixed = TRUE)) stop("unexpected request: ", url)
      httr2::response(status_code = 200L, url = url,
                      headers = list(`Content-Type` = "application/json"), body = body)
    }
  )
  sh <- nhl_game_shifts(2025020004)
  expect_s3_class(sh, "data.frame")
  expect_gt(nrow(sh), 0)
  txt <- unlist(lapply(sh[vapply(sh, is.character, logical(1))], unique), use.names = FALSE)
  # nothing left that would still repair, and no repair character
  expect_identical(.fix_mojibake(txt), txt)
  expect_false(any(grepl("\ufffd", txt, fixed = TRUE)))
  expect_true("Montréal Canadiens" %in% txt)
  expect_true(any(grepl("Slafkovský", txt, fixed = TRUE)))
})

test_that("nhl_stats_misc(endpoint = 'shiftcharts') returns repaired names too", {
  body <- shiftcharts_fixture()
  local_mocked_bindings(
    .retry_request = function(url, ...) {
      httr2::response(status_code = 200L, url = url,
                      headers = list(`Content-Type` = "application/json"), body = body)
    }
  )
  sc <- nhl_stats_misc(endpoint = "shiftcharts", game_id = 2025020004)
  expect_true("Montréal Canadiens" %in% sc$team_name)
  expect_identical(.fix_mojibake(sc$team_name), sc$team_name)
})
