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

moj <- "Ã|Â|â€"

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
  # correctly encoded names, plain ASCII, NA and strings that do not round-trip are unchanged
  keep <- c("Montréal Canadiens", "Slafkovský", "Bäck", "São Paulo", "Toronto", NA,
            "Ã alone", "Ãx", "MontrÃ©al ✓")
  expect_identical(.fix_mojibake(keep), keep)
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
  expect_false(any(grepl(moj, txt)), info = "double-encoded text left in nhl_game_shifts()")
  expect_true("Montréal Canadiens" %in% txt)
  expect_true(any(grepl("Slafkovský", txt, fixed = TRUE)))
})
