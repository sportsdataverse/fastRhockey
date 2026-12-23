test_that("package .rda datasets use serialization version 2", {
  data_dir <- testthat::test_path("..", "..", "data")
  testthat::skip_if_not(dir.exists(data_dir), "package source data directory not available")

  rdas <- tools::checkRdaFiles(data_dir)
  expect_gt(nrow(rdas), 0L)
  for (f in rownames(rdas)) {
    expect_lte(rdas[f, "version"], 2, label = basename(f))
  }
})

test_that("team logo .rda datasets load as non-empty data frames", {
  data_dir <- testthat::test_path("..", "..", "data")
  testthat::skip_if_not(dir.exists(data_dir), "package source data directory not available")

  expected <- list(
    nhl_team_logos = "nhl_team_logos.rda",
    phf_team_logos = "phf_team_logos.rda",
    pwhl_team_logos = "pwhl_team_logos.rda"
  )

  for (obj_name in names(expected)) {
    env <- new.env(parent = emptyenv())
    loaded <- load(file.path(data_dir, expected[[obj_name]]), envir = env)
    expect_identical(loaded, obj_name)
    df <- env[[obj_name]]
    expect_s3_class(df, "data.frame")
    expect_gt(nrow(df), 0L)
    expect_gt(ncol(df), 0L)
  }
})
