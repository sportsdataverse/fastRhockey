rda_dir <- testthat::test_path("..", "..", "data")

# covr runs the tests beside the installed package, where data/ holds no .rda files
skip_without_rda <- function() {
  testthat::skip_if(
    length(list.files(rda_dir, pattern = "[.]rda$")) == 0L,
    "package source .rda files not available"
  )
}

test_that("package .rda datasets use serialization version 2", {
  skip_without_rda()
  rdas <- tools::checkRdaFiles(rda_dir)
  expect_gt(nrow(rdas), 0L)
  for (f in rownames(rdas)) {
    expect_lte(rdas[f, "version"], 2, label = basename(f))
  }
})

test_that("team logo .rda datasets load as non-empty data frames", {
  skip_without_rda()
  expected <- list(
    nhl_team_logos = "nhl_team_logos.rda",
    phf_team_logos = "phf_team_logos.rda",
    pwhl_team_logos = "pwhl_team_logos.rda"
  )
  for (obj_name in names(expected)) {
    env <- new.env(parent = emptyenv())
    loaded <- load(file.path(rda_dir, expected[[obj_name]]), envir = env)
    expect_identical(loaded, obj_name)
    df <- env[[obj_name]]
    expect_s3_class(df, "data.frame")
    expect_gt(nrow(df), 0L)
    expect_gt(ncol(df), 0L)
  }
})
