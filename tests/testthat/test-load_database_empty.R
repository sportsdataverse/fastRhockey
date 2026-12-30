# A loader given a database writes a table only when it read a file. With no file
# read there are no columns: dbWriteTable() would stop, or leave an empty table.
test_that("no release loader writes to a database when it read no file", {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con))
  nothing <- function(...) data.table::data.table()
  local_mocked_bindings(csv_from_url = nothing, rds_from_url = nothing)
  ns <- asNamespace("fastRhockey")
  loaders <- Filter(function(fn) {
    f <- get(fn, envir = ns)
    is.function(f) && "dbConnection" %in% names(formals(f))
  }, grep("^load_", getNamespaceExports(ns), value = TRUE))
  # The defunct PHF loaders stop before they read anything.
  loaders <- grep("^load_phf_", loaders, value = TRUE, invert = TRUE)
  expect_gt(length(loaders), 30)
  for (fn in sort(loaders)) {
    said <- tryCatch({
      suppressMessages(suppressWarnings(get(fn, envir = ns)(dbConnection = con, tablename = fn)))
      ""
    }, error = conditionMessage)
    expect_identical(said, "", info = fn)
  }
  expect_identical(DBI::dbListTables(con), character())
})
