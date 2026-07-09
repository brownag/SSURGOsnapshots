library(testthat)

test_that("component-ecosite-coecoclass fixture conforms to schema", {
  snapshot_id <- "component-ecosite-coecoclass"
  fy <- 2026

  # Attempt to load schema from installed package; fallback to local inst/schemas
  schema_file <- system.file("schemas", paste0(snapshot_id, ".json"), package = "SSURGOsnapshots")
  if (schema_file == "") {
    schema_file <- file.path("inst", "schemas", paste0(snapshot_id, ".json"))
  }
  # Read schema reliably as text to avoid jsonlite treating the path string as JSON
  # Resolve schema file; tests may run with wd = tests/testthat so try a few relative paths
  cat('DEBUG initial schema_file=', schema_file, '\n')
  candidates <- c(schema_file, file.path('..', schema_file), file.path('..','..', schema_file))
  schema_path <- NULL
  for (p in candidates) {
    cat('DEBUG trying', p, 'exists=', file.exists(p), '\n')
    if (file.exists(p)) { schema_path <- p; break }
  }
  stopifnot(!is.null(schema_path))
  schema_txt <- paste(readLines(schema_path, warn = FALSE), collapse = "\n")
  schema <- jsonlite::fromJSON(schema_txt, simplifyVector = TRUE)

  # Load fixture — resolve paths similarly to schema
  fixture_candidates <- c(
    file.path('tests','testthat','fixtures','component-ecosite-coecoclass-sample.csv'),
    file.path('fixtures','component-ecosite-coecoclass-sample.csv'),
    file.path('..','tests','testthat','fixtures','component-ecosite-coecoclass-sample.csv'),
    file.path('..','fixtures','component-ecosite-coecoclass-sample.csv'),
    file.path('../../tests/testthat/fixtures','component-ecosite-coecoclass-sample.csv')
  )
  fixture_path <- NULL
  for (p in fixture_candidates) {
    cat('DEBUG trying fixture', p, 'exists=', file.exists(p), '\n')
    if (file.exists(p)) { fixture_path <- p; break }
  }
  stopifnot(!is.null(fixture_path))
  data <- read.csv(fixture_path, stringsAsFactors = FALSE)

  # Validate structure
  expect_equal(ncol(data), nrow(schema$data_structure$columns))
  expect_equal(names(data), schema$data_structure$columns$name)
})
