#' Create Component Ecological Site Coecoclass Snapshot
#'
#' Fetch component-specific ecological site correlations from SDA using soilDB::get_SDA_coecoclass(method = "none") for the current fiscal year, write an artifact CSV, and generate a draft schema.
#'
#' @param fy Numeric. Fiscal year. Default: SSURGOsnapshots::fiscal_year_from_date().
#' @param force Logical. Force regeneration even if artifact exists. Default: FALSE.
#' @param repo Character. GitHub repository for download helpers. Default: "brownag/SSURGOsnapshots".
#' @param areasymbols Character vector. Optional specific areasymbols to fetch; default NULL fetches all areasymbols from sacatalog.
#' @param batch_size Integer. Batch size for areasymbol batching. Default: 20.
#' @return Data frame invisibly with the fetched data.
#' @export
create_component_ecosite_coecoclass <- function(
  fy = fiscal_year_from_date(),
  force = FALSE,
  repo = "brownag/SSURGOsnapshots",
  areasymbols = NULL,
  batch_size = 20
) {
  snapshot_id <- "component-ecosite-coecoclass"

  #' Fetch data from SDA
  message("Querying SDA for component ecological site correlations (method='none')")

  # If the caller provided specific areasymbols, use them. Otherwise, fetch all areasymbols
  if (is.null(areasymbols)) {
    message('Retrieving list of areasymbols from sacatalog...')
    areas_res <- tryCatch({ soilDB::SDA_query('SELECT areasymbol FROM sacatalog') }, error = function(e) {
      stop('Failed to retrieve areasymbols from sacatalog: ', e$message)
    })
    if (!is.data.frame(areas_res) || nrow(areas_res) == 0) {
      stop('No areasymbols found in sacatalog')
    }
    areasymbols <- unique(as.character(areas_res[[1]]))
  }

  # Use helper to fetch in batches (keeps create_ focused and testable)
  dat <- fetch_coecoclass_batches(areasymbols = areasymbols, batch_size = batch_size)

  # Normalize types once: convert factors to character
  dat[] <- lapply(dat, function(x) if (is.factor(x)) as.character(x) else x)

  # Create artifacts dir
  dir.create("artifacts", showWarnings = FALSE)

  # Generate draft schema based on the fetched data
  message("Generating draft schema: inst/schemas/", snapshot_id, ".json")
  generate_draft_schema(dat, snapshot_id, fy)

  # Validate against the generated schema (use installed package schema when available)
  schema_file <- system.file("schemas", paste0(snapshot_id, ".json"), package = "SSURGOsnapshots")
  if (schema_file == "") {
    schema_file <- file.path('inst', 'schemas', paste0(snapshot_id, '.json'))
  }
  schema <- jsonlite::fromJSON(paste(readLines(schema_file, warn = FALSE), collapse = "\n"), simplifyVector = TRUE)
  validate_snapshot_data(dat, schema)

  # Write CSV artifact with documented '-lookup' suffix
  csv_path <- file.path("artifacts", sprintf("%s-lookup-FY%s.csv", snapshot_id, fy))
  write.csv(dat, csv_path, row.names = FALSE, quote = FALSE)

  # Write metadata to artifacts. generate_snapshot_metadata() expects an installed package schema
  # via system.file(); if that's not available (dev mode), read the just-written schema file directly.
  metadata <- tryCatch({
    generate_snapshot_metadata(snapshot_id, fy)
  }, error = function(e) {
    message('generate_snapshot_metadata failed: ', e$message, '\nFalling back to local schema file')
    schema_path <- file.path('inst', 'schemas', paste0(snapshot_id, '.json'))
    schema <- if (file.exists(schema_path)) jsonlite::fromJSON(schema_path, simplifyVector = TRUE) else NULL
    list(
      snapshot = schema,
      fiscal_year = fy,
      file_name = sprintf('%s-lookup-FY%s.csv', snapshot_id, fy),
      generated_at = Sys.time()
    )
  })
  jsonlite::write_json(metadata, file.path("artifacts", "metadata.json"), pretty = TRUE, auto_unbox = TRUE)

  invisible(dat)
}
