#' Create Component Ecological Site Coecoclass Snapshot
#'
#' Fetch component-specific ecological site correlations from SDA using soilDB::get_SDA_coecoclass(method = "none") for the current fiscal year, write an artifact CSV, and generate a draft schema.
#'
#' @param fy Numeric. Fiscal year. Default: SSURGOsnapshots::fiscal_year_from_date().
#' @param force Logical. Force regeneration even if artifact exists. Default: FALSE.
#' @param repo Character. GitHub repository for download helpers. Default: "brownag/SSURGOsnapshots".
#' @return Data frame invisibly with the fetched data.
#' @export
create_component_ecosite_coecoclass <- function(
  fy = fiscal_year_from_date(),
  force = FALSE,
  repo = "brownag/SSURGOsnapshots"
) {
  snapshot_id <- "component-ecosite-coecoclass"

  # Fetch data from SDA
  message("Querying SDA for component ecological site correlations (method='none')")

  # get_SDA_coecoclass requires mukeys, areasymbols, or WHERE. Prefer sampling areasymbols
  # from sacatalog (survey area catalog) to stay within SDA limits and avoid very large pulls.
  sample_areas <- tryCatch({
    res <- soilDB::SDA_query("SELECT TOP 5 areasymbol FROM sacatalog")
    if (is.data.frame(res) && ncol(res) >= 1) {
      unique(as.character(res[[1]]))
    } else {
      NULL
    }
  }, error = function(e) {
    message('Warning: could not sample areasymbols: ', e$message)
    NULL
  })

  if (!is.null(sample_areas) && length(sample_areas) > 0) {
    message('Sampling areasymbols: ', paste(head(sample_areas, 5), collapse = ', '))
    dat <- soilDB::get_SDA_coecoclass(areasymbols = sample_areas, method = "none")
  } else {
    # Fallback: sample mukeys if areasymbol sampling fails
    sample_mukeys <- tryCatch({
      res <- soilDB::SDA_query("SELECT TOP 5 mukey FROM mapunit")
      if (is.data.frame(res) && "mukey" %in% names(res)) {
        unique(as.character(res$mukey))
      } else if (is.data.frame(res) && ncol(res) >= 1) {
        unique(as.character(res[[1]]))
      } else {
        NULL
      }
    }, error = function(e) {
      message('Warning: could not sample mukeys: ', e$message)
      NULL
    })

    if (!is.null(sample_mukeys) && length(sample_mukeys) > 0) {
      message('Sampling mukeys: ', paste(head(sample_mukeys, 5), collapse = ', '))
      dat <- soilDB::get_SDA_coecoclass(mukeys = sample_mukeys, method = "none")
    } else {
      # As a last resort, attempt a broad call but warn the user
      message('No sample areas or mukeys found — attempting get_SDA_coecoclass without selection, may fail')
      dat <- soilDB::get_SDA_coecoclass(method = "none")
    }
  }

  # Ensure consistent types: no factors, all character where appropriate
  dat[] <- lapply(dat, function(x) {
    if (is.factor(x)) x <- as.character(x)
    x
  })

  # Create artifacts dir
  dir.create("artifacts", showWarnings = FALSE)

  # Write CSV artifact
  csv_path <- file.path("artifacts", sprintf("%s-FY%s.csv", snapshot_id, fy))
  write.csv(dat, csv_path, row.names = FALSE, quote = FALSE)

  # Generate draft schema based on the fetched data
  message("Generating draft schema: inst/schemas/", snapshot_id, ".json")
  generate_draft_schema(dat, snapshot_id, fy)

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
      file_name = sprintf('%s-FY%s.csv', snapshot_id, fy),
      generated_at = Sys.time()
    )
  })
  jsonlite::write_json(metadata, file.path("artifacts", "metadata.json"), pretty = TRUE, auto_unbox = TRUE)

  invisible(dat)
}
