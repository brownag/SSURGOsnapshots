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
  repo = "brownag/SSURGOsnapshots",
  areasymbols = NULL,
  batch_size = 20
) {
  snapshot_id <- "component-ecosite-coecoclass"

  # Fetch data from SDA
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

  # Batch over areasymbols to avoid very large single queries and to respect SDA limits
  areasymbols <- unique(as.character(areasymbols))
  batches <- split(areasymbols, ceiling(seq_along(areasymbols) / batch_size))

  out_list <- list()
  for (i in seq_along(batches)) {
    batch <- batches[[i]]
    message(sprintf('Fetching batch %d/%d (n=%d areasymbols)', i, length(batches), length(batch)))
    # Try fetching this batch; on error, retry with half-sized batches to be resilient
    attempt_fetch <- function(b) {
      tryCatch({
        soilDB::get_SDA_coecoclass(areasymbols = b, method = 'none')
      }, error = function(e) {
        message('Batch fetch failed: ', e$message)
        NULL
      })
    }
    dat_batch <- attempt_fetch(batch)
    if (is.null(dat_batch) && length(batch) > 1) {
      # Retry with smaller sub-batches
      sub_batches <- split(batch, ceiling(seq_along(batch) / max(1, floor(length(batch)/2))))
      for (sb in sub_batches) {
        message('Retrying with sub-batch size ', length(sb))
        sb_dat <- attempt_fetch(sb)
        if (!is.null(sb_dat)) out_list[[length(out_list) + 1]] <- sb_dat
      }
    } else if (!is.null(dat_batch)) {
      out_list[[length(out_list) + 1]] <- dat_batch
    } else {
      message('Skipping batch ', i, ' due to repeated failures')
    }
  }

  if (length(out_list) == 0) stop('No data fetched from SDA')

  # Combine results, ensuring consistent column set
  dat <- do.call(rbind, lapply(out_list, function(x) { x[] <- lapply(x, function(y) if(is.factor(y)) as.character(y) else y); x }))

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
