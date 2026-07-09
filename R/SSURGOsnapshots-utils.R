#' Download Snapshot Asset
#'
#' @param snapshot_id Character. The ID of the snapshot.
#' @param fy Numeric. Fiscal year.
#' @param repo Character. GitHub repository. Default: `"brownag/SSURGOsnapshots"`.
#' @param force Logical. Force redownload even if cached. Default: `FALSE`.
#' @return Data frame. From the downloaded CSV.
#' @importFrom utils unzip
#' @export
download_snapshot_asset <- function(snapshot_id, fy, repo = "brownag/SSURGOsnapshots", force = FALSE) {
  if (!requireNamespace("gh", quietly = TRUE)) {
    stop("Package 'gh' is required. Install with install.packages('gh')")
  }
  
  # Cache directory
  cache_dir <- file.path(tools::R_user_dir("SSURGOsnapshots", "cache"), sprintf("FY%s", fy))
  if (!dir.exists(cache_dir)) {
    dir.create(cache_dir, recursive = TRUE)
  }
  
  csv_file <- file.path(cache_dir, sprintf("%s-FY%s.csv", snapshot_id, fy))
  metadata_file <- file.path(cache_dir, "metadata.json")
  
  # Get release info
  releases <- gh::gh("GET /repos/{repo}/releases", repo = repo)
  tag <- sprintf("FY%s", fy)
  release <- releases[sapply(releases, function(x) x$tag_name == tag)]
  if (length(release) == 0) {
    stop("No release found for ", tag)
  }
  release <- release[[1]]
  current_commit <- release$target_commitish
  
  # Check if we need to redownload
  needs_download <- force || !file.exists(csv_file) || !file.exists(metadata_file)
  if (!needs_download && file.exists(metadata_file)) {
    cached_metadata <- jsonlite::fromJSON(metadata_file)
    needs_download <- cached_metadata$commit != current_commit
  }
  
  if (needs_download) {
    # Download and extract
    asset <- release$assets[sapply(release$assets, function(x) grepl("ssurgo-snapshot", x$name))][[1]]
    if (is.null(asset)) {
      stop("No asset found for snapshot")
    }
    temp_zip <- tempfile(fileext = ".zip")
    download.file(asset$browser_download_url, temp_zip)
    
    # Clear cache if force or commit changed
    if (force || (exists("cached_metadata") && !is.null(cached_metadata) && cached_metadata$commit != current_commit)) {
      unlink(list.files(cache_dir, full.names = TRUE), recursive = TRUE)
    }
    
    # Extract to cache dir
    unzip(temp_zip, exdir = cache_dir)
    
    # Save metadata
    metadata <- list(commit = current_commit, downloaded_at = Sys.time())
    jsonlite::write_json(metadata, metadata_file, auto_unbox = TRUE)
    
    # Clean up
    unlink(temp_zip)
  }
  
  # Read the CSV
  read.csv(csv_file, stringsAsFactors = FALSE)
}

#' Fiscal Year from Date
#'
#' @param current_date Date. The date to calculate fiscal year for. Default: `Sys.Date()`.
#' @param fy_start_date Character. The start date of fiscal year in MM-DD format. Default: `"2000-10-01"`.
#' @return Numeric. The fiscal year.
#' @export
fiscal_year_from_date <- function(
    current_date = Sys.Date(), 
    fy_start_date = "2000-10-01"
) {
  current_date <- as.Date(current_date)
  d0 <- as.Date(fy_start_date)
  fy <- as.numeric(format(current_date, "%Y"))
  
  if (format(current_date, "%m%d") >= format(d0, "%m%d")) {
    fy <- fy + 1
  }
  fy
}

#' Fetch coecoclass data in batches by areasymbol
#'
#' Helper to iterate over a vector of areasymbols in batches and call
#' soilDB::get_SDA_coecoclass for each batch, combining results robustly.
#'
#' @param areasymbols Character vector of areasymbols.
#' @param batch_size Integer. Number of areasymbols per batch.
#' @return data.frame Combined results from get_SDA_coecoclass calls.
#' @keywords internal
fetch_coecoclass_batches <- function(areasymbols, batch_size = 20) {
  if (length(areasymbols) == 0) stop('No areasymbols provided')
  areasymbols <- unique(as.character(areasymbols))
  batches <- split(areasymbols, ceiling(seq_along(areasymbols) / batch_size))
  out_list <- list()

  attempt_fetch <- function(b) {
    tryCatch({
      soilDB::get_SDA_coecoclass(areasymbols = b, method = 'none')
    }, error = function(e) {
      message('Batch fetch failed: ', e$message)
      NULL
    })
  }

  for (i in seq_along(batches)) {
    batch <- batches[[i]]
    message(sprintf('Fetching batch %d/%d (n=%d areasymbols)', i, length(batches), length(batch)))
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
  # Combine and coerce factors once
  combined <- do.call(rbind, out_list)
  combined[] <- lapply(combined, function(x) if (is.factor(x)) as.character(x) else x)
  combined
}