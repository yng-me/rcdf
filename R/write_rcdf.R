#' Write data to RCDF format
#'
#' This function writes data to an RCDF (Reusable Data Container Format) archive. It encrypts the data using AES, generates metadata,
#' and then creates a zip archive containing both the encrypted Parquet files and metadata. The function supports the inclusion of
#' metadata such as system information and encryption keys.
#'
#' @param data A list of data frames or tables to be written to RCDF format. Each element of the list represents a record.
#'   An element may be a lazy table on a DuckDB connection (e.g. from \code{dplyr::tbl()} or
#'   \code{read_rcdf(lazy = TRUE)}); it is streamed to the archive by DuckDB without being
#'   collected into R, so it can be larger than memory. Lazy tables on other databases are
#'   collected first. See \code{\link{write_parquet}} for the effect on the source connection.
#' @param path The path where the RCDF file will be written. The file will be saved with a \code{.rcdf} extension if not already specified.
#' @param pub_key The recipient's public key (an ML-KEM or RSA key object, or a path to its \code{.pem} file), used to encrypt the archive's data key. See [generate_keys()].
#' @param ... Additional arguments passed to helper functions if needed.
#' @param metadata A list of metadata to be included in the RCDF file. Recognised fields:
#'   \code{dictionary} (a data frame, or a path to a .json/.csv/.xlsx/.parquet file),
#'   \code{primary_key} (a data frame with \code{file} and \code{pk_field_name}),
#'   \code{meta}, \code{area_names}, \code{summary_statistics}, and
#'   \code{created_at} (keeps an original creation time, e.g. when re-writing or
#'   merging; the write time is then stored as \code{updated_at}).
#' @param ignore_duplicates A \code{logical} flag. If \code{TRUE}, a warning is issued when duplicates are found. If \code{FALSE}, the function stops with an error.
#'
#' @return NULL. The function writes the data to a \code{.rcdf} file at the specified path.
#' @export
#'
#' @examples
#' \dontrun{
#' # Example usage of writing an RCDF file
#'
#' rcdf_data <- rcdf_list()
#' rcdf_data$mtcars <- mtcars
#'
#' dir <- system.file("extdata", package = "rcdf")
#'
#' temp_dir <- tempdir()
#'
#' write_rcdf(
#'   data = rcdf_data,
#'   path = file.path(temp_dir, "mtcars.rcdf"),
#'   pub_key = file.path(dir, 'sample-public-key.pem')
#' )
#'
#' write_rcdf(
#'   data = rcdf_data,
#'   path = file.path(temp_dir, "mtcars-pw.rcdf"),
#'   pub_key = file.path(dir, 'sample-public-key-pw.pem')
#' )
#'
#' unlink(file.path(temp_dir, "mtcars.rcdf"), force = TRUE)
#' unlink(file.path(temp_dir, "mtcars-pw.rcdf"), force = TRUE)
#' }


write_rcdf <- function(data, path, pub_key, ..., metadata = list(), ignore_duplicates = TRUE) {

  # Private staging dir: a shared tempdir() would let leftovers from an earlier
  # failed write get packed into this archive.
  dir_temp <- tempfile("rcdf_")
  on.exit(unlink(dir_temp, recursive = TRUE, force = TRUE), add = TRUE)

  key_uuid <- generate_uuid()
  key_pub <-  openssl::read_pubkey(pub_key)
  key <- openssl::base64_encode(openssl::aes_keygen(32))

  pq_files <- write_rcdf_parquet(
    data = data,
    path = rcdf_lineage_dir(dir_temp),
    encryption_key = key,
    primary_key = metadata$primary_key,
    ignore_duplicates = ignore_duplicates
  )

  md5 <- tools::md5sum(pq_files)
  checksum <- data.frame(
    file = basename(names(md5)),
    value = unname(md5),
    stringsAsFactors = FALSE
  )

  if(!is.null(metadata$primary_key)) {
    # Checksum rows are keyed "<record>.parquet"; accept either form from the caller.
    pk <- metadata$primary_key
    pk$file <- paste0(rcdf_record_name(pk$file), ".parquet")
    checksum <- merge(checksum, pk, by = "file", all.x = TRUE)
  }

  dictionary <- NULL

  # length(): merge_rcdf() passes an empty list() when its sources had no dictionary.
  if(length(metadata$dictionary) > 0) {

    if(is.character(metadata$dictionary)) {
      dictionary <- read_metadata(metadata$dictionary)
    } else {
      dictionary <- metadata$dictionary
    }

    missing_cols <- setdiff(c("variable_name", "label", "type"), names(dictionary))
    if (length(missing_cols) > 0) {
      stop("`metadata$dictionary` is missing required column(s): ",
           paste(missing_cols, collapse = ", "), call. = FALSE)
    }
  }

  meta <- NULL
  area_names <- NULL
  if(!is.null(metadata$meta)) {
    meta <- metadata$meta
  }
  if(!is.null(metadata$area_names)) {
    area_names <- metadata$area_names
  }

  summary_statistics <- NULL
  if(!is.null(metadata$summary_statistics)) {
    summary_statistics <- metadata$summary_statistics
  }

  # UTC, so times from machines in different zones compare correctly (merge_rcdf keeps the earliest).
  current_time <- format(Sys.time(), "%Y-%m-%d %H:%M:%S UTC", tz = "UTC")

  meta <- list(
    log_id = key_uuid,
    created_at = current_time,
    meta = meta,
    area_names = area_names,
    summary_statistics = summary_statistics,
    dictionary = dictionary,
    ignore_duplicates = ignore_duplicates,
    pc_os = get_pc_metadata('pc_os'),
    pc_os_release_date = get_pc_metadata('pc_os_release_date'),
    pc_os_version = get_pc_metadata('pc_os_version'),
    pc_hardware = get_pc_metadata('pc_hardware'),
    version = as.character(utils::packageVersion('rcdf')),
    checksum = checksum
  )

  # Assigned, not built into list(): a NULL field would be written as {}.
  if (is_mlkem_key(key_pub)) {
    meta$wrapped_key <- wrap_key_mlkem(key, key_pub)
  } else {
    meta$key <- encrypt_string(key, pub_key = key_pub)
  }

  if(!is.null(metadata$created_at)) {
    meta$created_at <- metadata$created_at
    meta$updated_at <- current_time
  }

  if(!grepl('\\.rcdf$', path)) { path <- paste0(path, '.rcdf') }

  pack_rcdf(dir_temp, meta, path)

  return(data)

}
