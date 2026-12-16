#' @importFrom dplyr collect
NULL

#' Collect a lazy RCDF table into a data frame
#'
#' Materialises a lazy \code{rcdf_tbl_db} DuckDB-backed table into a regular
#' R data frame, optionally applying the variable labels and value labels stored
#' in the table's metadata dictionary.
#'
#' @param data A lazy \code{rcdf_tbl_db} object (returned by
#'   \code{\link{read_rcdf}} with \code{lazy = TRUE}), or any object supported
#'   by \code{dplyr::collect()}.
#' @param ... Additional arguments passed to \code{dplyr::collect()}.
#'
#' @returns A \code{tibble} with all rows materialised. If the table carries a
#'   metadata dictionary, variable labels and value labels are applied via
#'   \code{\link{add_metadata}} before returning.
#' @export
#'
#' @examples
#' dir <- system.file("extdata", package = "rcdf")
#' rcdf_path <- file.path(dir, "mtcars.rcdf")
#' prv_key <- file.path(dir, "sample-private-key-pw.pem")
#'
#' \dontrun{
#' result <- read_rcdf(path = rcdf_path, decryption_key = prv_key,
#'                     password = "1234", lazy = TRUE)
#' df <- collect(result$mtcars)
#' class(df)  # "tbl_df"
#' }
collect <- function(data, ...) { UseMethod('collect') }


#' @rdname collect
#' @export
collect.rcdf_tbl_db <- function(data, ...) {

  if (!DBI::dbIsValid(dbplyr::remote_con(data))) {
    stop("The DuckDB connection behind this lazy table is closed. All tables from one ",
         "`read_rcdf(lazy = TRUE)` call share one connection, so closing it closes them all, ",
         "and lazy tables do not survive an R restart. Read the file again.", call. = FALSE)
  }

  metadata <- attributes(data)$metadata
  attr(data, 'metadata') <- NULL
  class(data) <- setdiff(class(data), "rcdf_tbl_db")

  collected <- dplyr::collect(data)
  if (!is.null(metadata)) add_metadata(collected, metadata) else collected
}

# rcdf's collect() masks dplyr's when attached later; pass everything else through.
#' @rdname collect
#' @export
collect.default <- function(data, ...) dplyr::collect(data, ...)



#' Encrypt string using RSA
#'
#' @param x A character of length 1
#' @param pub_key A public key object or .pem file
#'
#' @returns Encrypted base64-encoded string
#' @export
#'
#' @examples
#' dir <- system.file("extdata", package = "rcdf")
#' pub_key <- file.path(dir, 'sample-public-key.pem')
#' encrypt_string('hello', pub_key)

encrypt_string <- function(x, pub_key) {
  if (!inherits(pub_key, c("key", "pubkey"))) pub_key <- openssl::read_pubkey(pub_key)
  check_rsa_key(pub_key)
  x |>
    serialize(connection = NULL) |>
    openssl::rsa_encrypt(pubkey = pub_key) |>
    openssl::base64_encode()
}


#' Decrypt string using RSA
#'
#' @param x Encrypted base64-encoded string
#' @param prv_key A private key object or .pem file
#' @param password Password of the private key (ignored when \code{prv_key} is a key object)
#'
#' @returns A decrpyted character of length 1
#' @export
#'
#' @examples
#' dir <- system.file("extdata", package = "rcdf")
#' pub_key <- file.path(dir, 'sample-public-key.pem')
#' prv_key <- file.path(dir, 'sample-private-key.pem')
#' x <- encrypt_string('hello', pub_key)
#' decrypt_string(x, prv_key = prv_key, password = '1234')

decrypt_string <- function(x, prv_key, password = NULL) {

  key <- read_private_key(prv_key, password)
  check_rsa_key(key)

  x |>
    openssl::base64_decode() |>
    openssl::rsa_decrypt(key) |>
    unserialize_string()
}

check_rsa_key <- function(key) {
  if (!inherits(key, "rsa")) {
    stop("This needs an RSA key; an ML-KEM key cannot be used here.", call. = FALSE)
  }
}

# unserialize() for bytes that come from an archive. Anyone with the public key
# can craft them, and on R < 4.4 unserializing a promise runs code
# (CVE-2024-27322). Only a plain character vector (type 16, no attributes) passes.
unserialize_string <- function(x) {
  int_at <- function(i) readBin(x[i:(i + 3)], "integer", size = 4, endian = "big")
  ok <- length(x) >= 18 && identical(x[1:2], charToRaw("X\n"))
  if (ok) {
    version <- int_at(3)
    flags_at <- if (version == 3L) 19 + int_at(15) else 15
    ok <- version %in% 2:3 && length(x) >= flags_at + 3 && int_at(flags_at) == 16L
  }
  if (!ok) stop("Unexpected content in encrypted RCDF key; refusing to load it.", call. = FALSE)
  unserialize(x)
}



