# ML-KEM key wrapping (docs/adr/0001-ml-kem-key-wrapping.md). The data key is
# AES-256-GCM encrypted under the ML-KEM shared secret and stored in
# metadata.json as `wrapped_key`. RSA archives keep using `key` (see decrypt_key()).

mlkem_available <- function() isTRUE(openssl::openssl_config()$mlkem)

check_mlkem <- function() {
  if (!mlkem_available()) {
    stop(
      "ML-KEM keys need OpenSSL 3.5 or newer, but the openssl package here uses ",
      openssl::openssl_config()$version, ". Update OpenSSL and reinstall the openssl ",
      "package, or create RSA keys with `generate_keys(algorithm = \"RSA\")`.",
      call. = FALSE
    )
  }
  invisible()
}

is_mlkem_key <- function(key) inherits(key, "mlkem")

# `data_key` is the base64 string write_rcdf() generates.
wrap_key_mlkem <- function(data_key, pubkey) {
  check_mlkem()
  kem <- openssl::kem_encapsulate(pubkey)
  sealed <- openssl::aes_gcm_encrypt(charToRaw(data_key), key = kem$secret)
  list(
    algorithm = as.list(pubkey)$data$variant,
    kem_ciphertext = openssl::base64_encode(kem$ciphertext),
    iv = openssl::base64_encode(attr(sealed, "iv")),
    tag = openssl::base64_encode(attr(sealed, "tag")),
    ciphertext = openssl::base64_encode(as.vector(sealed))
  )
}

# Returns the data key as list(key, value), like decrypt_key() does for RSA.
unwrap_key_mlkem <- function(wrapped, prv_key, password = NULL) {

  if (!is.character(wrapped$algorithm) || !startsWith(wrapped$algorithm, "ML-KEM-")) {
    stop(
      "This archive's key is wrapped with '", format(wrapped$algorithm),
      "', which this version of rcdf cannot read. Update rcdf.",
      call. = FALSE
    )
  }

  check_mlkem()

  key <- read_private_key(prv_key, password)
  if (!is_mlkem_key(key)) {
    stop("This archive needs an ML-KEM private key, not an RSA key.", call. = FALSE)
  }

  b64 <- function(x) openssl::base64_decode(wrapped[[x]])

  # A wrong ML-KEM key still decapsulates (to a random secret); GCM then fails.
  data_key <- tryCatch({
    secret <- openssl::kem_decapsulate(b64("kem_ciphertext"), key)
    openssl::aes_gcm_decrypt(b64("ciphertext"), key = secret, iv = b64("iv"), tag = b64("tag"))
  }, error = function(e) {
    stop("Could not unlock this archive: wrong private key, or the archive is damaged.", call. = FALSE)
  })

  list(key = "key256base64", value = rawToChar(data_key))
}

# A key object or a path to a PEM file, with an optional password.
read_private_key <- function(prv_key, password = NULL) {
  if (inherits(prv_key, "key")) return(prv_key)
  if (is.null(password)) openssl::read_key(prv_key) else openssl::read_key(prv_key, password = password)
}
