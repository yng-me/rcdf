mock_data <- function() as_rcdf(list(a = data.frame(x = 1:3, y = c("p", "q", "r"))))

test_that("generate_keys makes an ML-KEM-768 key pair by default", {
  skip_if_no_mlkem()
  dir <- withr::local_tempdir()
  pub <- generate_keys(dir, password = "pw")
  prv <- openssl::read_key(file.path(dir, "private-key.pem"), password = "pw")
  expect_true(inherits(openssl::read_pubkey(pub), "mlkem"))
  expect_equal(as.list(prv)$data$variant, "ML-KEM-768")
})

test_that("write_rcdf and read_rcdf round-trip with an ML-KEM key pair", {
  skip_if_no_mlkem()
  dir <- withr::local_tempdir()
  pub <- generate_keys(dir, password = "pw")
  path <- file.path(dir, "d.rcdf")

  write_rcdf(mock_data(), path, pub_key = pub)

  meta <- get_attrs(path)
  expect_null(meta$key)
  expect_equal(meta$wrapped_key$algorithm, "ML-KEM-768")

  out <- read_rcdf(path, decryption_key = file.path(dir, "private-key.pem"), password = "pw")
  expect_equal(out$a$x, 1:3)
  expect_equal(out$a$y, c("p", "q", "r"))

  # Key objects work too
  key <- openssl::mlkem_keygen()
  write_rcdf(mock_data(), path, pub_key = key$pubkey)
  expect_equal(read_rcdf(path, decryption_key = key)$a$x, 1:3)
})

test_that("the ML-KEM sample keys open an archive", {
  skip_if_no_mlkem()
  dir <- system.file("extdata", package = "rcdf")
  path <- withr::local_tempfile(fileext = ".rcdf")
  write_rcdf(mock_data(), path, pub_key = file.path(dir, "sample-mlkem-public-key.pem"))
  out <- read_rcdf(path, decryption_key = file.path(dir, "sample-mlkem-private-key.pem"), password = "1234")
  expect_equal(out$a$x, 1:3)
})

test_that("an ML-KEM archive refuses an RSA key and a different ML-KEM key", {
  skip_if_no_mlkem()
  path <- withr::local_tempfile(fileext = ".rcdf")
  write_rcdf(mock_data(), path, pub_key = openssl::mlkem_keygen()$pubkey)

  expect_error(read_rcdf(path, decryption_key = openssl::rsa_keygen()), "needs an ML-KEM private key")
  expect_error(read_rcdf(path, decryption_key = openssl::mlkem_keygen()), "wrong private key")
})

test_that("an RSA archive refuses an ML-KEM key", {
  skip_if_no_mlkem()
  path <- withr::local_tempfile(fileext = ".rcdf")
  write_rcdf(mock_data(), path, pub_key = openssl::rsa_keygen()$pubkey)
  expect_error(read_rcdf(path, decryption_key = openssl::mlkem_keygen()), "needs an RSA key")
})

test_that("merge_rcdf moves an RSA archive to ML-KEM", {
  skip_if_no_mlkem()
  dir <- withr::local_tempdir()
  rsa <- openssl::rsa_keygen()
  src <- file.path(dir, "src.rcdf")
  write_rcdf(mock_data(), src, pub_key = rsa$pubkey)

  kem <- openssl::mlkem_keygen()
  dst <- file.path(dir, "dst.rcdf")
  merge_rcdf(src, rsa, NULL, dst, pub_key = kem$pubkey)

  expect_false(is.null(get_attrs(dst)$wrapped_key))
  expect_equal(read_rcdf(dst, decryption_key = kem)$a$x, 1:3)
})

test_that("encrypt_string and decrypt_string refuse ML-KEM keys", {
  skip_if_no_mlkem()
  key <- openssl::mlkem_keygen()
  expect_error(encrypt_string("x", key$pubkey), "needs an RSA key")
  rsa <- openssl::rsa_keygen()
  expect_error(decrypt_string(encrypt_string("x", rsa$pubkey), key), "needs an RSA key")
})

test_that("an unknown wrapping algorithm asks to update rcdf", {
  meta <- list(wrapped_key = list(algorithm = "FUTURE-KEM", kem_ciphertext = "", iv = "", tag = "", ciphertext = ""))
  expect_error(decrypt_key(meta, openssl::rsa_keygen()), "Update rcdf")
})

test_that("ML-KEM without OpenSSL 3.5 stops instead of falling back to RSA", {
  local_mocked_bindings(mlkem_available = function() FALSE)
  dir <- withr::local_tempdir()
  expect_error(generate_keys(dir), "OpenSSL 3.5")
  expect_false(file.exists(file.path(dir, "public-key.pem")))
  expect_true(file.exists(generate_keys(dir, algorithm = "RSA")))
})
