skip_if_no_mlkem <- function() {
  skip_if_not(rcdf:::mlkem_available(), "openssl is not linked to OpenSSL >= 3.5 (no ML-KEM)")
}
