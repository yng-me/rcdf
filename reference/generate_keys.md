# Generate a key pair and save it to files

Generates a recipient key pair and saves the public and private keys as
`.pem` files. Pass the public key to
[`write_rcdf()`](https://yng-me.github.io/rcdf/reference/write_rcdf.md)
and the private key to
[`read_rcdf()`](https://yng-me.github.io/rcdf/reference/read_rcdf.md).

## Usage

``` r
generate_keys(
  path,
  ...,
  algorithm = c("ML-KEM-768", "RSA"),
  password = NULL,
  which = "public",
  prefix = NULL
)
```

## Arguments

- path:

  A character string specifying the directory path where the key files
  in `.pem` format should be saved.

- ...:

  Additional arguments passed to
  [`openssl::rsa_keygen()`](https://rdrr.io/pkg/openssl/man/keygen.html),
  such as key size. Only used when `algorithm = "RSA"`.

- algorithm:

  Key type: `"ML-KEM-768"` (default) or `"RSA"`.

- password:

  A character string specifying the password for the private key. If
  `NULL`, the private key will not be encrypted.

- which:

  A character string specifying which key to return. Can be either
  `"public"` or `"private"`. Default is `"public"`.

- prefix:

  A character string used as a prefix for the key file names. Defaults
  to `NULL`, which will result in no prefix.

## Value

A character string representing the file path of the generated key
(either public or private, based on the `which` argument).

## Details

The default, ML-KEM-768, is a post-quantum algorithm (FIPS 203):
archives written with it stay protected even against a future quantum
computer. It needs the openssl package to be linked to OpenSSL 3.5 or
newer (see
[`openssl::openssl_config()`](https://rdrr.io/pkg/openssl/man/openssl_config.html));
rcdf 0.2.2 and older cannot read archives written with it. Use
`algorithm = "RSA"` for keys that work everywhere.

## Examples

``` r
path_to <- tempdir()
if (isTRUE(openssl::openssl_config()$mlkem)) {
  generate_keys(path = path_to, password = "securepassword")
}
#> [1] "/tmp/RtmpEEVu8y/public-key.pem"
generate_keys(path = path_to, algorithm = "RSA", prefix = "rsa")
#> [1] "/tmp/RtmpEEVu8y/rsa-public-key.pem"
```
