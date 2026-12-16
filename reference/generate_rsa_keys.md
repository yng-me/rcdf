# Generate RSA key pair and save to files

**\[deprecated\]**

## Usage

``` r
generate_rsa_keys(path, ..., password = NULL, which = "public", prefix = NULL)
```

## Arguments

- path:

  A character string specifying the directory path where the key files
  in `.pem` format should be saved.

- ...:

  Additional arguments passed to
  [`openssl::rsa_keygen()`](https://rdrr.io/pkg/openssl/man/keygen.html),
  such as key size. Only used when `algorithm = "RSA"`.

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

Use
[`generate_keys()`](https://yng-me.github.io/rcdf/reference/generate_keys.md)
instead, which makes post-quantum ML-KEM keys by default.
`generate_rsa_keys()` is the same as `generate_keys(algorithm = "RSA")`.
