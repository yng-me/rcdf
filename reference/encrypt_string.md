# Encrypt string using RSA

Encrypt string using RSA

## Usage

``` r
encrypt_string(x, pub_key)
```

## Arguments

- x:

  A character of length 1

- pub_key:

  A public key object or .pem file

## Value

Encrypted base64-encoded string

## Examples

``` r
dir <- system.file("extdata", package = "rcdf")
pub_key <- file.path(dir, 'sample-public-key.pem')
encrypt_string('hello', pub_key)
#> [1] "SzpTykb1IfcIkthV4evf7uGxnqVF31wtwWIOt6HadbC2wJNYqVSb2HovvST3YQgbhMATqyYB6Rm/gXBYTu309glHirfW8bKN4tunYCfR/Xc+KvpvWy4TKTCWSzF2S0yfaP5nfRnmmCoFRcdLAc1XITqUjBLdzZqpPjs7+JCWmSuavtm/JE3i4KwQOXYnwwOeD1o2dJhXw/rp/K4Qa5uEJe62wqDT4mBwOjMkKv1Jvg8iJvmvvmD7Z0VviHMpc3Nd4gCfg+doaa3AXZvffi7DGMtPSf6DA0VgPBxXOPtS7fPUI3CzKq2oUtUrrByrrirBFDgaOv19eRDLSJwrm0uIng=="
```
