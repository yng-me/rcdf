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
#> [1] "sEKQf5U/EVoQq4qSXtbmhPyBjH0bXSN1Cp2pgY1yiZWiJxAklZHvAY57V4U1hsngpdDKDmiMw2C9K8nqWznWQvu9xSx6dFmpAcdZ+XW+2im/qOzA6ntgcSqj9HlKqaXa4Z4FQsrYAO2JrMNyJwKBmXgjCjw/IMIHYYCQbKgtQG/gNcHvos7qFW2Z2JRftEJF55rmcDAgb1x6sTNP5gvO6zUrHa+i+NQgudcQUQ+0pn8qfJHLdLcs69KzceaSMiBCzeZqGecsQJ3XBP/adDdGXBguZYLBumIdR8SsPf/Bw8lLfsrppJmInnBRZQInYDMy51fsCNyA1G/G1fyXCEayKQ=="
```
