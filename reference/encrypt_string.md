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
#> [1] "qsfIJMix8TojUrZ5B5i7M6POYmkVevv/xs5FFDX45JVhhyIHD3+G/FNRCQu7cznNlbZdL67wlnvBtn9k3/c+HZkYt+TEHt9wjZO9UNN+6yM12LunC+a03+8dEz6QbtQM06Mja1dnce0axrxMzlR0q4RqloasDWIgO7K40vhTKOiG6lpNbqnIGTbKHkKOAZ/cr4N1EWitwD2HiD/0QXMCAAw+gxGGXeQscwRQ8U0HNd452Wf/hRXwBRsQdu0qBBSXnSoshFlmS6cNrTiahA2Of7/vT2l/SinnvhbXKUiIWAi5ptt0jImjS8SKKdshUoMUMCsR6I+P35bOhzWC9CDYNQ=="
```
