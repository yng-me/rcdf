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
#> [1] "HFZtFkAFMpdlbe5H0viKCKiPGBa1yZlDlwO1DM+pecNCH0Kif4NEQ+kPcVsbMayIZUT7RW5s/ccBnTjJqT2cY/Xz14tja+U5JXw48ZUa0WaGYs0rlZldVsIYN9g1FQfaCi5Nh1y5Vl8sRclHutYiJaqDuIMobNx3Oybpd1RTIsIACpNtDi0AUDLjS1yx9FO2Ne9SCKdwE6ME8Nu8e6T41X3qQxG5lCQ7ep21KeX4jkO/TSao150Qp8Ap+OPDD1VE6Vk1anFj0lIBrMmClokIQbaU67TM9Tfp8G099YJ6gY/idQyuXwM1WJGyl8EqAatPEEfWhMfMaJUeDgfwxEKuhg=="
```
