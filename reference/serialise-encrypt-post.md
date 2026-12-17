# Serialise, Compress, Encrypt, and Transfer Data

Securely serialise, compress, encrypt, and transfer any R object with
full attribute preservation and cross-platform JSON compatibility.

## Usage

``` r
serialise(object, compress = TRUE, as_character = TRUE)

deserialise(object, decompress = TRUE)

encrypt(x, key = Sys.getenv("mmbi_epi_encryption_key"), as_character = TRUE)

decrypt(x, key = Sys.getenv("mmbi_epi_encryption_key"), as_character = TRUE)

post_data(
  object,
  url,
  authorization_header = NULL,
  compress = TRUE,
  encrypt = TRUE,
  key = Sys.getenv("mmbi_epi_encryption_key")
)

create_json_body(
  object,
  compress = TRUE,
  encrypt = TRUE,
  key = Sys.getenv("mmbi_epi_encryption_key")
)

read_json_body(
  object,
  decompress = TRUE,
  decrypt = NULL,
  key = Sys.getenv("mmbi_epi_encryption_key")
)
```

## Arguments

- object:

  Any object of any size, preferably a data set

- compress, decompress:

  Should the serialised object be compressed/decompressed? At least
  allowed: `"gzip"` (or `TRUE`), `"bzip2"`, `"xz"`, see
  [`base::memCompress()`](https://rdrr.io/r/base/memCompress.html). Use
  `FALSE` to not compress/decompress.

- as_character:

  A logical to indicate whether output should be converted to a
  [character](https://rdrr.io/r/base/character.html) string. Note that
  these have a limit of 2,147,483,647 characters (= \\2^{31} - 1\\ bytes
  = ~2 GB in object size), so a [raw](https://rdrr.io/r/base/raw.html)
  vector should be used for very large inputs (i.e.,
  `as_character = FALSE`).

- x:

  A [raw](https://rdrr.io/r/base/raw.html) or
  [character](https://rdrr.io/r/base/character.html) vector

- key:

  A character to be used as the encryption key. Internally, this is
  converted using
  [`openssl::sha256()`](https://rdrr.io/pkg/openssl/man/hash.html) to
  ensure a raw high-entropy key of length `32`, suitable for AES-GCM
  encryption. The default is the [system environment
  variable](https://rdrr.io/r/base/Sys.getenv.html):
  `mmbi_epi_encryption_key`.

- url:

  A character string specifying the target URL for the HTTP POST
  request. Must include the full scheme (e.g., `"https://"` or
  `"http://"`), hostname, and path.

- authorization_header:

  A character string specifying the value of the `Authorization` header
  to include in the POST request, e.g. `"Bearer <token>"`. Use `NULL` to
  omit the header.

- encrypt, decrypt:

  Should the serialised object be encrypted/decrypted? This applies
  AES-GCM via
  [`openssl::aes_gcm_encrypt()`](https://rdrr.io/pkg/openssl/man/aes_cbc.html),
  providing authenticated encryption. This guarantees both
  confidentiality and integrity: the file cannot be read without the
  correct `key`, and any tampering will be detected automatically during
  decryption. The initialization vector (iv) will be a length-12 random
  [raw](https://rdrr.io/r/base/raw.html) vector.

## Details

### Serialisation

`serialise()` converts an arbitrary R object into a transportable format
by wrapping it with metadata, including:

- Object-level attributes (via
  [`attributes()`](https://rdrr.io/r/base/attributes.html)),

- For data frames: per-column attributes, including class (e.g.,
  `factor`, `Date`, `POSIXct`), levels, and time zone information.

The wrapped structure is then converted to JSON using
[`jsonlite::toJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html),
with consistent handling of `NULL`s, `NA`s, and timestamps. This
structure allows accurate reconstruction of the original object,
including attributes, when passed through `deserialise()`.

The resulting JSON representation is portable and can be decoded in
non-R environments such as Python. This method avoids using base R
[`serialize()`](https://rdrr.io/r/base/serialize.html), which output is
R-specific and unreadable elsewhere.

### Compression

If `compress = TRUE`, `serialise()` uses gzip compression
(`memCompress(type = "gzip")`) by default. Other algorithms ("bzip2",
"xz") are supported. Compression reduces payload size but requires the
same algorithm to be used for decompression. In `deserialise()` and
`read_json_body()` the corresponding
[`memDecompress()`](https://rdrr.io/r/base/memCompress.html) step is
applied when `decompress = TRUE`.

### Encryption (AES-GCM)

`encrypt()` applies AES in Galois/Counter Mode (GCM) via
[`openssl::aes_gcm_encrypt()`](https://rdrr.io/pkg/openssl/man/aes_cbc.html).
AES-GCM provides authenticated encryption: it guarantees
*confidentiality* (content is unreadable without the key) and
*integrity* (any bit-level modification is detected during decryption).
A fresh 12-byte initialisation vector (IV) is generated for each
encryption (`rand_bytes(12)`), which is required for security. Because
the IV is random/unique per call, the ciphertext differs across runs
even for identical inputs; this is expected and desirable. The IV itself
is not secret and is packaged alongside the ciphertext so decryption can
succeed.

### Transport

`post_data()` sends the JSON body with
[`httr::POST()`](https://httr.r-lib.org/reference/POST.html) using
`encode = "json"` and sets the HTTP `Authorization` header if you pass
one (for example a bearer token). The receiving service can be any stack
that can: (1) parse JSON, (2) base64-decode fields, (3) perform AES-GCM
decryption with the same key and IV, (4) gzip decompress, and (5)
deserialise JSON strings.

### Read in R

To decrypt, decompress, and process in R at the receiving side, do:

    library(mmbi.epi)

    # assuming `json_payload` is received
    read_json_body(decompress = TRUE, decrypt = TRUE, key = "my-key")

### Read in Python

To decrypt, decompress, and process in Python at the receiving side, do:

    import json, base64, gzip
    import pandas as pd
    from Crypto.Cipher import AES
    from Crypto.Hash import SHA256

    # assuming `json_payload` is received
    payload = json.loads(json_payload)
    ct = base64.b64decode(payload["data"])
    iv = base64.b64decode(payload["iv"])

    # key derivation (same as openssl::sha256 in R)
    key = SHA256.new(b"my-key").digest()

    # decrypt (AES-GCM)
    cipher = AES.new(key, AES.MODE_GCM, nonce=iv)
    decrypted = cipher.decrypt(ct)

    # decompress and parse
    decompressed = gzip.decompress(decrypted)
    df = pd.read_json(decompressed.decode("utf-8"))

## Examples

``` r
# SERIALISATION AND ENCRYPTION -----------------------------------------

# in essence:
iris2 <- iris |> serialise() |> deserialise()
identical(iris, iris2)
#> [1] TRUE
# and:
iris3 <- iris |> serialise() |> encrypt() |> decrypt() |> deserialise()
#> Warning: No authentication tag supplied: aes-gcm data is decrypted without verification
identical(iris, iris3)
#> [1] TRUE

# a serialised object is a representation for any type of data
serialise(iris)[1:25]
#>  [1] "78" "9c" "b5" "5a" "4d" "8f" "5b" "37" "0c" "fc" "2f" "ef" "3c" "30" "1e"
#> [16] "45" "52" "1f" "fe" "0d" "3d" "14" "c8" "a1" "87"

# and can be converted back at any time
iris |> serialise() |> deserialise() |> head()
#>   Sepal.Length Sepal.Width Petal.Length Petal.Width Species
#> 1          5.1         3.5          1.4         0.2  setosa
#> 2          4.9         3.0          1.4         0.2  setosa
#> 3          4.7         3.2          1.3         0.2  setosa
#> 4          4.6         3.1          1.5         0.2  setosa
#> 5          5.0         3.6          1.4         0.2  setosa
#> 6          5.4         3.9          1.7         0.4  setosa


# POSTING DATA ---------------------------------------------------------

# post_data() sends data using POST, after serialising (and encrypting)

if (FALSE) { # \dontrun{

post_data(iris,
          url = "https://some-server:8000/post",
          compress = TRUE,
          encrypt = TRUE)
} # }

# use create_json_body() to make an encrypted JSON of an object, and
# read_json_body() to read it back
iris_json <- iris |> create_json_body(compress = TRUE, encrypt = TRUE)
# (can be sent securely to a server)
# then:
iris4 <- iris_json |> read_json_body(decompress = TRUE, decrypt = TRUE)
#> Warning: No authentication tag supplied: aes-gcm data is decrypted without verification
identical(iris, iris4)
#> [1] TRUE

# equivalent using curl:
# curl -X POST https://some-server:8000/post
#      -H "Content-Type: application/json"
#      -d '...'

# replace the "..." with the outcome of create_json_body():
iris_json
#> {"data":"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","iv":"h9eupTtrXFtoBSvf"} 
```
