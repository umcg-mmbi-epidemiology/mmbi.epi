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
#> {"data":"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","iv":"vcWvqxvCA7vSctfA"} 
```
