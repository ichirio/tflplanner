# Where an AI API connection's key is, and saving it in the keyring

A key or token is never written to a file (spec 6-6-3-3) and never
shown. `tfl_ai_api_key_where()` says only where it is found: the OS
keyring (the keyring package; service `"tflplanner-ai"`, user name the
connection's name), else the environment variable of the connection's
kind (see
[`tfl_ai_api_connection_save()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_connection_save.md)).

## Usage

``` r
tfl_ai_api_key_where(name)

tfl_ai_api_key_set(name)
```

## Arguments

- name:

  The connection's name.

## Value

`tfl_ai_api_key_where()`: `"keyring"`, `"env"` or `"none"`.
`tfl_ai_api_key_set()`: `"keyring"`, invisibly.

## Details

`tfl_ai_api_key_set()` asks for the key with hidden input (it takes no
value: a key typed into code would stay in the history).

A connection that signs with AWS keys (`auth = "sigv4"`) has three
values: the access key ID, the secret access key and, for temporary keys
(AWS SSO), the session token. `tfl_ai_api_key_set()` asks for the three,
one after another, and saves them as one set, which replaces an older
one as a whole; a long session token is kept in several keyring entries
(Windows Credential Manager takes 2,560 bytes an entry). They are read
from one place: the keyring's set, else the environment variables
`AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` and `AWS_SESSION_TOKEN` –
never some from each. Temporary keys expire: take new ones from the AWS
access portal and save them again.

## Examples

``` r
old <- options(tflplanner.home = tempfile("tflplanner-home"))
tfl_ai_api_connection_save("claude", "anthropic")
tfl_ai_api_key_where("claude")
#> Warning: Selecting ‘env’ backend. Secrets are stored in environment variables
#> [1] "none"
options(old)
```
