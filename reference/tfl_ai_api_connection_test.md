# Try an AI API connection

Sends one short message ("Reply with OK.") to the connection and says
what came back (spec 6-6-2-4). It costs a few tokens. On failure it
stops, saying where (6-6-2-4-1): no key, auth refused (HTTP 401 / 403),
model not found, no network – or the service still busy after the
retries (6-6-1-13).

## Usage

``` r
tfl_ai_api_connection_test(name)
```

## Arguments

- name:

  The connection's name.

## Value

A list: `name`, `kind`, `auth_ok` (`TRUE`), `key_where`, `model` (the
model that answered), `seconds`, `input_tokens`, `output_tokens`,
`reply` (its text).

## Examples

``` r
if (FALSE) { # \dontrun{
# sends a request (with your key)
tfl_ai_api_connection_save("claude", "anthropic")
tfl_ai_api_connection_test("claude")
} # }
```
