# Save, list and delete the AI API's connections

A connection is a name for one way to reach Claude through its API (spec
6-6-2): its kind, endpoint, auth method, model and region. They are kept
in `ai_connections.yml` in the tflplanner home
([`tflplanner_home()`](https://ichirio.github.io/tflplanner/reference/tflplanner_home.md)),
which holds **no key or token**: those are in the OS keyring
([`tfl_ai_api_key_set()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_key_where.md))
or in an environment variable
([`tfl_ai_api_key_where()`](https://ichirio.github.io/tflplanner/reference/tfl_ai_api_key_where.md)).

## Usage

``` r
tfl_ai_api_connection_save(
  name,
  kind,
  model = NULL,
  endpoint = NULL,
  auth = NULL,
  region = NULL,
  ...
)

tfl_ai_api_connections()

tfl_ai_api_connection_delete(name)
```

## Arguments

- name:

  The connection's name: letters, digits, `.`, `_` and `-`. Saving a
  name again replaces that connection.

- kind:

  One of `"anthropic"`, `"bedrock"`, `"bedrock_runtime"`, `"vertex"`,
  `"foundry"`, `"claude_platform_aws"`, `"other"` (spec 6-6-2-1).

- model:

  The model. `NULL`: the kind's default. On Bedrock a `claude-*` ID gets
  the `anthropic.` prefix. `"bedrock_runtime"` has no default: give an
  inference profile ID with a region prefix, as it is.

- endpoint:

  The URL a request is sent to. `NULL`: the kind's. Required for
  `"vertex"`, `"foundry"` and `"other"`.

- auth:

  The auth method (see the table). `NULL`: the kind's first.

- region:

  The region (`"bedrock"`, `"bedrock_runtime"`, `"claude_platform_aws"`:
  required).

- ...:

  Other settings, none of them secret: `workspace_id` (Claude Platform
  on AWS; otherwise `ANTHROPIC_AWS_WORKSPACE_ID` is read); `aws_service`
  (`"bedrock"` or `"bedrock_runtime"` with `auth = "sigv4"`): the
  service name the request is signed with (AWS Signature Version 4),
  e.g. `"bedrock"` or `"bedrock-mantle"`. None: `"bedrock-mantle"` for
  `"bedrock"`, `"bedrock"` for `"bedrock_runtime"`.

## Value

`tfl_ai_api_connection_save()`, `tfl_ai_api_connection_delete()`: the
file, invisibly. `tfl_ai_api_connections()`: a data frame, a row per
connection: `name`, `kind`, `model`, `endpoint`, `auth`, `region`,
`aws_service`, `untested`.

## Details

The kinds:

|  |  |  |  |  |
|----|----|----|----|----|
| `kind` | Endpoint | `auth` | Default model | Key (environment variable) |
| `"anthropic"` | `https://api.anthropic.com/v1/messages` | `"x-api-key"`, `"bearer"` | `claude-opus-5-5` | `ANTHROPIC_API_KEY`; bearer `ANTHROPIC_AUTH_TOKEN` |
| `"bedrock"` | `https://bedrock-mantle.<region>.api.aws/anthropic/v1/messages` | `"bearer"`, `"sigv4"` | `anthropic.claude-opus-5-5` | `AWS_BEARER_TOKEN_BEDROCK`; sigv4 `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` (`AWS_SESSION_TOKEN`) |
| `"bedrock_runtime"` | `https://bedrock-runtime.<region>.amazonaws.com/model/<model>/invoke` | `"bearer"`, `"sigv4"` | given: an inference profile ID with a region prefix | `AWS_BEARER_TOKEN_BEDROCK`; sigv4 `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` (`AWS_SESSION_TOKEN`) |
| `"vertex"` | given | `"bearer"` | `claude-opus-5-5` | keyring only |
| `"foundry"` | given (`https://<resource>.services.ai.azure.com/anthropic/v1/messages`) | `"x-api-key"`, `"bearer"` | `claude-opus-5-5` | `ANTHROPIC_FOUNDRY_API_KEY`; bearer keyring only |
| `"claude_platform_aws"` | `https://aws-external-anthropic.<region>.api.aws/v1/messages` | `"sigv4"` | `claude-opus-5-5` | `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` (`AWS_SESSION_TOKEN`) |
| `"other"` | given | `"x-api-key"`, `"bearer"` | given | `ANTHROPIC_API_KEY`; bearer `ANTHROPIC_AUTH_TOKEN` |

`"bedrock_runtime"` is Amazon Bedrock's older entrance,
`bedrock-runtime` (InvokeModel). Its model is an inference profile ID
**with a region prefix** (`jp.`, `global.`, `us.`, `eu.`, `au.`), e.g.
`jp.anthropic.claude-sonnet-5-5`, typed as it is: a bare `claude-*` or
`anthropic.claude-*` ID is refused there by AWS (HTTP 400), and no
prefix is added. The model goes in the address, not in the body. The
request carries no `fallbacks`, no `anthropic-version` or
`anthropic-beta` header; the connection test sends the version,
`max_tokens` and one message only. There is no token count for this
kind: the dry run's estimate (characters / 3.5) is used.

Only `"anthropic"` is meant to be tested against the live API; the other
kinds are **untested** (the list's `untested` column): their requests
follow the reference, but no request has been sent with them. For Vertex
AI the reference gives no URL, so the URL is yours to give.

## Examples

``` r
old <- options(tflplanner.home = tempfile("tflplanner-home"))
tfl_ai_api_connection_save("claude", "anthropic")
tfl_ai_api_connection_save("relay", "other", model = "claude-sonnet-5-5",
                           endpoint = "https://relay.example.com/v1/messages",
                           auth = "bearer")
tfl_ai_api_connections()
#>     name      kind             model                              endpoint
#> 1 claude anthropic   claude-opus-5-5 https://api.anthropic.com/v1/messages
#> 2  relay     other claude-sonnet-5-5 https://relay.example.com/v1/messages
#>        auth region aws_service untested
#> 1 x-api-key   <NA>        <NA>    FALSE
#> 2    bearer   <NA>        <NA>     TRUE
tfl_ai_api_connection_delete("relay")
#> Warning: Selecting ‘env’ backend. Secrets are stored in environment variables
#> Warning: Selecting ‘env’ backend. Secrets are stored in environment variables
#> Warning: Selecting ‘env’ backend. Secrets are stored in environment variables
#> Warning: Selecting ‘env’ backend. Secrets are stored in environment variables
options(old)
```
