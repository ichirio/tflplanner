# AI connection (API): handover

Branch `proto/ai-screens` (from tflplanner `next`), 2026-12-04/07. This is the
minimum that works end to end: configure a connection, send a request, get a
report definition (SPEC YAML) back, check it with tflspec, send the check's
fix text back, and see the draft in the app. Speed and polish were not goals.
Providers: Anthropic API or Amazon Bedrock, chosen in settings (screen 0).

---

## Part 1 -- for an AI assistant working on this code

### Where things are

| File | What it does |
|---|---|
| `R/ai_http.R` | The transport. `.ai_send(conn, system, messages)` is the one interface. `.ai_body()` builds the body, `.ai_http_req()` the URL + headers + bytes per provider, `.ai_sigv4()` signs for AWS, `.ai_aws_credentials()` is AWS's default chain, `.ai_http_perform()` (blocking) / `.ai_http_start()` + `.ai_http_poll()` (curl multi, polled by the app's timer), `.ai_reply()` reads the answer or the error, `.ai_redact()` removes secrets from any text, `.ai_conn_try()` is the "Try the connection" ping, `.ai_mock_on()` the mock switch. |
| `R/ai_api_run.R` | The request loop (port of `ai-api-check/api_check.py --transfer bedrock`). `.ai_kit_system()` / `.ai_kit_message()` assemble the prompt from the study's AI kit (`ai/`), `.ai_reply_save()` writes the `<file path=...>` blocks (only `spec/outputs/*.yml`, `decisions.md`, `defaults.md`, `questions-end.md`), `.ai_reply_questions()` reads `<questions>`, `.ai_live_check()` runs tflspec's check (`tfl_check_spec()` via `.ai_check_drafts()`, plus `tfl_ai_collect_answers()` refusals), `.ai_live_step()` is the state machine (queued -> sending -> checking -> ok / resend / warning / error). `.ai_usage_log()` writes token usage and cost (no text, no secret). |
| `R/ai_connect.R` | Connections (kinds, defaults, prices), the run state (`.ai_run_new()`, `.ai_run_step()` -- dispatches to `.ai_live_step()` for a live run, else the mock), questions -> `ai/decisions.md`. |
| `R/ai_connect_ui.R` | Screens 0 (AI settings), 2 (Ask the AI), 3's lower tabs, 4's preview card. |
| `R/ai_store.R` | The four settings stores behind `.ai_stores()`: secret (keyring, else environment variable), person (YAML in `tools::R_user_dir("tflplanner", "config")`), study (`ai/connection.yml` until tflspec takes `ai: connection` in study.yml), company (read only). A server swaps them with `options(tflplanner.ai_stores = list(secret =, person =, study =, company =))`. |
| `inst/ai/api_preamble.md` | The text that tells the model it runs through the API (reply format). |
| `tests/testthat/test-ai-http.R` | SigV4 vectors, both providers' requests, credential chain order, redaction, two runs end to end against `ai-mock-server.R` (a local httpuv stand-in started with processx). |
| `tests/manual/ai-bedrock-local.R` | The Bedrock path end to end offline on a real study kit: body + SigV4 through curl to the local stand-in, canned replies (`ai-replies/`, round 0 broken on purpose), tflspec's real check, the resend, the signature recomputed from the wire. |

### Wire details (verified against the official docs on 2026-12-04)

- **Anthropic API**: `POST {base}/v1/messages`, base `https://api.anthropic.com`;
  headers `x-api-key`, `anthropic-version: 2023-06-01`, `content-type: application/json`.
  Body: `model`, `max_tokens`, `system` (blocks), `messages`, `thinking: {type: adaptive}`,
  `output_config: {effort}`.
- **Amazon Bedrock (bedrock-runtime, InvokeModel)**: `POST {base}/model/{modelId}/invoke`,
  base `https://bedrock-runtime.{region}.amazonaws.com`. The model id is URL-encoded once
  in the path (an ARN's `:` and `/` become `%3A` / `%2F`); SigV4 encodes the path again
  (every service but S3). Body = the Messages body **without `model`** and with
  `anthropic_version: "bedrock-2023-05-31"`. Model ids are **inference profile ids**:
  `global.anthropic.claude-sonnet-5-5`, `global.anthropic.claude-opus-5-5`, regional
  `us.` / `eu.` / `jp.` / `au.` (Sonnet 5.5 has no `jp.`; the base id alone fails in most
  regions). An inference profile ARN also works.
  - Auth A, AWS credentials: SigV4, **service name `bedrock`** (not `bedrock-runtime`),
    scope `{date}/{region}/bedrock/aws4_request`; signed headers
    `accept;content-type;host;x-amz-date[;x-amz-security-token]`.
  - Auth B, Bedrock API key: `Authorization: Bearer <key>`, key from
    `AWS_BEARER_TOKEN_BEDROCK` (or the name in the connection's `key_env`).
  - bedrock-runtime does **not** take the top-level `cache_control` (automatic caching):
    the code uses explicit breakpoints only (2 system blocks + the last PDF block).
    No server-side `fallbacks`, no Files API, no Batches. Request limit 20 MB.
- Sources: platform.claude.com `claude-on-amazon-bedrock-legacy`, AWS `API_runtime_InvokeModel`,
  AWS `api-keys-use`; SigV4 vectors from `awslabs/aws-c-auth` tests/aws-signing-test-suite/v4
  (`get-vanilla`, `get-vanilla-with-session-token`, `post-x-www-form-urlencoded`).

### AWS credentials: the chain (`.ai_aws_credentials()`)

1. Environment: `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, `AWS_SESSION_TOKEN`.
2. Web identity (EKS IRSA): `AWS_WEB_IDENTITY_TOKEN_FILE` + `AWS_ROLE_ARN` -> STS
   `AssumeRoleWithWebIdentity` (unsigned call). **Mock-tested only.**
3. Shared config profile: the connection's `aws_profile`, else `AWS_PROFILE`, else `default`;
   static keys in `~/.aws/credentials` / `~/.aws/config` (`AWS_SHARED_CREDENTIALS_FILE`,
   `AWS_CONFIG_FILE`; on Windows `~` is `%USERPROFILE%`), or `credential_process`.
   A profile named on the connection is used alone (1, 2, 4, 5 skipped).
4. Container role: `AWS_CONTAINER_CREDENTIALS_RELATIVE_URI` (169.254.170.2) or `_FULL_URI`,
   with `AWS_CONTAINER_AUTHORIZATION_TOKEN[_FILE]` (ECS, EKS Pod Identity).
5. Instance role: IMDSv2 (PUT token, then role name, then credentials); off with
   `AWS_EC2_METADATA_DISABLED=true`; endpoint `AWS_EC2_METADATA_SERVICE_ENDPOINT`.

Region: the connection's, else `AWS_REGION`, `AWS_DEFAULT_REGION`, else the profile's `region`.

**Not implemented (gaps):** SSO profiles (`sso_session`, `sso_*`) and assumed-role profiles
(`role_arn` + `source_profile`) -- the code stops with a message that says to add
`credential_process = aws configure export-credentials --profile <p> --format process`
to the profile (needs AWS CLI v2; run `aws sso login` first). No credential caching (each
request resolves the chain again; IMDS/container calls are cheap). No refresh of expiring
credentials mid-request.

### Secrets

- Never in a file, the browser, a log, or an error. The person store refuses fields named
  like secrets and values shaped like keys (`.ai_strip_secrets()`, `.ai_secret_like()`).
- `.ai_redact()` runs on every error shown or logged: the request's own secret values plus
  patterns (`sk-ant-...`, `AKIA/ASIA...`, `ABSK...`, `bedrock-api-key-...`, `Bearer ...`,
  `Signature=`, `Credential=`, `x-api-key: ...`).
- The screen shows only "found / not found" for a key (`secret$has()`); `secret$get()` is
  called only by `.ai_http_req()` at send time.

### Mock mode

`options(tflplanner.ai_mock = TRUE)` or environment `TFLPLANNER_AI_MOCK=true`: the secret
store is a mock (reads nothing), the run uses canned replies (`.ai_mock_messages()`), and
the screen shows "Mock mode: nothing is sent". The tests turn it on in
`tests/testthat/setup-ai-mock.R`; the transport tests give their own secret store and
endpoint explicitly. A run with no study folder is always the mock.

### Options (not on any screen)

- `tflplanner.ai_ledger`: a CSV path; every reply's usage is appended (time, run, model,
  effort, request, round, tokens, USD, seconds, stop reason). Same columns as
  `ai-api-check/ledger.csv`.
- `tflplanner.ai_budget_usd`: a live run stops before sending when its cost reaches this.
  (The owner decided on no cost cap on the screen; this is a developer guard.)
- `tflplanner.ai_phase`: the ledger's `phase` column.
- `tflplanner.ai_check_child` (TRUE): the check (and build) after each reply runs in a child
  Rscript (`.ai_check_start()` / `.ai_check_poll()`, processx), so the app stays usable; FALSE
  runs it in the session.
- `tflplanner.ai_retry_base` (5): the first wait in seconds before trying a busy service again.
- `tflplanner.ai_stores`: replace the four stores (server).

### Tests

- `test-ai-http.R` and `test-ai-connect.R` (all pass on 2026-12-04): run
  `testthat::test_dir("tests/testthat", filter = "ai-(http|connect)$", package = "tflplanner", load_package = "installed")`.
  The end-to-end blocks start `ai-mock-server.R` with processx (needs httpuv, in Suggests).
- `tests/manual/ai-bedrock-local.R <study>`: see above. Needs a study with an AI kit.

---

## Part 2 -- for the developer

### What was tested for real, and what only against a stand-in

| Path | How tested |
|---|---|
| Anthropic API, `claude-sonnet-5-5` | **Real**, through the app's R path (`.ai_run_new()` / `.ai_run_step()`), high effort, 5-minute cache, 2 resends at most, the check with build (2026-12-04): **dummy study DMY-001** -- T-AE, T-LB-SUM, T-LB-SHIFT, L-SAE OK first time; T-DM OK first time; F-KM OK first time (`template: {name: km}`); General-conventions ERROR (it bundles the figure 14.2.1 into a table request: see "tflspec-side"). **CDISC Pilot (CDISCPILOT01, public data, SAP text + define.xml as documents)** -- all 8 OK (14-3.02 first time, the others after 1-2 resends), USD 3.72, 20 min. Requests are 250-330 KB (DMY) and 950 KB-1 MB (Pilot); replies 5-105 s, at most 25,604 output tokens; no `max_tokens` stop. "Try the connection": 1.5 s. |
| Bedrock, SigV4 (AWS credentials) | Local stand-in only: body, headers and signature through the full code path (curl on the wire, signature recomputed from what arrived), tflspec's real check and the resend. SigV4 itself matches AWS's published test vectors. **Never sent to AWS.** |
| Bedrock API key (Bearer) | Unit test of the header only. |
| AWS credential chain | Unit tests with stubbed files / HTTP (order, profile, credential_process, container, IMDSv2). |

### What you must verify with your own AWS account

1. Model access in the Bedrock console for the Claude model, and the inference profile id
   your region offers (`aws bedrock list-inference-profiles --region <r>`). Put it in
   "Model (model)" on screen 0, e.g. `global.anthropic.claude-sonnet-5-5` or
   `jp.anthropic.claude-opus-5-5`.
2. "Try the connection" with each auth you will use: environment keys, a profile, the
   instance/container role on your server, a Bedrock API key. Expected: "Connected: ...".
   A 403 `UnrecognizedClientException` / `AccessDeniedException` means credentials or IAM
   (`bedrock:InvokeModel` on the inference profile **and** on the foundation model in each
   region it routes to).
3. That Bedrock accepts the body as sent: `thinking: {type: adaptive}`,
   `output_config: {effort}`, explicit `cache_control` breakpoints, a base64 PDF
   document block. If one is refused (400 ValidationException), the error on screen says
   which field; drop it in `.ai_body()` for `kind == "bedrock"`.
4. Prompt caching works (the run's "cache read" column is non-zero from the 2nd request
   within 5 minutes).
5. A long request does not time out at your proxy / gateway (requests are not streamed; a
   reply can take several minutes). curl's timeout is 30 minutes.
6. Prices: Bedrock prices are typed on screen 0 (USD per million tokens); the built-in ones
   are the Anthropic API's. Regional (`jp.` etc.) profiles cost about 10% more than `global.`.

### Configure

**PC, Anthropic API**: screen 0 -> New -> Kind "Anthropic API", Model `claude-sonnet-5-5`
(or opus), key: set `ANTHROPIC_API_KEY` as a user environment variable (restart R
afterwards), or, with the keyring package installed, the key store entry of that name
(service `tflplanner`). Try the connection. Choose it as "The AI this study uses".

**PC, Bedrock**: Kind "Amazon Bedrock", Region (e.g. `ap-northeast-1`), Model = inference
profile id, Authentication "AWS credentials" (leave the profile blank for AWS's order, or
name one) or "Bedrock API key" (`AWS_BEARER_TOKEN_BEDROCK`). Base URL only for a company
gateway / VPC endpoint (it replaces `https://bedrock-runtime.<region>.amazonaws.com`;
signing still uses the region and service `bedrock`).

**Server (EC2 / ECS / EKS)**: give the instance / task / pod an IAM role with
`bedrock:InvokeModel`; leave the profile blank and set no keys: the chain finds the role
(IMDSv2, container endpoint, or web identity). Nothing long-lived is stored, nothing reaches
the browser. Replace the person store per user when there are several users
(`options(tflplanner.ai_stores =)`).

### Known gaps (open)

- No streaming (Anthropic SSE / Bedrock event stream): replies come whole; the progress
  shows "sending" until the reply is in.
- The question chat ("Ask the AI about this question") is mock only; it is hidden when
  sending for real. Questions are shown in the table and answers go to `ai/decisions.md`;
  "Send again the requests the answers change" re-sends with a rework line.
- Screen 4's picture is still the mock's picture; the SPEC (YAML) tab and screen 3's check
  are real. "Make the preview" (tfl_ai_run()) is not wired.
- Vertex AI, Foundry, Claude Platform on AWS, "Other": listed, not sent ("built for Anthropic
  API and Amazon Bedrock only").
- `ai/docs`: PDFs go as document blocks; Word / Excel need `officer` / `readxl` for
  `tflspec::tfl_ai_doc_text()`, otherwise skipped (logged "not sent (no text)").
- Retries: 4 at most per request, only for "busy / failing" answers (no connection, 408,
  429, 5xx, `overloaded_error`, Bedrock's `ThrottlingException`, `ServiceUnavailableException`,
  `ModelNotReadyException`); the wait is the service's `retry-after` (at most 120 s), else
  5, 10, 20, 40 s. A 4xx the service refuses (bad request, auth) is not retried.
- The API preamble lives in tflplanner (`inst/ai/api_preamble.md`), not in tflspec's kit.

### Open spec questions (not decided here)

1. Should the API preamble (reply format, `<file path=...>` blocks, `<questions>`) move into
   tflspec's AI kit, so the CLI path and the app send the same text?
2. Build before the check: now "any review depth >= 1 builds". Should it follow each
   type's depth (Figure / Table / Listing) instead?
3. Cost: no cap on the screen (owner's decision); the developer option
   `tflplanner.ai_budget_usd` stops a run. Keep it hidden, show it, or drop it?
4. Default effort per model (now `high`), and whether 1-hour caching should be the default
   for long sessions.
5. Bedrock default model: `global.` (cheapest, may route outside Japan) or `jp.` (data in
   Japan, +10%, Sonnet 5.5 has none). An organization's data-location rule may decide this.
6. Non-streaming with `max_tokens` 32000: acceptable, or must the next step add streaming
   (needed if a gateway cuts idle connections)?
7. Keep the PC fallback that reads a user environment variable set after R started
   (Windows registry) -- only the test harness does this now, not the package.
8. Should the question chat be built for the API (a short extra request per question), or
   stay a file round trip (`ai/decisions.md`)?
9. Where usage logs live: the study (`ai/api/logs/`) is the default; does an organization
   want a central ledger?
