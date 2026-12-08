# Serverless Quail AI-SQL Endpoint on Modal

This template deploys an authenticated HTTP endpoint for `scans::quail_backend()`
running [Quail](https://github.com/fsdatalab/quail) on an on-demand NVIDIA H100
GPU via [Modal](https://modal.com). Model weights and compiled kernels are
persisted on a Modal Volume so subsequent cold starts stay fast, and the GPU
scales to zero when idle.

## 1. Create an API secret (required by default)

Authentication fails closed with HTTP `503` if `QUAIL_API_KEY` is missing from
the `quail-api-key` Modal secret, so public traffic cannot reach the H100
worker unauthenticated.

```sh
modal secret create quail-api-key QUAIL_API_KEY="$(openssl rand -hex 24)"
```

For local/ephemeral testing without a secret, set
`QUAIL_ALLOW_UNAUTHENTICATED=true` explicitly on the deployment.

If you also use gated Hugging Face models (such as DiffusionGemma), add `HF_TOKEN`
to the secret or create an `hf-token` secret.

## 2. Deploy to Modal

```sh
modal deploy deploy/quail-modal/app.py
```

Modal prints the HTTPS base URL for `web` (for example
`https://<workspace>--scans-quail-web.modal.run`).

## 3. Connect from R (`scans`)

```r
library(scans)

backend <- quail_backend(
  endpoint = "https://<workspace>--scans-quail-web.modal.run",
  model = "qwen3-4b-fp8",
  api_key = Sys.getenv("QUAIL_API_KEY"),
  mode = "server"
)

# Inspect token budget before executing
triage_trajectories(
  bundle,
  criterion = "Did the assistant fabricate a tool outcome or ignore a tool error?",
  backend = backend,
  dry_run = TRUE
)
```

## Architecture & endpoints exposed

The FastAPI `web` gateway runs on CPU (`web_image`) and dispatches queries to a
warm `@app.cls(gpu="H100")` `QuailWorker` that caches loaded `quail.Session`
weights across requests. Result columns named `char_span` (or `*_char_span`)
are normalized from Quail's 0-based half-open `[start, end)` offsets to `scans`'
1-based inclusive `[start, end]` indexing.

- `GET /health` — unauthenticated health check.
- `POST /v1/query` — synchronous execution (`mode = "sync"`).
- `POST /v1/runs` + `GET /v1/runs/{run_id}` — asynchronous background execution
  (`mode = "server"`, default) backed by a `modal.Dict`.
