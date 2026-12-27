# llama.cpp metrics — wishlist

> **Note (2026-12-27):** the grom dashboard that consumed this data is retired
> (binary, `~/.config/grom/llama-metrics.yaml`, `llama-metrics-tui.sh` and the
> installer script all removed). The metric inventory below is still accurate
> for `curl <router>:808x/metrics` and Prometheus.

Target: `llama.cpp`'s `/metrics` endpoint (exposed by both routers, served with
`?model=InternScience/Sage-A1.5-Q4_K_M-GGUF:Q4_K_M&autoload=false`).

Scraped every 1s by prometheus into the jobs `card1` (:8081, V100-SXM2) and
`card2` (:8082, V100-PCIE). grom dashboard reads it from `http://127.0.0.1:9090`.

---

## Currently available (prometheus jobs card1/card2)

All cumulative counters or live gauges — per model-instance:

| Metric | Type | Meaning |
|---|---|---|
| `llamacpp:prompt_tokens_seconds` | gauge | avg prompt throughput, tokens/s |
| `llamacpp:predicted_tokens_seconds` | gauge | avg generation throughput, tokens/s |
| `llamacpp:requests_processing` | gauge | queued in-flight requests |
| `llamacpp:requests_deferred` | gauge | deferred requests |
| `llamacpp:n_busy_slots_per_decode` | gauge | busy slots per `llama_decode()` call |
| `llamacpp:prompt_tokens_total` | counter | prompt tokens processed (excl. cache) |
| `llamacpp:prompt_tokens_cached_total` | counter | prompt tokens reused from KV cache |
| `llamacpp:prompt_seconds_total` | counter | time spent processing prompts |
| `llamacpp:tokens_predicted_total` | counter | generation tokens processed |
| `llamacpp:tokens_predicted_seconds_total` | counter | time spent generating |
| `llamacpp:n_decode_total` | counter | `llama_decode()` calls |
| `llamacpp:n_tokens_max` | counter | largest observed sequence length (prompt+gen) |
| speculative draft/accepted/drafts counters | counter | speculative decoding counts |

## Not available — wishlist

As soon as llama.cpp provides them, they should land here:

- **Current ctx size allocated** (KV cache in use / context window occupancy)
- **Context reload signal** (when a model/context is being reloaded — currently only
  visible via the `load_model:` journalctl log line; not exposed by `/metrics`)
- **Model reload counter** (each model load/reload event as a counter)
- **KV cache hit ratio / miss rate** (would make caching behaviour visible in grom)

## Known gaps in what we have

- No context-reload or model-reload metric at all. The state you see in journalctl
  (`load_model: loading model '...'`) is a log event, never a metric.
- `n_tokens_max` is the only context-size proxy — cumulative since instance start, so
  it never shrinks. It shows the largest context that ever ran through this instance,
  not the current allocation.
- card2's scrape returns `HTTP 400 'model is not loaded'` when unloaded (the router
  reloads Sage on that card), so no metrics reach prometheus while it's in that state.

## How we use it today

grom dashboard (`~/.config/grom/llama-metrics.yaml`) runs via
`llama-metrics-tui.sh` — three full-width `timeseries` rows (prompt tokens / s, pred
tokens / s, queued requests), all for card1. The right column is reserved for card2
once it stabilises.
