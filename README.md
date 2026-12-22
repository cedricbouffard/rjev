# rjev

R interface to [Jev](https://typesafe.ai/), TypeSafe AI's "System One"
decision model. Jev turns messy text into **typed, calibrated decisions** — a
`choice`, a `score`, or a yes/no `noul` probability — instead of free text.

```r
library(rjev)

jev_set_key("sk-...")  # or: Sys.setenv(TYPESAFE_API_KEY = "sk-...")

res <- jev_decide(
  state = "Customer: I was charged twice and nobody has replied for 3 days.",
  questions = list(
    "route"    = jev_choice("Where should this go?",
                            c(billing = "money", bug = "broken", account = "login")),
    "urgency"  = jev_score("How urgent is this?",
                           c("routine", "today", "urgent", "critical")),
    "escalate" = jev_noul("Escalate to a human now?")
  )
)

res
#> Jev decision | model: jev-1.14.0
#>
#>  - route (choice): billing  [conf 1]
#>  - urgency (score): 1.94  [conf 0.89]
#>  - escalate (noul): 0.82
#> usage: 389 in / 71 out
```

## Setup

Get an API key from the [TypeSafe console](https://console.typesafe.ai/keys)
(keys look like `sk-...`). Then either:

```r
jev_set_key("sk-...")
```

or put it in your environment:

```r
Sys.setenv(TYPESAFE_API_KEY = "sk-...")  # or add to .Renviron
```

`rjev` talks to the official TypeSafe API endpoint
`POST https://api.typesafe.ai/v1/systemone`.

## The three question types

- `jev_choice(instructions, criteria)` — pick one of up to 255 labelled options.
  Returns `choice`, per-option `probabilities`, and `confidence`.
- `jev_score(instructions, criteria)` — rate on an ordered 2-10 level scale.
  Returns a fractional `score`, per-level `probabilities`, `legend`, and
  `confidence`.
- `jev_noul(instructions)` — a calibrated yes/no probability (0-1).

Mix any number of questions in one `jev_decide()` call; they're evaluated in
parallel and share the `state` cost.

## Response

`jev_decide()` returns a `jev_decision` list with:

- `model` — the resolved model version.
- `answers` — a named list keyed to your questions (choice / score / noul).
- `usage` — `input_tokens` and `output_tokens`.

Branch on the results directly:

```r
if (res$answers$escalate$noul > 0.7) handoff_human()
route <- res$answers$route$choice
```

## Pinning a model version

By default Jev uses `jev-latest`. Pin a version in production so your thresholds
don't shift:

```r
jev_decide(state = "...", questions = list(...), model = "jev-1.16.0")
```

## Errors

`rjev` surfaces API errors as R errors with a clear message, for example `401`
(bad key), `422` (invalid request), `429` (rate limit) or `529` (API overloaded).

Temporary errors (`408`, `429`, `529` and other `5xx`) are retried twice by
default, with an increasing wait. Change this with `max_retries`; `0` disables it.

## See also

- [TypeSafe documentation](https://docs.typesafe.ai/)
- TypeSafe SDKs: `pip install typesafe-sdk`, `npm install @typesafe-ai/sdk`
