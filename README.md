# llm-clients2

A small Clojure interface for asking a model by class of job.

You describe the job (tags, the most you will pay, how fast the first text must arrive).
A policy table picks the model row. Every call writes a receipt. Recent receipts become timings,
and the policy uses those timings to rank rows.

## What is in it

- `model.core`: `models`, `explain`, `ask`, `start!` (streaming), `verify!`, `timings`.
- `model.policy`: the pure selection function. It refuses unknown keys and never switches to a
  more expensive cost class unless you allow it.
- `model.receipt`: telemetry for each call. A receipt holds counts and times, never the prompt
  text or the answer text.
- `model.timings`: folds the last seven days of receipts into p50 and p95 per row.
- `model.runner.gemini-api`: runs a row through the `gemini-api` command.
- `resources/model/rows.edn`: the policy table. A row is eligible only after `verify!` has
  recorded evidence for it in `:best-known-way`.

## Depend on it

```clojure
{:deps {genek/llm-clients2 {:git/url "https://github.com/realgenekim/llm-clients2"
                            :git/sha "<commit sha>"}}}
```

## Example

```clojure
(require '[model.core :as model])

;; Which row would answer, and why? No call is made.
(model/explain {:tags #{:cheap} :max-cost :metered-cheap} {:prompt "Say OK"})

;; Ask. The result has :status, :text, :model and :receipt.
(model/ask :gemini/flash-low {:system "Reply with exactly the word asked for."
                              :prompt "Say OK"})
```

## Credentials

This library reads no keys. This runner expects a `gemini-api` command on `PATH`: that is
Google's Gemini API command-line client (`github.com/google-gemini/gemini-api-cli`), not part of
this repository. The client owns its own login. The runner removes `GEMINI_API_KEY` and
`GOOGLE_API_KEY` from the child process environment, so the client uses its own configuration.

## Receipts

Receipts go to `~/.local/state/llm-clients/receipts/<date>.edn`. Live tests write to
`~/.local/state/llm-clients/receipts-test/`. The folder name and the `:owner :llm-clients` value
in verification evidence keep the name of the earlier repository on purpose: renaming them would
cut the timings off from receipts already written and from the evidence in `rows.edn`.

## Tests

```sh
clojure -M:test:run-tests --skip-meta :integration --no-notifications
```

The unit tests make no network calls. They use `test/model/fake-gemini-api`, a shell script that
replays the fixtures. The fixtures carry made-up interaction ids. Tests marked `:integration`
make real, paid model calls and run only with `LLM_CLIENTS_LIVE=1`:

```sh
LLM_CLIENTS_LIVE=1 clojure -M:test:run-tests --focus-meta :integration --no-notifications
```

## Licence

No licence has been chosen yet; all rights reserved until one is added.
