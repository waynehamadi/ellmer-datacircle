# Datacircle tools for ellmer

Find the best GTM APIs. We benchmark all the GTM APIs and we put the results on our website: https://datacircle.dev

This R package gives [ellmer](https://github.com/tidyverse/ellmer) four tools on Datacircle's open API, https://api.datacircle.dev/v1. You need no key and no account.

| Tool | What it gives | Call |
| --- | --- | --- |
| `datacircle_list_apis` | Every GTM API on Datacircle, with the API's slug, number of plans, number of providers and best plan | `GET /apis` |
| `datacircle_best_plans` | One API's plans, sorted by score out of 100, best first. Each plan comes with a rank and a price per 1,000 calls | `GET /apis/{slug}/best` |
| `datacircle_search_plans` | Plans that match a provider or plan name, on all APIs or on one API. Sort by score, provider or price | `GET /plans` |
| `datacircle_provider` | The APIs a provider has, and the provider's rank on each API | `GET /providers/{slug}` |

## Install

Install it from its tag on GitHub:

```r
pak::pak("waynehamadi/ellmer-datacircle@v0.1.0")
```

Or with remotes:

```r
remotes::install_github("waynehamadi/ellmer-datacircle@v0.1.0")
```

It works with ellmer 0.3.0 or later and R 4.1 or later.

## Use it in a chat

`datacircle_tools()` gives the four tools. Register them on a chat beside your own:

```r
library(ellmer)
library(ellmer.datacircle)

chat <- chat_openai(model = "gpt-5-mini")
chat$register_tools(datacircle_tools())
chat$register_tool(your_tool)

chat$chat("Which 3 providers are best for an email finder API?")
```

Any chat of ellmer that calls tools works the same way, like `chat_anthropic()`, `chat_google_gemini()`, `chat_ollama()` or `chat_openai_compatible()`.

## Call a tool yourself

Each tool is a function. It gives the JSON text the model reads:

```r
tools <- datacircle_tools()

tools$datacircle_best_plans(slug = "email-finder", limit = 3)
tools$datacircle_search_plans(query = "bright data", sort = "price")
tools$datacircle_list_apis(query = "email")
tools$datacircle_provider(slug = "Bright Data")
```

Read it as a list with `jsonlite::fromJSON(text, simplifyVector = FALSE)`.

## What a tool gives

Each tool gives back a JSON object as text. Each plan comes with its rank, provider, plan, score, price per 1,000 (`perThousand`, in dollars) and its page on datacircle.dev. That page lists every field. A tool also takes an API's or a provider's name where it asks for a slug.

When the API gives no data, like for a slug it doesn't know, the tool gives `{"error": "..."}` with the API's own words and what to send instead, so the model can call again. A network failure is given the same way, and a tool never throws.

## Settings

```r
datacircle_tools(timeout = 10)
```

`timeout` is 30 seconds when left out.

## Network

Each tool call makes one HTTPS GET request to https://api.datacircle.dev/v1, or a few when a tool tries a name again another way, and nothing else. The request holds only the tool's own arguments: no key, no config, nothing from your chats. The API takes up to 60 calls a minute from one IP address. A tool waits once, for a minute at most, when the API asks it to wait. The package stores nothing.

## Links

- Datacircle: https://datacircle.dev
- The API: https://datacircle.dev/api
- The API's spec: https://api.datacircle.dev/v1/openapi.json
- What each key means: https://datacircle.dev/fields

MIT license.
