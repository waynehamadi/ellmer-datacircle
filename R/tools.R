dc_about <- list(
  datacircle_list_apis = paste0(
    "Lists the GTM APIs on Datacircle's sheet (https://datacircle.dev), with each API's slug, how many plans ",
    "and providers it has and its best plan. Call it for an API's slug you don't know: datacircle_best_plans takes ",
    "a slug, like email-finder. A provider's plans are in datacircle_search_plans and datacircle_provider."
  ),
  datacircle_best_plans = paste0(
    "Gives an API's plans best first by their score out of 100 on Datacircle's benchmark ",
    "(https://datacircle.dev), each with its rank, provider, plan, $ per 1,000 calls and its page. It takes an ",
    "API's slug, never a provider's: a provider's plans are in datacircle_search_plans. One provider may hold ",
    "several of the best plans. perThousand is a plan's price of 1,000 items in dollars, pay the plan's whole ",
    "price in its currency."
  ),
  datacircle_search_plans = paste0(
    "Searches every plan on Datacircle's sheet (https://datacircle.dev), or one API's, by provider or plan ",
    "name, sorted by score, provider or price. A provider's plans: its name as query, like bright data, and sort ",
    "price for its cheapest. Gives how many were found and up to limit of them. perThousand is a plan's price of ",
    "1,000 items in dollars, pay the plan's whole price in its currency."
  ),
  datacircle_provider = paste0(
    "Gives the APIs one provider has and its rank on each on Datacircle's benchmark ",
    "(https://datacircle.dev), with its best plan there, its best rank first. total counts the APIs it has, ",
    "ranked those where it has a rank (its place among the API's providers, 1 the best)."
  )
)

dc_titles <- list(
  datacircle_list_apis = "List the GTM APIs",
  datacircle_best_plans = "Who is best for an API",
  datacircle_search_plans = "Search the plans",
  datacircle_provider = "One provider on every API"
)

#' Datacircle's tools for an ellmer chat
#'
#' Four [ellmer::tool()]s on Datacircle's open API,
#' <https://api.datacircle.dev/v1>: every GTM API, who is best for each, plan
#' search and a provider. No key and no account. Register them on a chat
#' beside your own tools with `chat$register_tools(datacircle_tools())`.
#'
#' Each tool gives the model a JSON object as text: the API's data, or
#' `{"error": "..."}` with the API's own words and what to send instead, so
#' that the model can call again. A tool never throws. Each one is a function
#' you can call yourself too, like
#' `datacircle_tools()$datacircle_best_plans(slug = "email-finder", limit = 3)`.
#'
#' * `datacircle_list_apis(query, limit)`: every GTM API on Datacircle, with
#'   its slug, number of plans, number of providers and best plan
#'   (`GET /apis`).
#' * `datacircle_best_plans(slug, limit)`: one API's plans, best first by
#'   score out of 100 (`GET /apis/{slug}/best`).
#' * `datacircle_search_plans(api, query, sort, limit, offset)`: the plans
#'   whose provider's or plan's name holds the words of `query`, on all APIs
#'   or on one, sorted by score, provider or price (`GET /plans`).
#' * `datacircle_provider(slug, limit)`: the APIs one provider has and its
#'   rank on each (`GET /providers/{slug}`).
#'
#' @param timeout How long a call waits for the API, in seconds.
#' @param base_url The API's address, [datacircle_base_url] when left out.
#' @return A named list of the four tools, each made by [ellmer::tool()].
#' @export
#' @examples
#' tools <- datacircle_tools()
#' names(tools)
#' \dontrun{
#' chat <- ellmer::chat_openai(model = "gpt-5-mini")
#' chat$register_tools(datacircle_tools())
#' chat$chat("Which 3 providers are best for an email finder API?")
#' }
datacircle_tools <- function(timeout = 30, base_url = datacircle_base_url) {
  client <- dc_client(base_url, timeout)
  annotations <- function(name) {
    ellmer::tool_annotations(
      title = dc_titles[[name]], read_only_hint = TRUE, open_world_hint = TRUE, idempotent_hint = TRUE
    )
  }
  count <- function(text) ellmer::type_integer(text, required = FALSE)
  plans_limit <- count("How many plans to give, 1 to 50. 10 when left out")

  list(
    datacircle_list_apis = ellmer::tool(
      function(query = NULL, limit = NULL) dc_run(dc_list_apis(client, query, limit)),
      name = "datacircle_list_apis",
      description = dc_about$datacircle_list_apis,
      arguments = list(
        query = ellmer::type_string(paste0(
          "Words of the API's name or slug, like email or linkedin profile: the APIs that hold the ",
          "most of them come first. The sheet's order when left out"
        ), required = FALSE),
        limit = count("How many APIs to give, 1 to 200. 10 when left out")
      ),
      annotations = annotations("datacircle_list_apis")
    ),
    datacircle_best_plans = ellmer::tool(
      function(slug = NULL, limit = NULL) dc_run(dc_best_plans(client, slug, limit)),
      name = "datacircle_best_plans",
      description = dc_about$datacircle_best_plans,
      arguments = list(
        slug = ellmer::type_string(
          "The API's slug, like email-finder or linkedin-profile, as datacircle_list_apis gives it"
        ),
        limit = plans_limit
      ),
      annotations = annotations("datacircle_best_plans")
    ),
    datacircle_search_plans = ellmer::tool(
      function(api = NULL, query = NULL, sort = NULL, limit = NULL, offset = NULL) {
        dc_run(dc_search_plans(client, api, query, sort, limit, offset))
      },
      name = "datacircle_search_plans",
      description = dc_about$datacircle_search_plans,
      arguments = list(
        api = ellmer::type_string(paste0(
          "Only this API's plans: its name or slug, like email-finder. A provider's name goes in query, ",
          "never here. Every API when left out"
        ), required = FALSE),
        query = ellmer::type_string(
          "Words that must all appear in the provider's or plan's name, like bright data",
          required = FALSE
        ),
        sort = ellmer::type_enum(
          values = c("score", "provider", "price"),
          description = "score (best first, the default), provider (A to Z) or price ($ per 1,000, lowest first)",
          required = FALSE
        ),
        limit = plans_limit,
        offset = count("How many found plans to skip first. 0 when left out")
      ),
      annotations = annotations("datacircle_search_plans")
    ),
    datacircle_provider = ellmer::tool(
      function(slug = NULL, limit = NULL) dc_run(dc_provider(client, slug, limit)),
      name = "datacircle_provider",
      description = dc_about$datacircle_provider,
      arguments = list(
        slug = ellmer::type_string(
          "The provider's slug, like bright-data, or its name, like Bright Data: the name is made a slug"
        ),
        limit = count("How many of its APIs to give, its best rank first, 1 to 200. 10 when left out")
      ),
      annotations = annotations("datacircle_provider")
    )
  )
}

# The JSON text a model reads of a tool's answer, or of its error: told,
# never thrown into the chat's loop.
dc_run <- function(answer) {
  tryCatch(
    dc_json(answer),
    datacircle_error = function(error) dc_json(list(error = conditionMessage(error))),
    error = function(error) {
      dc_json(list(error = paste0("Datacircle's API answered what the tool could not read: ", conditionMessage(error))))
    }
  )
}
