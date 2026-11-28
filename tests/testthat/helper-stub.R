# A stub of Datacircle's API: `routes` maps a path (and its query, as the
# tool sends it) to a status and a body. Every request is kept in `sent`.
stub_api <- function(routes, env = parent.frame()) {
  sent <- new.env()
  sent$urls <- character()
  httr2::local_mocked_responses(function(req) {
    url <- req$url
    sent$urls <- c(sent$urls, url)
    key <- sub("^https://api\\.datacircle\\.dev/v1", "", url)
    route <- routes[[key]] %||% routes[[sub("\\?.*$", "", key)]]
    if (is.null(route)) {
      return(httr2::response(404, body = charToRaw('{"error": "no such stub"}')))
    }
    if (is.function(route)) route <- route()
    httr2::response(
      status_code = route$status %||% 200,
      headers = c(list("content-type" = "application/json"), route$headers),
      body = charToRaw(enc2utf8(jsonlite::toJSON(route$body, auto_unbox = TRUE, null = "null")))
    )
  }, env = env)
  sent
}

read_json <- function(text) jsonlite::fromJSON(text, simplifyVector = FALSE)

plan <- function(provider, rank, plan = "Pro", api = "Employee email") {
  list(
    api = api, rank = rank, provider = provider, plan = plan, score = 90 - rank, perThousand = 1.5,
    notFoundPerThousand = 0, billing = "monthly", pay = 49, currency = "USD",
    page = paste0("https://datacircle.dev/find-email-apis/", tolower(provider)), terms = "a key a model needs not"
  )
}

apis_body <- list(
  list(api = "Employee profile", slug = "linkedin-profile", plans = 4582, providers = 425, bestPage = "https://datacircle.dev/best-linkedin-profile-api"),
  list(api = "Employee email", slug = "email-finder", plans = 900, providers = 120, bestPage = "https://datacircle.dev/best-email-finder-api"),
  list(api = "Email validation", slug = "email-verification", plans = 500, providers = 80)
)
