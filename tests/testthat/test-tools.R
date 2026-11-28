test_that("the four tools are ellmer tools with their names", {
  tools <- datacircle_tools()
  expect_named(tools, c("datacircle_list_apis", "datacircle_best_plans", "datacircle_search_plans", "datacircle_provider"))
  for (name in names(tools)) {
    expect_s3_class(tools[[name]], "ellmer::ToolDef")
    expect_equal(tools[[name]]@name, name)
    expect_true(tools[[name]]@annotations$read_only_hint)
  }
  expect_equal(names(tools$datacircle_search_plans@arguments@properties), c("api", "query", "sort", "limit", "offset"))
  expect_true(tools$datacircle_best_plans@arguments@properties$slug@required)
  expect_false(tools$datacircle_best_plans@arguments@properties$limit@required)
})

test_that("a chat takes them beside its own tools", {
  chat <- if (utils::packageVersion("ellmer") >= "0.4.0") {
    ellmer::chat_openai_compatible(base_url = "http://127.0.0.1:9/v1", model = "any", credentials = function() "none")
  } else {
    ellmer::chat_openai(base_url = "http://127.0.0.1:9/v1", model = "any", api_key = "none")
  }
  own <- ellmer::tool(function() "12:00", name = "own_time", description = "The time")
  chat$register_tools(c(datacircle_tools(), list(own)))
  expect_setequal(names(chat$get_tools()), c(names(datacircle_tools()), "own_time"))
})

test_that("datacircle_list_apis finds an API by words of its name and slug", {
  sent <- stub_api(list("/apis" = list(body = apis_body)))
  answer <- read_json(datacircle_tools()$datacircle_list_apis(query = "email finder"))
  expect_equal(answer$total, 2)
  expect_equal(answer$apis[[1]]$slug, "email-finder")
  expect_null(answer$note)
  expect_equal(names(answer), c("total", "apis"))

  answer <- read_json(datacircle_tools()$datacircle_list_apis(limit = 1))
  expect_equal(answer$total, 3)
  expect_length(answer$apis, 1)

  answer <- read_json(datacircle_tools()$datacircle_list_apis(query = "Bright Data"))
  expect_equal(answer$total, 0)
  expect_match(answer$note, "datacircle_search_plans")
})

test_that("datacircle_best_plans sends a slug and keeps the keys that choose a plan", {
  sent <- stub_api(list("/apis/email-finder/best?limit=2" = list(body = list(
    api = "Employee email", slug = "email-finder", total = 2, plans = list(plan("GetProspect", 1), plan("Hunter", 2))
  ))))
  answer <- read_json(datacircle_tools()$datacircle_best_plans(slug = "Email Finder", limit = 2))
  expect_equal(sent$urls, "https://api.datacircle.dev/v1/apis/email-finder/best?limit=2")
  expect_equal(answer$plans[[1]]$provider, "GetProspect")
  expect_null(answer$plans[[1]]$terms)
  expect_equal(names(answer)[1:2], c("api", "slug"))
  expect_equal(names(answer)[length(answer)], "plans")
})

test_that("datacircle_best_plans tells a provider sent as an API where its plans are", {
  stub_api(list(
    "/apis/bright-data/best" = list(status = 404, body = list(error = "no API has the slug bright-data")),
    "/providers/bright-data" = list(body = list(provider = "Bright Data", slug = "bright-data", apis = list()))
  ))
  answer <- read_json(datacircle_tools()$datacircle_best_plans(slug = "Bright Data"))
  expect_match(answer$error, "^Bright Data is a provider, not an API")

  answer <- read_json(datacircle_tools()$datacircle_best_plans())
  expect_match(answer$error, "^Give an API's slug")
})

test_that("datacircle_search_plans takes an API's name, and a provider's name sent as the API", {
  stub_api(list(
    "/plans?api=Employee%20Email&query=hunter&sort=price&limit=3" = list(status = 400, body = list(error = "api must be one of: Employee email")),
    "/apis" = list(body = apis_body),
    "/plans?api=email-finder&query=hunter&sort=price&limit=3" = list(body = list(total = 1, offset = 0, plans = list(plan("Hunter", 2)))),
    "/plans?api=Bright%20Data" = list(status = 400, body = list(error = "api must be one of: Employee email")),
    "/plans?query=Bright%20Data" = list(body = list(total = 1, offset = 0, plans = list(plan("Bright Data", 4))))
  ))
  tools <- datacircle_tools()
  answer <- read_json(tools$datacircle_search_plans(api = "Employee Email", query = "hunter", sort = "price", limit = 3))
  expect_equal(answer$plans[[1]]$provider, "Hunter")

  answer <- read_json(tools$datacircle_search_plans(api = "Bright Data"))
  expect_equal(answer$plans[[1]]$provider, "Bright Data")
  expect_match(answer$note, "No API is named \"Bright Data\"")
})

test_that("datacircle_search_plans reads a slug sent as a name as its words", {
  stub_api(list(
    "/plans?query=bright-data" = list(body = list(total = 0, offset = 0, plans = list())),
    "/plans?query=bright%20data" = list(body = list(total = 1, offset = 0, plans = list(plan("Bright Data", 4))))
  ))
  answer <- read_json(datacircle_tools()$datacircle_search_plans(query = "bright-data"))
  expect_equal(answer$total, 1)
  expect_match(answer$note, "whose name holds \"bright data\"")
})

test_that("datacircle_provider gives its APIs best rank first and the counts in words", {
  stub_api(list("/providers/bright-data" = list(body = list(
    provider = "Bright Data", slug = "bright-data", website = "https://brightdata.com",
    apis = list(
      list(api = "Employee profile", slug = "linkedin-profile", rank = 85, plans = list(plan("Bright Data", 85))),
      list(api = "Web scraping", slug = "web-scraping", plans = list(plan("Bright Data", NULL))),
      list(api = "SERP", slug = "serp", rank = 3, plans = list(plan("Bright Data", 7), plan("Bright Data", 3, "Scale")))
    )
  ))))
  answer <- read_json(datacircle_tools()$datacircle_provider(slug = "Bright Data", limit = "2"))
  expect_equal(names(answer)[1], "about")
  expect_match(answer$about, "Bright Data has plans on 3 APIs on Datacircle and a rank on 2 of them")
  expect_match(answer$about, "Its best rank: 3, on SERP.")
  expect_equal(answer$total, 3)
  expect_length(answer$apis, 2)
  expect_equal(answer$apis[[1]]$slug, "serp")
  expect_equal(answer$apis[[1]]$best$plan, "Scale")
  expect_equal(answer$apis[[1]]$plans, 2)
})

test_that("an unknown provider gets the API's words and where names are", {
  stub_api(list("/providers/nope" = list(status = 404, body = list(error = "no provider has the slug nope"))))
  answer <- read_json(datacircle_tools()$datacircle_provider(slug = "nope"))
  expect_match(answer$error, "^no provider has the slug nope\\. datacircle_search_plans")
})

test_that("a 429 is waited for once", {
  calls <- 0
  stub_api(list("/apis" = function() {
    calls <<- calls + 1
    if (calls == 1) list(status = 429, headers = list("retry-after" = "1"), body = list(error = "slow down")) else list(body = apis_body)
  }))
  answer <- read_json(datacircle_tools()$datacircle_list_apis())
  expect_equal(calls, 2)
  expect_equal(answer$total, 3)
})

test_that("a server error is told, never thrown", {
  stub_api(list("/apis" = list(status = 503, body = list())))
  expect_match(read_json(datacircle_tools()$datacircle_list_apis())$error, "answered 503: try again later")
})

test_that("an unreachable API is told, never thrown", {
  answer <- read_json(datacircle_tools(base_url = "http://127.0.0.1:9/v1", timeout = 5)$datacircle_list_apis())
  expect_match(answer$error, "^Datacircle's API (could not be reached|did not answer in time)")
})

test_that("slugs fold accents as the API does", {
  expect_equal(dc_slugify("  Zoé & Co. Data "), "zoe-co-data")
  expect_equal(dc_slugify("bright-data"), "bright-data")
})
