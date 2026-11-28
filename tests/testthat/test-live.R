# One real call of each tool on Datacircle's API. Skipped on CRAN and
# offline.
test_that("each tool answers on the live API", {
  skip_on_cran()
  skip_if_offline("api.datacircle.dev")
  tools <- datacircle_tools()

  apis <- read_json(tools$datacircle_list_apis(query = "email", limit = 3))
  expect_gt(apis$total, 0)
  expect_true(any(vapply(apis$apis, function(api) api$slug == "email-finder", logical(1))))

  best <- read_json(tools$datacircle_best_plans(slug = "email-finder", limit = 3))
  expect_null(best$error)
  expect_length(best$plans, 3)
  expect_equal(best$plans[[1]]$rank, 1)

  found <- read_json(tools$datacircle_search_plans(query = "bright data", sort = "price", limit = 2))
  expect_null(found$error)
  expect_gt(found$total, 0)
  expect_match(found$plans[[1]]$provider, "Bright Data")

  provider <- read_json(tools$datacircle_provider(slug = "Bright Data", limit = 2))
  expect_null(provider$error)
  expect_equal(provider$slug, "bright-data")
  expect_match(provider$about, "^Bright Data has plans on")
})
