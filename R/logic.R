# What each tool does with the API's answers: the keys a model needs of a
# plan, and words that tell it what to send when it sent a provider where an
# API goes, or a slug where a name does.

# A plan holds about 90 keys (its terms of use, its aggregators...); these
# choose a plan, the rest is on its page: 10 plans of these keys take about
# 2,500 bytes of a model's context.
dc_plan_keys <- c(
  "api", "rank", "provider", "plan", "score", "perThousand",
  "notFoundPerThousand", "billing", "pay", "currency", "page"
)

# Where a provider's plans are, for a model that sent a provider's name to an
# API's tool.
dc_for_provider <- paste0(
  "A provider's plans: datacircle_search_plans with its ",
  "name as query, like bright data, or datacircle_provider."
)

dc_list_apis <- function(client, query = NULL, limit = NULL) {
  query <- trimws(dc_text(query, "query") %||% "")
  limit <- dc_count(limit, "limit")
  answer <- dc_get(client, "/apis")
  words <- dc_words(gsub("-", " ", tolower(query), fixed = TRUE))

  found <- list()
  matched <- integer()
  for (api in dc_items(answer)) {
    name <- tolower(paste(dc_string(api[["api"]]), gsub("-", " ", dc_string(api[["slug"]]), fixed = TRUE)))
    n <- sum(vapply(words, function(word) grepl(word, name, fixed = TRUE), logical(1)))
    if (n > 0 || length(words) == 0) {
      found[[length(found) + 1]] <- dc_brief(api, c("api", "slug", "plans", "providers", "best", "bestPage"))
      matched <- c(matched, n)
    }
  }
  # The most words matched first, the sheet's order within each (order() is
  # stable).
  found <- found[order(-matched)]
  matched <- matched[order(-matched)]

  out <- list(total = length(found), apis = utils::head(found, dc_clamp(limit, 10, 1, 200)))
  if (length(words) > 0 && (length(found) == 0 || matched[[1]] != length(words))) {
    # A provider's name sent as an API's, like Bright Data, whose data matches
    # many APIs: where its plans are.
    out$note <- paste0(
      "No API's name holds every word of ", dc_quote(query), ". A ",
      "provider's plans: datacircle_search_plans with its name as query, or ",
      "datacircle_provider."
    )
  }
  out
}

dc_best_plans <- function(client, slug = NULL, limit = NULL) {
  slug <- dc_slugify(dc_text(slug, "slug") %||% "")
  limit <- dc_count(limit, "limit")
  dc_given(slug, paste0(
    "Give an API's slug, like email-finder: datacircle_list_apis ",
    "gives every slug. ", dc_for_provider
  ))

  answer <- tryCatch(
    dc_get(client, paste0("/apis/", slug, "/best"), list(limit = dc_upto(limit, 50))),
    datacircle_error = function(error) {
      if (error$kind != "api" || !identical(error$status, 404L)) stop(error)
      # A provider's name sent as the API's slug, like bright data: said so
      # when it is one, else the API's words and where a provider's plans are.
      message <- tryCatch(
        {
          found <- dc_get(client, paste0("/providers/", slug))
          if (is.list(found) && !is.null(names(found))) {
            paste0(
              dc_name_of(found[["provider"]], slug), " is a provider, not an API: ",
              "datacircle_provider with slug ", slug, " gives the APIs it has, ",
              "datacircle_search_plans with its name as query its plans"
            )
          } else {
            paste0(error$message, ". datacircle_list_apis gives every API's slug. ", dc_for_provider)
          }
        },
        datacircle_error = function(e) {
          paste0(error$message, ". datacircle_list_apis gives every API's slug. ", dc_for_provider)
        }
      )
      dc_stop("api", message, 404L)
    }
  )
  out <- dc_object(answer)
  out$plans <- dc_brief_plans(out[["plans"]])
  out
}

dc_search_plans <- function(client, api = NULL, query = NULL, sort = NULL, limit = NULL, offset = NULL) {
  api <- trimws(dc_text(api, "api") %||% "")
  query <- trimws(dc_text(query, "query") %||% "")
  sort <- trimws(dc_text(sort, "sort") %||% "")
  limit <- dc_count(limit, "limit")
  offset <- dc_count(offset, "offset")
  search <- function(api, query) dc_search(client, api, query, sort, limit, offset)

  note <- ""
  tried <- tryCatch(
    dc_search_or_slug(client, api, query, search),
    datacircle_error = function(error) {
      if (!dc_not_an_api(error)) stop(error)
      # A provider's name sent as the API: the plans whose provider or plan
      # name holds it. With words of its own in query, where every API is
      # instead, as the API's answer names all of them.
      if (nzchar(query)) {
        dc_stop("api", paste0(
          "No API is named ", dc_quote(api), ". datacircle_list_apis gives every ",
          "API's name and slug."
        ), 400L)
      }
      list(
        answer = search("", api), api = "", query = api,
        note = paste0("No API is named ", dc_quote(api), ": these are the plans whose provider or plan name holds it.")
      )
    }
  )
  api <- tried$api %||% api
  query <- tried$query %||% query
  note <- tried$note %||% note

  out <- dc_object(tried$answer)
  # A slug sent as a name, like bright-data, which no name holds: its words,
  # like bright data. A name with a hyphen, like A-Leads, is found as it is
  # first.
  if (identical(as.numeric(out[["total"]]), 0) && grepl("-", query, fixed = TRUE)) {
    words <- paste(dc_words(gsub("-", " ", query, fixed = TRUE)), collapse = " ")
    again <- tryCatch(search(api, words), datacircle_error = function(e) NULL)
    if (is.list(again) && !is.null(names(again))) {
      out <- again
      note <- trimws(paste0(
        note, " No provider's or plan's name holds ", dc_quote(query),
        ": these are the plans whose name holds ", dc_quote(words), "."
      ))
    }
  }
  out$plans <- dc_brief_plans(out[["plans"]])
  if (nzchar(note)) out$note <- note
  out
}

# The search as sent, or, when the API takes no such API, again with the slug
# of the API whose name or slug it is in another way of writing it, like
# Email-finder or employee email.
dc_search_or_slug <- function(client, api, query, search) {
  tryCatch(
    list(answer = search(api, query)),
    datacircle_error = function(error) {
      if (!dc_not_an_api(error)) stop(error)
      slug <- dc_api_slug(client, api)
      if (is.null(slug)) stop(error)
      list(answer = search(slug, query), api = slug)
    }
  )
}

dc_not_an_api <- function(error) {
  error$kind == "api" && identical(error$status, 400L) && startsWith(error$message, "api must be")
}

# The slug of the API whose name or slug is `api` in any case, as /apis gives
# it, if it is another way of writing it.
dc_api_slug <- function(client, api) {
  wanted <- dc_slugify(api)
  apis <- tryCatch(dc_items(dc_get(client, "/apis")), datacircle_error = function(e) list())
  for (each in apis) {
    slug <- each[["slug"]]
    if (is.character(slug) && length(slug) == 1 && nzchar(slug) && slug != api &&
      (dc_slugify(slug) == wanted || dc_slugify(dc_string(each[["api"]])) == wanted)) {
      return(slug)
    }
  }
  NULL
}

dc_search <- function(client, api, query, sort, limit, offset) {
  dc_get(client, "/plans", list(
    api = if (nzchar(api)) api,
    query = if (nzchar(query)) query,
    sort = if (sort %in% c("score", "provider", "price")) sort,
    limit = dc_upto(limit, 50),
    offset = if (!is.null(offset) && offset > 0) offset
  ))
}

dc_provider <- function(client, slug = NULL, limit = NULL) {
  slug <- dc_slugify(dc_text(slug, "slug") %||% "")
  limit <- dc_count(limit, "limit")
  dc_given(slug, "Give a provider's slug or name, like bright-data or Bright Data")

  found <- tryCatch(
    dc_get(client, paste0("/providers/", slug)),
    datacircle_error = function(error) {
      if (error$kind != "api" || !identical(error$status, 404L)) stop(error)
      # The API's words name its own address: the tool that finds a
      # provider's name instead.
      dc_stop("api", paste0(
        error$message, ". datacircle_search_plans with words of its name as ",
        "query gives each plan's provider."
      ), 404L)
    }
  )
  answer <- dc_object(found)

  apis <- list()
  for (entry in dc_items(answer[["apis"]])) {
    plans <- dc_items(entry[["plans"]])
    kept <- dc_brief(entry, c("api", "slug", "rank", "bestPage"))
    kept$plans <- length(plans)
    best <- dc_best_plan(plans)
    if (!is.null(best)) kept$best <- dc_brief(best, c("plan", "score", "perThousand", "page"))
    apis[[length(apis) + 1]] <- kept
  }
  # Its best rank first, the APIs where it has none last, in the API's order.
  ranks <- vapply(apis, function(api) if (is.numeric(api[["rank"]])) as.numeric(api[["rank"]]) else Inf, numeric(1))
  apis <- apis[order(ranks)]
  ranks <- ranks[order(ranks)]

  ranked <- sum(is.finite(ranks))
  name <- dc_name_of(answer[["provider"]], slug)
  # The counts in words, first of the answer's keys: a model read total,
  # after 63 APIs, as where it is ranked.
  about <- paste0(
    name, " has plans on ", length(apis), " APIs on Datacircle and a rank on ",
    ranked, " of them (1 is the best)."
  )
  if (ranked > 0) {
    best_at <- vapply(apis[ranks == ranks[[1]]], function(api) dc_string(api[["api"]]), character(1))
    about <- paste0(about, " Its best rank: ", format(ranks[[1]]), ", on ", paste(best_at, collapse = ", "), ".")
  }

  answer$about <- about
  answer$total <- length(apis)
  answer$ranked <- ranked
  answer$apis <- utils::head(apis, dc_clamp(limit, 10, 1, 200))
  answer
}

# A provider's best plan on an API: its lowest rank, else its first.
dc_best_plan <- function(plans) {
  if (length(plans) == 0) return(NULL)
  ranks <- vapply(plans, function(plan) if (is.numeric(plan[["rank"]])) as.numeric(plan[["rank"]]) else Inf, numeric(1))
  if (all(!is.finite(ranks))) return(plans[[1]])
  plans[[which.min(ranks)]]
}
