# One GET of Datacircle's API, its JSON read. A 429 is waited for once, as
# its Retry-After says.

#' The address of Datacircle's API
#'
#' The tools call it when [datacircle_tools()] is given no other.
#'
#' @export
datacircle_base_url <- "https://api.datacircle.dev/v1"

dc_agent <- "ellmer.datacircle/0.1.0"

# The longest a 429 is waited for, and the wait when its Retry-After says none.
dc_longest_wait <- 60

dc_client <- function(base_url = datacircle_base_url, timeout = 30) {
  if (!is.character(base_url) || length(base_url) != 1 || !nzchar(base_url)) {
    stop("`base_url` must be the API's address, like ", datacircle_base_url, call. = FALSE)
  }
  if (!is.numeric(timeout) || length(timeout) != 1 || is.na(timeout) || timeout <= 0) {
    stop("`timeout` must be a number of seconds", call. = FALSE)
  }
  list(base_url = sub("/+$", "", base_url), timeout = timeout)
}

# An error a tool gives the model in words: `kind` is api (the API's own
# words, with its `status`), advice (what to send instead), network, timeout,
# status or decode.
dc_error <- function(kind, message, status = NULL) {
  structure(
    class = c("datacircle_error", "error", "condition"),
    list(message = message, call = NULL, kind = kind, status = status)
  )
}

dc_stop <- function(kind, message, status = NULL) {
  stop(dc_error(kind, message, status))
}

# The API's answer to GET `path` with `params` (NULL ones left out), its JSON
# as lists, or a datacircle_error.
dc_get <- function(client, path, params = list()) {
  params <- params[!vapply(params, is.null, logical(1))]
  req <- httr2::request(paste0(client$base_url, path))
  if (length(params) > 0) req <- do.call(httr2::req_url_query, c(list(req), params))
  req <- httr2::req_headers(req, accept = "application/json")
  req <- httr2::req_user_agent(req, dc_agent)
  req <- httr2::req_timeout(req, client$timeout)
  req <- httr2::req_error(req, is_error = function(resp) FALSE)
  dc_send(req, waited = FALSE)
}

dc_send <- function(req, waited) {
  resp <- tryCatch(httr2::req_perform(req), error = function(e) {
    # httr2 says "Failed to perform HTTP request.", curl's own words (like
    # "Timeout was reached") are its parent's.
    cause <- if (inherits(e$parent, "condition")) e$parent else e
    words <- trimws(gsub("\\s+", " ", conditionMessage(cause)))
    if (grepl("timeout|timed out", words, ignore.case = TRUE)) {
      dc_stop("timeout", "Datacircle's API did not answer in time: try again later")
    }
    dc_stop("network", paste0("Datacircle's API could not be reached: ", words))
  })

  status <- httr2::resp_status(resp)
  if (status == 429 && !waited) {
    Sys.sleep(dc_retry_after(resp))
    return(dc_send(req, waited = TRUE))
  }
  if (status >= 400 && status < 500) {
    words <- paste0("Datacircle's API answered ", status)
    body <- tryCatch(
      jsonlite::fromJSON(httr2::resp_body_string(resp, encoding = "UTF-8"), simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (is.list(body) && is.character(body$error) && length(body$error) == 1 && nzchar(body$error)) {
      words <- body$error
    }
    dc_stop("api", words, status)
  }
  if (status != 200) {
    dc_stop("status", paste0("Datacircle's API answered ", status, ": try again later"), status)
  }
  tryCatch(
    jsonlite::fromJSON(httr2::resp_body_string(resp, encoding = "UTF-8"), simplifyVector = FALSE),
    error = function(e) {
      dc_stop("decode", paste0("Datacircle's API answered no JSON: ", conditionMessage(e)))
    }
  )
}

dc_retry_after <- function(resp) {
  seconds <- suppressWarnings(as.integer(trimws(httr2::resp_header(resp, "retry-after", default = ""))))
  if (length(seconds) == 1 && !is.na(seconds) && seconds >= 1 && seconds <= dc_longest_wait) {
    seconds
  } else {
    dc_longest_wait
  }
}
