# vars are glued into the query text while variables are sent as GraphQL variables
github_api_v4_graphql = function(query, vars = list(), max_retries = 3L,
                                 max_wait = github_get_max_wait(), variables = NULL) {
  arg_is_chr_scalar(query)

  query = graphql_glue(query, vars)
  cap = if (is.null(max_wait)) 600 else max_wait

  body = list(query = query)
  body[["variables"]] = variables

  attempt = 0
  repeat {
    # The request may still have been processed when the connection is lost
    req = tryCatch(
      httr::POST(
        github_graphql_url(),
        httr::add_headers(
          Authorization = paste("bearer", github_get_token())
        ),
        encode = "json",
        body = body,
        status_httr_config()
      ),
      error = function(e) abort_graphql(conditionMessage(e), "ghclass_graphql_timeout")
    )

    # Gateway errors (e.g. a 504 when a request is too large) may not have a json body
    code = httr::status_code(req)
    res = tryCatch(httr::content(req), error = function(e) NULL)
    if (!rlang::is_bare_list(res))
      res = list()
    if (code < 300 && !("data" %in% names(res)) && !length(res[["errors"]]) &&
        !graphql_blocked(graphql_messages(res)))
      abort_graphql("Invalid response from GitHub GraphQL API.", "ghclass_graphql_invalid_response")

    wait = graphql_rate_limit_wait(req, res, code)

    if (is.null(wait) || attempt >= max_retries)
      break

    attempt = attempt + 1
    wait = min(max(wait, 0), cap)
    cli::cli_alert_info(
      "GitHub API v4 rate limit reached; waiting {round(wait)}s before retry {attempt}/{max_retries}."
    )
    Sys.sleep(wait)
  }

  msg = graphql_messages(res)
  timed_out = code %in% c(502, 504) || any(grepl("result of a timeout", msg, fixed = TRUE))
  blocked = code == 429 || graphql_blocked(msg)

  if (code >= 300) {
    if (is.null(msg))
      msg = purrr::possibly(httr::http_status, list(reason = "Unknown error"))(code)[["reason"]]
    msg = paste0("GitHub API v4 error code (", code, ") - ", paste(msg, collapse = "\n"))
  }

  if (blocked)
    abort_graphql(msg, "ghclass_graphql_rate_limit")

  if (timed_out)
    abort_graphql(msg, "ghclass_graphql_timeout")

  if (code >= 300 || !is.null(res[["errors"]]))
    abort_graphql(msg)

  res
}

# Messages are not passed through cli since they can contain braces
abort_graphql = function(msg, class = NULL) {
  stop(rlang::error_cnd(class, message = paste(msg, collapse = "\n")))
}

graphql_messages = function(res) {
  c(res[["message"]], unlist(purrr::map(res[["errors"]], "message")))
}

graphql_blocked = function(msg) {
  any(grepl("secondary rate limit|abuse detection|submitted too quickly", msg, ignore.case = TRUE))
}

# Number of seconds to wait before retrying a rate-limited v4 request, or NULL
# if the response is not a rate-limit response. GitHub signals GraphQL rate
# limits either with a 403/429 status (secondary limits, usually carrying a
# Retry-After header) or a 200 with a RATE_LIMITED error (the points budget,
# with x-ratelimit-reset).
graphql_rate_limit_wait = function(req, res, code) {
  err_types = purrr::map_chr(res[["errors"]], "type", .default = NA_character_)
  hdr = httr::headers(req)

  # A 403 can also be a permission error, which would fail again
  rate_limited = code == 429L || any(err_types == "RATE_LIMITED", na.rm = TRUE) ||
    graphql_blocked(graphql_messages(res)) ||
    (code == 403L && (!is.null(hdr[["retry-after"]]) || identical(hdr[["x-ratelimit-remaining"]], "0")))

  if (!rate_limited)
    return(NULL)

  retry_after = hdr[["retry-after"]]
  if (!is.null(retry_after))
    return(as.numeric(retry_after))

  remaining = hdr[["x-ratelimit-remaining"]]
  reset = hdr[["x-ratelimit-reset"]]
  if (!is.null(remaining) && remaining == "0" && !is.null(reset))
    return(as.numeric(reset) - as.numeric(Sys.time()))

  5
}

github_api_v4_graphql_paginated = function(query, page_info, cursor_var = "cursor") {
  arg_is_chr_scalar(query)
  arg_is_chr(page_info)

  vars = list()
  vars[cursor_var] = list(NULL)

  page_info = as.list(page_info)
  if (page_info[[1]] != "data")
    page_info = c("data",page_info)
  if (page_info[[length(page_info)]] != "pageInfo")
    page_info = c(page_info, "pageInfo")


  res = list()
  i = 1

  repeat {
    res[[i]] = github_api_v4_graphql(query, vars)
    page = purrr::pluck(res[[i]], !!!page_info)

    if (is.null(page)) {
      cli_stop("Unable to locate page info for this query.")
    }

    if (!page$hasNextPage)
      break

    vars[[cursor_var]] = page$endCursor
    i = i + 1
  }

  res
}


graphql_glue = function(query, vars) {
  glue::glue_data(vars, query, .open = "<", .close = ">")
}

graphql_quote = function(x) {
  if (is.null(x)) {
    "null"
  } else if (is.na(x)) {
    cli_stop("{.val NA} values are not supported by graphql.")
  } else {
    glue::double_quote(x)
  }
}

graphql_escape = function(x) {
  if (is.null(x))
    return(x)

  x = gsub("\\", "\\\\", x, fixed = TRUE)
  gsub('"', '\\"', x, fixed = TRUE)
}
