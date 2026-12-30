# A real plumber router, with a stand-in for the API. No key, no network.
library(plumber)

# A reply captured from GET /ip/91.0.0.1?get=geoLocation,timezone,currency,security
germany <- paste(
  readLines(test_path("reply-91.0.0.1.json"), warn = FALSE, encoding = "UTF-8"),
  collapse = ""
)
australia <- sub('"countryCode":"DE"', '"countryCode":"AU"', germany, fixed = TRUE)

answer <- function(status = 200L, body = germany) list(status = status, body = body)

# `reply` gets the number of the call and the URL.
fake_api <- function(reply = function(n, url) answer()) {
  calls <- list()
  list(
    fetch = function(url, headers, timeout) {
      calls[[length(calls) + 1L]] <<- list(url = url, headers = headers, timeout = timeout)
      reply(length(calls), url)
    },
    calls = function() calls
  )
}

# A router with the lookup added, and the options a test wants.
lookup_app <- function(api, ...) {
  options <- utils::modifyList(
    list(api_key = "test-key", trusted_proxies = 1, fetch = api$fetch, on_error = function(error) NULL),
    list(...)
  )
  app <- pr() |> pr_set_serializer(serializer_unboxed_json(null = "null", na = "null"))
  do.call(pr_ipwho, c(list(app), options))
}

# lookup_app() with an endpoint that answers with req$ipwho.
echo_app <- function(api, ...) {
  lookup_app(api, ...) |> pr_get("/", function(req) req$ipwho)
}

# One request through the router, shaped as httpuv hands it over. `ip` goes in
# X-Forwarded-For, which the one trusted proxy of lookup_app() would write.
request <- function(app, ip = NULL, path = "/", method = "GET", query = "",
                    from = "127.0.0.1", headers = character()) {
  if (!is.null(ip)) headers <- c("x-forwarded-for" = ip, headers)
  req <- new.env()
  req$REQUEST_METHOD <- method
  req$PATH_INFO <- path
  req$QUERY_STRING <- query
  req$REMOTE_ADDR <- from
  req$HEADERS <- headers
  for (name in names(headers)) {
    assign(paste0("HTTP_", toupper(gsub("-", "_", name))), headers[[name]], envir = req)
  }
  req$rook.input <- list(
    read = function() raw(0), read_lines = function() "", rewind = function() 0
  )
  utils::capture.output(res <- app$call(req))
  res
}

# The response, after waiting for it if the router answered with a promise.
settled <- function(res) {
  if (!promises::is.promising(res)) return(res)
  value <- NULL
  failure <- NULL
  done <- FALSE
  promises::then(
    res,
    function(x) {
      value <<- x
      done <<- TRUE
    },
    function(error) {
      failure <<- error
      done <<- TRUE
    }
  )
  deadline <- Sys.time() + 10
  while (!done && Sys.time() < deadline) later::run_now(0.1)
  if (!done) stop("the response never came")
  if (!is.null(failure)) stop(failure)
  value
}

json <- function(res) jsonlite::parse_json(as.character(res$body))

# What req$ipwho was, for a request from `ip`.
seen <- function(app, ip = NULL, ...) json(request(app, ip, ...))

header <- function(res, name) {
  unlist(res$headers[tolower(names(res$headers)) == tolower(name)], use.names = FALSE)
}
