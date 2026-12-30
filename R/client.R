# The lookup, its cache and the visitor's address.

api_url <- "https://api.ipwho.org/ip/"
api_fields <- "geoLocation,timezone,currency,security"
version_string <- "0.1.0"

# [[ ]] throughout, never $: on a list, $country would also match countryCode.
field <- function(x, name) if (is.list(x)) x[[name]] else NULL
as_string <- function(x) if (is.character(x) && length(x) == 1L) x else NA_character_
as_flag <- function(x) if (is.logical(x) && length(x) == 1L) x else NA

# What an endpoint finds in req$ipwho.
ipwho_info <- function(ip, data = NULL, error = NA_character_) {
  geo <- field(data, "geoLocation")
  security <- field(data, "security")
  code <- as_string(field(geo, "countryCode"))
  list(
    ip = ip,
    country_code = code,
    country = as_string(field(geo, "country")),
    # With no country the API can still say is_in_eu: true, so it is not trusted.
    is_eu = if (is.na(code)) NA else as_flag(field(geo, "is_in_eu")),
    currency = as_string(field(field(data, "currency"), "code")),
    timezone = as_string(field(field(data, "timezone"), "time_zone")),
    is_vpn = as_flag(field(security, "isVpn")),
    is_tor = as_flag(field(security, "isTor")),
    data = data,
    error = error
  )
}

# The built-in transport. curl follows redirects unless told not to, and would
# send the key header on to wherever it is pointed.
ipwho_curl_fetch <- function(url, headers, timeout) {
  milliseconds <- as.integer(ceiling(timeout * 1000))
  handle <- curl::new_handle()
  curl::handle_setopt(
    handle,
    followlocation = 0L,
    timeout_ms = milliseconds,
    connecttimeout_ms = milliseconds
  )
  curl::handle_setheaders(handle, .list = headers)
  response <- curl::curl_fetch_memory(url, handle = handle)
  list(status = response$status_code, body = response$content)
}

parse_body <- function(body) {
  tryCatch({
    if (is.raw(body)) body <- rawToChar(body)
    Encoding(body) <- "UTF-8"
    # parse_json reads only the text. fromJSON would open a URL or a file name.
    jsonlite::parse_json(body)
  }, error = function(e) NULL)
}

is_timeout <- function(e) {
  inherits(e, "curl_error_operation_timedout") ||
    grepl("timeout was reached|timed out", conditionMessage(e), ignore.case = TRUE)
}

check_number <- function(value, name, least, most, whole = FALSE) {
  ok <- is.numeric(value) && length(value) == 1L && is.finite(value) &&
    value >= least && value <= most && (!whole || value == round(value))
  if (!ok) {
    stop(sprintf(
      "ipwho: %s must be %s from %s to %s", name,
      if (whole) "a whole number" else "a number",
      format(least, scientific = FALSE), format(most, scientific = FALSE)
    ), call. = FALSE)
  }
}

check_function <- function(value, name) {
  if (!is.null(value) && !is.function(value)) {
    stop(sprintf("ipwho: %s must be a function", name), call. = FALSE)
  }
}

ipwho_client <- function(api_key, timeout, cache_ttl, max_entries, trusted_proxies,
                         get_ip, skip, on_error, fetch) {
  key <- if (is.character(api_key) && length(api_key) == 1L && !is.na(api_key)) trimws(api_key) else ""
  if (!nzchar(key)) {
    stop("ipwho: set IPWHO_API_KEY or pass api_key. Free key: https://www.ipwho.org/free-plan", call. = FALSE)
  }
  if (grepl("[[:space:][:cntrl:]]", key)) {
    stop("ipwho: api_key must not contain spaces or line breaks", call. = FALSE)
  }
  check_number(timeout, "timeout", 0.001, 60)
  check_number(cache_ttl, "cache_ttl", 0, 31536000)
  check_number(max_entries, "max_entries", 1, 10000000, whole = TRUE)
  check_number(trusted_proxies, "trusted_proxies", 0, 100, whole = TRUE)
  check_function(get_ip, "get_ip")
  check_function(skip, "skip")
  check_function(on_error, "on_error")
  check_function(fetch, "fetch")
  if (is.null(on_error)) on_error <- function(error) message(conditionMessage(error))
  if (is.null(fetch)) fetch <- ipwho_curl_fetch

  # hashtab, not an environment: R keeps every name ever used in an environment,
  # so visitors' addresses as names would grow memory without limit.
  cache <- utils::hashtab() # cache key -> list(expires, value, known, seq)
  queue <- utils::hashtab() # seq -> cache key, oldest first
  next_seq <- 0
  oldest <- 1
  paused_until <- 0
  paused_code <- NA_character_
  warned_no_public_ip <- FALSE

  clock <- function() proc.time()[["elapsed"]]

  report <- function(code, status = NA_integer_, message = NULL) {
    if (is.null(message)) {
      message <- paste0("lookup failed (", code, if (!is.na(status)) paste0(", HTTP ", status), ")")
    }
    error <- structure(
      class = c("ipwho_error", "error", "condition"),
      list(message = paste0("ipwho: ", message), call = NULL, code = code, status = status)
    )
    # A broken logger must not break the request, now or later.
    tryCatch({
      result <- on_error(error)
      if (promises::is.promising(result)) promises::then(result, onRejected = function(e) NULL)
    }, error = function(e) NULL)
    invisible(NULL)
  }

  pause <- function(seconds, code) {
    # A short pause must not cut a longer one.
    if (clock() + seconds > paused_until) {
      paused_until <<- clock() + seconds
      paused_code <<- code
    }
  }

  failed <- function(ip, code, ttl, status = NA_integer_) {
    report(code, status)
    list(result = ipwho_info(ip, error = code), ttl = ttl, answered = FALSE)
  }

  # Never signals an error. A ttl of 0 means "ask again next time".
  lookup <- function(ip) {
    attempt <- tryCatch(
      list(response = fetch(
        paste0(api_url, ip, "?get=", api_fields),
        list("X-API-Key" = key, "User-Agent" = paste0("ipwho-plumber/", version_string)),
        timeout
      )),
      error = function(e) list(failure = if (is_timeout(e)) "timeout" else "network_error")
    )
    # Reported outside the handler, so on_error can't reach the transport's
    # error object, which could hold the request's headers.
    if (!is.null(attempt[["failure"]])) {
      # This R process serves nothing else while it waits, so after a failure
      # like this it stops waiting on new addresses for a few seconds.
      pause(5, attempt[["failure"]])
      return(failed(ip, attempt[["failure"]], 60))
    }

    status <- field(attempt[["response"]], "status")
    if (!is.numeric(status) || length(status) != 1L || is.na(status)) {
      return(failed(ip, "bad_response", 60))
    }
    status <- as.integer(status)
    body <- parse_body(field(attempt[["response"]], "body"))
    data <- field(body, "data")

    if (status == 200L && isTRUE(field(body, "success")) && is.list(data) && !is.null(names(data))) {
      # current_time is the time of the lookup; kept in a cache it would be wrong.
      if (is.list(data[["timezone"]])) data[["timezone"]][["current_time"]] <- NULL
      return(list(result = ipwho_info(ip, data), ttl = cache_ttl, answered = TRUE))
    }
    # Only the API's own "no such address" reply counts. Any other 404 (a proxy
    # or routing fault) is a failure that is tried again.
    if (status == 404L && isFALSE(field(body, "success"))) {
      return(list(result = ipwho_info(ip, error = "not_found"), ttl = cache_ttl, answered = TRUE))
    }

    code <- as_string(field(body, "error"))
    if (is.na(code)) code <- if (status == 200L) "bad_response" else paste0("http_", status)
    if (status %in% c(401L, 403L, 429L)) {
      pause(if (code == "burst_limit_exceeded") 1 else 60, code)
      return(failed(ip, code, 0, status))
    }
    failed(ip, code, 60, status)
  }

  store <- function(id, entry) {
    old <- utils::gethash(cache, id)
    if (!is.null(old)) utils::remhash(queue, old[["seq"]])
    next_seq <<- next_seq + 1
    entry[["seq"]] <- next_seq
    utils::sethash(cache, id, entry)
    utils::sethash(queue, next_seq, id)
    while (utils::numhash(cache) > max_entries) {
      victim <- utils::gethash(queue, oldest)
      if (!is.null(victim)) {
        utils::remhash(queue, oldest)
        utils::remhash(cache, victim)
      }
      oldest <<- oldest + 1
    }
  }

  find <- function(ip) {
    id <- cache_key(ip)
    entry <- utils::gethash(cache, id)
    if (!is.null(entry) && entry[["expires"]] > clock()) return(entry[["value"]])
    # The last real answer. It is used when a new lookup can't be made, so a
    # failure doesn't turn a known country into an unknown one.
    known <- if (!is.null(entry)) entry[["known"]]
    if (paused_until > clock()) {
      return(if (!is.null(known)) known else ipwho_info(ip, error = paused_code))
    }
    outcome <- lookup(ip)
    if (outcome[["answered"]]) known <- outcome[["result"]]
    value <- if (!is.null(known)) known else outcome[["result"]]
    store(id, list(expires = clock() + outcome[["ttl"]], value = value, known = known))
    value
  }

  # All X-Forwarded-For lines, joined in order, or NA. HEADERS holds the names as
  # they were sent: in req$HTTP_X_FORWARDED_FOR, a header the visitor writes as
  # X_Forwarded_For replaces the one your proxy wrote.
  forwarded_for <- function(req) {
    headers <- req$HEADERS
    value <- if (is.null(headers)) req$HTTP_X_FORWARDED_FOR else unname(headers["x-forwarded-for"])
    if (length(value) != 1L || is.na(value) || !nzchar(value)) return(NA_character_)
    iconv(value, "latin1", "ASCII", sub = "?")
  }

  client_ip <- function(req) {
    if (trusted_proxies > 0) {
      value <- forwarded_for(req)
      if (!is.na(value)) {
        # The extra entry keeps a trailing empty one, which strsplit would drop.
        chain <- strsplit(paste0(value, ",x"), ",", fixed = TRUE)[[1]]
        chain <- chain[-length(chain)]
        # Counted from the right: what is further left was written by the visitor.
        if (length(chain) >= trusted_proxies) {
          return(trimws(chain[[length(chain) - trusted_proxies + 1]]))
        }
      }
    }
    req$REMOTE_ADDR
  }

  resolve <- function(req) {
    if (!is.null(skip) && isTRUE(skip(req))) return(ipwho_info(NA_character_, error = "skipped"))
    ip <- public_ip(if (is.null(get_ip)) client_ip(req) else get_ip(req))
    if (is.null(ip)) {
      # A forwarded request with no public address usually means the proxy
      # setting is wrong, and then no visitor's country is ever known.
      if (!warned_no_public_ip && !is.na(forwarded_for(req))) {
        warned_no_public_ip <<- TRUE
        report("no_public_ip", message = "no public address for a forwarded request. Check trusted_proxies or get_ip.")
      }
      return(ipwho_info(NA_character_, error = "no_public_ip"))
    }
    result <- find(ip)
    # Addresses in one IPv6 block share an answer, so put this visitor's own on it.
    result[["ip"]] <- ip
    result
  }

  list(resolve = resolve, pause = pause, paused = function() max(0, paused_until - clock()))
}
