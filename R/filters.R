# Filters for plumber. The help pages are in man/.

# A second filter of the same kind gets a number, so each name is its own.
filter_name <- function(pr, base) {
  taken <- vapply(pr$filters, function(f) f$name, character(1))
  name <- base
  i <- 1L
  while (name %in% taken) {
    i <- i + 1L
    name <- paste0(base, "_", i)
  }
  name
}

ipwho_filter <- function(api_key = Sys.getenv("IPWHO_API_KEY"), timeout = 1.5,
                         cache_ttl = 86400, max_entries = 10000, trusted_proxies = 0,
                         get_ip = NULL, skip = NULL, on_error = NULL, fetch = NULL) {
  client <- ipwho_client(
    api_key, timeout, cache_ttl, max_entries, trusted_proxies, get_ip, skip, on_error, fetch
  )
  function(req, res) {
    req$ipwho <- client$resolve(req)
    plumber::forward()
  }
}

pr_ipwho <- function(pr, ...) {
  plumber::pr_filter(pr, filter_name(pr, "ipwho"), ipwho_filter(...))
}

country_set <- function(countries, name) {
  if (!is.character(countries) || anyNA(countries)) {
    stop(sprintf("ipwho: %s takes a character vector of two-letter country codes", name), call. = FALSE)
  }
  codes <- toupper(trimws(countries))
  codes <- codes[nzchar(codes)]
  for (code in codes) {
    if (code == "UK") stop(sprintf('ipwho: %s: use "GB" for the United Kingdom', name), call. = FALSE)
    if (code == "EU") {
      stop(sprintf('ipwho: %s: "EU" is not a country. List each one, or check req$ipwho$is_eu', name), call. = FALSE)
    }
    if (!grepl("^[ABCDEFGHIJKLMNOPQRSTUVWXYZ]{2}$", code)) {
      stop(sprintf('ipwho: %s: "%s" is not a two-letter country code', name, code), call. = FALSE)
    }
  }
  unique(codes)
}

# One block or allow list: which visitors it refuses, and how.
country_rule <- function(name, allow, countries, unknown, status, on_block) {
  codes <- country_set(countries, name)
  if (allow && !length(codes)) {
    stop(sprintf("ipwho: %s: the list is empty, which would block every country", name), call. = FALSE)
  }
  if (!identical(unknown, "allow") && !identical(unknown, "block")) {
    stop(sprintf('ipwho: %s: unknown must be "allow" or "block"', name), call. = FALSE)
  }
  check_number(status, "status", 200, 599, whole = TRUE)
  check_function(on_block, "on_block")

  refuses <- function(info) {
    if (is.null(info)) {
      stop("ipwho: a country rule ran without the lookup. Add pr_ipwho() (or the ipwho_filter() filter) before it.",
           call. = FALSE)
    }
    code <- info[["country_code"]]
    if (is.na(code)) return(unknown == "block")
    listed <- toupper(code) %in% codes
    if (allow) !listed else listed
  }

  refuse <- function(req, res) {
    res$status <- as.integer(status)
    res$headers <- res$headers[tolower(names(res$headers)) != "cache-control"]
    res$setHeader("Cache-Control", "private, no-store")
    usual <- function() {
      res$setHeader("Content-Type", "text/plain; charset=utf-8")
      res$body <- "Sorry, this is not available in your country."
      res
    }
    if (is.null(on_block)) return(usual())

    # What to answer once the hook has finished.
    settle <- function(value) {
      # A hook that calls forward() would let the request through, so that is
      # undone and the request gets the usual refusal.
      if (isTRUE(utils::getFromNamespace("hasForwarded", "plumber")())) {
        utils::getFromNamespace("resetForward", "plumber")()
        return(usual())
      }
      if (!is.null(value)) return(value)
      if (!is.null(res$body)) return(res)
      usual()
    }
    value <- on_block(req, res)
    # An asynchronous hook can call forward() later, so look when it is done.
    if (promises::is.promising(value)) return(promises::then(value, settle))
    settle(value)
  }

  list(refuses = refuses, refuse = refuse)
}

rule_filter <- function(rule) {
  force(rule)
  function(req, res) {
    if (!rule$refuses(req$ipwho)) return(plumber::forward())
    rule$refuse(req, res)
  }
}

ipwho_block <- function(countries, unknown = "allow", status = 403, on_block = NULL) {
  rule_filter(country_rule("ipwho_block", FALSE, countries, unknown, status, on_block))
}

ipwho_allow <- function(countries, unknown = "allow", status = 403, on_block = NULL) {
  rule_filter(country_rule("ipwho_allow", TRUE, countries, unknown, status, on_block))
}

pr_ipwho_block <- function(pr, countries, unknown = "allow", status = 403, on_block = NULL) {
  plumber::pr_filter(pr, filter_name(pr, "ipwho_block"), ipwho_block(countries, unknown, status, on_block))
}

pr_ipwho_allow <- function(pr, countries, unknown = "allow", status = 403, on_block = NULL) {
  plumber::pr_filter(pr, filter_name(pr, "ipwho_allow"), ipwho_allow(countries, unknown, status, on_block))
}

# The arguments of an endpoint's request that `handler` takes, as plumber picks them.
handler_args <- function(args, handler) {
  takes <- names(formals(handler))
  if (!length(takes)) return(list())
  if (!"..." %in% takes) args <- args[names(args) %in% takes]
  args[!(names(args) %in% takes & duplicated(names(args)))]
}

ipwho_guard <- function(handler, block = NULL, allow = NULL, unknown = "allow", status = 403,
                        on_block = NULL) {
  if (!is.function(handler)) stop("ipwho: ipwho_guard: handler must be a function", call. = FALSE)
  if (is.null(block) && is.null(allow)) {
    stop("ipwho: ipwho_guard: give block, allow or both", call. = FALSE)
  }
  rules <- list()
  if (!is.null(block)) {
    rules <- c(rules, list(country_rule("ipwho_guard", FALSE, block, unknown, status, on_block)))
  }
  if (!is.null(allow)) {
    rules <- c(rules, list(country_rule("ipwho_guard", TRUE, allow, unknown, status, on_block)))
  }

  function(req, res, ...) {
    for (rule in rules) {
      if (rule$refuses(req$ipwho)) return(rule$refuse(req, res))
    }
    do.call(handler, handler_args(list(req = req, res = res, ...), handler), quote = TRUE)
  }
}
