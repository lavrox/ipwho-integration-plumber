# One real lookup through the filter, with its own transport and API address.
check <- function() {
  if (!nzchar(Sys.getenv("IPWHO_API_KEY"))) {
    cat("LIVE FAIL error=missing_key\n")
    return(1L)
  }
  filter <- ipwhoPlumber::ipwho_filter(
    get_ip = function(req) "91.0.0.1",
    timeout = 15,
    on_error = function(error) NULL
  )
  req <- new.env()
  invisible(filter(req, new.env()))
  info <- req$ipwho

  filled <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  country <- info[["country_code"]]
  currency <- info[["currency"]]
  timezone <- info[["timezone"]]
  error <- info[["error"]]
  if (filled(error) || !filled(country) || nchar(country) != 2L || !filled(currency) || !filled(timezone)) {
    cat(sprintf("LIVE FAIL error=%s\n", if (filled(error)) error else "missing_field"))
    return(1L)
  }
  cat(sprintf("LIVE OK country=%s currency=%s timezone=%s\n", country, currency, timezone))
  0L
}

status <- tryCatch(check(), error = function(e) {
  cat(sprintf("LIVE FAIL error=%s\n", class(e)[1]))
  1L
})
quit(save = "no", status = status)
