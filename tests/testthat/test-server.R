# The real thing: a plumber server and a stand-in API, each in its own R
# process, talking over HTTP with the built-in curl transport. One R process
# can't do both, as it would be waiting for itself.

start_api <- function(port, log) {
  callr::r_bg(function(port, log, body) {
    httpuv::runServer("127.0.0.1", port, list(call = function(req) {
      cat(req$PATH_INFO, "|", req$HTTP_X_API_KEY, "|", req$HTTP_USER_AGENT, "\n",
          sep = "", file = log, append = TRUE)
      if (req$PATH_INFO == "/ip/91.0.0.8") {
        return(list(status = 302L, headers = list(Location = "/stolen"), body = ""))
      }
      if (req$PATH_INFO == "/ip/91.0.0.9") Sys.sleep(3)
      list(status = 200L, headers = list("Content-Type" = "application/json"), body = body)
    }))
  }, args = list(port = port, log = log, body = charToRaw(enc2utf8(germany))))
}

start_app <- function(port, api_port, app_wide = FALSE) {
  callr::r_bg(function(port, api_port, app_wide) {
    library(plumber)
    library(ipwhoPlumber)
    # The built-in transport, pointed at the stand-in.
    to_stand_in <- function(url, headers, timeout) {
      url <- sub("https://api.ipwho.org", paste0("http://127.0.0.1:", api_port), url, fixed = TRUE)
      ipwhoPlumber:::ipwho_curl_fetch(url, headers, timeout)
    }
    members <- pr() |>
      pr_ipwho_allow("AU") |>
      pr_get("/", function() "secret content")
    app <- pr() |>
      pr_set_serializer(serializer_unboxed_json(null = "null", na = "null")) |>
      pr_ipwho(api_key = "test-key", trusted_proxies = 1, timeout = 1,
               fetch = to_stand_in, on_error = function(error) NULL) |>
      pr_get("/", function(req) req$ipwho) |>
      pr_get("/shop", ipwho_guard(function() "secret content", block = "DE")) |>
      pr_mount("/members", members)
    if (app_wide) app <- pr_ipwho_block(app, "DE")
    pr_run(app, host = "127.0.0.1", port = port, docs = app_wide, quiet = TRUE)
  }, args = list(port = port, api_port = api_port, app_wide = app_wide))
}

get <- function(port, path, headers = list()) {
  handle <- curl::new_handle()
  # path_as_is: send the path as written, "..", "//" and all.
  curl::handle_setopt(handle, followlocation = 0L, path_as_is = 1L, timeout = 10)
  if (length(headers)) curl::handle_setheaders(handle, .list = headers)
  res <- curl::curl_fetch_memory(paste0("http://127.0.0.1:", port, path), handle = handle)
  list(status = res$status_code, body = rawToChar(res$content))
}

wait_for <- function(process, port) {
  for (i in 1:200) {
    up <- tryCatch({
      get(port, "/ping")
      TRUE
    }, error = function(e) FALSE)
    if (up) return(invisible())
    if (!process$is_alive()) stop(process$read_all_error())
    Sys.sleep(0.1)
  }
  stop("the server did not start")
}

test_that("over real HTTP: key, redirects, time limit, proxy headers and paths", {
  log <- tempfile()
  file.create(log)
  api_port <- httpuv::randomPort()
  api <- start_api(api_port, log)
  on.exit(api$kill(), add = TRUE)
  wait_for(api, api_port)
  port <- httpuv::randomPort()
  server <- start_app(port, api_port)
  on.exit(server$kill(), add = TRUE)
  wait_for(server, port)
  file.create(log) # forget the pings

  calls <- function() readLines(log)
  info <- function(headers) jsonlite::parse_json(get(port, "/", headers)$body)
  from <- function(ip) list("X-Forwarded-For" = ip)

  body <- info(from("91.0.0.1"))
  expect_equal(body$country_code, "DE")
  expect_equal(body$currency, "EUR")
  expect_equal(
    calls(),
    paste0("/ip/91.0.0.1|test-key|ipwho-plumber/", utils::packageVersion("ipwhoPlumber"))
  )

  # Two header lines: the proxy's is the last one.
  body <- info(list("X-Forwarded-For" = "8.8.4.4", "X-Forwarded-For" = "91.0.0.2"))
  expect_equal(body$ip, "91.0.0.2")
  # A look-alike header the visitor sends does not replace it.
  body <- info(list("X-Forwarded-For" = "91.0.0.3", "X_Forwarded_For" = "8.8.4.4"))
  expect_equal(body$ip, "91.0.0.3")
  # No header: the peer is this machine, which is not looked up.
  expect_equal(info(list())$error, "no_public_ip")

  # Country rules, for the paths they are on and for other spellings of them.
  expect_equal(get(port, "/shop", from("91.0.0.1"))$status, 403)
  expect_equal(get(port, "/members/", from("91.0.0.1"))$status, 403)
  for (path in c("//shop", "/shop/", "/SHOP", "/%73hop", "/x/../shop", "/members",
                 "//members/", "/%6Dembers/", "/members//", "/x/../members/")) {
    expect_no_match(get(port, path, from("91.0.0.1"))$body, "secret", info = path)
  }

  # A redirect is not followed, so the key goes nowhere else.
  body <- info(from("91.0.0.8"))
  expect_equal(body$error, "http_302")
  expect_false(any(grepl("stolen", calls())))

  # A slow API is given up on. (Last: it pauses lookups for a few seconds.)
  started <- Sys.time()
  body <- info(from("91.0.0.9"))
  expect_equal(body$error, "timeout")
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 2.5)
})

test_that("an app-wide rule covers the documentation that pr_run() adds", {
  log <- tempfile()
  file.create(log)
  api_port <- httpuv::randomPort()
  api <- start_api(api_port, log)
  on.exit(api$kill(), add = TRUE)
  wait_for(api, api_port)
  port <- httpuv::randomPort()
  server <- start_app(port, api_port, app_wide = TRUE)
  on.exit(server$kill(), add = TRUE)
  wait_for(server, port)

  for (path in c("/openapi.json", "/__docs__/", "/__docs__/index.html", "/nothing")) {
    expect_equal(get(port, path, list("X-Forwarded-For" = "91.0.0.1"))$status, 403, info = path)
  }
  # Without a public address the country is unknown, so these are there to see.
  expect_equal(get(port, "/openapi.json")$status, 200)
  expect_equal(get(port, "/__docs__/index.html")$status, 200)
})
