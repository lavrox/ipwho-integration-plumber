test_that("sets country, currency, time zone and VPN/Tor flags", {
  app <- echo_app(fake_api())
  body <- seen(app, "91.0.0.1")
  expect_equal(body$ip, "91.0.0.1")
  expect_equal(body$country_code, "DE")
  expect_equal(body$country, "Germany")
  expect_true(body$is_eu)
  expect_equal(body$currency, "EUR")
  expect_equal(body$timezone, "Europe/Berlin")
  expect_false(body$is_vpn)
  expect_false(body$is_tor)
  expect_null(body$error)
  expect_equal(body$data$geoLocation$postal_Code, "40211") # the API's own key names
  expect_equal(body$data$geoLocation$city, "D\u00fcsseldorf")
  expect_false("current_time" %in% names(body$data$timezone))
})

test_that("an address with no known country gives no value, not \"in the EU\"", {
  # The shape returned for 2606:4700:4700::1111 on 29 December 2026.
  shape <- '{"success":true,"data":{"currency":null,"geoLocation":{"countryCode":null,"country":null,"is_in_eu":true}}}'
  app <- echo_app(fake_api(function(n, url) answer(200L, shape)))
  body <- seen(app, "2606:4700:4700::1111")
  for (name in c("country_code", "country", "is_eu", "currency", "timezone", "is_vpn", "is_tor", "error")) {
    expect_null(body[[name]], info = name)
  }
})

test_that("a missing country is not read from countryCode", {
  shape <- '{"success":true,"data":{"geoLocation":{"countryCode":"DE"}}}'
  app <- echo_app(fake_api(function(n, url) answer(200L, shape)))
  body <- seen(app, "91.0.0.1")
  expect_equal(body$country_code, "DE")
  expect_null(body$country)
})

test_that("sends the key in a header only", {
  api <- fake_api()
  seen(echo_app(api), "91.0.0.1")
  call <- api$calls()[[1]]
  expect_equal(call$url, "https://api.ipwho.org/ip/91.0.0.1?get=geoLocation,timezone,currency,security")
  expect_equal(call$headers[["X-API-Key"]], "test-key")
  expect_equal(
    call$headers[["User-Agent"]],
    paste0("ipwho-plumber/", utils::packageVersion("ipwhoPlumber"))
  )
  expect_equal(call$timeout, 1.5)
})

test_that("the key can come from IPWHO_API_KEY", {
  previous <- Sys.getenv("IPWHO_API_KEY", unset = NA)
  on.exit(if (is.na(previous)) Sys.unsetenv("IPWHO_API_KEY") else Sys.setenv(IPWHO_API_KEY = previous))
  Sys.setenv(IPWHO_API_KEY = " from-env ")
  api <- fake_api()
  app <- pr() |>
    pr_ipwho(fetch = api$fetch) |>
    pr_get("/", function(req) "ok")
  request(app, from = "91.0.0.1")
  expect_equal(api$calls()[[1]]$headers[["X-API-Key"]], "from-env")
})

test_that("one lookup for repeat requests from one address", {
  api <- fake_api()
  app <- echo_app(api)
  for (i in 1:4) expect_equal(seen(app, "91.0.0.1")$country_code, "DE")
  expect_length(api$calls(), 1)
})

test_that("looks an address up again when the cache time is over", {
  api <- fake_api()
  app <- echo_app(api, cache_ttl = 0.01)
  seen(app, "91.0.0.1")
  Sys.sleep(0.05)
  seen(app, "91.0.0.1")
  expect_length(api$calls(), 2)
})

test_that("keeps at most max_entries addresses, dropping the oldest", {
  api <- fake_api()
  app <- echo_app(api, max_entries = 2)
  for (ip in c("91.0.0.1", "91.0.0.2", "91.0.0.3")) seen(app, ip)
  seen(app, "91.0.0.3")
  seen(app, "91.0.0.2")
  expect_length(api$calls(), 3)
  seen(app, "91.0.0.1")
  expect_length(api$calls(), 4)
})

test_that("private, reserved and unreadable addresses are not sent to the API", {
  api <- fake_api()
  app <- echo_app(api)
  for (ip in c(
    "10.0.0.1", "192.168.1.5", "172.16.0.1", "100.64.0.1", "127.0.0.1", "169.254.1.1",
    "192.0.0.1", "192.0.2.1", "198.18.0.1", "198.51.100.7", "203.0.113.9", "224.0.0.1",
    "255.255.255.255", "0.1.2.3", "::", "::1", "fd00::1", "fc00::1", "fe80::1%eth0",
    "ff02::1", "64:ff9b::5b00:1", "2001:db8::1", "::ffff:127.0.0.1", "::ffff:a00:1",
    "garbage", "91.0.0.256", "091.0.0.1", "1:2:3:4:5:6:7:8:", "1::2::3", ":::1",
    "91.0.0.1/../../x", "91.0.0.1?get=x", rawToChar(as.raw(c(0xff, 0xfe)))
  )) {
    body <- seen(app, ip)
    expect_equal(body$error, "no_public_ip", info = ip)
    expect_null(body$ip, info = ip)
  }
  expect_equal(seen(app, from = "")$error, "no_public_ip")
  expect_length(api$calls(), 0)
})

test_that("cleans ports, brackets and zone IDs, and handles IPv6", {
  app <- echo_app(fake_api())
  expect_equal(seen(app, "91.0.0.1:5555")$ip, "91.0.0.1")
  expect_equal(seen(app, "[2a02:8100::1]:443")$ip, "2a02:8100::1")
  expect_equal(seen(app, "2a02:8100::2%eth0")$ip, "2a02:8100::2")
  expect_equal(seen(app, "2a02:8100:1:2:3:4:5:6")$ip, "2a02:8100:1:2:3:4:5:6")
})

test_that("IPv4 written as IPv6, in any spelling, is looked up as that IPv4 address", {
  api <- fake_api()
  app <- echo_app(api)
  cases <- c(
    "::ffff:5b00:1" = "91.0.0.1",
    "::FFFF:5B00:0002" = "91.0.0.2",
    "0:0:0:0:0:ffff:5b00:3" = "91.0.0.3",
    "0000:0000:0000:0000:0000:ffff:91.0.0.4" = "91.0.0.4",
    "[::ffff:91.0.0.5]:443" = "91.0.0.5"
  )
  for (sent in names(cases)) expect_equal(seen(app, sent)$ip, cases[[sent]], info = sent)
  expect_length(api$calls(), length(cases)) # one each: they are different visitors
})

test_that("IPv6 addresses in one /64 share a lookup, each keeping its own ip", {
  api <- fake_api()
  app <- echo_app(api)
  expect_equal(seen(app, "2a02:8100:1:2::1")$ip, "2a02:8100:1:2::1")
  second <- seen(app, "2a02:8100:0001:0002:ffff:ffff:ffff:ffff")
  expect_equal(second$ip, "2a02:8100:0001:0002:ffff:ffff:ffff:ffff")
  expect_equal(second$country_code, "DE")
  expect_length(api$calls(), 1)
  seen(app, "2a02:8100:1:3::1")
  seen(app, "2a02:8100::1")
  expect_length(api$calls(), 3)
})

test_that("X-Forwarded-For is not read unless there is a trusted proxy", {
  app <- echo_app(fake_api(), trusted_proxies = 0)
  body <- seen(app, "8.8.4.4", from = "91.0.0.1")
  expect_equal(body$ip, "91.0.0.1")
})

test_that("a visitor cannot pick their address past the trusted proxy", {
  one <- echo_app(fake_api())
  expect_equal(seen(one, "8.8.4.4, 91.0.0.1")$ip, "91.0.0.1")
  two <- echo_app(fake_api(), trusted_proxies = 2)
  expect_equal(seen(two, "8.8.4.4, 91.0.0.1, 10.0.0.2")$ip, "91.0.0.1")
  # Fewer entries than proxies: the request did not come the usual way.
  expect_equal(seen(two, "8.8.4.4", from = "91.0.0.9")$ip, "91.0.0.9")
  # An empty last entry is still an entry.
  expect_equal(seen(one, "8.8.4.4,", from = "91.0.0.9")$error, "no_public_ip")
})

test_that("a header spelled with underscores does not replace X-Forwarded-For", {
  app <- echo_app(fake_api())
  req_headers <- c("x-forwarded-for" = "91.0.0.1", "x_forwarded_for" = "8.8.4.4")
  # httpuv gives both the same HTTP_ name, and the second wins there.
  body <- seen(app, headers = req_headers)
  expect_equal(body$ip, "91.0.0.1")
})

test_that("skip makes no lookup, and get_ip replaces the address", {
  api <- fake_api()
  app <- echo_app(
    api,
    skip = function(req) !is.null(req$HTTP_X_SKIP),
    get_ip = function(req) "91.0.0.9"
  )
  expect_equal(seen(app, headers = c("x-skip" = "1"))$error, "skipped")
  expect_length(api$calls(), 0)
  expect_equal(seen(app)$ip, "91.0.0.9")
})

test_that("failures never fail the request, and say why", {
  cases <- list(
    not_found = function() answer(404L, '{"success":false,"message":"Reserved range/Invalid IP address"}'),
    invalid_api_key = function() answer(401L, '{"error":"invalid_api_key"}'),
    missing_entitlement = function() answer(403L, '{"error":"missing_entitlement"}'),
    rate_limit_exceeded = function() answer(429L, '{"error":"rate_limit_exceeded"}'),
    runtime_unavailable = function() answer(503L, '{"error":"runtime_unavailable"}'),
    http_500 = function() answer(500L, '{"success":false,"message":"lookup error"}'),
    http_302 = function() answer(302L, ""),
    http_404 = function() answer(404L, "<html>not found</html>"),
    bad_response = function() answer(200L, "<html>"),
    bad_response = function() answer(200L, '"text"'),
    bad_response = function() answer(200L, '{"success":true,"data":null}'),
    bad_response = function() list(),
    network_error = function() stop("could not resolve host"),
    timeout = function() stop("Timeout was reached")
  )
  for (i in seq_along(cases)) {
    code <- names(cases)[[i]]
    reply <- cases[[i]]
    reported <- character()
    app <- echo_app(
      fake_api(function(n, url) reply()),
      on_error = function(error) reported <<- c(reported, error$code)
    )
    res <- request(app, "91.0.0.1")
    expect_equal(res$status, 200, info = code)
    body <- json(res)
    expect_equal(body$error, code, info = code)
    expect_null(body$country_code, info = code)
    expect_null(body$data, info = code)
    # "No such address" is an answer, not a failure.
    expect_equal(reported, if (code == "not_found") character() else code, info = code)
  }
})

test_that("after a refusal it stops calling for a while", {
  for (status in c(401L, 403L, 429L)) {
    api <- fake_api(function(n, url) answer(status, '{"error":"rate_limit_exceeded"}'))
    app <- echo_app(api)
    seen(app, "91.0.0.1")
    expect_equal(seen(app, "91.0.0.2")$error, "rate_limit_exceeded")
    expect_length(api$calls(), 1)
  }
})

test_that("after a burst limit it calls again about a second later", {
  api <- fake_api(function(n, url) {
    if (n == 1) answer(429L, '{"error":"burst_limit_exceeded"}') else answer()
  })
  app <- echo_app(api)
  seen(app, "91.0.0.1")
  Sys.sleep(1.2)
  expect_equal(seen(app, "91.0.0.1")$country_code, "DE")
})

test_that("a short pause does not cut a longer one", {
  client <- ipwhoPlumber:::ipwho_client("k", 1.5, 60, 10, 0, NULL, NULL, NULL, NULL)
  client$pause(60, "rate_limit_exceeded")
  client$pause(1, "burst_limit_exceeded")
  expect_gt(client$paused(), 50)
})

test_that("after a timeout or a network error it stops waiting for a few seconds", {
  for (message in c("Timeout was reached", "connection refused")) {
    api <- fake_api(function(n, url) stop(message))
    app <- echo_app(api)
    first <- seen(app, "91.0.0.1")$error
    expect_equal(seen(app, "91.0.0.2")$error, first)
    expect_length(api$calls(), 1)
  }
})

test_that("a known country is kept when a later lookup fails or is refused", {
  for (status in c(500L, 429L)) {
    api <- fake_api(function(n, url) {
      if (n == 1) answer() else answer(status, '{"error":"rate_limit_exceeded"}')
    })
    app <- echo_app(api, cache_ttl = 0.01) |> pr_ipwho_block("DE")
    for (i in 1:3) {
      expect_equal(request(app, "91.0.0.1")$status, 403, info = paste(status, i))
      Sys.sleep(0.05)
    }
  }
})

test_that("nothing reported holds the key or the transport's error", {
  reported <- list()
  app <- echo_app(
    fake_api(function(n, url) stop("bad header: secret-key-123")),
    api_key = "secret-key-123",
    on_error = function(error) reported[[length(reported) + 1L]] <<- error
  )
  res <- request(app, "91.0.0.1")
  expect_length(reported, 1)
  text <- paste(c(conditionMessage(reported[[1]]), deparse(reported[[1]])), collapse = " ")
  expect_no_match(text, "secret-key-123")
  expect_no_match(as.character(res$body), "secret-key-123")
  expect_null(conditionCall(reported[[1]]))
})

test_that("an on_error that fails does not fail the request", {
  app <- echo_app(
    fake_api(function(n, url) answer(500L, "{}")),
    on_error = function(error) stop("logger down")
  )
  res <- request(app, "91.0.0.1")
  expect_equal(res$status, 200)
  expect_equal(json(res)$error, "http_500")
})

test_that("an on_error whose promise is rejected is no trouble either", {
  app <- echo_app(
    fake_api(function(n, url) answer(500L, "{}")),
    on_error = function(error) promises::promise_reject("logger down")
  )
  expect_equal(request(app, "91.0.0.1")$status, 200)
  expect_no_warning(for (i in 1:5) later::run_now(0.05))
})

test_that("warns once when a forwarded request has no public address", {
  reported <- character()
  app <- echo_app(fake_api(), on_error = function(error) reported <<- c(reported, conditionMessage(error)))
  seen(app)
  expect_length(reported, 0) # local development: nothing forwarded, nothing to say
  seen(app, "10.0.0.1")
  seen(app, "10.0.0.2")
  expect_length(reported, 1)
  expect_match(reported, "trusted_proxies")
})
