# Each rule test adds a rule to a router with the lookup, then asks as a visitor
# from Germany (what the stand-in API says for every address).
hello <- function() "secret content"

test_that("a block list refuses a listed country and lets others through", {
  blocked <- lookup_app(fake_api()) |> pr_get("/", hello) |> pr_ipwho_block(c(" de ", ""))
  res <- request(blocked, "91.0.0.1")
  expect_equal(res$status, 403)
  expect_equal(header(res, "Cache-Control"), "private, no-store")
  expect_no_match(as.character(res$body), "secret")

  legal <- lookup_app(fake_api()) |> pr_get("/", hello) |> pr_ipwho_block("DE", status = 451)
  expect_equal(request(legal, "91.0.0.1")$status, 451)

  other <- lookup_app(fake_api()) |> pr_get("/", hello) |> pr_ipwho_block("FR")
  expect_equal(request(other, "91.0.0.1")$status, 200)

  none <- lookup_app(fake_api()) |> pr_get("/", hello) |> pr_ipwho_block(character())
  expect_equal(request(none, "91.0.0.1")$status, 200)
})

test_that("an allow list lets through only the listed countries", {
  eu <- lookup_app(fake_api()) |> pr_get("/", hello) |> pr_ipwho_allow(c("DE", "FR"))
  expect_equal(request(eu, "91.0.0.1")$status, 200)
  au <- lookup_app(fake_api()) |> pr_get("/", hello) |> pr_ipwho_allow("AU")
  expect_equal(request(au, "91.0.0.1")$status, 403)
})

test_that("a rule covers what is not an endpoint too", {
  app <- lookup_app(fake_api()) |> pr_get("/", hello) |> pr_ipwho_block("DE")
  expect_equal(request(app, "91.0.0.1", path = "/nothing")$status, 403)
  for (method in c("HEAD", "OPTIONS", "POST")) {
    expect_equal(request(app, "91.0.0.1", method = method)$status, 403, info = method)
  }
})

test_that("an app-wide rule covers static files", {
  folder <- tempfile()
  dir.create(folder)
  writeLines("secret content", file.path(folder, "file.txt"))
  app <- lookup_app(fake_api(function(n, url) {
    answer(200L, if (grepl("91.0.0.2", url, fixed = TRUE)) australia else germany)
  })) |>
    pr_static("/files", folder) |>
    pr_ipwho_block("DE")
  expect_equal(request(app, "91.0.0.2", path = "/files/file.txt")$status, 200)
  for (path in c("/files/file.txt", "/files/%66ile.txt")) {
    expect_equal(request(app, "91.0.0.1", path = path)$status, 403, info = path)
  }
})

test_that("an unknown country is let through, unless unknown is \"block\"", {
  api <- fake_api(function(n, url) answer(500L, "{}"))
  lenient <- lookup_app(api) |>
    pr_get("/", hello) |>
    pr_ipwho_allow("AU") |>
    pr_ipwho_block("DE")
  expect_equal(request(lenient, "91.0.0.1")$status, 200)
  strict <- lookup_app(api) |> pr_get("/", hello) |> pr_ipwho_block("DE", unknown = "block")
  expect_equal(request(strict, "91.0.0.1")$status, 403)
})

test_that("a mounted router's rule and a guarded endpoint hold for every spelling of the path", {
  for (country in c("DE", "AU")) {
    reply <- if (country == "DE") germany else australia
    members <- pr() |>
      pr_ipwho_allow("AU") |>
      pr_get("/", hello) |>
      pr_get("/list", hello)
    app <- lookup_app(fake_api(function(n, url) answer(200L, reply))) |>
      pr_get("/", function() "home") |>
      pr_get("/shop", ipwho_guard(hello, block = "DE")) |>
      pr_mount("/members", members)
    served <- c("/members/", "/members/list", "/shop")
    other <- c(
      "/members", "//members/", "/MEMBERS/", "/%6Dembers/", "/members//", "/members//list",
      "/members/list/", "/x/../members/", "/shop/", "//shop", "/SHOP", "/%73hop", "/./shop"
    )
    for (path in served) {
      status <- request(app, "91.0.0.1", path = path)$status
      expect_equal(status, if (country == "DE") 403 else 200, info = paste(country, path))
    }
    if (country == "DE") {
      for (path in other) {
        res <- request(app, "91.0.0.1", path = path)
        expect_no_match(paste(as.character(res$body), collapse = ""), "secret", info = path)
      }
      expect_equal(request(app, "91.0.0.1")$status, 200) # outside the rules
    }
  }
})

test_that("ipwho_guard passes on what the endpoint's function asks for", {
  app <- lookup_app(fake_api()) |>
    pr_get("/item/<id:int>", ipwho_guard(function(id, colour = "red") list(id = id, colour = colour), block = "FR")) |>
    pr_get("/all", ipwho_guard(function(req, ...) list(ip = req$ipwho$ip, more = list(...)$more), allow = "DE"))
  expect_equal(json(request(app, "91.0.0.1", path = "/item/7", query = "?colour=blue&req=x&res=y")),
               list(id = 7L, colour = "blue"))
  expect_equal(json(request(app, "91.0.0.1", path = "/all", query = "?more=1&req=x")),
               list(ip = "91.0.0.1", more = "1"))
  both <- lookup_app(fake_api()) |> pr_get("/", ipwho_guard(hello, block = "FR", allow = "AU"))
  expect_equal(request(both, "91.0.0.1")$status, 403)
})

test_that("rules work in an annotated plumber file", {
  file <- tempfile(fileext = ".R")
  writeLines(c(
    "library(ipwhoPlumber)",
    sprintf("reply <- %s", paste(deparse(germany), collapse = "")),
    "#* @filter ipwho",
    "ipwho_filter(api_key = 'test-key', fetch = function(url, headers, timeout) list(status = 200L, body = reply))",
    "#* @get /shop",
    "ipwho_guard(function() 'secret content', block = 'DE')",
    "#* @get /open",
    "ipwho_guard(function() 'open', block = 'FR')"
  ), file)
  app <- plumb(file)
  expect_equal(request(app, path = "/shop", from = "91.0.0.1")$status, 403)
  expect_equal(request(app, path = "/open", from = "91.0.0.1")$status, 200)
})

test_that("a custom refusal hook never lets the request through", {
  ran <- FALSE
  endpoint <- function() {
    ran <<- TRUE
    "secret content"
  }
  hooks <- list(
    nothing = list(function(req, res) NULL, 403),
    forward = list(function(req, res) plumber::forward(), 403),
    redirect = list(function(req, res) {
      res$status <- 302L
      res$setHeader("Location", "/sorry")
      res$body <- ""
      res
    }, 302),
    value = list(function(req, res) list(reason = "country"), 403),
    failing = list(function(req, res) stop("view missing"), 403)
  )
  for (name in names(hooks)) {
    hook <- hooks[[name]][[1]]
    apps <- list(
      filter = lookup_app(fake_api()) |> pr_get("/", endpoint) |> pr_ipwho_block("DE", on_block = hook),
      guard = lookup_app(fake_api()) |> pr_get("/", ipwho_guard(endpoint, block = "DE", on_block = hook))
    )
    for (kind in names(apps)) {
      res <- request(apps[[kind]], "91.0.0.1")
      info <- paste(kind, name)
      expect_equal(res$status, hooks[[name]][[2]], info = info)
      expect_no_match(paste(as.character(res$body), collapse = ""), "secret", info = info)
      expect_false(ran, info = info)
    }
  }
})

test_that("a country rule without the lookup is an error, not a silent pass", {
  ran <- FALSE
  endpoint <- function() {
    ran <<- TRUE
    "secret content"
  }
  apps <- list(
    filter = pr() |> pr_get("/", endpoint) |> pr_ipwho_block("DE"),
    guard = pr() |> pr_get("/", ipwho_guard(endpoint, block = "DE")),
    wrong_order = pr() |>
      pr_get("/", endpoint) |>
      pr_ipwho_block("FR") |>
      pr_ipwho(api_key = "k", fetch = fake_api()$fetch)
  )
  for (name in names(apps)) {
    res <- request(apps[[name]], from = "91.0.0.1")
    expect_equal(res$status, 500, info = name)
    expect_false(ran, info = name)
  }
})

test_that("setup mistakes fail at start", {
  previous <- Sys.getenv("IPWHO_API_KEY", unset = NA)
  on.exit(if (!is.na(previous)) Sys.setenv(IPWHO_API_KEY = previous))
  Sys.unsetenv("IPWHO_API_KEY")
  expect_error(ipwho_filter(), "IPWHO_API_KEY")
  expect_error(ipwho_filter(api_key = "  "), "IPWHO_API_KEY")
  expect_error(ipwho_filter(api_key = NULL), "IPWHO_API_KEY")
  expect_error(ipwho_filter(api_key = "a\nb"), "spaces or line breaks")

  bad <- list(
    list(timeout = "1.5"), list(timeout = NA), list(timeout = 0), list(timeout = 1500),
    list(cache_ttl = -1), list(cache_ttl = "50"), list(max_entries = 0), list(max_entries = 1.5),
    list(trusted_proxies = -1), list(trusted_proxies = TRUE), list(get_ip = "x-real-ip"),
    list(skip = TRUE), list(on_error = 1), list(fetch = "curl")
  )
  for (option in bad) {
    expect_error(do.call(ipwho_filter, c(list(api_key = "k"), option)), names(option), info = names(option))
  }

  expect_error(ipwho_block(1), "two-letter")
  expect_error(ipwho_block(NA_character_), "two-letter")
  expect_error(ipwho_block("Germany"), "two-letter")
  expect_error(ipwho_block("uk"), "GB")
  expect_error(ipwho_block("EU"), "not a country")
  expect_error(ipwho_allow(character()), "empty")
  expect_error(ipwho_allow(""), "empty")
  expect_error(ipwho_block("DE", unknown = "deny"), "unknown")
  expect_error(ipwho_block("DE", status = "403"), "status")
  expect_error(ipwho_block("DE", status = 100), "status")
  expect_error(ipwho_block("DE", on_block = "/sorry"), "on_block")
  expect_error(ipwho_guard(hello), "block, allow or both")
  expect_error(ipwho_guard("hello", block = "DE"), "function")
})

test_that("an asynchronous on_block that calls forward() later does not let the request through", {
  later_on <- function(fun) promises::then(promises::promise_resolve(1), function(x) fun())
  ran <- 0L
  page <- function() {
    ran <<- ran + 1L
    "secret content"
  }
  hooks <- list(
    forwards = list(function(req, res) later_on(function() plumber::forward()), "not available"),
    nothing = list(function(req, res) later_on(function() NULL), "not available"),
    body = list(function(req, res) {
      later_on(function() {
        res$body <- "go away"
        res
      })
    }, "go away")
  )
  for (name in names(hooks)) {
    hook <- hooks[[name]][[1]]
    apps <- list(
      filter = lookup_app(fake_api()) |> pr_get("/", page) |> pr_ipwho_block("DE", on_block = hook),
      guard = lookup_app(fake_api()) |> pr_get("/", ipwho_guard(page, block = "DE", on_block = hook))
    )
    for (where in names(apps)) {
      res <- settled(request(apps[[where]], "91.0.0.1"))
      expect_equal(res$status, 403, info = paste(where, name))
      expect_match(as.character(res$body), hooks[[name]][[2]], info = paste(where, name))
    }
  }
  expect_equal(ran, 0L)
})

test_that("a mounted router with its own lookup is not bound by what the outer one skipped or missed", {
  outer <- list(
    skipped = lookup_app(fake_api(), skip = function(req) TRUE),
    failed = lookup_app(fake_api(function(n, url) answer(500L, "{}")))
  )
  for (name in names(outer)) {
    members <- lookup_app(fake_api()) |> pr_get("/", hello) |> pr_ipwho_block("DE")
    app <- outer[[name]] |> pr_mount("/members", members)
    expect_equal(request(app, "91.0.0.1", path = "/members/")$status, 403, info = name)
  }
})

test_that("a rule on a mounted router refuses before a graphics serializer runs", {
  skip_if_not(capabilities("png"), "no PNG device")
  for (country in c("DE", "AU")) {
    drawn <- 0L
    chart <- function() {
      drawn <<- drawn + 1L
      plot(1)
    }
    charts <- pr() |>
      pr_ipwho_block("DE") |>
      pr_get("/png", chart, serializer = serializer_png()) |>
      pr_get("/pdf", chart, serializer = serializer_pdf())
    reply <- if (country == "DE") germany else australia
    app <- lookup_app(fake_api(function(n, url) answer(200L, reply))) |> pr_mount("/charts", charts)
    png <- request(app, "91.0.0.1", path = "/charts/png")
    pdf <- request(app, "91.0.0.1", path = "/charts/pdf")
    if (country == "DE") {
      for (res in list(png, pdf)) {
        expect_equal(res$status, 403)
        expect_equal(as.character(res$body), "Sorry, this is not available in your country.")
      }
      expect_equal(drawn, 0L)
    } else {
      expect_equal(png$status, 200)
      expect_equal(png$body[2:4], charToRaw("PNG"))
      expect_equal(pdf$body[1:4], charToRaw("%PDF"))
      expect_equal(drawn, 2L)
    }
  }
})

test_that("a guard on a graphics endpoint still refuses, though not with the refusal message", {
  skip_if_not(capabilities("png"), "no PNG device")
  drawn <- 0L
  chart <- function() {
    drawn <<- drawn + 1L
    plot(1)
  }
  app <- lookup_app(fake_api()) |>
    pr_get("/png", ipwho_guard(chart, block = "DE"), serializer = serializer_png())
  res <- request(app, "91.0.0.1", path = "/png")
  expect_true(res$status %in% c(403, 500))
  expect_equal(drawn, 0L)
})
