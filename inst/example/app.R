# Run from the repository root after installing the package:
#   IPWHO_API_KEY=your-key TRUSTED_PROXIES=1 Rscript inst/example/app.R
#   curl -H 'X-Forwarded-For: 91.0.0.1' http://127.0.0.1:8000/
# TRUSTED_PROXIES=1 lets the header above stand in for a visitor's address while
# you test. In production, set it to the number of proxies you really have.
library(plumber)
library(ipwhoPlumber)

# Only for Australia and New Zealand, and refused when the country is unknown.
members <- pr() |>
  pr_ipwho_allow(c("AU", "NZ"), unknown = "block") |>
  pr_get("/", function() "Kia ora, and g'day.")

# Refused for Antarctica, as an example.
shop <- function(req) {
  currency <- req$ipwho$currency
  paste("Shop open. Prices in", if (is.na(currency)) "USD" else currency)
}

app <- pr() |>
  pr_set_serializer(serializer_unboxed_json(null = "null", na = "null")) |>
  pr_ipwho(
    trusted_proxies = as.numeric(Sys.getenv("TRUSTED_PROXIES", "0")),
    skip = function(req) req$PATH_INFO == "/favicon.ico"
  ) |>
  pr_get("/", function(req) {
    req$ipwho[c("country_code", "currency", "timezone", "is_vpn", "is_tor", "error")]
  }) |>
  pr_get("/shop", ipwho_guard(shop, block = "AQ")) |>
  pr_mount("/members", members)

pr_run(app, port = as.integer(Sys.getenv("PORT", "8000")))
