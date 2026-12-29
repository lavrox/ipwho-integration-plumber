# ipwhoPlumber

IP geolocation filters for [plumber](https://www.rplumber.io), using the [IPWho.org](https://www.ipwho.org) IP geolocation API. Add one line and each request carries the visitor's country, currency, time zone and VPN and Tor flags. Block or allow countries with one more.

Beyond plumber, it uses the `curl`, `jsonlite` and `promises` packages. R 4.3 or later and plumber 1.3 or later in the 1.x line (CI tests R 4.3 and 4.6, with plumber 1.3.3). plumber2 is not supported.

## Install

```r
install.packages("ipwhoPlumber")
```

Until the first release, install from GitHub: `remotes::install_github("lavrox/ipwho-integration-plumber")`.

## Set up

Get an API key from the [free plan](https://www.ipwho.org/free-plan) (2,000 lookups a day, no card), and keep it on your server:

```bash
export IPWHO_API_KEY=your-key
```

or put `IPWHO_API_KEY=your-key` in a `.Renviron` file that you don't commit.

The key is checked when the router is built, so your tests need one set too. Any value will do there: requests from your own machine are private, and nothing is sent for them.

## Use

```r
library(plumber)
library(ipwhoPlumber)

members <- pr() |>
  pr_ipwho_allow(c("AU", "NZ")) |>
  pr_get("/", function() "members")

pr() |>
  pr_ipwho() |> # sets req$ipwho. Behind your own proxy, see "Behind a proxy"
  pr_get("/", function(req) req$ipwho[c("country_code", "currency", "timezone", "is_vpn")]) |>
  pr_get("/shop", ipwho_guard(function() "shop", block = "AQ")) |> # one endpoint
  pr_mount("/members", members) |> # a group: /members/ and below
  pr_run()
```

A mounted router's home is `/members/`, with the slash.

In an annotated plumber file:

```r
library(ipwhoPlumber)

#* @filter ipwho
ipwho_filter()

#* @get /
function(req) req$ipwho$country_code

#* @get /shop
ipwho_guard(function() "shop", block = "AQ")
```

## What `req$ipwho` holds

For the address `91.0.0.1`:

| Field | Example | |
| --- | --- | --- |
| `ip` | `"91.0.0.1"` | The public address that was looked up. |
| `country_code` | `"DE"` | Two-letter country code. |
| `country` | `"Germany"` | |
| `is_eu` | `TRUE` | Is the country in the EU. |
| `currency` | `"EUR"` | The currency of the country. |
| `timezone` | `"Europe/Berlin"` | IANA time zone name. |
| `is_vpn` | `FALSE` | VPN flag. |
| `is_tor` | `FALSE` | Tor flag. |
| `data` | a list: `geoLocation`, `timezone`, `currency`, `security` | The API's reply, with its own key names (for example `postal_Code`). |
| `error` | `NA` | Why there is no answer, if there is none. |

Any field can be `NA` (`data` is `NULL` when there is no reply), so compare with `isTRUE()` or `%in%`. Region and city in `data` often are missing. Location from an IP address is an estimate, and a visitor using a VPN can appear to be in another country. The VPN and Tor flags are basic signals, not a fraud check.

## Block or allow countries

For every endpoint of a router:

```r
app |> pr_ipwho_block("AQ")                        # 403 for these
app |> pr_ipwho_block("AQ", status = 451)          # your own status
app |> pr_ipwho_allow("AU", unknown = "block")     # only these
app |> pr_ipwho_block("AQ", on_block = function(req, res) {
  res$status <- 302                                # your own response
  res$setHeader("Location", "/not-available")
  res$body <- ""
  res
})
```

For one endpoint, wrap its function: `ipwho_guard(handler, block = "AQ")` or `ipwho_guard(handler, allow = "AU")`, with the same `unknown`, `status` and `on_block`. The wrapped function can take the same arguments as before; give the types of path parameters in the path (`/item/<id:int>`). The API documentation page doesn't list the wrapped function's arguments, because plumber reads them from the wrapper; path parameters in the path and `#* @param` lines are still listed.

**Don't use `ipwho_guard` with a graphics serializer** (`@serializer png`, `pdf` and the like): a refused request gets an error or an empty image, not your refusal. Put those endpoints in a mounted router with the rule on it.

Add `pr_ipwho()` before any rule. A rule that runs without it is an error (500), never a pass.

What a rule covers:

- A rule added to your outermost router covers its endpoints, mounted routers, static files (`pr_static()`, `@assets`), the documentation page and unknown paths.
- A rule added to a mounted router covers what that router serves. An endpoint of the outer router, or a router mounted earlier, that answers the same path is not covered.
- A filter added before the rule that answers a request itself (a login filter, say) answers without the rule.
- An endpoint with `@preempt` for `__first__`, for a filter before the rule or for the rule itself skips the rule.
- Plumber does not serve WebSockets, and filters are not run for a WebSocket upgrade.

A refusal is marked `Cache-Control: private, no-store`. If a CDN or page cache answers without running your app, your rules don't run, so don't let it cache the pages you guard.

## When there is no answer

**By default, a visitor whose country is unknown is let through**, by both block and allow lists. This includes the case where your daily lookups have run out. Pass `unknown = "block"` to refuse unknown visitors instead. That also refuses visitors on your own machine or private network, and every new visitor while lookups can't be made.

A country that is already known stays known: if a later lookup for that address fails or is refused, the last answer is used.

A failed lookup never fails the request (an error raised by your own `get_ip` or `skip` goes to plumber's error handler). `req$ipwho$error` says what happened:

| `error` | Meaning |
| --- | --- |
| `no_public_ip` | The address is private, local or missing. Nothing was sent. |
| `not_found` | The API does not recognise the address. |
| `skipped` | Your `skip` function returned `TRUE`. |
| `timeout`, `network_error`, `bad_response`, `http_500`, `runtime_unavailable` and similar | The lookup failed. That address is tried again after a minute. After a `timeout` or `network_error`, no new lookups are made for 5 seconds. |
| `invalid_api_key`, `missing_entitlement`, `rate_limit_exceeded`, `burst_limit_exceeded` and other [API refusals](https://www.ipwho.org/docs/gettingstarted/errors) (401, 403, 429) | The API refused. The filter stops calling for a minute (a second for the burst limit), then tries again. |

Failures are printed with `message()`. Pass `on_error` to send them elsewhere. Your key is never in them.

## Behind a proxy

Plumber has no setting that says which proxies to trust, so by default the filter looks up `req$REMOTE_ADDR`, the machine that connected, and ignores `X-Forwarded-For`. Behind a proxy or load balancer, set `trusted_proxies` to the number of proxies you control; the address is then taken that many entries from the right of `X-Forwarded-For`:

```r
app |> pr_ipwho(trusted_proxies = 1)
```

Too low, and every visitor looks like your proxy: they all get no country, or the proxy's country, and no error says so. Too high, and a visitor can choose their own address and get past your rules. With no proxy, leave it at 0. It assumes that visitors can't reach your app except through those proxies.

On a host that puts the address in its own header, pass `get_ip`. `req$HEADERS` holds the header names in lower case, as they were sent:

```r
# Only if Cloudflare is in front.
app |> pr_ipwho(get_ip = function(req) unname(req$HEADERS["cf-connecting-ip"]))
```

The guide to [a visitor's real IP address](https://www.ipwho.org/guides/get-visitor-ip-address) covers common hosts.

## Lookups and caching

**An R process handles one request at a time.** While a lookup is waiting, every other request to that process waits too, for up to `timeout`. The cache means only an address it does not already hold does this. Keep `timeout` low, and run more than one process if you have much traffic.

Each new visitor address uses one lookup (IPv6 addresses in the same /64 share one). The answer is kept in memory for 24 hours. A restart empties the cache, and each process keeps its own. Bots have IP addresses too, so count their traffic when you choose a plan.

The time limit is enforced by libcurl. A libcurl built without a threaded or asynchronous DNS resolver cannot cut a slow DNS lookup short.

## Options

Arguments of `pr_ipwho()` and `ipwho_filter()`:

| Option | Default | |
| --- | --- | --- |
| `api_key` | `Sys.getenv("IPWHO_API_KEY")` | Sent in the `X-API-Key` header, never in the URL. |
| `timeout` | `1.5` | Seconds a request waits for a lookup. |
| `cache_ttl` | `86400` (24 hours) | Seconds an answer is kept. |
| `max_entries` | `10000` | Most addresses kept in memory. |
| `trusted_proxies` | `0` | See "Behind a proxy". |
| `get_ip(req)` | none | Where the visitor's address comes from. Replaces `trusted_proxies`. |
| `skip(req)` | none | Return `TRUE` to make no lookup, for example `req$PATH_INFO == "/health"`. Country rules then treat the country as unknown. |
| `on_error(error)` | `message` | Has `error$code` and `error$status`. |
| `fetch(url, headers, timeout)` | `curl` | Returns `list(status, body)`. For tests or your own HTTP client. It must not follow redirects, and must keep to the time limit. |

## Privacy

The filter sends visitors' IP addresses to IPWho.org. IP addresses can be personal data, so say so in your privacy notice.

## Links

- [IPWho.org](https://www.ipwho.org)
- [Free API key](https://www.ipwho.org/free-plan)
- [API documentation](https://www.ipwho.org/docs)
- [Source](https://github.com/lavrox/ipwho-integration-plumber)

Built and run by [Lavrox](https://lavrox.com). MIT licence.
