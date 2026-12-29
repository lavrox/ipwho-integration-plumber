# Reading IP addresses. Base R has no IP type, so the two forms are read here.

# Four numbers, or NULL.
parse_ipv4 <- function(x) {
  if (!grepl("^[0-9]{1,3}(\\.[0-9]{1,3}){3}$", x)) return(NULL)
  parts <- strsplit(x, ".", fixed = TRUE)[[1]]
  if (any(nchar(parts) > 1 & startsWith(parts, "0"))) return(NULL)
  numbers <- as.integer(parts)
  if (any(numbers > 255L)) return(NULL)
  numbers
}

# Eight 16-bit groups, or NULL.
parse_ipv6 <- function(x) {
  if (!grepl("^[0-9A-Fa-f:.]+$", x) || !grepl(":", x, fixed = TRUE)) return(NULL)
  if (grepl(".", x, fixed = TRUE)) {
    # An IPv4 address written at the end.
    last <- sub("^.*:", "", x)
    v4 <- parse_ipv4(last)
    if (is.null(v4)) return(NULL)
    x <- paste0(
      substr(x, 1, nchar(x) - nchar(last)),
      sprintf("%x:%x", v4[1] * 256L + v4[2], v4[3] * 256L + v4[4])
    )
  }
  if (grepl(":::", x, fixed = TRUE)) return(NULL)
  # A single colon can't start or end an address.
  if (grepl("^:[^:]", x) || grepl("[^:]:$", x)) return(NULL)

  split <- function(part) if (nzchar(part)) strsplit(part, ":", fixed = TRUE)[[1]] else character()
  gaps <- gregexpr("::", x, fixed = TRUE)[[1]]
  if (gaps[1] == -1L) {
    groups <- split(x)
    if (length(groups) != 8L) return(NULL)
  } else {
    if (length(gaps) > 1L) return(NULL)
    left <- split(substr(x, 1, gaps[1] - 1L))
    right <- split(substr(x, gaps[1] + 2L, nchar(x)))
    if (length(left) + length(right) > 7L) return(NULL)
    groups <- c(left, rep("0", 8L - length(left) - length(right)), right)
  }
  if (!all(grepl("^[0-9A-Fa-f]{1,4}$", groups))) return(NULL)
  strtoi(groups, 16L)
}

# Private, local and reserved ranges have no location, and asking about them
# still uses a lookup, so these are not sent.
reserved_ipv4 <- list(
  c("0.0.0.0", 8), c("10.0.0.0", 8), c("100.64.0.0", 10), c("127.0.0.0", 8),
  c("169.254.0.0", 16), c("172.16.0.0", 12), c("192.168.0.0", 16),
  c("192.0.0.0", 24), c("192.0.2.0", 24), c("198.18.0.0", 15),
  c("198.51.100.0", 24), c("203.0.113.0", 24), c("224.0.0.0", 4),
  c("240.0.0.0", 4)
)

is_public_ipv4 <- function(numbers) {
  value <- sum(numbers * c(16777216, 65536, 256, 1))
  for (range in reserved_ipv4) {
    size <- 2^(32 - as.integer(range[[2]]))
    base <- sum(parse_ipv4(range[[1]]) * c(16777216, 65536, 256, 1))
    if (value %/% size == base %/% size) return(FALSE)
  }
  TRUE
}

is_public_ipv6 <- function(g) {
  first <- g[1]
  !(
    (all(g[1:7] == 0L) && g[8] <= 1L) ||                        # :: and ::1
      (first == 0x64L && g[2] == 0xff9bL && all(g[3:6] == 0L)) || # 64:ff9b::/96
      (first == 0x2001L && g[2] == 0x0db8L) ||                    # 2001:db8::/32
      bitwAnd(first, 0xfe00L) == 0xfc00L ||                       # fc00::/7
      bitwAnd(first, 0xffc0L) == 0xfe80L ||                       # fe80::/10
      bitwAnd(first, 0xff00L) == 0xff00L                          # ff00::/8
  )
}

# A public IP address in plain form, or NULL.
public_ip <- function(value) {
  if (!is.character(value) || length(value) != 1L || is.na(value)) return(NULL)
  # A header can hold any bytes; only ASCII can be part of an address.
  ip <- trimws(iconv(value, "latin1", "ASCII", sub = "?"))
  if (is.na(ip) || nchar(ip) > 100L) return(NULL)
  # Some load balancers add a port: 203.0.113.7:5555 or [2001:db8::1]:5555.
  ip <- sub("^\\[(.*)\\](:[0-9]+)?$", "\\1", ip)
  ip <- sub("^([0-9.]+):[0-9]+$", "\\1", ip)
  ip <- sub("%.*$", "", ip) # zone ID

  if (grepl(":", ip, fixed = TRUE)) {
    g <- parse_ipv6(ip)
    if (is.null(g)) return(NULL)
    if (!(all(g[1:5] == 0L) && g[6] == 0xffffL)) {
      return(if (is_public_ipv6(g)) ip else NULL)
    }
    # An IPv4 address written as IPv6, in any spelling, is looked up as IPv4.
    ip <- paste(c(g[7] %/% 256L, g[7] %% 256L, g[8] %/% 256L, g[8] %% 256L), collapse = ".")
  }
  numbers <- parse_ipv4(ip)
  if (is.null(numbers) || !is_public_ipv4(numbers)) return(NULL)
  ip
}

# IPv4 addresses are cached one by one. IPv6 addresses are cached by their /64,
# the block one connection usually gets, so a visitor who changes address inside
# it doesn't use up a lookup each time.
cache_key <- function(ip) {
  if (!grepl(":", ip, fixed = TRUE)) return(ip)
  paste0(paste(sprintf("%x", parse_ipv6(ip)[1:4]), collapse = ":"), "::/64")
}
