\name{ipwho_filter}
\alias{ipwho_filter}
\alias{pr_ipwho}
\title{Look up the visitor's IP address}
\description{
A 'plumber' filter that asks the IP geolocation API of 'IPWho.org' about the
visitor and sets \code{req$ipwho}. It never fails the request: if there is no
answer, the fields are \code{NA} and \code{req$ipwho$error} says why.
\code{pr_ipwho()} adds the filter to a router.
}
\usage{
ipwho_filter(api_key = Sys.getenv("IPWHO_API_KEY"), timeout = 1.5,
  cache_ttl = 86400, max_entries = 10000, trusted_proxies = 0,
  get_ip = NULL, skip = NULL, on_error = NULL, fetch = NULL)

pr_ipwho(pr, ...)
}
\arguments{
\item{api_key}{Your API key. Free key: \url{https://www.ipwho.org/free-plan}.}
\item{timeout}{Seconds a request waits for a lookup, up to 60.}
\item{cache_ttl}{Seconds an answer is kept.}
\item{max_entries}{Most addresses kept in memory.}
\item{trusted_proxies}{How many of your own proxies add to
\code{X-Forwarded-For}. With 0, the header is not read.}
\item{get_ip}{A function of \code{req} that returns the visitor's address. It
replaces \code{trusted_proxies}.}
\item{skip}{A function of \code{req}. Return \code{TRUE} to make no lookup.}
\item{on_error}{A function of the error, which has \code{code} and
\code{status}. The default prints a message.}
\item{fetch}{A function of \code{url}, \code{headers} and \code{timeout} that
returns a list with \code{status} and \code{body}. It must not follow
redirects, and must give up after \code{timeout} seconds.}
\item{pr}{A 'plumber' router.}
\item{...}{Passed to \code{ipwho_filter()}.}
}
\value{
\code{ipwho_filter()} returns a filter function. \code{pr_ipwho()} returns the
router.
}
