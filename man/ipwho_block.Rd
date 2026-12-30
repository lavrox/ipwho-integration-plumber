\name{ipwho_block}
\alias{ipwho_block}
\alias{ipwho_allow}
\alias{pr_ipwho_block}
\alias{pr_ipwho_allow}
\title{Block or allow countries}
\description{
Filters that refuse visitors by country, for every endpoint of the router they
are added to, including what is mounted on it. Add the lookup, with
\code{\link{pr_ipwho}}, before them.
}
\usage{
ipwho_block(countries, unknown = "allow", status = 403, on_block = NULL)

ipwho_allow(countries, unknown = "allow", status = 403, on_block = NULL)

pr_ipwho_block(pr, countries, unknown = "allow", status = 403,
  on_block = NULL)

pr_ipwho_allow(pr, countries, unknown = "allow", status = 403,
  on_block = NULL)
}
\arguments{
\item{countries}{Two-letter country codes.}
\item{unknown}{What to do when the country is not known: \code{"allow"} or
\code{"block"}.}
\item{status}{The status of a refusal.}
\item{on_block}{A function of \code{req} and \code{res} that makes your own
refusal. Its value is the response.}
\item{pr}{A 'plumber' router.}
}
\value{
\code{ipwho_block()} and \code{ipwho_allow()} return a filter function. The
\code{pr_} forms return the router.
}
