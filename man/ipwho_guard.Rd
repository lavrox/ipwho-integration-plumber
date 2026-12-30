\name{ipwho_guard}
\alias{ipwho_guard}
\title{Block or allow countries for one endpoint}
\description{
Wraps the function of one endpoint in a country rule. Add the lookup, with
\code{\link{pr_ipwho}}, to the router.
}
\usage{
ipwho_guard(handler, block = NULL, allow = NULL, unknown = "allow",
  status = 403, on_block = NULL)
}
\arguments{
\item{handler}{The endpoint's function.}
\item{block}{Two-letter country codes to refuse.}
\item{allow}{Two-letter country codes to let through.}
\item{unknown}{What to do when the country is not known: \code{"allow"} or
\code{"block"}.}
\item{status}{The status of a refusal.}
\item{on_block}{A function of \code{req} and \code{res} that makes your own
refusal. Its value is the response.}
}
\value{
A function to use as the endpoint.
}
