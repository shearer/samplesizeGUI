\name{run_app}
\alias{run_app}
\title{Launch the Sample Size Calculator}
\usage{
run_app(...)
}
\arguments{
\item{...}{Additional arguments passed to \code{\link[shiny]{runApp}},
e.g. \code{port}, \code{launch.browser}.}
}
\value{
Called for its side effect. Does not return a meaningful value.
}
\description{
Opens an interactive Shiny application for computing sample sizes for
t-tests and the Wilcoxon-Mann-Whitney test with ordered categorical
responses.
}
\examples{
if (interactive()) {
  run_app()
}
}
