\name{process_area_covariates}
\alias{process_area_covariates}
\title{Prepare Area Predictors for Sequential Models}
\description{
Convert historical outcome totals into conditional shares for each model
stage.
}
\usage{
process_area_covariates(area_data, area_variable, outcome_variable,
    value_variable, outcome_order = NULL)
}
\arguments{
  \item{area_data}{Data frame, CSV path or named list of either. List names become predictor
    names.}
  \item{area_variable}{Name of the column identifying areas.}
  \item{outcome_variable}{Name of the column identifying outcome levels.}
  \item{value_variable}{Name of one nonnegative numeric value column.}
  \item{outcome_order}{Optional vector of outcome levels in the desired order.}
}
\details{
Supply at most one row per area and outcome. Missing pairs count as zero.
Each dataset must cover the same areas and include every modeled outcome
somewhere. At each stage, divide the current outcome value by the sum over
remaining outcomes. A zero denominator gives zero. For example, with counts
50, 30 and 20, the second stage share is 30 divided by 50.
}
\value{
Without an order, an area by outcome matrix or named list of matrices for
the fitter to process. With an order, a named list of matrices, one per
fitted stage, with areas in rows and datasets in columns.
}
\seealso{
\code{\link{fit_sequential_logit}}
}
\examples{
history <- data.frame(area = "east", vote = c("A", "B", "C"),
                      N = c(50, 30, 20))
shares <- process_area_covariates(history, "area", "vote", "N",
                                  c("A", "B", "C"))
shares[["B"]]
}
