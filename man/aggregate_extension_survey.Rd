\name{aggregate_extension_survey}
\alias{aggregate_extension_survey}
\title{Count Survey Outcomes by Predictor Cell}
\description{
Combine respondents with identical predictor values into a single row of
outcome counts.
}
\usage{
aggregate_extension_survey(survey, extension_variable, predictors, no_vote,
    outcome_order = NULL)
}
\arguments{
  \item{survey}{Respondent-level data frame.}
  \item{extension_variable}{Name of the categorical outcome column.}
  \item{predictors}{Names of columns defining a cell.}
  \item{no_vote}{Outcome label for nonvoting, if present.}
  \item{outcome_order}{Optional vector of outcome levels in the desired order.}
}
\details{
Empty strings count as missing. Incomplete rows are dropped with a warning.
By default, all recorded choices determine decreasing frequency order, with
ties broken by label. Each outcome needs at least one complete row. A
specified nonvoting label always comes first, even with an explicit order.
}
\value{
A list with cells (distinct predictors in first appearance order), counts
(cell by outcome table), \code{outcome_order} (column labels) and omitted
(number of incomplete rows).
}
\seealso{
\code{\link{fit_sequential_logit}}
}
\examples{
survey <- data.frame(area = c("east", "east", "west"),
                     vote = c("A", "B", "A"))
tab <- aggregate_extension_survey(survey, "vote", "area", no_vote = NULL)
cbind(tab$cells, as.matrix(tab$counts))
}
