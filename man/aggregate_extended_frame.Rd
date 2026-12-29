\name{aggregate_extended_frame}
\alias{aggregate_extended_frame}
\title{Sum Expected Outcome Counts by Group}
\description{
Multiply each cell probability by its population and sum the resulting
counts separately for each draw.
}
\usage{
aggregate_extended_frame(frame, posterior, by = character())
}
\arguments{
  \item{frame}{Original population data frame with unique cell keys and counts.}
  \item{posterior}{Posterior probability object returned by \code{predict_sequential_logit}.}
  \item{by}{Grouping column names. Use \code{character()} to combine all cells.}
}
\details{
Cells match by key values. With no grouping columns, the result gives
population totals for each outcome. Supply all original key columns to
retain cell detail for calibration. When population draws are present,
counts and probabilities pair by draw number.
}
\value{
A data frame with one row per group and outcome. With the default count
name, N is the mean count and \code{N_draw_1}, \code{N_draw_2} and
subsequent columns hold individual draws.
}
\seealso{
\code{\link{predict_sequential_logit}},
\code{\link{collapse_extended_frame}},
\code{\link{rake_extended_frame}}
}
\examples{
survey <- data.frame(
  area = rep(letters[1:4], each = 60),
  vote = c(rep(c("A", "B"), c(20, 40)), rep(c("A", "B"), c(25, 35)),
           rep(c("A", "B"), c(35, 25)), rep(c("A", "B"), c(40, 20)))
)
frame <- data.frame(area = letters[1:4], N = c(100, 200, 150, 250))
set.seed(42)
fit <- fit_sequential_logit(survey, "vote", "area", frame = frame,
                            depth = 0, log_file = tempfile())
post <- predict_sequential_logit(fit, n_draws = 20, write_files = FALSE)
aggregate_extended_frame(frame, post)[, c("vote", "N")]
}
