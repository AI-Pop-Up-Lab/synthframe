\name{collapse_extended_frame}
\alias{collapse_extended_frame}
\title{Keep Mean Outcome Counts for Each Cell}
\description{
Expand each original cell into one row per outcome and average the expected
counts over draws.
}
\usage{
collapse_extended_frame(frame, posterior)
}
\arguments{
  \item{frame}{Original population data frame with unique cell keys and counts.}
  \item{posterior}{Posterior probability object returned by \code{predict_sequential_logit}.}
}
\details{
Cell keys match by value. For varying populations, the function averages the
products of matched population and probability draws. Use
\code{aggregate_extended_frame} with all cell keys to keep individual draws.
}
\value{
A data frame containing the original cell keys, the outcome and the mean
count. Summing over outcomes recovers the cell population for a fixed frame.
}
\seealso{
\code{\link{predict_sequential_logit}},
\code{\link{aggregate_extended_frame}}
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
means <- collapse_extended_frame(frame, post)
aggregate(N ~ area, means, sum)
}
