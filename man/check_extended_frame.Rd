\name{check_extended_frame}
\alias{check_extended_frame}
\title{Compare Estimated Shares with Benchmarks}
\description{
Compare group shares before or after calibration with an external table of
population shares.
}
\usage{
check_extended_frame(extended_frame, targets, by, extension_variable,
    target_variable = "target", count_variable = "N", plot_file = NULL,
    outcome_order = NULL, coverage_tolerance = 0, no_vote = NULL,
    draw_plot = TRUE)
}
\arguments{
  \item{extended_frame}{Frame with one row per population cell and outcome combination.}
  \item{targets}{Benchmark table with grouping columns, outcome labels and population shares
    between zero and one.}
  \item{by}{Grouping column names. Use \code{character()} to combine all cells.}
  \item{extension_variable}{Name of the categorical outcome column.}
  \item{target_variable}{Name of the column holding target values.}
  \item{count_variable}{Name of the population count column.}
  \item{plot_file}{Path for a PNG plot, when requested.}
  \item{outcome_order}{Optional vector of outcome levels in the desired order.}
  \item{coverage_tolerance}{Numerical tolerance used when checking interval coverage.}
  \item{no_vote}{Outcome label for nonvoting, if present.}
  \item{draw_plot}{Whether to draw the benchmark plot.}
}
\details{
Supply targets on the population scale. When \code{no_vote} identifies
nonvoters, include their target in each group with party targets. Party
shares then use voters as the denominator, while nonvoting uses the entire
population. Set \code{draw_plot} to \code{FALSE} for a numerical check
alone.
}
\value{
Invisibly, a list with comparison (targets, estimates and 90 percent
intervals), metrics (bias and root mean square error in percentage points,
Spearman correlation and interval coverage in percent) and \code{plot_file}.
Intervals and coverage are missing without draws.
}
\seealso{
\code{\link{check_post_rake}},
\code{\link{rake_extended_frame}}
}
\examples{
frame <- data.frame(area = c("east", "west"), N = c(100, 200))
extended <- data.frame(area = rep(frame$area, each = 2),
                       vote = rep(c("A", "B"), 2), N = c(40, 60, 100, 100))
targets <- data.frame(vote = c("A", "B"), target = c(0.6, 0.4))
check <- check_extended_frame(extended, targets, character(), "vote",
                              draw_plot = FALSE)
check$comparison
}
