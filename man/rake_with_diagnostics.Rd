\name{rake_with_diagnostics}
\alias{rake_with_diagnostics}
\title{Calibrate Counts and Save Diagnostic Plots}
\description{
Run single-outcome calibration, compare the result with targets and plot
changes in unconstrained groups.
}
\usage{
rake_with_diagnostics(extended_frame, frame, targets, by,
    extension_variable, target_variable = "target", count_variable = "N",
    target_scale = c("share", "count"), output_dir = "data/output",
    outcome_order = NULL, area = by, tolerance = 1e-12,
    max_iterations = 1000L, no_vote = NULL)
}
\arguments{
  \item{extended_frame}{Frame with one row per population cell and outcome combination.}
  \item{frame}{Original population data frame with unique cell keys and counts.}
  \item{targets}{Table with grouping columns, outcome labels and target values.}
  \item{by}{Grouping column names. Use \code{character()} to combine all cells.}
  \item{extension_variable}{Name of the categorical outcome column.}
  \item{target_variable}{Name of the column holding target values.}
  \item{count_variable}{Name of the population count column.}
  \item{target_scale}{Use \code{"share"} for proportions or \code{"count"} for population counts.}
  \item{output_dir}{Directory for generated files.}
  \item{outcome_order}{Optional vector of outcome levels in the desired order.}
  \item{area}{Names of geographic columns used to identify local groupings.}
  \item{tolerance}{Numerical tolerance for calibration.}
  \item{max_iterations}{Maximum number of solver iterations.}
  \item{no_vote}{Outcome label for nonvoting, if present.}
}
\details{
Count targets are converted to shares for comparison. The function creates
the output directory and writes PNGs for outcome shares, original cell
totals and, when available, changes in unconstrained margins.
}
\value{
Invisibly, a list with frame (adjusted counts), \code{target_check} (the
\code{check_post_rake} result) and \code{change_plot} (a PNG path or
\code{NULL} if no grouping remains).
}
\seealso{
\code{\link{rake_extended_frame}},
\code{\link{check_post_rake}},
\code{\link{plot_raking_changes}}
}
\examples{
frame <- data.frame(area = c("east", "west"), N = c(100, 200))
extended <- data.frame(area = rep(frame$area, each = 2),
                       vote = rep(c("A", "B"), 2), N = c(40, 60, 100, 100))
targets <- data.frame(vote = c("A", "B"), target = c(0.6, 0.4))
out <- rake_with_diagnostics(extended, frame, targets, character(), "vote",
                             area = "area", output_dir = tempfile())
out$target_check$outcome$metrics
}
