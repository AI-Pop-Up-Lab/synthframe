\name{check_post_rake}
\alias{check_post_rake}
\title{Check Outcome Shares and Original Cell Totals}
\description{
Compare calibrated shares with benchmarks and check that outcome counts sum
back to the original population in each cell.
}
\usage{
check_post_rake(raked_frame, frame, targets, by, extension_variable,
    target_variable = "target", count_variable = "N", outcome_order = NULL,
    outcome_plot_file = NULL, joint_plot_file = NULL,
    share_tolerance = 2e-12, count_tolerance = 1e-08, no_vote = NULL)
}
\arguments{
  \item{raked_frame}{Calibrated extended frame.}
  \item{frame}{Original population data frame with unique cell keys and counts.}
  \item{targets}{Benchmark table with grouping columns, outcome labels and population shares
    between zero and one.}
  \item{by}{Grouping column names. Use \code{character()} to combine all cells.}
  \item{extension_variable}{Name of the categorical outcome column.}
  \item{target_variable}{Name of the column holding target values.}
  \item{count_variable}{Name of the population count column.}
  \item{outcome_order}{Optional vector of outcome levels in the desired order.}
  \item{outcome_plot_file}{Optional PNG path for the outcome comparison.}
  \item{joint_plot_file}{Optional PNG path for the original-cell comparison.}
  \item{share_tolerance}{Tolerance used for outcome share comparisons.}
  \item{count_tolerance}{Tolerance used for original-cell count comparisons.}
  \item{no_vote}{Outcome label for nonvoting, if present.}
}
\details{
Provide shares even if calibration used counts. The two tolerances widen the
interval coverage checks in share and count units respectively. Inspect the
comparisons to assess discrepancies. With no file paths, plots use the
current graphics device.
}
\value{
Invisibly, a list with outcome (share diagnostics) and joint (original cell
diagnostics). Both contain comparison, metrics and \code{plot_file}.
}
\seealso{
\code{\link{check_extended_frame}},
\code{\link{post_rake_cell_comparison}},
\code{\link{rake_with_diagnostics}}
}
\examples{
frame <- data.frame(area = c("east", "west"), N = c(100, 200))
extended <- data.frame(area = rep(frame$area, each = 2),
                       vote = rep(c("A", "B"), 2), N = c(40, 60, 100, 100))
targets <- data.frame(vote = c("A", "B"), target = c(0.6, 0.4))
raked <- rake_extended_frame(extended, frame, targets, character(), "vote")
checks <- check_post_rake(raked, frame, targets, character(), "vote",
                          outcome_plot_file = tempfile(fileext = ".png"),
                          joint_plot_file = tempfile(fileext = ".png"))
checks$joint$comparison
}
