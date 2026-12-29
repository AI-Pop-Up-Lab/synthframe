\name{post_rake_cell_comparison}
\alias{post_rake_cell_comparison}
\title{Compare Reconstructed and Original Cell Counts}
\description{
Sum over added outcomes and match each reconstructed total to its original
cell.
}
\usage{
post_rake_cell_comparison(raked_frame, frame, extension_variable,
    count_variable = "N", include_max_error = FALSE)
}
\arguments{
  \item{raked_frame}{Calibrated extended frame.}
  \item{frame}{Original population data frame with unique cell keys and counts.}
  \item{extension_variable}{Names of all outcome columns added to the original frame.}
  \item{count_variable}{Name of the population count column.}
  \item{include_max_error}{Whether to report maximum count error across the mean and draw columns.}
}
\details{
All original cells must be covered. If the original frame has population
draws, the comparison pairs draws by number. Set \code{include_max_error} to
detect a discrepancy that cancels out across draws.
}
\value{
One row per original cell with its keys, \code{target_population}, estimate,
\code{lower_90} and \code{upper_90}. Interval bounds are missing without
draws. Optional \code{max_abs_error} is the largest absolute discrepancy
across the mean and individual draws.
}
\seealso{
\code{\link{check_post_rake}},
\code{\link{rake_joint_extended_frame}}
}
\examples{
frame <- data.frame(area = c("east", "west"), N = c(100, 200))
extended <- data.frame(area = rep(frame$area, each = 2),
                       vote = rep(c("A", "B"), 2), N = c(40, 60, 100, 100))
targets <- data.frame(vote = c("A", "B"), target = c(0.6, 0.4))
raked <- rake_extended_frame(extended, frame, targets, character(), "vote")
cells <- post_rake_cell_comparison(raked, frame, "vote",
                                   include_max_error = TRUE)
max(cells$max_abs_error)
}
