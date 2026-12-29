\name{rake_extended_frame}
\alias{rake_extended_frame}
\title{Calibrate One Outcome to Known Margins}
\description{
Adjust counts to match outcome targets while preserving the total in every
original cell.
}
\usage{
rake_extended_frame(extended_frame, frame, targets, by, extension_variable,
    target_variable = "target", count_variable = "N",
    target_scale = c("share", "count"), tolerance = 1e-12,
    max_iterations = 1000L)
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
  \item{tolerance}{Numerical tolerance for calibration.}
  \item{max_iterations}{Maximum number of solver iterations.}
}
\details{
Supply one row per targeted group and outcome. Complete shares must sum to
one within each group. Complete counts must sum to its population. Partial
targets leave the remaining mass for unspecified outcomes. Targets must be
attainable with the available cells. A zero starting count cannot supply
positive mass.
}
\value{
The extended data frame with adjusted counts and any draw columns. Incoming
population draws are matched by number.
}
\seealso{
\code{\link{rake_joint_extended_frame}},
\code{\link{rake_with_diagnostics}},
\code{\link{check_post_rake}}
}
\examples{
frame <- data.frame(area = c("east", "west"), N = c(100, 200))
extended <- data.frame(area = rep(frame$area, each = 2),
                       vote = rep(c("A", "B"), 2), N = c(40, 60, 100, 100))
targets <- data.frame(vote = c("A", "B"), target = c(0.6, 0.4))
raked <- rake_extended_frame(extended, frame, targets, character(), "vote")
aggregate(N ~ vote, raked, sum)
}
