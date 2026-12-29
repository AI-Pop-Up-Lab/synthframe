\name{plot_raking_changes}
\alias{plot_raking_changes}
\title{Plot Changes in Unconstrained Outcome Shares}
\description{
Show how calibration changed outcome shares across combinations of original
frame columns.
}
\usage{
plot_raking_changes(extended, raked, frame, area, outcome, plot_file,
    count_variable = "N", constrained_by = area, no_vote = NULL)
}
\arguments{
  \item{extended}{Extended frame before calibration.}
  \item{raked}{Extended frame after calibration, in the same row order.}
  \item{frame}{Original population data frame with unique cell keys and counts.}
  \item{area}{Names of geographic columns used to identify local groupings.}
  \item{outcome}{Name of the outcome column.}
  \item{plot_file}{Path for a PNG plot, when requested.}
  \item{count_variable}{Name of the population count column.}
  \item{constrained_by}{Grouping columns whose margins were constrained by calibration.}
  \item{no_vote}{Outcome label for nonvoting, if present.}
}
\details{
The two frames must have identical cell and outcome keys in the same row
order. Groupings made entirely of constrained columns are excluded. For a
national constraint use character(). All outcomes use the original group
population as denominator, including when a nonvoting label is supplied.
}
\value{
The PNG path invisibly, or \code{NULL} without writing a file when every
grouping is constrained.
}
\seealso{
\code{\link{rake_with_diagnostics}},
\code{\link{check_extended_frame}}
}
\examples{
frame <- data.frame(area = c("east", "west"), N = c(100, 200))
extended <- data.frame(area = rep(frame$area, each = 2),
                       vote = rep(c("A", "B"), 2), N = c(40, 60, 100, 100))
targets <- data.frame(vote = c("A", "B"), target = c(0.6, 0.4))
raked <- rake_extended_frame(extended, frame, targets, character(), "vote")
path <- plot_raking_changes(extended, raked, frame, "area", "vote",
                            tempfile(fileext = ".png"),
                            constrained_by = character())
file.exists(path)
}
