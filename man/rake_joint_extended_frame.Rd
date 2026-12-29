\name{rake_joint_extended_frame}
\alias{rake_joint_extended_frame}
\title{Calibrate Several Margins Together}
\description{
Balance the same extended counts against multiple tables while retaining
original cell totals.
}
\usage{
rake_joint_extended_frame(extended_frame, frame, targets, by,
    extension_variables = names(targets), target_variable = "target",
    count_variable = "N", target_scale = "share", tolerance = 1e-12,
    max_iterations = 1000L,
    margin_variables = stats::setNames(names(targets), names(targets)),
    area_variable = NULL, parent_area_variable = NULL,
    areas_per_batch = NULL, progress = NULL, solver_trace = FALSE)
}
\arguments{
  \item{extended_frame}{Frame with one row per population cell and outcome combination.}
  \item{frame}{Original population data frame with unique cell keys and counts.}
  \item{targets}{Named list of target tables with grouping keys, outcome labels and target
    values.}
  \item{by}{Shared grouping columns or a named list by margin. Use \code{character()}
    for a population total.}
  \item{extension_variables}{Names of the outcome columns jointly calibrated.}
  \item{target_variable}{Target column name or named vector by margin.}
  \item{count_variable}{Name of the population count column.}
  \item{target_scale}{One of \code{"share"} or \code{"count"}, or a named vector of these values
    by margin.}
  \item{tolerance}{Numerical tolerance for calibration.}
  \item{max_iterations}{Maximum number of solver iterations.}
  \item{margin_variables}{Named mapping from margin names to outcome columns.}
  \item{area_variable}{Name of the column identifying areas.}
  \item{parent_area_variable}{Optional column naming the preferred geographic batch for each area.}
  \item{areas_per_batch}{Optional number of areas per batch. Calibration margins that span areas keep
    their areas together.}
  \item{progress}{Optional callback accepting completed work, total work, and a message.}
  \item{solver_trace}{Whether to emit solver diagnostic output.}
}
\details{
Name each target table after its outcome for the default mapping. For
several margins on one outcome, give each table a unique name and map those
names to the same outcome with \code{margin_variables}. Use a named by list
when the grouping columns differ. All constraints must be mutually feasible.
Each original cell and outcome combination must be unique.
}
\value{
The extended data frame with jointly calibrated counts and any draw columns.
Each population draw supplies its own original cell totals.
}
\seealso{
\code{\link{rake_extended_frame}},
\code{\link{MasterP}},
\code{\link{post_rake_cell_comparison}}
}
\examples{
frame <- data.frame(area = c("east", "west"), N = c(100, 200))
extended <- data.frame(area = rep(frame$area, each = 2),
                       vote = rep(c("A", "B"), 2), N = c(40, 60, 100, 100))
targets <- data.frame(vote = c("A", "B"), target = c(0.6, 0.4))
joint <- rbind(transform(extended, member = "yes", N = N / 2),
               transform(extended, member = "no", N = N / 2))
members <- data.frame(member = c("yes", "no"), target = c(0.7, 0.3))
out <- rake_joint_extended_frame(joint, frame,
    targets = list(vote = targets, member = members), by = character())
aggregate(N ~ member, out, sum)
aggregate(N ~ vote, out, sum)
}
