\name{MasterP}
\alias{MasterP}
\title{Fit, Extend, and Calibrate a Population Frame}
\description{
Split each population cell across one or more survey outcomes, then
calibrate all outcomes together.
}
\usage{
MasterP(mother_frame, extensions, n_draws = NULL, count_variable = "N",
    aggregate_by = list(), tolerance = 1e-12, max_iterations = 1000L,
    keep_fits = FALSE, pre_rake_mode = "auto", pre_rake_dir = NULL,
    area_variable = NULL, parent_area_variable = NULL,
    areas_per_batch = NULL, verbose = FALSE, log_file = NULL,
    minimum_slope_support = 10L)
}
\arguments{
  \item{mother_frame}{Data frame with one row per distinct combination of population keys and a
    nonnegative count column.}
  \item{extensions}{Named list in fitting order. Each name becomes an outcome column. See
    Details for the required entries.}
  \item{n_draws}{Number of posterior draws. In \code{MasterP}, \code{NULL} uses the incoming
    draw count when present and 125 otherwise.}
  \item{count_variable}{Name of the population count column.}
  \item{aggregate_by}{Named list of grouping columns for summaries. Use \code{character()} for a
    population total.}
  \item{tolerance}{Numerical tolerance for calibration.}
  \item{max_iterations}{Maximum number of solver iterations.}
  \item{keep_fits}{Whether to include the fitted models in the return value.}
  \item{pre_rake_mode}{Storage mode for the extended frame used by diagnostics. One of \code{auto},
    \code{memory}, \code{temporary}, or \code{keep}.}
  \item{pre_rake_dir}{Directory for pre-rake storage. Required in \code{keep} mode.}
  \item{area_variable}{Name of the column identifying areas.}
  \item{parent_area_variable}{Optional column naming the preferred geographic batch for each area.}
  \item{areas_per_batch}{Optional number of areas per batch. Calibration margins that span areas keep
    their areas together.}
  \item{verbose}{Whether to print pipeline progress.}
  \item{log_file}{Optional path for the run log.}
  \item{minimum_slope_support}{Minimum mean number of eligible respondents per retained level whose
    predictor value differs from their level's most frequent exact value.
    This provides a respondent-based support budget for the additional slope
    coefficients. Supply a nonnegative integer (default \code{10L}) or use
    \code{0L} to disable slope screening. An extension's \code{fit} list can
    override this setting. See \code{\link{fit_sequential_logit}}.}
}
\details{
For each outcome, provide a survey data frame (or list of data frames), a
fit list containing at least \code{area_variable}, and a named rake list
with at least one margin. Each margin needs targets and by. Use character()
for a national margin. Optional \code{target_variable} and
\code{target_scale} select the target column and units.

The default predictors are columns shared by the current frame and all
surveys for this outcome. Later surveys can therefore use earlier outcomes.
Set \code{register_frame} = \code{TRUE} to pass the current frame to the
fitter. The optional predict list overrides prediction settings. File
exports default to off here.

Use a named plots list for benchmark comparisons. Each entry takes targets
and by, with optional \code{before_file} and \code{after_file} PNG paths.
The run log defaults to data/output/\code{masterp_logs}.
}
\value{
A list containing frame (calibrated counts), aggregates (named summaries),
diagnostics (benchmark checks), \code{fit_info} (stage logs and ordering),
fits (models if requested, otherwise \code{NULL}) and \code{log_file} (run
log path).
}
\seealso{
\code{\link{fit_sequential_logit}},
\code{\link{predict_sequential_logit}},
\code{\link{rake_joint_extended_frame}}
}
\examples{
survey <- data.frame(
  area = rep(letters[1:4], each = 60),
  vote = c(rep(c("A", "B"), c(20, 40)), rep(c("A", "B"), c(25, 35)),
           rep(c("A", "B"), c(35, 25)), rep(c("A", "B"), c(40, 20)))
)
frame <- data.frame(area = letters[1:4], N = c(100, 200, 150, 250))
targets <- data.frame(vote = c("A", "B"), target = c(0.6, 0.4))
spec <- list(survey = survey, fit = list(area_variable = "area", depth = 0),
             rake = list(national = list(targets = targets, by = character())))
set.seed(42)
result <- MasterP(frame, list(vote = spec), n_draws = 20,
                  aggregate_by = list(totals = "vote"), log_file = tempfile())
result$aggregates$totals[, c("vote", "N")]
}
