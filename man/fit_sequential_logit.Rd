\name{fit_sequential_logit}
\alias{fit_sequential_logit}
\title{Fit a Sequence of Multilevel Logistic Models}
\description{
Estimate a categorical outcome with one binary model per category except the
last.
}
\usage{
fit_sequential_logit(auxiliary_survey, extension_variable, area_variable,
    area_covariates = NULL, no_vote = NULL, depth = 1L, splines = TRUE,
    predictors = NULL, control = NULL,
    log_file = tempfile("synthframe-fit-", tmpdir = ".", fileext = ".csv"),
    frame = NULL, outcome_order = NULL, no_interactions = character(),
    tolerance_parameters = NULL, tolerance_elbo = NULL,
    max_iterations = NULL, interaction_support_log = NULL,
    depth_support_dir = NULL, minimum_support = -1L, progress = NULL,
    solver_trace = FALSE, minimum_slope_support = 10L)
}
\arguments{
  \item{auxiliary_survey}{Respondent-level data frame containing the predictors and outcome.}
  \item{extension_variable}{Name of the categorical outcome column.}
  \item{area_variable}{Name of the column identifying areas.}
  \item{area_covariates}{Optional output of \code{\link{process_area_covariates}} or a list of stage
    matrices with area IDs as row names.}
  \item{no_vote}{Outcome label for nonvoting, if present.}
  \item{depth}{Maximum candidate depth. Use 0 for area random intercepts, 0.5 to add other
    categorical intercepts, 0.75 to add linear area covariates, 1 for main
    effects or a larger integer for interactions up to that order.}
  \item{splines}{Whether to consider spline terms.}
  \item{predictors}{Survey column names. Defaults to all columns except the outcome. The area ID
    is always included.}
  \item{control}{Optional control list from \code{vglmer::vglmer_control}.}
  \item{log_file}{CSV path for stage diagnostics, written as fitting proceeds.}
  \item{frame}{Optional population frame used to assess support and stored for prediction.}
  \item{outcome_order}{Optional vector of outcome levels in the desired order.}
  \item{no_interactions}{Predictor columns to exclude from interactions.}
  \item{tolerance_parameters}{Optional convergence tolerance on parameter change.}
  \item{tolerance_elbo}{Optional convergence tolerance on the evidence lower bound.}
  \item{max_iterations}{Maximum number of solver iterations.}
  \item{interaction_support_log}{Optional path for the interaction support CSV.}
  \item{depth_support_dir}{Optional directory for candidate-depth diagnostic plots.}
  \item{minimum_support}{Minimum respondent count for fixed columns and random-intercept levels. Both
    \code{-1L} (default) and \code{0L} disable this screen.}
  \item{progress}{Optional callback accepting completed work, total work, and a message.}
  \item{solver_trace}{Whether to emit solver diagnostic output.}
  \item{minimum_slope_support}{Nonnegative integer giving the minimum mean respondent count for a varying
    slope across retained levels. Defaults to \code{10L}. Use \code{0L} to
    disable only this screen.}
}
\details{
For outcomes A, B and C, the first model estimates A among all respondents.
The second estimates B among those who did not choose A. C receives the
remaining probability. Outcomes default to decreasing frequency, with
nonvoting first when specified.

Each stage screens terms for support and collinearity and can select a lower
depth. For each retained grouping level, count eligible respondents whose
predictor
value (the product for an interaction) differs from the level's most
frequent
exact value. Constant levels count as zero. Each level adds one slope
coefficient.
Requiring the mean count to reach \code{minimum_slope_support}
provides a
respondent-based support budget for the additional slope coefficients.
A lower mean removes the slope and its grouped smooth across all levels.
The stage log records the cutoff and the mean support of each rejected
slope.
}
\value{
A \code{synthframe_sequential_logit} object. Inspect stages for the fitted
models, \code{outcome_order} for their sequence, \code{survey_cells} and
\code{survey_counts} for the aggregated data, \code{omitted_rows} for
missing observations and \code{fit_log} for stage diagnostics. The object
also stores frame and the CSV path \code{log_file}.
}
\seealso{
\code{\link{aggregate_extension_survey}},
\code{\link{process_area_covariates}},
\code{\link{predict_sequential_logit}}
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
fit$outcome_order
names(fit$stages)
}
