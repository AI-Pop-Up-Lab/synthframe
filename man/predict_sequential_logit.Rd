\name{predict_sequential_logit}
\alias{predict_sequential_logit}
\title{Draw Outcome Probabilities for Population Cells}
\description{
Turn conditional stage probabilities into probabilities that sum to one
within each cell and draw.
}
\usage{
predict_sequential_logit(fit, frame = fit$frame, n_draws = 125L,
    count_variable = "N", output_dir = "data/output",
    allow_missing_levels = TRUE, new_fixed_sd = NULL, write_files = TRUE,
    draw_state = NULL, batch_size = nrow(frame), progress = NULL)
}
\arguments{
  \item{fit}{Sequential model returned by \code{fit_sequential_logit}.}
  \item{frame}{Population cells with predictors and counts. Defaults to the frame stored in
    the fit.}
  \item{n_draws}{Positive number of posterior draws. Defaults to the number of incoming count
    draws if present, otherwise 125.}
  \item{count_variable}{Name of the population count column.}
  \item{output_dir}{Directory for generated files.}
  \item{allow_missing_levels}{Whether to allow frame levels absent from the fit.}
  \item{new_fixed_sd}{Optional positive prior standard deviation for unseen fixed effects.}
  \item{write_files}{Whether to save posterior probabilities and expanded counts to disk.}
  \item{draw_state}{Optional environment for sharing sampled coefficients and new-level effects
    across batches.}
  \item{batch_size}{Maximum number of prediction rows to process at once.}
  \item{progress}{Optional callback accepting completed work, total work, and a message.}
}
\details{
When the frame contains numbered population draws, omitting \code{n_draws}
uses their number. An explicit number must match. Each probability draw
pairs with the corresponding population draw when calculating counts.

Batching limits the design matrix size. The result still holds all cells.
For separate calls on partitions, reuse an initially empty environment with
the same fit, draw count and \code{new_fixed_sd}. File exports replace
\code{posterior_probabilities}.rds and \code{extended_frame}.csv in the
output directory.
}
\value{
A \code{synthframe_posterior} list containing cells (keys), draws (a cell by
outcome by draw probability array), \code{extension_variable},
\code{count_variable}, prediction settings and the paths
\code{posterior_file} and \code{extended_frame_file} when written.
}
\seealso{
\code{\link{fit_sequential_logit}},
\code{\link{aggregate_extended_frame}},
\code{\link{collapse_extended_frame}}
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
dim(post$draws)
rowSums(post$draws[, , 1])
}
