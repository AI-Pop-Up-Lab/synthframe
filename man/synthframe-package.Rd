\name{synthframe-package}
\alias{synthframe-package}
\alias{synthframe}
\docType{package}
\title{Extend Population Frames with Survey Outcomes}
\description{
A population frame records how many people share each combination of
characteristics, such as age group and area. SynthFrame uses survey responses
to split those counts across new categories. Raking then adjusts the estimates
to match known totals while preserving each original cell population.
}
\details{
Start with \code{\link{MasterP}} for a complete example. To inspect each
step separately, follow this sequence.
\enumerate{
  \item Inspect respondent counts with \code{\link{aggregate_extension_survey}}.
  Prepare optional historical shares with \code{\link{process_area_covariates}}.
  \item Fit the respondent data with \code{\link{fit_sequential_logit}} and
  draw cell probabilities with \code{\link{predict_sequential_logit}}.
  \item Use \code{\link{aggregate_extended_frame}} to retain draws or
  \code{\link{collapse_extended_frame}} for cell means alone.
  \item Compare shares with \code{\link{check_extended_frame}}.
  Calibrate one margin with \code{\link{rake_extended_frame}} or several
  with \code{\link{rake_joint_extended_frame}}.
  \item Verify the result with \code{\link{check_post_rake}} or inspect
  individual cells with \code{\link{post_rake_cell_comparison}}.
  Use \code{\link{plot_raking_changes}} to see changes outside the target
  margins. For one margin, \code{\link{rake_with_diagnostics}} combines
  calibration and plotting.
}
}
\keyword{package}
