#' CBT-I for Depression Response: 18-trial extracted dataset
#'
#' Per-arm aggregated dataset for 18 randomized trials of cognitive
#' behavioral therapy for insomnia (CBT-I) as adjunct treatment for major
#' depressive disorder (MDD) with comorbid insomnia, with depression
#' response (>= 50 percent reduction on a depression severity scale) as
#' the binary outcome.
#'
#' The data are real: study names, sample sizes, and event counts are the
#' values each trial actually reported, as extracted for the source review.
#' Seventeen trials report the outcome and enter the pooled estimate; the
#' remaining trial (Lopez2019) did not report this outcome, so it carries
#' \code{d_r = NA} and is therefore a genuine missing-results case for the
#' publication-bias / ROB-ME workflow.
#'
#' Source: Furukawa Y, et al. J Affect Disord. 2024.
#'
#' Multi-arm CBT-I trials are aggregated to a single CBT-I row per study
#' by summing events and sample sizes across CBT-I arms.
#'
#' @format A data frame with 36 rows (18 studies x 2 arms) and 7 columns
#'   (the lean analysis subset; the full extraction with all variables is
#'   bundled as \code{inst/extdata/cbti_depression.csv}; see Details):
#' \describe{
#'   \item{study}{Study identifier (first author + year).}
#'   \item{arm}{Arm label within the study (mirrors \code{treatment}).}
#'   \item{year}{Publication year.}
#'   \item{treatment}{\code{"CBT-I"} or \code{"Control"}.}
#'   \item{n_randomized}{Number of participants randomized to this arm.}
#'   \item{d_r}{Number of depression responders (binary outcome).}
#'   \item{rob_d}{Cochrane RoB 2 judgment for the depression outcome:
#'     \code{"L"} low risk of bias, \code{"S"} some concerns, \code{"H"} high
#'     risk of bias -- the three levels RoB 2 defines.}
#' }
#'
#' @details
#' The bundled CSV holds two constructs in similarly named columns. Depression:
#' \code{d_r} (responders), \code{d_bl_*} and \code{d_ep_*} (severity at
#' baseline and endpoint, as \code{n}, \code{m}, \code{sd}) and \code{rob_d}.
#' Insomnia: \code{n_remission} (remitters), \code{severity_baseline_*} and
#' \code{severity_endpoint_*} (severity on the scale named in
#' \code{severity_scale}, signed so that lower is better) and \code{rob_i}.
#'
#' @examples
#' head(cbti_depression)
#' table(cbti_depression$rob_d)
#'
#' @references
#' Furukawa Y, et al. J Affect Disord. 2024.
#'
#' @source Furukawa Y, et al. J Affect Disord. 2024.
"cbti_depression"
