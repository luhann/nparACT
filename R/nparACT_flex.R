#' nparACT_flex
#'
#' Computes interdaily stability (IS), intradaily variability (IV), relative
#' amplitude (RA), L5, M10, and `Lflex` (the lowest-activity window of a
#' user-specified duration in minutes) along with their start times for a single
#' actigraphy dataset. Optionally produces summary actigraphy plots.
#'
#' @param data A `data.frame` (or matrix) containing actigraphy data: either two
#'   columns (`datetime`, `activity`) where `datetime` is `POSIXt`, `Date`, or
#'   `YYYY-MM-DD HH:MM:SS` / `YYYY/MM/DD HH:MM:SS`, or three columns (`date`,
#'   `time`, `activity`).
#' @param SR Sampling rate in Hz.
#' @param cutoff Threshold below which actigraphy values are set to `0`. Default
#'   is `1`.
#' @param minutes Number of minutes (`1` to `1440`) for which `Lflex` is
#'   computed.
#' @param plot Logical; if `TRUE`, plots are produced (requires `ggplot2`).
#'   Default is `FALSE`.
#' @param fulldays Logical; if `TRUE`, only complete multiples of 24 hours are
#'   included and trailing partial-day samples are discarded. Default is `TRUE`.
#' @param quiet Logical; retained for backward compatibility. Default is `FALSE`.
#' @param legacy_cran Logical; if `TRUE`, reproduces CRAN v0.8's off-by-one `NA`
#'   padding quirk that drops the final hour when data length is an exact
#'   multiple of 24 hours. Default is `FALSE`.
#' @return A one-row `data.frame` with columns `IS`, `IV`, `RA`, `L5`,
#'   `L5_starttime`, `M10`, `M10_starttime`, `Lflex`, and `Lflex_starttime`.
#' @examples
#' data(sleepstudy)
#' r <- nparACT_flex(sleepstudy, SR = 4 / 60, minutes = 435)
#' @export
nparACT_flex <- function(
    data,
    SR,
    cutoff = 1,
    minutes,
    plot = FALSE,
    fulldays = TRUE,
    quiet = FALSE,
    legacy_cran = FALSE) {
  nparact_single_impl(
    data = data,
    SR = SR,
    cutoff = cutoff,
    plot = plot,
    fulldays = fulldays,
    has_flex = TRUE,
    minutes = minutes,
    legacy_cran = legacy_cran,
    caller_env = parent.frame()
  )
}
