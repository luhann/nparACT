#' nparACT_flex_loop
#'
#' Computes interdaily stability (IS), intradaily variability (IV), relative
#' amplitude (RA), L5, M10, and `Lflex` (the lowest-activity window of a
#' user-specified duration in minutes) along with their start times across a
#' directory of actigraphy files in parallel using native C worker threads.
#' Optionally produces a 24-hour grand-average hourly plot.
#'
#' @param path Character string giving the directory containing actigraphy files
#'   (CSV, TSV, semicolon-delimited, or whitespace-delimited text files with two
#'   or three columns and no header row).
#' @param SR Sampling rate in Hz.
#' @param cutoff Threshold below which actigraphy values are set to `0`. Default
#'   is `1`.
#' @param minutes Number of minutes (`1` to `1440`) for which `Lflex` is
#'   computed.
#' @param plot Logical; if `TRUE`, a grand-average hourly plot is produced
#'   (requires `ggplot2`). Default is `FALSE`.
#' @param fulldays Logical; if `TRUE`, only complete multiples of 24 hours are
#'   included and trailing partial-day samples are discarded. Default is `TRUE`.
#' @param quiet Logical; retained for backward compatibility. Default is `FALSE`.
#' @param threads Integer number of C worker threads to use. `0` (or `NULL`,
#'   default `getOption("nparACT.threads", 0L)`) automatically uses all
#'   available CPU cores.
#' @param legacy_cran Logical; if `TRUE`, reproduces CRAN v0.8's off-by-one `NA`
#'   padding quirk that drops the final hour when data length is an exact
#'   multiple of 24 hours. Default is `FALSE`.
#' @param filenames Logical; if `TRUE` (default), prepends a `file` column with
#'   each file's basename so rows are unambiguously labeled regardless of locale
#'   collation. Set to `FALSE` to omit the `file` column.
#' @return A `data.frame` with one row per file and columns (`file` when
#'   `filenames = TRUE`), `IS`, `IV`, `RA`, `L5`, `L5_starttime`, `M10`,
#'   `M10_starttime`, `Lflex`, and `Lflex_starttime`.
#' @examples
#' data(sleepstudy)
#' newdir <- file.path(tempdir(), "sleepstudy_flex_example")
#' dir.create(newdir, showWarnings = FALSE)
#' write.table(sleepstudy, file = file.path(newdir, "sleepstudy.txt"),
#'             row.names = FALSE, col.names = FALSE)
#' r <- nparACT_flex_loop(newdir, SR = 4 / 60, minutes = 435, threads = 1L)
#' unlink(newdir, recursive = TRUE)
#' @export
nparACT_flex_loop <- function(
    path,
    SR,
    cutoff = 1,
    minutes,
    plot = FALSE,
    fulldays = TRUE,
    quiet = FALSE,
    threads = getOption("nparACT.threads", 0L),
    legacy_cran = FALSE,
    filenames = TRUE) {
  nparact_loop_impl(
    path = path,
    SR = SR,
    cutoff = cutoff,
    plot = plot,
    fulldays = fulldays,
    has_flex = TRUE,
    minutes = minutes,
    threads = threads,
    legacy_cran = legacy_cran,
    filenames = filenames
  )
}
