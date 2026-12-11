# Internal fast R -> C bridge (zero external package dependencies)

nparact_extract_t0 <- function(tcol) {
  if (length(tcol) == 0L) {
    stop("Insufficient actigraphy data to compute non-parametric measures.", call. = FALSE)
  }

  if (is.character(tcol) || is.factor(tcol)) {
    sec <- .Call(C_nparact_parse_t0, tcol)
    if (!is.na(sec)) return(sec)
    lt <- tryCatch(as.POSIXlt(as.character(tcol[1L]), tz = "UTC"), error = function(e) NULL)
    if (!is.null(lt) && !is.na(lt)) {
      return((as.integer(lt$hour) * 3600L + as.integer(lt$min) * 60L + as.integer(round(lt$sec))) %% 86400L)
    }
    stop("Oops, your data does not seem to have the correct format.", call. = FALSE)
  }

  if (inherits(tcol, "POSIXt")) {
    lt <- as.POSIXlt(tcol[1L])
    if (is.na(lt)) {
      stop("Oops, your data does not seem to have the correct format.", call. = FALSE)
    }
    return((as.integer(lt$hour) * 3600L + as.integer(lt$min) * 60L + as.integer(round(lt$sec))) %% 86400L)
  }

  if (inherits(tcol, "Date")) {
    if (is.na(tcol[1L])) {
      stop("Oops, your data does not seem to have the correct format.", call. = FALSE)
    }
    return(0L)
  }

  if (inherits(tcol, "difftime")) {
    s <- as.numeric(tcol[1L], units = "secs")
    if (is.na(s)) {
      stop("Oops, your data does not seem to have the correct format.", call. = FALSE)
    }
    return(as.integer(round(s)) %% 86400L)
  }

  s1 <- as.character(tcol[1L])
  sec <- .Call(C_nparact_parse_t0, s1)
  if (is.na(sec)) {
    stop("Oops, your data does not seem to have the correct format.", call. = FALSE)
  }
  sec
}

nparact_single_impl <- function(
    data,
    SR,
    cutoff = 1,
    plot = FALSE,
    fulldays = TRUE,
    has_flex = FALSE,
    minutes = 0L,
    legacy_cran = FALSE,
    caller_env = parent.frame()) {

  if (is.character(data) && length(data) == 1L) {
    data <- get(data, envir = caller_env)
  }
  if (!is.data.frame(data)) {
    data <- as.data.frame(data, stringsAsFactors = FALSE)
  }

  nc <- length(data)
  if (nc != 2L && nc != 3L) {
    stop("Oops, your data does not seem to have the correct format.", call. = FALSE)
  }

  if (!is.numeric(SR) || length(SR) != 1L || is.na(SR) || SR <= 0) {
    stop("'SR' must be a positive numeric sampling rate in Hz.", call. = FALSE)
  }
  if (!is.numeric(cutoff) || length(cutoff) != 1L || is.na(cutoff)) {
    stop("'cutoff' must be a single numeric value.", call. = FALSE)
  }
  if (has_flex) {
    if (!is.numeric(minutes) || length(minutes) != 1L || is.na(minutes) || minutes < 1 || minutes > 1440) {
      stop("'minutes' must be a single number between 1 and 1440.", call. = FALSE)
    }
  }

  tcol <- .subset2(data, if (nc == 2L) 1L else 2L)
  t0_sec <- nparact_extract_t0(tcol)

  act <- .subset2(data, nc)
  if (is.factor(act)) {
    act <- suppressWarnings(as.numeric(levels(act))[act])
  } else if (!is.numeric(act)) {
    act <- suppressWarnings(as.numeric(act))
  }

  want_plot <- isTRUE(plot)
  if (want_plot) {
    check_package("ggplot2")
  }

  res <- .Call(
    C_nparact_single,
    act,
    as.double(SR),
    as.double(cutoff),
    isTRUE(fulldays),
    isTRUE(has_flex),
    if (has_flex) as.integer(round(minutes)) else 0L,
    as.integer(t0_sec),
    want_plot,
    isTRUE(legacy_cran)
  )

  if (!want_plot) {
    return(res)
  }

  nparACT_plot_hourly(res[[2L]], t0_sec)
  nparACT_plot_minaverage(res[[3L]], t0_sec)
  nparACT_plot_hraverage(res[[3L]], t0_sec)
  res[[1L]]
}

nparact_loop_impl <- function(
    path,
    SR,
    cutoff = 1,
    plot = FALSE,
    fulldays = TRUE,
    has_flex = FALSE,
    minutes = 0L,
    threads = getOption("nparACT.threads", 0L),
    legacy_cran = FALSE,
    filenames = TRUE) {

  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop("'path' must be a single directory path string.", call. = FALSE)
  }
  if (!is.numeric(SR) || length(SR) != 1L || is.na(SR) || SR <= 0) {
    stop("'SR' must be a positive numeric sampling rate in Hz.", call. = FALSE)
  }
  if (!is.numeric(cutoff) || length(cutoff) != 1L || is.na(cutoff)) {
    stop("'cutoff' must be a single numeric value.", call. = FALSE)
  }
  if (has_flex) {
    if (!is.numeric(minutes) || length(minutes) != 1L || is.na(minutes) || minutes < 1 || minutes > 1440) {
      stop("'minutes' must be a single number between 1 and 1440.", call. = FALSE)
    }
  }

  want_plot <- isTRUE(plot)
  if (want_plot) {
    check_package("ggplot2")
  }

  dir_path <- path.expand(path)
  n_threads <- if (is.null(threads) || is.na(threads)) 0L else as.integer(threads)

  res <- .Call(
    C_nparact_loop,
    dir_path,
    as.double(SR),
    as.double(cutoff),
    isTRUE(fulldays),
    isTRUE(has_flex),
    if (has_flex) as.integer(round(minutes)) else 0L,
    want_plot,
    isTRUE(legacy_cran),
    n_threads,
    isTRUE(filenames)
  )

  if (!want_plot) {
    return(res)
  }

  nparACT_plot_hraverage_GA_loop(res[[2L]])
  res[[1L]]
}
