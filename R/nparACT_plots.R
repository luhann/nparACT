check_package <- function(package) {
  if (requireNamespace(package, quietly = TRUE)) {
    TRUE
  } else {
    err <- simpleError(paste(package, "is not installed, please install it to use these functions"))
    class(err) <- c("package_not_installed", class(err))
    stop(err)
  }
}

nparACT_plot_hourly <- function(data_hrs, t0_sec) {
  check_package("ggplot2")

  start_hour <- (as.integer(t0_sec) %/% 3600L) %% 24L

  mf_labeller <- ggplot2::as_labeller(function(day_count) {
    d <- as.integer(day_count)
    sprintf("Days %d-%d", 2L * d - 1L, 2L * d)
  })

  data_hrs2 <- c(rep(NA_real_, start_hour), as.numeric(data_hrs))
  hours_plot <- length(data_hrs2)
  days_plot <- as.integer(ceiling(hours_plot / 24))
  days_hours_plot <- days_plot * 24L
  if (hours_plot < days_hours_plot) {
    length(data_hrs2) <- days_hours_plot
  }

  count_plot <- rep_len(0:47, days_hours_plot)
  day_count <- rep(seq_len(as.integer(ceiling(days_plot / 2))), each = 48L)[seq_len(days_hours_plot)]

  df_plot <- data.frame(day_count = day_count, count_plot = count_plot, data_hrs2 = data_hrs2)

  p <- ggplot2::ggplot(df_plot, ggplot2::aes(x = count_plot, y = data_hrs2)) +
    ggplot2::geom_bar(stat = "identity", width = 1, position = ggplot2::position_dodge(width = 0.5)) +
    ggplot2::theme_bw() +
    ggplot2::facet_grid(day_count ~ ., labeller = mf_labeller) +
    ggplot2::scale_x_discrete(expand = c(0, 0), limits = as.character(0:47), breaks = seq(0, 47, 2)) +
    ggplot2::expand_limits(x = -1) +
    ggplot2::xlab("Time \n (Start: 0am)") +
    ggplot2::ylab("Movement Intensity") +
    ggplot2::ggtitle("Actigraphy Plot (48 hrs)", subtitle = "Dual Day Display") +
    ggplot2::theme(
      plot.margin = ggplot2::unit(c(1, 14, 1, 14), "cm"),
      axis.text.x = ggplot2::element_blank(),
      axis.title.x = ggplot2::element_text(face = "bold", size = 12),
      axis.title.y = ggplot2::element_text(face = "bold", size = 12, vjust = 1.2),
      plot.title = ggplot2::element_text(face = "bold", size = 14, vjust = 1)
    )
  print(p)
}

nparACT_plot_hraverage <- function(minaverage, t0_sec) {
  check_package("ggplot2")

  hraverage <- .colMeans(as.numeric(minaverage), 60L, 24L, na.rm = TRUE)
  start_hour <- (as.integer(t0_sec) %/% 3600L) %% 24L
  hraverage_plot_time <- (start_hour + 0:23) %% 24L
  hraverage_plot_df <- data.frame(hraverage_plot_time = hraverage_plot_time, hraverage = hraverage)

  ppp <- ggplot2::ggplot(hraverage_plot_df, ggplot2::aes(x = hraverage_plot_time, y = hraverage)) +
    ggplot2::geom_bar(stat = "identity", width = 1, position = ggplot2::position_dodge(width = 0.5)) +
    ggplot2::scale_x_discrete(expand = c(0, 0), limits = as.character(0:23), breaks = 0:23) +
    ggplot2::expand_limits(x = -1) +
    ggplot2::xlab("Time \n (Start: 0am)") +
    ggplot2::ylab("Movement Intensity") +
    ggplot2::ggtitle("Actigraphy Plot (24 hrs)", subtitle = "Average across days") +
    ggplot2::theme_bw() +
    ggplot2::theme(
      plot.margin = ggplot2::unit(c(1, 2, 1, 2), "cm"),
      axis.text.x = ggplot2::element_blank(),
      axis.title.x = ggplot2::element_text(face = "bold", size = 12),
      axis.title.y = ggplot2::element_text(face = "bold", size = 12, vjust = 1.2),
      plot.title = ggplot2::element_text(face = "bold", size = 14, vjust = 1)
    )
  print(ppp)
}

nparACT_plot_minaverage <- function(minaverage, t0_sec) {
  check_package("ggplot2")

  start_min_of_day <- (as.integer(t0_sec) %/% 60L) %% 1440L
  minaverage_plot_time <- ((start_min_of_day - 1L + 0:1439) %% 1440L) + 1L
  minaverage_plot_df <- data.frame(
    minaverage_plot_time = minaverage_plot_time,
    minaverage = as.numeric(minaverage)
  )

  pp <- ggplot2::ggplot(minaverage_plot_df, ggplot2::aes(x = minaverage_plot_time, y = minaverage)) +
    ggplot2::geom_bar(stat = "identity", width = 1, position = ggplot2::position_dodge(width = 0.5)) +
    ggplot2::theme_bw() +
    ggplot2::scale_x_discrete(limits = as.character(1:1440), breaks = seq(1, 1440, 60)) +
    ggplot2::expand_limits(x = c(-30, 1470)) +
    ggplot2::xlab("Time \n (Start: 0am)") +
    ggplot2::ylab("Movement Intensity") +
    ggplot2::ggtitle("Actigraphy Plot (24 hrs)", subtitle = "Average across days") +
    ggplot2::theme(
      plot.margin = ggplot2::unit(c(1, 2, 1, 2), "cm"),
      axis.text.x = ggplot2::element_blank(),
      axis.title.x = ggplot2::element_text(face = "bold", size = 12),
      axis.title.y = ggplot2::element_text(face = "bold", size = 12, vjust = 1.2),
      plot.title = ggplot2::element_text(face = "bold", size = 14, vjust = 1)
    )
  print(pp)
}

nparACT_plot_hraverage_GA_loop <- function(matrix_hraverage) {
  check_package("ggplot2")

  GA_hraverage <- if (is.matrix(matrix_hraverage) && nrow(matrix_hraverage) > 1L) {
    colMeans(matrix_hraverage, na.rm = TRUE)
  } else {
    as.numeric(matrix_hraverage)
  }
  GA_hraverage_plot_time <- 0:23
  GA_hraverage_plot_df <- data.frame(
    GA_hraverage_plot_time = GA_hraverage_plot_time,
    GA_hraverage = GA_hraverage
  )

  p <- ggplot2::ggplot(GA_hraverage_plot_df, ggplot2::aes(x = GA_hraverage_plot_time, y = GA_hraverage)) +
    ggplot2::geom_bar(stat = "identity", width = 1, position = ggplot2::position_dodge(width = 0.5)) +
    ggplot2::theme_bw() +
    ggplot2::scale_x_discrete(expand = c(0, 0), limits = as.character(0:23), breaks = 0:23) +
    ggplot2::expand_limits(x = -1) +
    ggplot2::xlab("Time \n (Start: 0am)") +
    ggplot2::ylab("Movement Intensity") +
    ggplot2::ggtitle("Grand Average Actigraphy Plot (24 hrs)", subtitle = "Average across days") +
    ggplot2::theme(
      plot.margin = ggplot2::unit(c(1, 2, 1, 2), "cm"),
      axis.text.x = ggplot2::element_blank(),
      axis.title.x = ggplot2::element_text(face = "bold", size = 12),
      axis.title.y = ggplot2::element_text(face = "bold", size = 12, vjust = 1.2),
      plot.title = ggplot2::element_text(face = "bold", size = 14, vjust = 1)
    )
  print(p)
}
