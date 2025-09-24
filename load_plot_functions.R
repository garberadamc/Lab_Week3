
### LOAD PLOT FUNCTIONS SCRIPT

library(tidyverse)
library(ggrepel)
library(here)

### Create plot theme `theme_classic_grid`

theme_classic_grid <- function(base_size = 14) {
  theme_classic(base_size = base_size) +
    theme(
      panel.grid.major = element_line(color = "grey85"),
      #panel.grid.minor = element_line(color = "grey92"),
      axis.title.x = element_text(size = base_size + 2),
      axis.title.y = element_text(size = base_size + 2)
    )
}

### Create function `hist_plot`

hist_plot <- function(
    data,
    x_var,
    binwidth = NULL,
    fill = "orange",
    color = "white",
    alpha = 0.6,
    mean_line = FALSE,
    median_line = FALSE,
    skew_value = FALSE,
    kurtosis_value = FALSE,
    break_min = NULL,
    break_max = NULL,
    break_by  = NULL,
    x_label   = NULL,
    title     = NULL
) {
  # pull vector, drop non-finite
  x <- dplyr::pull(data, {{ x_var }})
  x <- as.numeric(x[is.finite(x)])
  
  # summary stats
  m   <- mean(x); md <- median(x); sdv <- stats::sd(x)
  z   <- if (sdv > 0) (x - m) / sdv else x*0
  sk  <- if (sdv > 0) mean(z^3) else 0
  kt  <- if (sdv > 0) mean(z^4) - 3 else 0
  
  # smart binwidth
  if (is.null(binwidth)) {
    iqr <- stats::IQR(x, na.rm = TRUE); n <- length(x)
    bw_fd <- if (iqr > 0) 2 * iqr / (n^(1/3)) else NA_real_
    bw_sc <- if (sdv > 0) 3.5 * sdv / (n^(1/3)) else NA_real_
    binwidth <- bw_fd
    if (!is.finite(binwidth) || binwidth <= 0) binwidth <- bw_sc
    if (!is.finite(binwidth) || binwidth <= 0) binwidth <- diff(range(x))/30
  }
  
  # breaks for counts / ymax
  xmin <- floor(min(x) / binwidth) * binwidth
  xmax <- ceiling(max(x) / binwidth) * binwidth
  brks <- seq(xmin, xmax + binwidth, by = binwidth)
  h    <- hist(x, breaks = brks, plot = FALSE)
  ymax <- max(h$counts)
  
  # y-axis (integers only)
  by_int   <- max(1L, floor(ymax / 6))
  y_breaks <- seq(0, ymax, by = by_int)
  
  # x-axis breaks: user-specified or auto
  if (!is.null(break_min) && !is.null(break_max) && !is.null(break_by)) {
    x_breaks <- seq(break_min, break_max, by = break_by)
    x_limits <- c(break_min, break_max)
  } else {
    x_min_lab <- floor(min(x))
    x_max_lab <- ceiling(max(x))
    x_step <- max(1, round((x_max_lab - x_min_lab) / 8))
    x_breaks <- seq(x_min_lab, x_max_lab, by = x_step)
    x_limits <- c(x_min_lab, x_max_lab)
  }
  
  # ----- labels text & placement (top-right) -----
  skew_lab <- paste0("Skew = ", round(sk,1))
  kurt_lab <- paste0("Kurtosis = ", round(kt,1))
  mean_lab <- paste0("Mean = ", round(m,1))
  medn_lab <- paste0("Median = ", round(md,1))
  
  # your requested placement rule:
  lab_x    <- max(x_limits) * 0.85
  lab_y_mn <- ymax * 0.95
  lab_y_md <- ymax * 0.85
  lab_y_sk <- ymax * 0.75   # mean below kurtosis
  lab_y_kt <- ymax * 0.65   # median below mean
  
  p <- ggplot(data, aes(x = {{ x_var }})) +
    geom_histogram(binwidth = binwidth, fill = fill, color = color, alpha = alpha, boundary = xmin) +
    scale_y_continuous(breaks = y_breaks, expand = expansion(mult = c(0, 0.05))) +
    scale_x_continuous(breaks = x_breaks, limits = x_limits, expand = expansion(mult = c(0.01, 0.01))) +
    labs(x = x_label, y = "Frequency", title = title) +
    theme_classic() +
    theme(
      panel.grid.major.y = element_line(colour = "grey92"),
      panel.grid.major.x = element_line(colour = "grey95"),
      panel.grid.minor = element_blank()
    )
  
  if (mean_line)   p <- p + geom_vline(xintercept = m,  color = "darkblue", linewidth = 0.8)
  if (median_line) p <- p + geom_vline(xintercept = md, color = "darkblue", linetype = "dashed", linewidth = 0.8)
  
  # top-right labels (no leader lines)
  if (skew_value) {
    p <- p + geom_label(
      data = tibble(x = lab_x, y = lab_y_sk, lab = skew_lab),
      aes(x = x, y = y, label = lab),
      inherit.aes = FALSE, fill = "white", color = "darkblue", size = 5, label.size = 0.25
    )
  }
  if (kurtosis_value) {
    p <- p + geom_label(
      data = tibble(x = lab_x, y = lab_y_kt, lab = kurt_lab),
      aes(x = x, y = y, label = lab),
      inherit.aes = FALSE, fill = "white", color = "darkblue", size = 5, label.size = 0.25
    )
  }
  if (mean_line) {
    p <- p + geom_label(
      data = tibble(x = lab_x, y = lab_y_mn, lab = mean_lab),
      aes(x = x, y = y, label = lab),
      inherit.aes = FALSE, fill = "white", color = "darkblue", size = 5, label.size = 0.25
    )
  }
  if (median_line) {
    p <- p + geom_label(
      data = tibble(x = lab_x, y = lab_y_md, lab = medn_lab),
      aes(x = x, y = y, label = lab),
      inherit.aes = FALSE, fill = "white", color = "darkblue", size = 5, label.size = 0.25
    )
  }
  
  p
}

### Create function `scatter_plot`

scatter_plot <- function(
    data,
    x_var,
    y_var,
    point_color = "steelblue",
    size = 3,
    alpha = 0.7,
    jitter_width = 0.4,
    jitter_height = 0.4,
    corr_line = TRUE,
    title = NULL,
    x_label = NULL,
    y_label = NULL
) {
  # pull vectors & drop non-finite pairs
  x <- dplyr::pull(data, {{ x_var }})
  y <- dplyr::pull(data, {{ y_var }})
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]
  df <- tibble(x = x, y = y)
  
  # correlation
  r_val <- suppressWarnings(cor(x, y, use = "complete.obs"))
  r_lab <- paste0("Correlation = ", sprintf("%.2f", r_val))
  
  # label position (top-right corner at 0.9*max)
  x_rng <- range(x); y_rng <- range(y)
  x0 <- x_rng[1] + 0.9 * diff(x_rng)
  y0 <- y_rng[1] + 0.9 * diff(y_rng)
  
  p <- ggplot(df, aes(x = x, y = y)) +
    geom_jitter(
      color = point_color,
      size = size,
      alpha = alpha,
      width = jitter_width,
      height = jitter_height
    )
  
  if (isTRUE(corr_line)) {
    p <- p + geom_smooth(method = "lm", se = FALSE, color = "darkblue")
  }
  
  p +
    geom_label(
      data = tibble(x = x0, y = y0, lab = r_lab),
      aes(x = x, y = y, label = lab),
      inherit.aes = FALSE,
      color = "darkblue",
      fill = "white",
      size = 5,
      label.size = 0.25
    ) +
    labs(
      title = title,
      x = x_label,
      y = y_label
    ) +
    theme_classic() +
    theme(
      panel.grid.major.y = element_line(colour = "grey92"),
      panel.grid.major.x = element_line(colour = "grey95"),
      panel.grid.minor = element_blank()
    )
}

