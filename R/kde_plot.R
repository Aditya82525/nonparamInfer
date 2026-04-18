#' Kernel Density Estimation (KDE) Plot
#'
#' @description Estimates and plots the probability density of one or more
#'   numeric samples using kernel density estimation (KDE). Supports three
#'   kernels — Gaussian, Epanechnikov, and Uniform — and can overlay multiple
#'   groups in a single plot with an automatic colour legend.
#'
#' @param x          A numeric vector \strong{or} a named list of numeric
#'   vectors. If a list, each element is treated as a separate group and all
#'   groups are overlaid on the same plot.
#' @param kernel     Character string selecting the kernel:
#'   \describe{
#'     \item{\code{"gaussian"}}{(Default) Symmetric bell-shaped kernel.
#'       Produces smooth estimates; suitable for most continuous data.}
#'     \item{\code{"epanechnikov"}}{Parabolic kernel with finite support.
#'       Theoretically optimal in mean-squared-error sense; creates estimates
#'       with compact support.}
#'     \item{\code{"uniform"}}{Flat / rectangular kernel. Creates a very rough
#'       estimate; mainly used for illustration.}
#'   }
#' @param bw         Bandwidth selector. Either a positive numeric value or
#'   one of \code{"nrd0"} (default, Silverman's rule), \code{"nrd"},
#'   \code{"ucv"}, \code{"bcv"}, \code{"SJ"}. Passed to
#'   \code{\link[stats]{density}}.
#' @param n          Integer. Number of equally-spaced points at which to
#'   evaluate the density (default \code{512}).
#' @param fill       Logical. Shade the area under each density curve
#'   (default \code{TRUE}).
#' @param alpha      Numeric in \[0, 1\]. Transparency for the shaded area
#'   (default \code{0.25}).
#' @param col        Character vector of colours. Recycled if fewer colours
#'   than groups are supplied. Defaults to a colourblind-friendly palette.
#' @param lwd        Numeric. Line width for density curves (default \code{2}).
#' @param main       Character. Plot title. Auto-generated if \code{NULL}.
#' @param xlab       Character. x-axis label (default \code{"Value"}).
#' @param ylab       Character. y-axis label (default \code{"Density"}).
#' @param legend_pos Character or numeric. Position of the legend as accepted
#'   by \code{\link[graphics]{legend}} (default \code{"topright"}). Set to
#'   \code{NULL} to suppress the legend.
#' @param rug        Logical. Draw a rug plot of raw observations along the
#'   x-axis (default \code{TRUE}).
#' @param add        Logical. If \code{TRUE}, add to an existing plot rather
#'   than creating a new one (default \code{FALSE}).
#'
#' @return Invisibly returns a list (or a single list for one group) of the
#'   \code{\link[stats]{density}} objects used for each group, allowing the
#'   caller to extract x/y coordinates for custom plotting.
#'
#' @details
#' ### Kernel Functions
#' Let \eqn{u = (x - x_i)/h} where \eqn{h} is the bandwidth and
#' \eqn{x_i} is an observation.
#'
#' | Kernel | \eqn{K(u)} |
#' |---|---|
#' | Gaussian | \eqn{\phi(u)} (standard normal PDF) |
#' | Epanechnikov | \eqn{\frac{3}{4}(1 - u^2) \cdot \mathbf{1}(|u| \le 1)} |
#' | Uniform | \eqn{\frac{1}{2} \cdot \mathbf{1}(|u| \le 1)} |
#'
#' The built-in \code{\link[stats]{density}} function implements these using
#' its \code{kernel} argument (mapped from the user-friendly names above).
#'
#' @seealso \code{\link[stats]{density}}, \code{\link{ks_test}}
#' @export
#'
#' @examples
#' set.seed(42)
#'
#' # ── Single sample, default Gaussian kernel ──────────────────────────────
#' x <- c(rnorm(80), rnorm(30, mean = 4))  # bimodal
#' kde_plot(x, main = "Bimodal Distribution — Gaussian KDE")
#'
#' # ── Compare three kernels on the same data ───────────────────────────────
#' op <- par(mfrow = c(1, 3))
#' for (k in c("gaussian", "epanechnikov", "uniform")) {
#'   kde_plot(x, kernel = k, fill = FALSE, rug = FALSE,
#'            main = paste(tools::toTitleCase(k), "kernel"))
#' }
#' par(op)
#'
#' # ── Multiple groups overlaid ─────────────────────────────────────────────
#' groups <- list(
#'   "Control"   = rnorm(100, mean = 0,   sd = 1),
#'   "Treatment" = rnorm(100, mean = 1.5, sd = 1.2),
#'   "Placebo"   = rnorm(100, mean = 0.5, sd = 0.8)
#' )
#' kde_plot(groups, kernel = "epanechnikov",
#'          main = "Group Comparison — Epanechnikov KDE")
kde_plot <- function(x,
                     kernel     = "gaussian",
                     bw         = "nrd0",
                     n          = 512L,
                     fill       = TRUE,
                     alpha      = 0.25,
                     col        = NULL,
                     lwd        = 2,
                     main       = NULL,
                     xlab       = "Value",
                     ylab       = "Density",
                     legend_pos = "topright",
                     rug        = TRUE,
                     add        = FALSE) {

  # ── Input normalisation ────────────────────────────────────────────────────
  kernel <- match.arg(kernel, c("gaussian", "epanechnikov", "uniform"))

  # Convert single vector → named list so the rest of the code is uniform
  single_group <- !is.list(x)
  if (single_group) {
    if (!is.numeric(x))
      stop("`x` must be a numeric vector or a list of numeric vectors.",
           call. = FALSE)
    group_name <- deparse(substitute(x))
    x <- stats::setNames(list(x), group_name)
  } else {
    if (!all(vapply(x, is.numeric, logical(1L))))
      stop("All elements of the list `x` must be numeric vectors.",
           call. = FALSE)
    if (is.null(names(x)))
      names(x) <- paste0("Group", seq_along(x))
  }
  n_groups <- length(x)

  # ── Colours ────────────────────────────────────────────────────────────────
  default_palette <- c(
    "#2166AC", "#D6604D", "#1A9850",
    "#762A83", "#E08214", "#4D4D4D",
    "#74ADD1", "#F46D43", "#66BD63"
  )
  if (is.null(col))
    col <- default_palette
  col <- rep_len(col, n_groups)

  # ── Map user-friendly kernel name → stats::density kernel string ───────────
  kernel_map <- c(gaussian = "gaussian", epanechnikov = "epanechnikov",
                  uniform  = "rectangular")
  density_kernel <- kernel_map[[kernel]]

  # ── Compute densities ──────────────────────────────────────────────────────
  dens_list <- lapply(x, function(grp) {
    density(grp, kernel = density_kernel, bw = bw, n = n)
  })

  # ── Build plot axes range ──────────────────────────────────────────────────
  all_x <- unlist(lapply(dens_list, `[[`, "x"))
  all_y <- unlist(lapply(dens_list, `[[`, "y"))
  xlim  <- range(all_x)
  ylim  <- c(0, max(all_y) * 1.08)   # 8 % headroom for legend / rug

  # ── Title ──────────────────────────────────────────────────────────────────
  if (is.null(main)) {
    kernel_label <- switch(kernel,
                           gaussian     = "Gaussian",
                           epanechnikov = "Epanechnikov",
                           uniform      = "Uniform")
    main <- if (single_group)
      paste("Kernel Density Estimate —", kernel_label, "Kernel")
    else
      paste("KDE Comparison —", kernel_label, "Kernel")
  }

  # ── Add fill colour with transparency ─────────────────────────────────────
  .add_alpha <- function(hex, a) {
    rgb_val <- grDevices::col2rgb(hex) / 255
    grDevices::rgb(rgb_val[1], rgb_val[2], rgb_val[3], alpha = a)
  }

  # ── Draw ───────────────────────────────────────────────────────────────────
  if (!add) {
    plot(NA,
         xlim = xlim, ylim = ylim,
         xlab = xlab, ylab = ylab,
         main = main, bty = "l")
  }

  for (i in seq_len(n_groups)) {
    d <- dens_list[[i]]
    c_solid <- col[i]
    c_fill  <- .add_alpha(c_solid, alpha)

    if (fill) {
      polygon(c(d$x, rev(d$x)),
              c(d$y, rep(0, length(d$y))),
              col = c_fill, border = NA)
    }
    lines(d$x, d$y, col = c_solid, lwd = lwd)

    if (rug) {
      rug(x[[i]], col = .add_alpha(c_solid, 0.5), ticksize = 0.02,
          side = 1)
    }
  }

  # ── Legend ─────────────────────────────────────────────────────────────────
  if (!is.null(legend_pos) && !single_group) {
    legend(legend_pos,
           legend = names(x),
           col    = col,
           lwd    = lwd,
           lty    = 1,
           bty    = "n",
           pt.cex = 1.2)
  }

  invisible(if (single_group) dens_list[[1L]] else dens_list)
}
