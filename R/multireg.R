#' Draws and estimates a multiple regression model with two independent variables
#'
#' The function chooses a linear model, a logistic regression or a multinomial
#' model depending on the scale of \code{y}, and draws the corresponding
#' effect display with base graphics.
#'
#' @param y a numeric, binary or factor response variable
#' @param x a numeric or factor variable
#' @param z a numeric or factor variable
#' @param interaction Logical. If \code{TRUE} calculates and draws the model
#'   with interaction
#' @param lowess Logical. If \code{TRUE} adds a lowess smoother to the plots.
#'   For a metric response the smoother is drawn for \code{y}; for a binary
#'   response it is drawn for the observed 0/1 values; for a multinomial
#'   response one smoother per response class is drawn for the observed class
#'   indicators. In plots with a factor independent variable, one lowess curve
#'   is drawn per factor level. With two metric independent variables, one
#'   lowess curve is drawn per quantile in \code{quantiles_z}, using the
#'   observations between the previous and the next quantile; the curves have
#'   the same colors as the model lines. Lowess needs a metric variable on the
#'   x axis, so it is not drawn when both independent variables are factors.
#' @param lowessOnly Logical. If \code{TRUE} the model lines/curves are hidden
#'   and only the lowess smoother is shown; the lowess lines are then solid
#'   instead of dashed. With two metric independent variables the legend
#'   describes the quantile windows of the lowess curves. This implies
#'   \code{lowess = TRUE}.
#' @param ylab y axis label; defaults to the name of \code{y}
#' @param xlab x axis label; defaults to the name of the variable on the x axis
#' @param main main title
#' @param col color(s) used for points/groups; for metric \code{x} and \code{z}
#'   a vector of length at least 2 is used as the \code{colorRampPalette}
#'   anchor colors for points
#' @param xlim limits of the x axis
#' @param ylim limits of the y axis
#' @param lwd regression line width
#' @param pch point character
#' @param legend Logical. If \code{TRUE} draws a legend
#' @param locator (legacy) former legend location; the legend is now always
#'   drawn to the right of the plot with vertically stacked entries
#' @param lty line type of the legend elements
#' @param bty box type of the legend
#' @param title legend title; defaults to \code{"Quantiles of <variable>"} for
#'   two metric independent variables, \code{"Levels of <variable>"} when at
#'   least one independent variable is a factor, and \code{"Levels of <response>"}
#'   for the multinomial plot with two factor independent variables
#' @param shift distance of the groups in the interaction plot
#' @param quantiles_z vector of quantiles used to split \code{z}; the legend
#'   additionally encodes the 0 and 1 quantiles so that the full color
#'   gradient is decodable
#' @param colquant (legacy) vector of colors; quantile line colors are generated
#'   with \code{colorRampPalette} and this argument is not used for line colors
#' @return The fitted model, invisibly.
#' @export
#' @examples
#' # create variables
#' metricX1 <- rnorm(100)
#' metricX2 <- rnorm(100)
#' factorX1 <- factor(sample(c("low", "medium", "high"), 100, TRUE), c("low", "medium", "high"))
#' factorX2 <- factor(sample(paste("Group", 1:3), 100, TRUE))
#' metricY <- metricX1 * metricX2 + rnorm(100)
#' binaryY <- ifelse(((metricX1 * metricX2) + rnorm(100)) > 0, 1, 0)
#' factorY <- factor(sample(paste("Category", 1:3), 100, TRUE))
#' # use multireg
#' multireg(metricY, metricX1, metricX2, legend = TRUE,
#'          main = "metric Y ~ metric X1 * metric X2")
#' multireg(metricY, metricX1, metricX2, legend = TRUE, lowess = TRUE,
#'          main = "metric Y ~ metric X1 * metric X2 with lowess")
#' multireg(metricY, metricX1, factorX2, legend = TRUE, title = NULL,
#'          main = "metric Y ~ metric X1 * factor X2")
#' multireg(metricY, factorX1, factorX2, legend = TRUE,
#'          main = "metric Y ~ factor X1 * factor X2")
#' multireg(binaryY, metricX1, metricX2, legend = TRUE,
#'          main = "binary Y ~ metric X1 * metric X2")
#' multireg(binaryY, metricX1, metricX2, legend = TRUE, lowess = TRUE,
#'          main = "binary Y ~ metric X1 * metric X2 with lowess")
#' multireg(binaryY, metricX1, factorX2, legend = TRUE,
#'          main = "binary Y ~ metric X1 * factor X2")
#' multireg(binaryY, factorX1, factorX2, legend = TRUE,
#'          main = "binary Y ~ factor X1 * factor X2")
#' multireg(factorY, metricX1, metricX2, legend = TRUE,
#'          main = "factor Y ~ metric X1 * metric X2")
#' multireg(factorY, metricX1, metricX2, legend = TRUE, lowess = TRUE,
#'          main = "factor Y ~ metric X1 * metric X2 with lowess")
#' multireg(factorY, metricX1, factorX2, legend = TRUE,
#'          main = "factor Y ~ metric X1 * factor X2")
#' multireg(factorY, factorX1, factorX2, legend = TRUE,
#'          main = "factor Y ~ factor X1 * factor X2")

multireg <- function(y,
                     x, # a numeric or factor variable
                     z, # a numeric or factor variable
                     interaction = TRUE,
                     ylab = NULL,
                     xlab = NULL,
                     main = NULL,
                     col = NULL,
                     xlim = NULL,
                     ylim = NULL,
                     lwd = 2,
                     pch = 16,
                     # legend
                     legend = TRUE,
                     locator = "top",
                     lty = NULL,
                     bty = "n",
                     title = NULL,
                     # interaction plot
                     shift = .15,
                     # 2 metric IVs
                     quantiles_z = c(.25, .5, .75),
                     colquant = 2:(length(quantiles_z) + 1),
                     # lowess smoother
                     lowess = FALSE,
                     lowessOnly = FALSE) {

  ## names are taken before the variables are modified
  y_name <- deparse(substitute(y))
  x_name <- deparse(substitute(x))
  z_name <- deparse(substitute(z))

  ## Helpers to fit the models with the original variable names, so that the
  ## model tables show the input variable names instead of the internal
  ## placeholders x, z, x1 and x2.
  quote_name <- function(nm) paste0("`", nm, "`")
  model_formula <- function(response, predictor1, predictor2,
                            interaction = TRUE) {
    rhs <- paste(quote_name(predictor1),
                 if (interaction) "*" else "+",
                 quote_name(predictor2))
    as.formula(paste(quote_name(response), "~", rhs))
  }
  model_data <- function(values, names) {
    setNames(data.frame(values, check.names = FALSE), names)
  }

  ## reserve space for the legend to the right of the plot. Only 'mar' is
  ## restored on exit; restoring all parameters would also reset 'usr' and
  ## break annotations such as abline() added after the function returns.
  mar_old <- par("mar")
  on.exit(par(mar = mar_old), add = TRUE)
  if (isTRUE(legend)) {
    mar <- mar_old
    mar[4] <- max(mar[4], 10)
    par(mar = mar)
  }

  ## Function to build a dummy code matrix
  dummy.code <- function(x) diag(1, length(x), length(x))

  ## Draw a lowess smoother. The computation is skipped when there are too few
  ## distinct x values to estimate a local regression.
  draw_lowess <- function(xv, yv, col = par("fg"), lty = lowess_lty,
                          lwd_lowess = lwd, clamp = NULL) {
    ok <- is.finite(xv) & is.finite(yv)
    xv <- xv[ok]
    yv <- yv[ok]
    if (length(xv) < 2L || length(unique(xv)) < 2L) return(invisible(NULL))
    lo <- stats::lowess(xv, yv)
    if (!is.null(clamp)) {
      lo$y <- pmin(pmax(lo$y, clamp[1]), clamp[2])
    }
    lines(lo$x, lo$y, col = col, lty = lty, lwd = lwd_lowess)
    invisible(lo)
  }

  ## Draw one lowess curve per quantile in quantiles_z. Each curve uses the
  ## values from the previous to the next quantile (a window centered on the
  ## quantile), so the number and color of the curves match the model lines.
  draw_lowess_windows <- function(xv, yv, zv, z_col, quantiles_z,
                                  clamp = NULL) {
    probs <- sort(unique(c(0, quantiles_z, 1)))
    br <- sort(unique(as.numeric(quantile(zv, probs, na.rm = TRUE))))
    qz <- quantile(zv, quantiles_z, na.rm = TRUE)
    for (j in seq_along(quantiles_z)) {
      idx <- which.min(abs(br - qz[j]))
      lo <- br[max(1L, idx - 1L)]
      hi <- br[min(length(br), idx + 1L)]
      sel_i <- zv >= lo & zv <= hi
      draw_lowess(xv[sel_i], yv[sel_i], col = z_col(qz[j]), clamp = clamp)
    }
    invisible(NULL)
  }

  ## lowessOnly without lowess would leave an empty plot, so it enables the
  ## smoother as well
  lowessOnly <- isTRUE(lowessOnly)
  lowess <- isTRUE(lowess) || lowessOnly

  ## without model lines the lowess curves are solid by default, otherwise
  ## they are dashed to distinguish them from the model lines
  lowess_lty <- if (lowessOnly) 1 else 2

  ## Uniform legend helper: color coding only through 'fill', placed to the
  ## right of the plot with all entries stacked vertically
  draw_legend <- function(locator, labels, title = NULL,
                          bty = "n", fill = NULL, ...) {
    if (length(title) == 1L && (is.na(title) || !nzchar(title))) title <- NULL
    if (is.null(title)) title <- NULL
    if (is.null(fill)) fill <- par("bg")

    usr <- par("usr")
    xpos <- usr[2] + 0.03 * diff(usr[1:2])
    ypos <- usr[4]

    legend(x = xpos, y = ypos, xjust = 0, yjust = 1,
           legend = labels, title = title,
           fill = fill, col = par("fg"), pch = NA, lty = 0, lwd = 0,
           horiz = FALSE, bty = bty,
           xpd = NA, bg = "white",
           title.adj = 0, title.cex = 0.9, title.font = 2,
           cex = 0.8, seg.len = 1.5, x.intersp = 0.8, y.intersp = 1,
           ...)
  }

  ## Legend label for a quantile: Q_<quantile>, with the 0 and 1
  ## quantiles shown as "Min." and "Max."
  quantile_label <- function(q, value) {
    if (q == 0) {
      bquote(plain("Min.") == .(value))
    } else if (q == 1) {
      bquote(plain("Max.") == .(value))
    } else {
      bquote(Q[.(q)] == .(value))
    }
  }

  ## Legend label for a quantile interval: "Min. - Q_0.25",
  ## "Q_0.25 - Q_0.5", ..., "Q_0.75 - Max."
  interval_label <- function(q1, q2) {
    lo <- if (q1 == 0) bquote(plain("Min.")) else bquote(Q[.(q1)])
    hi <- if (q2 == 1) bquote(plain("Max.")) else bquote(Q[.(q2)])
    bquote(.(lo) ~ "-" ~ .(hi))
  }

  ## Window around a quantile: from the previous to the next quantile
  quantile_window_label <- function(q, probs) {
    idx <- which.min(abs(probs - q))
    lo <- probs[max(1L, idx - 1L)]
    hi <- probs[min(length(probs), idx + 1L)]
    interval_label(lo, hi)
  }

  ## character variables are treated as factors
  if (is.character(y)) y <- factor(y)
  if (is.character(x)) x <- factor(x)
  if (is.character(z)) z <- factor(z)

  ## remove NA (keep the variables aligned)
  sel <- !is.na(y) & !is.na(x) & !is.na(z)
  t1 <- length(x)
  x <- x[sel]
  y <- y[sel]
  z <- z[sel]
  t2 <- length(x)
  sumNA <- t1 - t2
  if (t2 == 0) stop("no complete cases in y, x and z")

  ## data frame with the original variable names for the model fits
  dat <- model_data(list(y, x, z), c(y_name, x_name, z_name))

  ## main model class selection
  n_y <- length(unique(y))
  if (n_y == 2) {
    mod_main <- "glm"
  } else if (is.factor(y)) {
    mod_main <- "mlogit"
  } else if (is.numeric(y)) {
    mod_main <- "lm"
  } else {
    stop("unsupported class of y")
  }

  ## sub model class selection
  if (is.factor(x) && is.factor(z)) {
    mod_sub <- "2factorIVs"
  } else if (is.factor(x) && is.numeric(z)) {
    mod_sub <- "xfactor"
  } else if (is.numeric(x) && is.factor(z)) {
    mod_sub <- "zfactor"
  } else if (is.numeric(x) && is.numeric(z)) {
    mod_sub <- "2metricIVs"
  } else {
    stop("unsupported classes of x and z")
  }

  ## default axis labels
  if (is.null(ylab) && mod_main == "mlogit" && mod_sub == "2factorIVs") {
    ## the 3D stacked bar plot shows proportions, not the raw response
    ylab <- "Proportion"
  } else if (is.null(ylab) && mod_main != "glm") {
    ylab <- y_name
  }
  if (is.null(xlab)) {
    xlab <- switch(mod_sub,
      "2factorIVs" = x_name,
      "xfactor"    = z_name, # x axis shows the metric variable z
      "zfactor"    = x_name,
      "2metricIVs" = x_name
    )
  }

  ## legend title: default and TRUE use a descriptive title, custom titles
  ## are kept as given
  legend_title_default <- is.null(title) || isTRUE(title)
  if (legend_title_default) {
    if (mod_sub == "2metricIVs") {
      ## with two metric IVs the legend shows quantiles of z
      title <- paste("Quantiles of", z_name)
    } else {
      ## with at least one factor IV the legend shows its levels
      grouping_name <- switch(mod_sub,
        "2factorIVs" = z_name,
        "zfactor"    = z_name,
        "xfactor"    = x_name
      )
      title <- paste("Levels of", grouping_name)
    }
  }

  #########################
  ## metric DV (LM)
  ######################
  if (mod_main == "lm") {
    ## model and coefficients
    f <- model_formula(y_name, x_name, z_name, interaction)
    mod <- lm(f, data = dat)
    ## show the variable names instead of the helper call in the model output
    mod$call$formula <- f
    coefs <- coef(mod)

    ## both IVs are factor variables
    if (mod_sub == "2factorIVs") {
      lz <- levels(z)
      lx <- levels(x)
      if (is.null(ylim)) ylim <- range(y)
      if (is.null(col)) col <- seq_along(lz) + 1
      ## line/point shift
      shift <- (seq_along(lz) - mean(seq_along(lz))) / 15

      interaction.plot(x, z, y, ylim = ylim, col = "white", lwd = .0001,
                       main = main, xlab = xlab, ylab = ylab, legend = FALSE)

      if (!lowessOnly) {
        if (interaction) {
          m <- matrix(tapply(y, z:x, mean), ncol = length(lx), byrow = TRUE)
          for (i in seq_along(lz)) {
            points((seq_along(lx)) + shift[i], m[i, ], type = "l",
                   col = col[i], lwd = lwd)
          }
        } else {
          dx <- dummy.code(lx)
          dz <- dummy.code(lz)
          for (i in seq_along(lz)) {
            ypoints <- numeric(length(lx))
            xpoints <- numeric(length(lx))
            for (j in seq_along(lx)) {
              temp <- c(1, dx[j, -1], dz[i, -1])
              ypoints[j] <- sum(temp * coefs)
              xpoints[j] <- j + shift[i]
            }
            lines(xpoints, ypoints, col = col[i], lwd = lwd)
          }
        }
      }

      ## draw points and legend
      cols <- col[as.integer(z)]
      points(as.numeric(x) + (as.numeric(z) - mean(unique(as.numeric(z)))) / 15,
             y, pch = pch, col = cols)

      ## one lowess curve per level of z
      if (lowess) {
        for (i in seq_along(lz)) {
          sel_i <- z == lz[i]
          draw_lowess(as.numeric(x)[sel_i] + shift[i], y[sel_i], col = col[i])
        }
      }

      if (legend) {
        draw_legend(locator, labels = lz, bty = bty,
                    title = title, fill = col)
      }
    }

    ## z or x is a factor
    if (mod_sub == "zfactor" || mod_sub == "xfactor") {
      if (mod_sub == "zfactor") {
        x1 <- x
        x2 <- factor(z)
        if (interaction) {
          curvefun_a <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, v, a, a * v) %*% coefs
          }
        } else {
          curvefun_a <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, v, a) %*% coefs
          }
        }
      } else {
        x1 <- z
        x2 <- factor(x)
        if (interaction) {
          curvefun_a <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, a, v, a * v) %*% coefs
          }
        } else {
          curvefun_a <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, a, v) %*% coefs
          }
        }
      }

      l2 <- levels(x2)
      if (is.null(col)) col <- seq_along(l2) + 1
      cols <- col[as.integer(x2)]
      if (is.null(xlim)) xlim <- range(x1, na.rm = TRUE)
      rangex <- xlim + c(-abs(xlim[1]), abs(xlim[2])) / 8
      if (is.null(ylim)) ylim <- range(y, na.rm = TRUE)

      ## dummy matrix (without the reference category)
      a <- dummy.code(l2)[, -1, drop = FALSE]

      ## draw points
      plot(y ~ x1, type = "n", main = main, xlab = xlab, ylab = ylab,
           ylim = ylim, xlim = xlim)
      points(y ~ x1, col = cols, pch = pch)

      ## draw model lines
      if (!lowessOnly) {
        for (i in seq_along(l2)) {
          points(rangex,
                 c(curvefun_a(rangex[1], a[i, ]), curvefun_a(rangex[2], a[i, ])),
                 type = "l", col = col[i], lwd = lwd)
        }
      }

      ## one lowess curve per factor level
      if (lowess) {
        for (i in seq_along(l2)) {
          sel_i <- x2 == l2[i]
          draw_lowess(x1[sel_i], y[sel_i], col = col[i])
        }
      }

      ## draw legend
      if (legend) {
        draw_legend(locator, labels = l2, bty = bty,
                    title = title, fill = col)
      }
    } # End z or x is factor

    ## both IVs metric
    if (mod_sub == "2metricIVs") {
      ## prediction function
      if (interaction) {
        curvefun_zz <- function(v, zz) cbind(1, v, zz, v * zz) %*% coefs
      } else {
        curvefun_zz <- function(v, zz) cbind(1, v, zz) %*% coefs
      }
      if (is.null(ylim)) ylim <- range(y, na.rm = TRUE)
      if (is.null(xlim)) xlim <- range(x, na.rm = TRUE)
      rangex <- xlim + c(-abs(xlim[1]), abs(xlim[2])) / 8

      plot(y ~ x, type = "n", main = main, xlab = xlab, ylab = ylab,
           ylim = ylim, xlim = xlim)

      ## continuous color code for z: low values red, high values blue
      ramp_cols <- if (is.null(col) || length(col) < 2) c("red", "blue") else col
      zpal <- colorRampPalette(ramp_cols)(100)
      zr <- range(z, na.rm = TRUE)
      z_col <- function(v) {
        if (diff(zr) == 0) {
          return(rep(zpal[ceiling(length(zpal) / 2)], length(v)))
        }
        zidx <- round((v - zr[1]) / diff(zr) * (length(zpal) - 1)) + 1
        zpal[pmax(1, pmin(length(zpal), zidx))]
      }
      points(x, y, pch = pch, col = z_col(z))

      ## draw model lines in the z-palette color of the corresponding z quantile
      if (!lowessOnly) {
        qz <- quantile(z, quantiles_z, na.rm = TRUE)
        qcols <- z_col(qz)
        for (i in seq_along(quantiles_z)) {
          points(rangex, c(curvefun_zz(rangex[1], qz[i]),
                           curvefun_zz(rangex[2], qz[i])),
                 type = "l", col = qcols[i], lwd = lwd)
        }
      }

      ## one lowess curve per quantile window of z
      if (lowess) draw_lowess_windows(x, y, z, z_col, quantiles_z)

      ## draw legend. Without model lines the legend describes the z
      ## intervals of the lowess curves; otherwise it shows the quantiles of
      ## the model lines and the full color gradient of the points.
      if (legend) {
        leg_q <- sort(unique(c(0, quantiles_z, 1)))
        legz <- quantile(z, leg_q, na.rm = TRUE)
        if (lowessOnly) {
          probs <- sort(unique(c(0, quantiles_z, 1)))
          qz <- quantile(z, quantiles_z, na.rm = TRUE)
          legtext <- as.expression(lapply(quantiles_z,
            function(q) quantile_window_label(q, probs)))
          draw_legend(locator, labels = legtext, title = title,
                      bty = bty, fill = z_col(qz))
        } else {
          legtext <- as.expression(lapply(seq_along(leg_q), function(i) {
            quantile_label(leg_q[i], round(legz[i], 2))
          }))
          draw_legend(locator, labels = legtext, title = title, 
                      bty = bty, fill = z_col(legz))
        }
      }
    } # End both IVs metric

  } # End LM

  ## dichotomous DV (GLM)
  if (mod_main == "glm") {
    f <- model_formula(y_name, x_name, z_name, interaction)
    mod <- glm(f, data = dat, family = binomial)
    ## show the variable names instead of the helper call in the model output
    mod$call$formula <- f
    coefs <- coef(mod)
    if (is.null(ylab)) {
      ylab <- paste0("P(", y_name, " = ", levels(factor(y))[2], ")")
    }
    if (is.factor(y)) y <- as.numeric(y) - 1

    ## x and z factor
    if (mod_sub == "2factorIVs") {
      x1 <- x
      x2 <- z
      if (is.null(col)) {
        col <- paste0("grey", round(seq(20, 75, length.out = nlevels(x2))))
      }
      tab <- table(x2, x1, y)
      denom <- tab[, , 2] + tab[, , 1]
      table1 <- ifelse(denom == 0, NA, tab[, , 2] / denom)
      barplot(table1, main = main, xlab = xlab, ylab = ylab, beside = TRUE,
              col = col)
      if (legend) {
        draw_legend(locator, labels = levels(x2), title = title,
                    bty = bty, fill = col)
      }
    }

    ## x or z factor
    if (mod_sub == "zfactor" || mod_sub == "xfactor") {
      ## x metric, z factor
      if (mod_sub == "zfactor") {
        x1 <- x
        x2 <- factor(z)
        if (interaction) {
          curvefun_a <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, v, a, a * v) %*% coefs
          }
        } else {
          curvefun_a <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, v, a) %*% coefs
          }
        }
      }
      ## z metric, x factor
      if (mod_sub == "xfactor") {
        x2 <- factor(x)
        x1 <- z
        if (interaction) {
          curvefun_a <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, a, v, a * v) %*% coefs
          }
        } else {
          curvefun_a <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, a, v) %*% coefs
          }
        }
      }

      l2 <- levels(x2)
      if (is.null(col)) col <- seq_along(l2) + 1
      cols <- col[as.integer(x2)]
      if (is.null(xlim)) xlim <- range(x1, na.rm = TRUE)
      if (is.null(ylim)) ylim <- c(-.05, 1.05)
      rangex <- range(x1, na.rm = TRUE)

      ## draw points
      plot(jitter(y, .1) ~ x1, type = "p", pch = pch, main = main,
           xlab = xlab, ylab = ylab, xlim = xlim, ylim = ylim, col = cols)

      ## draw model curves
      if (!lowessOnly) {
        a <- dummy.code(l2)[, -1, drop = FALSE]
        xtemp <- seq(rangex[1], rangex[2], length.out = 20)
        for (i in seq_along(l2)) {
          ytemp <- curvefun_a(xtemp, a[i, ])
          ytemp <- exp(ytemp) / (1 + exp(ytemp))
          lines(xtemp, ytemp, col = col[i], lwd = lwd)
        }
      }

      ## one lowess curve of the observed 0/1 values per factor level
      if (lowess) {
        for (i in seq_along(l2)) {
          sel_i <- x2 == l2[i]
          draw_lowess(x1[sel_i], y[sel_i], col = col[i], clamp = c(0, 1))
        }
      }

      if (legend) {
        draw_legend(locator, labels = l2, title = title, 
                    bty = bty, fill = col)
      }
    } # End x or z is factor

    ## both IVs metric
    if (mod_sub == "2metricIVs") {
      if (interaction) {
        curvefun_zz <- function(v, zz) cbind(1, v, zz, v * zz) %*% coefs
      } else {
        curvefun_zz <- function(v, zz) cbind(1, v, zz) %*% coefs
      }
      if (is.null(xlim)) xlim <- range(x, na.rm = TRUE)
      rangex <- xlim + c(-abs(xlim[1]), abs(xlim[2])) / 8
      if (is.null(ylim)) ylim <- c(-.05, 1.05)

      ## continuous color code for z: low values red, high values blue
      ramp_cols <- if (is.null(col) || length(col) < 2) c("red", "blue") else col
      zpal <- colorRampPalette(ramp_cols)(100)
      zr <- range(z, na.rm = TRUE)
      z_col <- function(v) {
        if (diff(zr) == 0) {
          return(rep(zpal[ceiling(length(zpal) / 2)], length(v)))
        }
        zidx <- round((v - zr[1]) / diff(zr) * (length(zpal) - 1)) + 1
        zpal[pmax(1, pmin(length(zpal), zidx))]
      }

      plot(jitter(y, .1) ~ x, type = "n", main = main, xlab = xlab,
           ylab = ylab, xlim = xlim, ylim = ylim)
      points(x, jitter(y, .1), pch = pch, col = z_col(z))

      lev_z <- quantile(z, quantiles_z, na.rm = TRUE)
      xtemp <- seq(min(rangex, na.rm = TRUE), max(rangex, na.rm = TRUE),
                   length.out = 30)

      ## draw model curves in the z-palette color of the corresponding
      ## z quantile
      if (!lowessOnly) {
        qcols <- z_col(lev_z)
        for (i in seq_along(lev_z)) {
          ytemp <- curvefun_zz(xtemp, lev_z[i])
          ytemp <- exp(ytemp) / (1 + exp(ytemp))
          lines(xtemp, ytemp, col = qcols[i], lwd = lwd)
        }
      }

      ## one lowess curve of the observed 0/1 values per z quantile window
      if (lowess) {
        draw_lowess_windows(x, y, z, z_col, quantiles_z, clamp = c(0, 1))
      }

      ## draw legend. Without model lines the legend describes the z
      ## intervals of the lowess curves; otherwise it shows the quantiles of
      ## the model lines and the full color gradient of the points.
      if (legend) {
        leg_q <- sort(unique(c(0, quantiles_z, 1)))
        legz <- quantile(z, leg_q, na.rm = TRUE)
        if (lowessOnly) {
          probs <- sort(unique(c(0, quantiles_z, 1)))
          qz <- quantile(z, quantiles_z, na.rm = TRUE)
          legtext <- as.expression(lapply(quantiles_z,
            function(q) quantile_window_label(q, probs)))
          draw_legend(locator, labels = legtext, title = title,
                      bty = bty, fill = z_col(qz))
        } else {
          legtext <- as.expression(lapply(seq_along(leg_q), function(i) {
            quantile_label(leg_q[i], round(legz[i], 2))
          }))
          draw_legend(locator, labels = legtext, title = title, 
                      bty = bty, fill = z_col(legz))
        }
      }
    } # End both IVs metric
  } # End GLM

  ## polychotomous DV (multinomial logit)
  if (mod_main == "mlogit") {
    if (!requireNamespace("nnet", quietly = TRUE)) {
      stop("package 'nnet' is required for multinomial models")
    }

    if (mod_sub == "2factorIVs") {
      x1 <- factor(x)
      x2 <- factor(z)
      x1_name <- x_name
      x2_name <- z_name
    } else if (mod_sub == "zfactor") {
      x1 <- x
      x2 <- factor(z)
      x1_name <- x_name
      x2_name <- z_name
    } else if (mod_sub == "xfactor") {
      x1 <- z
      x2 <- factor(x)
      x1_name <- z_name
      x2_name <- x_name
    } else {
      x1 <- x
      x2 <- z
      x1_name <- x_name
      x2_name <- z_name
    }

    dat <- model_data(list(y, x1, x2), c(y_name, x1_name, x2_name))
    f <- model_formula(y_name, x1_name, x2_name, interaction)
    mod <- nnet::multinom(f, data = dat, trace = FALSE)
    ## show the variable names instead of the helper call in the model output
    mod$call$formula <- f

    ## prediction data uses the internal names x1/x2; rename them to the
    ## original variable names expected by the fitted model
    predict_data <- function(d) {
      names(d)[names(d) == "x1"] <- x1_name
      names(d)[names(d) == "x2"] <- x2_name
      d
    }

    ## both IVs factor
    if (mod_sub == "2factorIVs") {
      pcol <- if (is.null(col)) heat.colors(nlevels(y) + 2)[1:nlevels(y)] else col
      drawn <- TRUE
      if (exists("bp3d", mode = "function")) {
        bp3d(z, x, y, main = main, legend = FALSE, col = pcol)
      } else if (requireNamespace("graphing", quietly = TRUE)) {
        graphing::bp3d(z, x, y, main = main, legend = FALSE, col = pcol)
      } else {
        warning("package 'graphing' is required for the 3D interaction plot")
        drawn <- FALSE
      }
      if (drawn) {
        ## bp3d does not label the axes or title its legend
        mtext(xlab, side = 1, line = 3.2)
        mtext(z_name, side = 3, line = 1.4)
        mtext(ylab, side = 2, line = 3.2)
        if (legend) {
          leg_title <- if (legend_title_default) {
            paste("Levels of", y_name)
          } else {
            title
          }
          draw_legend(locator, labels = rev(levels(y)), title = leg_title,
                      fill = rev(pcol))
        }
      }
    } # End both IVs factor

    ## x or z factor
    if (mod_sub == "zfactor" || mod_sub == "xfactor") {
      if (!requireNamespace("ggplot2", quietly = TRUE) ||
          !requireNamespace("reshape2", quietly = TRUE)) {
        stop("packages 'ggplot2' and 'reshape2' are required for this plot")
      }

      dx1 <- data.frame(
        x2 = factor(rep(levels(x2), each = 20), levels = levels(x2)),
        x1 = rep(seq(min(x1, na.rm = TRUE), max(x1, na.rm = TRUE),
                     length.out = 20), times = nlevels(x2))
      )
      probs <- predict(mod, newdata = predict_data(dx1), type = "probs", se = FALSE)
      pp <- cbind(dx1, probs)
      lpp <- reshape2::melt(pp, id.vars = c("x2", "x1"),
                            value.name = "probability")

      ## raw observations for each response class, colored like the legend
      lev_y <- levels(lpp$variable)
      raw <- do.call(rbind, lapply(lev_y, function(k) {
        data.frame(x1 = x1, x2 = x2, variable = k,
                   probability = as.integer(as.character(y) == k))
      }))
      raw$variable <- factor(raw$variable, levels = lev_y)

      ## plot
      p <- ggplot2::ggplot(lpp, ggplot2::aes(x = x1, y = probability,
                                             colour = x2))
      if (!lowessOnly) p <- p + ggplot2::geom_line()
      p <- p + ggplot2::geom_jitter(
          data = raw,
          ggplot2::aes(x = x1, y = probability, colour = x2),
          width = 0.15, height = 0, size = 0.8, alpha = 0.45,
          show.legend = TRUE)
      if (lowess) {
        ## compute the lowess curves directly so that they can be clamped to
        ## the probability range and use the same span as base graphics
        lo <- lapply(split(raw, list(raw$variable, raw$x2), drop = TRUE),
                     function(d) {
          ok <- is.finite(d$x1) & is.finite(d$probability)
          d <- d[ok, , drop = FALSE]
          if (nrow(d) < 2L || length(unique(d$x1)) < 2L) return(NULL)
          fit <- stats::lowess(d$x1, d$probability)
          data.frame(x1 = fit$x,
                     probability = pmin(pmax(fit$y, 0), 1),
                     variable = d$variable[1], x2 = d$x2[1])
        })
        lo <- do.call(rbind, lo)
        if (!is.null(lo)) {
          lo$variable <- factor(lo$variable, levels = lev_y)
          lo$x2 <- factor(lo$x2, levels = levels(x2))
          p <- p + ggplot2::geom_line(
            data = lo,
            ggplot2::aes(x = x1, y = probability, colour = x2,
                         group = interaction(variable, x2)),
            linetype = if (lowessOnly) "solid" else "dashed",
            show.legend = FALSE)
        }
      }
      p <- p + ggplot2::facet_grid(variable ~ .)
      p <- p + ggplot2::theme(
        panel.background = ggplot2::element_rect(fill = NA))
      p <- p + ggplot2::ylab(ylab) + ggplot2::xlab(xlab) +
        ggplot2::labs(title = main) +
        ggplot2::scale_y_continuous(breaks = seq(0, 1, length.out = 11))
      p <- p + ggplot2::scale_colour_discrete(
        name = title,
        guide = ggplot2::guide_legend(
          override.aes = list(linetype = 0, shape = 15, size = 4,
                              alpha = 1)))
      p <- p + ggplot2::theme(
        legend.position = "right",
        legend.justification = c(0, 1),
        axis.title.y = ggplot2::element_text(vjust = 1),
        axis.title.x = ggplot2::element_text(vjust = -0.4))
      print(p)
    } # End x or z is factor

    ## both IVs metric
    if (mod_sub == "2metricIVs") {
      if (!requireNamespace("ggplot2", quietly = TRUE) ||
          !requireNamespace("reshape2", quietly = TRUE)) {
        stop("packages 'ggplot2' and 'reshape2' are required for this plot")
      }

      predz <- quantile(x2, quantiles_z, na.rm = TRUE)
      dx1 <- data.frame(
        x2 = rep(predz, each = 240),
        x1 = rep(seq(min(x1, na.rm = TRUE), max(x1, na.rm = TRUE),
                     length.out = 120), times = length(predz))
      )
      probs <- predict(mod, newdata = predict_data(dx1), type = "probs", se = FALSE)
      pp <- cbind(dx1, probs)
      lpp <- reshape2::melt(pp, id.vars = c("x2", "x1"),
                            value.name = "probability")

      ## legend levels: with model lines, include the 0 and 1 quantiles so
      ## that the point colors can be decoded; without model lines, use one
      ## level per lowess window
      leg_q <- sort(unique(c(0, quantiles_z, 1)))
      legz <- round(quantile(x2, leg_q, na.rm = TRUE), 2)
      keep <- !duplicated(legz)
      leg_q <- leg_q[keep]
      legz <- legz[keep]

      qz <- quantile(x2, quantiles_z, na.rm = TRUE)
      qz_lab <- as.character(round(qz, 2))
      probs <- sort(unique(c(0, quantiles_z, 1)))

      if (lowessOnly) {
        color_levels <- qz_lab
        legtext <- as.expression(lapply(quantiles_z,
          function(q) quantile_window_label(q, probs)))
        ## without model lines, color the points by the nearest window center
        lpp_central <- qz_lab[apply(
          abs(outer(round(lpp$x2, 2), qz, "-")), 1, which.min)]
        lpp$x2 <- factor(lpp_central, levels = color_levels)
      } else {
        color_levels <- as.character(legz)
        lpp$x2 <- factor(as.character(round(lpp$x2, 2)),
                         levels = color_levels)
        legtext <- as.expression(lapply(seq_along(leg_q), function(i) {
          quantile_label(leg_q[i], legz[i])
        }))
      }

      ## assign each observation to the nearest legend quantile (or window
      ## center) and build raw observations for each response class
      if (lowessOnly) {
        zgroup <- qz_lab[apply(abs(outer(x2, qz, "-")), 1, which.min)]
      } else {
        zgroup <- as.character(legz[apply(abs(outer(x2, legz, "-")), 1,
                                          which.min)])
      }
      lev_y <- levels(lpp$variable)
      raw <- do.call(rbind, lapply(lev_y, function(k) {
        data.frame(x1 = x1,
                   x2 = factor(zgroup, levels = color_levels),
                   variable = k,
                   probability = as.integer(as.character(y) == k))
      }))
      raw$variable <- factor(raw$variable, levels = lev_y)

      ## plot
      p <- ggplot2::ggplot(lpp, ggplot2::aes(x = x1, y = probability,
                                             colour = x2))
      if (!lowessOnly) p <- p + ggplot2::geom_line()
      p <- p + ggplot2::geom_jitter(
          data = raw,
          ggplot2::aes(x = x1, y = probability, colour = x2),
          width = 0.15, height = 0, size = 0.8, alpha = 0.45,
          show.legend = TRUE)
      if (lowess) {
        ## one lowess curve per quantile window. Each window spans from the
        ## previous to the next quantile, so there is one curve per model
        ## line and the colors match.
        br <- sort(unique(as.numeric(quantile(x2, probs, na.rm = TRUE))))
        lo_list <- list()
        for (j in seq_along(quantiles_z)) {
          idx <- which.min(abs(br - qz[j]))
          lo_z <- br[max(1L, idx - 1L)]
          hi_z <- br[min(length(br), idx + 1L)]
          sel_z <- x2 >= lo_z & x2 <= hi_z
          for (k in lev_y) {
            d <- data.frame(
              x1 = x1[sel_z],
              probability = as.integer(as.character(y[sel_z]) == k))
            ok <- is.finite(d$x1) & is.finite(d$probability)
            d <- d[ok, , drop = FALSE]
            if (nrow(d) < 2L || length(unique(d$x1)) < 2L) next
            fit <- stats::lowess(d$x1, d$probability)
            lo_list[[length(lo_list) + 1L]] <- data.frame(
              x1 = fit$x, probability = pmin(pmax(fit$y, 0), 1),
              variable = k, zbin = qz_lab[j])
          }
        }
        lo <- do.call(rbind, lo_list)
        if (!is.null(lo)) {
          lo$variable <- factor(lo$variable, levels = lev_y)
          lo$zbin <- factor(lo$zbin, levels = color_levels)
          p <- p + ggplot2::geom_line(
            data = lo,
            ggplot2::aes(x = x1, y = probability, colour = zbin,
                         group = interaction(variable, zbin)),
            linetype = if (lowessOnly) "solid" else "dashed",
            show.legend = FALSE)
        }
      }
      p <- p + ggplot2::facet_grid(variable ~ .)
      p <- p + ggplot2::theme(
        panel.background = ggplot2::element_rect(fill = NA))
      p <- p + ggplot2::labs(title = main) +
        ggplot2::scale_y_continuous(breaks = seq(0, 1, length.out = 11)) +
        ggplot2::ylab(ylab) + ggplot2::xlab(xlab)
      p <- p + ggplot2::scale_colour_discrete(
        name = title, labels = legtext, drop = FALSE,
        guide = ggplot2::guide_legend(
          override.aes = list(linetype = 0, shape = 15, size = 4,
                              alpha = 1)))
      p <- p + ggplot2::theme(
        legend.position = "right",
        legend.justification = c(0, 1),
        axis.title.y = ggplot2::element_text(vjust = 1),
        axis.title.x = ggplot2::element_text(vjust = -0.4))
      print(p)
    } # End both IVs metric
  } # End multinomial

  ## Model output
  print(summary(mod))

  ## NA report
  if (sumNA == 1) {
    warning(sumNA, " case was deleted due to missing values in x, y, and/or z")
  }
  if (sumNA > 1) {
    warning(sumNA, " cases were deleted due to missing values in x, y, and/or z")
  }

  invisible(mod)
}
