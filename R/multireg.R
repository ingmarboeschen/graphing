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
#' @param horiz (legacy) former horizontal legend layout; entries are now always
#'   stacked vertically
#' @param title legend title; defaults to \code{"Quantiles of <variable>"} for
#'   two metric independent variables and \code{"Levels of <variable>"} when at
#'   least one independent variable is a factor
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
#' metricY <- rnorm(100)
#' metricX1 <- rnorm(100)
#' metricX2 <- rnorm(100)
#' binaryY <- rbinom(100, 1, .5)
#' factorY <- factor(sample(paste("Category", 1:3), 100, TRUE))
#' factorX1 <- factor(sample(paste("Level X1", 1:3), 100, TRUE))
#' factorX2 <- factor(sample(paste("Level X2", 1:3), 100, TRUE))
#' metricY <- metricX1 * metricX2 + rnorm(100)
#' multireg(metricY, metricX1, metricX2, col = c("red", "grey", "green"))
#' binaryY <- ifelse(((metricX1 * metricX2) + rnorm(100)) > 0, 1, 0)
#' # use multireg
#' multireg(metricY, metricX1, metricX2, legend = TRUE,
#'          main = "metric Y ~ metric X1 * metric X2")
#' multireg(metricY, metricX1, factorX2, legend = TRUE, title = NULL,
#'          main = "metric Y ~ metric X1 * factor X2")
#' multireg(metricY, factorX1, factorX2, legend = TRUE,
#'          main = "metric Y ~ factor X1 * factor X2")
#' multireg(binaryY, metricX1, metricX2, legend = TRUE,
#'          main = "binary Y ~ metric X1 * metric X2")
#' multireg(binaryY, metricX1, factorX2, legend = FALSE, title = NULL,
#'          main = "binary Y ~ metric X1 * factor X2")
#' multireg(binaryY, factorX1, factorX2, legend = TRUE,
#'          main = "binary Y ~ factor X1 * factor X2")
#' multireg(factorY, metricX1, metricX2, legend = TRUE,
#'          main = "factor Y ~ metric X1 * metric X2")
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
                     horiz = TRUE,
                     title = NULL,
                     # interaction plot
                     shift = .15,
                     # 2 metric IVs
                     quantiles_z = c(.25, .5, .75),
                     colquant = 2:(length(quantiles_z) + 1)) {

  ## names are taken before the variables are modified
  y_name <- deparse(substitute(y))
  x_name <- deparse(substitute(x))
  z_name <- deparse(substitute(z))

  ## reserve space for the legend to the right of the plot
  op <- par(no.readonly = TRUE)
  on.exit(par(op), add = TRUE)
  if (isTRUE(legend)) {
    mar <- par("mar")
    mar[4] <- max(mar[4], 10)
    par(mar = mar)
  }

  ## Function to build a dummy code matrix
  dummy.code <- function(x) diag(1, length(x), length(x))

  ## Uniform legend helper: color coding only through 'fill', placed to the
  ## right of the plot with all entries stacked vertically
  draw_legend <- function(locator, labels, title = NULL, horiz = FALSE,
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
  if (is.null(ylab) && mod_main != "glm") ylab <- y_name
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
  if (is.null(title) || isTRUE(title)) {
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
    if (interaction) {
      mod <- lm(y ~ x * z)
    } else {
      mod <- lm(y ~ x + z)
    }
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

      ## draw points and legend
      cols <- col[as.integer(z)]
      points(as.numeric(x) + (as.numeric(z) - mean(unique(as.numeric(z)))) / 15,
             y, pch = pch, col = cols)
      if (legend) {
        draw_legend(locator, labels = lz, horiz = horiz, bty = bty,
                    title = title, fill = col)
      }
    }

    ## z or x is a factor
    if (mod_sub == "zfactor" || mod_sub == "xfactor") {
      if (mod_sub == "zfactor") {
        x1 <- x
        x2 <- factor(z)
        if (interaction) {
          curvefun <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, v, a, a * v) %*% coefs
          }
        } else {
          curvefun <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, v, a) %*% coefs
          }
        }
      } else {
        x1 <- z
        x2 <- factor(x)
        if (interaction) {
          curvefun <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, a, v, a * v) %*% coefs
          }
        } else {
          curvefun <- function(v, a) {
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

      ## draw lines
      for (i in seq_along(l2)) {
        points(rangex,
               c(curvefun(rangex[1], a[i, ]), curvefun(rangex[2], a[i, ])),
               type = "l", col = col[i], lwd = lwd)
      }

      ## draw legend
      if (legend) {
        draw_legend(locator, labels = l2, horiz = horiz, bty = bty,
                    title = title, fill = col)
      }
    } # End z or x is factor

    ## both IVs metric
    if (mod_sub == "2metricIVs") {
      ## prediction function
      if (interaction) {
        curvefun <- function(v, zz) cbind(1, v, zz, v * zz) %*% coefs
      } else {
        curvefun <- function(v, zz) cbind(1, v, zz) %*% coefs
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

      ## draw lines in the z-palette color of the corresponding z quantile
      qz <- quantile(z, quantiles_z, na.rm = TRUE)
      qcols <- z_col(qz)
      for (i in seq_along(quantiles_z)) {
        points(rangex, c(curvefun(rangex[1], qz[i]), curvefun(rangex[2], qz[i])),
               type = "l", col = qcols[i], lwd = lwd)
      }

      ## draw legend; the 0 and 1 quantiles are included so that the full
      ## color gradient of the points can be decoded
      if (legend) {
        leg_q <- sort(unique(c(0, quantiles_z, 1)))
        legz <- quantile(z, leg_q, na.rm = TRUE)
        legtext <- as.expression(lapply(seq_along(leg_q), function(i) {
          quantile_label(leg_q[i], round(legz[i], 2))
        }))
        draw_legend(locator, labels = legtext, title = title, horiz = horiz,
                    bty = bty, fill = z_col(legz))
      }
    } # End both IVs metric

  } # End LM

  ## dichotomous DV (GLM)
  if (mod_main == "glm") {
    if (interaction) {
      mod <- glm(y ~ x * z, family = binomial)
    } else {
      mod <- glm(y ~ x + z, family = binomial)
    }
    coefs <- coef(mod)
    if (is.null(ylab)) {
      ylab <- paste0("P(y = ", levels(factor(y))[2], ")")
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
                    bty = bty, horiz = horiz, fill = col)
      }
    }

    ## x or z factor
    if (mod_sub == "zfactor" || mod_sub == "xfactor") {
      ## x metric, z factor
      if (mod_sub == "zfactor") {
        x1 <- x
        x2 <- factor(z)
        if (interaction) {
          curvefun <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, v, a, a * v) %*% coefs
          }
        } else {
          curvefun <- function(v, a) {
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
          curvefun <- function(v, a) {
            a <- matrix(a, nrow = length(v), ncol = length(a), byrow = TRUE)
            cbind(1, a, v, a * v) %*% coefs
          }
        } else {
          curvefun <- function(v, a) {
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

      ## draw curves
      a <- dummy.code(l2)[, -1, drop = FALSE]
      xtemp <- seq(rangex[1], rangex[2], length.out = 20)
      for (i in seq_along(l2)) {
        ytemp <- curvefun(xtemp, a[i, ])
        ytemp <- exp(ytemp) / (1 + exp(ytemp))
        lines(xtemp, ytemp, col = col[i], lwd = lwd)
      }

      if (legend) {
        draw_legend(locator, labels = l2, title = title, horiz = horiz,
                    bty = bty, fill = col)
      }
    } # End x or z is factor

    ## both IVs metric
    if (mod_sub == "2metricIVs") {
      if (interaction) {
        curvefun <- function(v, zz) cbind(1, v, zz, v * zz) %*% coefs
      } else {
        curvefun <- function(v, zz) cbind(1, v, zz) %*% coefs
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

      ## draw lines in the z-palette color of the corresponding z quantile
      qcols <- z_col(lev_z)
      for (i in seq_along(lev_z)) {
        ytemp <- curvefun(xtemp, lev_z[i])
        ytemp <- exp(ytemp) / (1 + exp(ytemp))
        lines(xtemp, ytemp, col = qcols[i], lwd = lwd)
      }

      ## draw legend; the 0 and 1 quantiles are included so that the full
      ## color gradient of the points can be decoded
      if (legend) {
        leg_q <- sort(unique(c(0, quantiles_z, 1)))
        legz <- quantile(z, leg_q, na.rm = TRUE)
        legtext <- as.expression(lapply(seq_along(leg_q), function(i) {
          quantile_label(leg_q[i], round(legz[i], 2))
        }))
        draw_legend(locator, labels = legtext, title = title, horiz = horiz,
                    bty = bty, fill = z_col(legz))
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
    } else if (mod_sub == "zfactor") {
      x1 <- x
      x2 <- factor(z)
    } else if (mod_sub == "xfactor") {
      x1 <- z
      x2 <- factor(x)
    } else {
      x1 <- x
      x2 <- z
    }

    dat <- data.frame(y = y, x1 = x1, x2 = x2)
    if (interaction) {
      mod <- nnet::multinom(y ~ x1 * x2, data = dat, trace = FALSE)
    } else {
      mod <- nnet::multinom(y ~ x1 + x2, data = dat, trace = FALSE)
    }

    ## both IVs factor
    if (mod_sub == "2factorIVs") {
      if (exists("bp3d", mode = "function")) {
        bp3d(z, x, y, main = main, xlab = xlab, ylab = ylab, legend = legend)
      } else if (requireNamespace("mypack", quietly = TRUE)) {
        mypack::bp3d(z, x, y, main = main, xlab = xlab, ylab = ylab,
                     legend = legend)
      } else {
        warning("package 'mypack' is required for the 3D interaction plot")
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
      probs <- predict(mod, newdata = dx1, type = "probs", se = FALSE)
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
      p <- p + ggplot2::geom_line() +
        ggplot2::geom_jitter(
          data = raw,
          ggplot2::aes(x = x1, y = probability, colour = x2),
          width = 0.15, height = 0, size = 0.8, alpha = 0.45,
          show.legend = TRUE) +
        ggplot2::facet_grid(variable ~ .)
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
      probs <- predict(mod, newdata = dx1, type = "probs", se = FALSE)
      pp <- cbind(dx1, probs)
      lpp <- reshape2::melt(pp, id.vars = c("x2", "x1"),
                            value.name = "probability")

      ## the legend additionally encodes the 0 and 1 quantiles so that the
      ## full color gradient can be decoded; lines are only drawn for the
      ## quantiles in quantiles_z
      leg_q <- sort(unique(c(0, quantiles_z, 1)))
      legz <- round(quantile(x2, leg_q, na.rm = TRUE), 2)
      keep <- !duplicated(legz)
      leg_q <- leg_q[keep]
      legz <- legz[keep]
      lpp$x2 <- factor(as.character(round(lpp$x2, 2)),
                       levels = as.character(legz))

      legtext <- as.expression(lapply(seq_along(leg_q), function(i) {
        quantile_label(leg_q[i], legz[i])
      }))

      ## assign each observation to the nearest legend quantile and build
      ## raw observations for each response class, colored like the legend
      zgroup <- as.character(legz[apply(abs(outer(x2, legz, "-")), 1,
                                        which.min)])
      lev_y <- levels(lpp$variable)
      raw <- do.call(rbind, lapply(lev_y, function(k) {
        data.frame(x1 = x1,
                   x2 = factor(zgroup, levels = as.character(legz)),
                   variable = k,
                   probability = as.integer(as.character(y) == k))
      }))
      raw$variable <- factor(raw$variable, levels = lev_y)

      ## plot
      p <- ggplot2::ggplot(lpp, ggplot2::aes(x = x1, y = probability,
                                             colour = x2))
      p <- p + ggplot2::geom_line() +
        ggplot2::geom_jitter(
          data = raw,
          ggplot2::aes(x = x1, y = probability, colour = x2),
          width = 0.15, height = 0, size = 0.8, alpha = 0.45,
          show.legend = TRUE) +
        ggplot2::facet_grid(variable ~ .)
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
