## Copyright 2012 Felix Schönbrodt
## All rights reserved.
## 
## FreeBSD License
## 
## Redistribution and use in source and binary forms, with or without
## modification, are permitted provided that the following conditions are
## met:
## 
## 1. Redistributions of source code must retain the above copyright
## notice, this list of conditions and the following disclaimer.
##       
## 2. Redistributions in binary form must reproduce the above copyright
## notice, this list of conditions and the following disclaimer in the
## documentation and/or other materials provided with the distribution.
##       
## THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDER `AS IS'' AND ANY
## EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
## IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
## PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR
## CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL,
## EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO,
## PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR
## PROFITS; OR BUSINESS INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF
## LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING
## NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE OF THIS
## SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
## 
## The views and conclusions contained in the software and documentation
## are those of the authors and should not be interpreted as representing
## official policies, either expressed or implied, of the copyright
## holder.

## Version history:
## 0.1: original code
## 0.1.1: changed license to FreeBSD; re-established compability to ggplot2 (new version 0.9.2)

##' Visually weighted regression / Watercolor plots
##' 
##' Idea: Solomon Hsiang, with additional ideas from many blog commenters
##' Details: \url{https://web.archive.org/web/20250113033713/http://www.nicebread.de/visually-weighted-regression-in-r-a-la-solomon-hsiang/}
##' \url{https://web.archive.org/web/20250113022046/https://www.nicebread.de/visually-weighted-watercolor-plots-new-variants-please-vote/}
##' 
##' @title PEcAn worldmap
##'
##' @param formula variables to plot. See examples
##' @param data data frame containing all variables used in formula
##' @param title passed on to ggplot
##' @param B = number bootstrapped smoothers
##' @param shade plot the shaded confidence region?
##' @param shade.alpha should the CI shading fade out at the edges? (by reducing alpha; 0 = no alpha decrease, 0.1 = medium alpha decrease, 0.5 = strong alpha decrease)
##' @param spag plot spaghetti lines?
##' @param spag.color color of spaghetti lines
##' @param mweight should the median smoother be visually weighted?
##' @param show.lm should the linear regression line be plotted?
##' @param show.CI should the 95% CI limits be plotted?
##' @param show.median should the median smoother be plotted?
##' @param median.col color of the median smoother
##' @param shape shape of points
##' @param method the fitting function for the spaghettis; default: loess
##' @param bw = TRUE: define a default b&w-palette
##' @param slices number of slices in x and y direction for the shaded region. Higher numbers make a smoother plot, but takes longer to draw. I wouldn'T go beyond 500
##' @param palette provide a custom color palette for the watercolors
##' @param ylim restrict range of the watercoloring
##' @param quantize either 'continuous', or 'SD'. In the latter case, we get three color regions for 1, 2, and 3 SD (an idea of John Mashey)
##' @param add if add == FALSE, a new ggplot is returned. If add == TRUE, only the elements are returned, which can be added to an existing ggplot (with the '+' operator)
##' @param ... further parameters passed to the fitting function, in the case of loess, for example, 'span = .9', or 'family = 'symmetric''
##' 
##' @return NULL plot as side effect
##' @author Felix Schönbrodt
##' @export
##' @examples
##' # build a demo data set
##' set.seed(1)
##' x <- rnorm(200, 0.8, 1.2) 
##' e <- rnorm(200, 0, 3)*(abs(x)^1.5 + .5) + rnorm(200, 0, 4)
##' e2 <- rnorm(200, 0, 5)*(abs(x)^1.5 + .8) + rnorm(200, 0, 5)
##' y <- 8*x - x^3 + e
##' y2 <- 20 + 3*x + 0.6*x^3 + e2
##' df <- data.frame(x, y, y2)
##' p1 <- vwReg(y~x, df, spag=TRUE, shade=FALSE)
##' p2 <- vwReg(y2~x, df, add=TRUE, spag=TRUE, shade=FALSE, spag.color='red', shape=3)
##' p3 <- p1 + p2
##' p3
##' 
##' y <- x + x^2 + runif(200, 0, 0.4)
##' vwReg(y ~ x, df, method=lm)
##' vwReg(y ~ x + I(x^2), df, method=lm)
vwReg <- function(formula, data, title = "", B = 1000, shade = TRUE, shade.alpha = 0.1, 
                  spag = FALSE, spag.color = "darkblue", mweight = TRUE, show.lm = FALSE,
                  show.median = TRUE, median.col = "white", shape = 21, show.CI = FALSE, 
                  method = stats::loess, bw = FALSE, slices = 200,
                  palette = grDevices::colorRampPalette(c("#FFEDA0", "#DD0000"), bias = 2)(20),
                  ylim = NULL, quantize = "continuous", add = FALSE, ...) {
  IV <- all.vars(formula)[2]
  DV <- all.vars(formula)[1]
  data <- stats::na.omit(data[order(data[, IV]), c(IV, DV)])
  
  if (bw) {
    palette <- grDevices::colorRampPalette(c("#EEEEEE", "#999999", "#333333"), bias = 2)(20)
  }
  
  print("Computing boostrapped smoothers ...")
  newx <- data.frame(seq(min(data[, IV]), max(data[, IV]), length = slices))
  colnames(newx) <- IV
  l0.boot <- matrix(NA, nrow = nrow(newx), ncol = B)
  
  l0 <- method(formula, data)
  for (i in seq_len(B)) {
    data2 <- data[sample(nrow(data), replace = TRUE), ]
    data2 <- data2[order(data2[, IV]), ]
    if (inherits(l0, "loess")) {
      m1 <- method(
        formula,
        data2,
        control = stats::loess.control(
          surface = "i",
          statistics = "a",
          trace.hat = "a"),
        ...)
    } else {
      m1 <- method(formula, data2, ...)
    }
    l0.boot[, i] <- stats::predict(m1, newdata = newx)
  }
  
  # compute median and CI limits of bootstrap
  CI.boot <- plyr::adply(l0.boot, 1, function(x) {
    stats::quantile(
      x,
      prob = c(0.025, 0.5, 0.975,
               stats::pnorm(c(-3, -2, -1, 0, 1, 2, 3))),
      na.rm = TRUE)
  })[, -1]
  colnames(CI.boot)[1:10] <- c("LL", "M", "UL", paste0("SD", 1:7))
  CI.boot$x <- newx[, 1]
  CI.boot$width <- CI.boot$UL - CI.boot$LL
  
  # scale the CI width to the range 0 to 1 and flip it (bigger numbers = narrower CI)
  CI.boot$w2 <- (CI.boot$width - min(CI.boot$width))
  CI.boot$w3 <- 1 - (CI.boot$w2 / max(CI.boot$w2))
  
  # convert bootstrapped spaghettis to long format
  b2 <- reshape2::melt(l0.boot)
  b2$x <- newx[, 1]
  colnames(b2) <- c("index", "B", "value", "x")
  
  # Construct ggplot All plot elements are constructed as a list, so they can be added to
  # an existing ggplot
  
  # if add == FALSE: provide the basic ggplot object
  p0 <- ggplot2::ggplot(data, ggplot2::aes_string(x = IV, y = DV)) + ggplot2::theme_bw()
  
  # initialize elements with NULL (if they are defined, they are overwritten with something
  # meaningful)
  gg.tiles <- gg.poly <- gg.spag <- gg.median <- gg.CI1 <- gg.CI2 <- gg.lm <- gg.points <- gg.title <- NULL
  
  if (shade) {
    quantize <- match.arg(quantize, c("continuous", "SD"))
    if (quantize == "continuous") {
      print("Computing density estimates for each vertical cut ...")
      utils::flush.console()

      if (is.null(ylim)) {
        min_value <- min(min(l0.boot, na.rm = TRUE), min(data[, DV], na.rm = TRUE))
        max_value <- max(max(l0.boot, na.rm = TRUE), max(data[, DV], na.rm = TRUE))
        ylim <- c(min_value, max_value)
      }
      
      # vertical cross-sectional density estimate
      d2 <- plyr::ddply(b2[, c("x", "value")], "x", function(df) {
        res <- data.frame(stats::density(df$value,
                                  na.rm = TRUE,
                                  n = slices, 
                                  from = ylim[1], 
                                  to = ylim[2])[c("x", "y")])
        # res <- data.frame(stats::density(df$value, na.rm=TRUE, n=slices)[c('x', 'y')])
        colnames(res) <- c("y", "dens")
        return(res)
      }, .progress = "text")
      
      maxdens <- max(d2$dens)
      mindens <- min(d2$dens)
      d2$dens.scaled <- (d2$dens - mindens) / maxdens
      
      ## Tile approach
      d2$alpha.factor <- d2$dens.scaled^shade.alpha
      gg.tiles <- list(
        ggplot2::geom_tile(
          data = d2,
          ggplot2::aes(x = .data$x, y = .data$y, fill = .data$dens.scaled, alpha = .data$alpha.factor)),
        ggplot2::scale_fill_gradientn("dens.scaled", colours = palette),
        ggplot2::scale_alpha_continuous(range = c(0.001, 1)))
    }
    if (quantize == "SD") {
      ## Polygon approach
      
      SDs <- reshape2::melt(CI.boot[, c("x", paste0("SD", 1:7))], id.vars = "x")
      count <- 0
      d3 <- data.frame()
      col <- c(1, 2, 3, 3, 2, 1)
      for (i in 1:6) {
        seg1 <- SDs[SDs$variable == paste0("SD", i), ]
        seg2 <- SDs[SDs$variable == paste0("SD", i + 1), ]
        seg <- rbind(seg1, seg2[nrow(seg2):1, ])
        seg$group <- count
        seg$col <- col[i]
        count <- count + 1
        d3 <- rbind(d3, seg)
      }
      
      gg.poly <- list(
        ggplot2::geom_polygon(data = d3, ggplot2::aes(x = .data$x, y = .data$value, color = NULL, fill = col, group = .data$group)),
        ggplot2::scale_fill_gradientn("dens.scaled", colours = palette, values = seq(-1, 3, 1)))
    }
  }
  
  print("Build ggplot figure ...")
  utils::flush.console()
  
  if (spag) {
    gg.spag <- ggplot2::geom_path(
      data = b2,
      ggplot2::aes(x = .data$x, y = .data$value, group = B),
      size = 0.7,
      alpha = 10 / B,
      color = spag.color)
  }
  
  if (show.median) {
    if (mweight) {
      gg.median <- ggplot2::geom_path(
        data = CI.boot,
        ggplot2::aes(x = .data$x, y = .data$M, alpha = .data$w3 ^ 3),
        size = 0.6,
        linejoin = "mitre",
        color = median.col)
    } else {
      gg.median <- ggplot2::geom_path(
        data = CI.boot,
        ggplot2::aes(x = .data$x, y = .data$M),
        size = 0.6,
        linejoin = "mitre",
        color = median.col)
    }
  }
  
  # Confidence limits
  if (show.CI) {
    gg.CI1 <- ggplot2::geom_path(data = CI.boot, ggplot2::aes(x = .data$x, y = .data$UL), size = 1, color = "red")
    gg.CI2 <- ggplot2::geom_path(data = CI.boot, ggplot2::aes(x = .data$x, y = .data$LL), size = 1, color = "red")
  }
  
  # plain linear regression line
  if (show.lm) {
    gg.lm <- ggplot2::geom_smooth(method = "lm", color = "darkgreen", se = FALSE)
  }
  
  gg.points <- ggplot2::geom_point(
    data = data,
    ggplot2::aes_string(x = IV, y = DV),
    size = 1,
    shape = shape,
    fill = "white",
    color = "black")
  
  if (title != "") {
    gg.title <- ggplot2::theme(title = title)
  }
  
  gg.elements <- list(gg.tiles, gg.poly, gg.spag, gg.median, gg.CI1, gg.CI2,
                      gg.lm, gg.points, gg.title, ggplot2::theme(legend.position = "none"))
  
  if (!add) {
    return(p0 + gg.elements)
  } else {
    return(gg.elements)
  }
}  # vwReg
