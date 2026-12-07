
###############################################################################
### Example distributions: continuous
# von Mises density
dvm <- function(theta, mu = 0, kappa = 1) {
  exp(kappa * cos(theta - mu)) / (2 * pi * besselI(kappa, 0))
}


plotCont <- function(x, y, type, file, xlabs = NULL){
  png(file,
      width     = 4,
      height    = 1.5,
      units     = "in",
      res       = 300,
      pointsize = 14)
  par(mar = c(1.5, 0.5, 1.6, 0.5))   # little wasted space
  plot(x    = x,
       y    = y,
       ylim = c(-0.15 * max(y), 
                1.05 * max(y)),
       type = "l",
       axes = FALSE,
       lwd  = 4,
       col  = plot_colour,
       main = type,
       cex.main = 1.4,
       xlab = "",
       ylab = "")
  abline(h   = 0,
         lwd = 3,
         col = "grey")
  if (!is.null(xlabs)) {
    text(x      = xlabs$at,
         y      = 0,
         labels = xlabs$labels,
         pos    = 1,
         cex    = 1.3,
         xpd    = TRUE)
  }
  dev.off()
}

# Normal
x1 <- seq(-4, 4, length = 200)
plotCont(x1, 
         dnorm(x1), 
         "Normal",
         "Images/ExampleNormal.png")

# Gamma
x2 <- seq(0, 5, length = 200)
plotCont(x2, 
         dgamma(x2, shape = 1.5, scale = 0.8), 
         "Gamma",
         "Images/ExampleGamma.png",
         xlabs = list(at = 0,
                      labels = "0"))

# Beta
x3 <- seq(0, 1, length = 200)
plotCont(x3, 
         dbeta(x3, shape1 = 1.5, shape2 = 1.15), 
         "Beta",
         "Images/ExampleBeta.png",
         xlabs = list(at = c(0, 1),
                      labels = c("0", "1")))

# von Mises
x4 <- seq(0, 2 * pi, length = 200)
plotCont(x4, dvm(x4, mu = pi/4, kappa = 1.15), "von Mises",
         "Images/ExampleVonMises.png",
         xlabs = list(at = c(0, 2 * pi), labels = expression(0, 2 * pi)))





###############################################################################
### Example distributions: discrete

plotDiscrete <- function(x, y, type, file, xlabs = NULL, devoff = TRUE, zeroinflated = FALSE){
  png(file,
      width     = 4,
      height    = 1.5,
      units     = "in",
      res       = 300,
      pointsize = 14)
  par(mar = c(1.5, 0.5, 1.6, 0.5))   # little wasted space
  plot(x    = x,
       y    = y,
       ylim = c(-0.15 * max(y), 
                1.05 * max(y)),
       type = "h",
       axes = FALSE,
       lwd  = 4,
       col  = plot_colour,
       main = type,
       cex.main = 1.4,
       xlab = "",
       ylab = "")

  pch <- rep(19, length(x))
  if (zeroinflated){ pch[1] <- NA}
  points(x = x,
         y = y,
         pch = pch
  )
  
  abline(h   = 0,
         lwd = 3,
         col = "grey")
  if (!is.null(xlabs)) {
    text(x      = xlabs$at,
         y      = 0,
         labels = xlabs$labels,
         pos    = 1,
         cex    = 1.3,
         xpd    = TRUE)
  }
  if (devoff) dev.off()
}

# Poisson
x1 <- seq(0, 5, by = 1)
plotDiscrete(x1, 
             dpois(x1, lambda = 1.8), 
             "Poisson",
             "Images/ExamplePoisson.png",
             xlabs = list(at = 0:5,
                          labels = c("0", "1", "2", "3", "4", "..."))
)

# Zero-inflated
x3         <- seq(0, 5, by = 1)
p3         <- dpois(x3, lambda = 1.8)
p3Inflated <- p3[1] * 1.8

plotDiscrete(x3,
             p3, 
             "Zero-inflated",
             "Images/ExampleZeroInflated.png",
             xlabs = list(at = 0:5,
                          labels = list("0", "1", "2", "3", "4", "...")),
             devoff = FALSE,
             zeroinflated = TRUE
)

# Grey line for standard zero prob
lines(x   = c(0, 0),
      y   = c(0, p3[1]),
      col = "grey",
      lwd = 4)
points(x  = 0,
      y   = p3Inflated,
      pch = 19)

dev.off()

# Binomial
x2 <- seq(0, 5, by = 1)
plotDiscrete(x2, 
             dbinom(x2, size = 5, prob = 0.40), 
             "Binomial",
             "Images/ExampleBinomial.png",
             xlabs = list(at = 0:5,
                          labels = list("0", "1", "2", "3", "...", "m"))
)



###############################################################################
### Example distributions: Mixed
# Tweedie

plotMixed <- function(x, y, type, file, xlabs = NULL){
  png(file,
      width     = 4,
      height    = 1.5,
      units     = "in",
      res       = 300,
      pointsize = 14)
  par(mar = c(1.5, 0.5, 1.6, 0.5))   # little wasted space
  plot(x    = x[x>0],
       y    = y[x>0],
       ylim = c(-0.15 * max(y), 
                1.05 * max(y)),
       type = "l",
       axes = FALSE,
       lwd  = 4,
       col  = plot_colour,
       main = type,
       cex.main = 1.4,
       xlab = "",
       ylab = "")
  points(x   = x[x==0],
         y   = y[x==0],
         pch = 19,
         col = plot_colour)
  
  abline(h   = 0,
         lwd = 3,
         col = "grey")
  if (!is.null(xlabs)) {
    text(x      = xlabs$at,
         y      = 0,
         labels = xlabs$labels,
         pos    = 1,
         cex    = 1.3,
         xpd    = TRUE)
  }
  dev.off()
}

# Poisson
x1 <- seq(0, 5, length = 100)
plotMixed(x1, 
          dtweedie(x1, mu = 1,phi = 1, xi=1.2), 
          "???????",
          "Images/ExampleTweedie.png",
          xlabs = list(at = 0,
                       labels = 0)
)
