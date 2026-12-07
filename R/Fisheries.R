
data(flathead)

# I'm about to change some things, so remember old values
oldpar <- par()  
# Change margins around plot edges (usually used to stick x-labels in, etc.)
par(mai = c(0,0,0,0) + 0.1)

png("Images/FisheriesMap.png",
    width = 5, 
    height = 3.5,
    units = "in",
    res = 300)

plot( x = c(147, 151), y = c(-36, -39), # The x and y limits of the plots
      type = "n",                     # This plots *n*othing, but sets up the axes
      axes = FALSE,                   # Supress drawing the x and y axes
      xlab = "", ylab = "",           # No x/y labels
      asp = 1)                        # Sets the aspect ratio to 1, so plots looks nicer

# Now, draw the bits of Australia that are relevant
oz(sections = c(4,5,13,14,15,16), 
   col  = plot_colour,
   ar = 1, 
   lwd = 3,
   add = TRUE) 

# Define a scaling function
rescaler <- function(x) { 
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE) )
}

# Rescale to between 0 and 1, so we can be fancy
Biomass.rescaled <- rescaler( log(flathead$Biomass + 0.1) ) 
points(flathead$Lat, flathead$Lon,   # Plot the location of the trawls
       pch = 19,                       # Use solid dots
       col = grey( Biomass.rescaled) ) # Colour scale: Darker means larger biomass

text(147, -37, 
     "VICTORIA")   # Label Vic
text(149, -36.5, 
     "NSW")      # Label NSW
text(150.5, -38.5,
     cex = 0.65,
     "Darker:\nlarger biomass")
# Restore plotting defaults (warnings, but all's good)

dev.off()





###
flathead$Number <- as.integer(flathead$Number)
m1 <- glm(Number ~ poly(Distance, 3) * poly(Depth, 2) + offset(log(Area)), 
          data = flathead, 
          family = poisson())
summary(m1)
anova(m1, 
      test = "Chisq")




###

#png("Images/FisheriesDataPredictions.png",
#    width = 8, 
#    height = 3,
#    units = "in",
#    res = 300)

### Flathead data: positives on a log scale, zeros in a separate strip
plot_with_zeros <- function(x, y, xlab, main, xlim, 
                            col_pos = "steelblue", col_zero = "darkorange") {
  pos    <- y > 0
  ly     <- log10(y[pos])
  gap    <- 0.12 * diff(range(ly))          # space between the zero strip and the log axis
  zero_y <- min(ly) - 2 * gap               # where the zeros are drawn
  
  plot(x[pos], ly,
       xlim = xlim,
       ylim = c(zero_y - 0.5 * gap, max(ly)),
       pch  = 19, 
       col  = col_pos,
       axes = FALSE,
       xlab = xlab, 
       ylab = "Biomass per unit area",
       main = main)
  points(x[!pos], rep(zero_y, sum(!pos)),
         pch = 4, 
         lwd = 2,
         col = col_zero)
  
  ## Axes: log scale for positives, a separate "0" for the zeros
  ticks <- pretty(ly)
  ticks <- ticks[ ticks >= min(ly) & 
                  ticks <= max(ly)    ]
  axis(1)
  axis(2, 
       at = ticks, 
       labels = format(10^ticks, scientific = FALSE, drop0trailing = TRUE),
       las = 1)
  axis(2, 
       at        = zero_y, 
       labels    = "0", 
       las       = 1, 
       col.axis  = col_zero, 
       font.axis = 2)
  abline(h   = zero_y + gap, 
         lty = 2, 
         col = "grey")   # the axis break
  box()
  
  ## Smooth through the positives only (optional)
  o <- order(x[pos])
  lines(lowess(x[pos][o], ly[o]), 
        lwd = 3, 
        col = col_pos)
}

y_area <- flathead$Biomass / flathead$Area

png("Images/FisheriesDataPredictions.png",
    width  = 7, 
    height = 2.5,
    units  = "in",
    res    = 300)
par(mfrow = c(1, 2),
    mar   = c(4.5, 5, 3, 1))
plot_with_zeros(flathead$Depth, y_area,
                xlim = c(0-250, 0),
                xlab = "Depth",
                main = "Flathead catch vs depth")
plot_with_zeros(flathead$Distance, y_area,
                xlim = c(20, 140),
                xlab = "Distance along coast",
                main = "Flathead catch vs distance")
#legend("topright",
#       legend = c("Catch > 0 (log scale)", "Zero catch"),
#       pch    = c(19, 4),
#       col    = c("steelblue", "darkorange"),
#       bty    = "n")
dev.off()





png("Images/FisheriesPlotProfile.png",
    width = 5, 
    height = 3,
    units = "in",
    res = 300)
fh.xi <- tweedie_profile(
  Biomass ~ poly(Distance, 3) * poly(Depth, 2) + offset( log(Area) ), 
  data = flathead,
  do.plot = TRUE, 
  do.smooth = TRUE,
  glm.method = "glm.fit2",
  xi.vec = seq(1.45, 1.7, length = 11),
  line_args = list(lwd = 2, 
                   col = plot_colour),
  point_args = list(cex = 1.2,
                     col = plot_colour_light)
)

abline(v = fh.xi$xi.max,
       lty = 3)
text(x = fh.xi$xi.max,
     y = -461,
     pos = 4,
     expression(hat(xi)==1.58))       
fh.xi$xi.max

dev.off()
###




fh.m <- glm(Biomass ~ poly(Distance, 3) * poly(Depth, 2) + offset(log(Area)), 
            data = flathead,
            method = "glm.fit2",
            family = tweedie(link.power = 0, var.power = fh.xi$xi.max))
summary(fh.m)
anova(fh.m, 
      test = "F")
###

png("Images/FisheriesQresA.png",
    width = 4, 
    height = 3.5,
    units = "in",
    res = 300)

qr <- qresid(fh.m)
qqnorm(qr, 
       las = 1,
       pch = 19,
       col = plot_colour,
       main = "Normal Q-Q plot\nQuantile residuals")
qqline(qr, 
       col = plot_colour_light)

#scatter.smooth( qr ~ fitted(fh.m)^( (2-fh.xi$xi.max)/2 ),
#                las = 1,
#                col = plot_colour,
#                xlab = "Const. Information Scale Fitted values",
#                ylab = "Quantile resids")
#abline(0, 0,
#       lty = 2)
dev.off()





###

png("Images/FisheriesQresB.png",
    width = 7, 
    height = 3.5,
    units = "in",
    res = 300)

par(mfrow = c(1, 2))
plot( cooks.distance(fh.m), 
      type = "h", 
      las = 1, 
      col = plot_colour,
      main = "Cook's distance",
      ylab = "Cook's distance" )
plot( hatvalues(fh.m), 
      type = "h", 
      las = 1, 
      col = plot_colour,
      main = "Hat values",
      ylab = "hat values" )
dev.off()






maxhat <- which.max( hatvalues(fh.m) ) # Largest leverage
maxinfl <- which.max( cooks.distance(fh.m)) # Most influential
maxqr <- which.max( abs(qr) ) # Largest abs. residual
c( MaxLeverage = maxhat, 
   MaxResid = maxqr, 
   MaxInfluence = maxinfl)
fh.inf <- which(influence.measures(fh.m)$is.inf[,"cook.d"] )


png("Images/FisheriesQPlot2.png",
    width = 7, 
    height = 3.5,
    units = "in",
    res = 300)
par(mfrow = c(1, 2))
qr <- qresid(fh.m)
qqnorm(qr, 
       las = 1,
       col = plot_colour,
       main = "Normal Q-Q plot\nQuantile residuals")
qqline(qr)

res <- resid(fh.m)
qqnorm(res, 
       las = 1,
       col = plot_colour,
       main = "Normal Q-Q plot\nDeviance residuals")
qqline(res)
dev.off()



###


### PREDICTIONS FROM THE POISSON--GAMMA GLM FOR FLATHEAD BIOMASS

library(statmod)

xi_hat <- fh.xi$xi.max # From tweedie_profile()
fh_tw  <- glm(Biomass ~ poly(Distance, 3) * poly(Depth, 2) + offset(log(Area)),
              data   = flathead,
              family = tweedie(var.power = xi_hat, 
                               link.power = 0))
phi_hat <- summary(fh_tw)$dispersion   # Pearson estimate; or use phi.max from tweedie_profile()


### Three along-coast positions: 10%, 50% and 90% quantiles of Distance
dist_vals <- quantile(flathead$Distance, 
                      c(0.1, 0.5, 0.9))
cols      <- c("steelblue", 
               "darkorange", 
               "darkgreen")
area_typ  <- median(flathead$Area)                  # a typical area swept
band      <- 0.1 * diff(range(flathead$Distance))   # "nearby" hauls


### For each position, predict only over depths actually sampled nearby
### (a cubic x quadratic surface can do wild things if extrapolated)
pred_list <- lapply(dist_vals, function(d) {
  near <- abs(flathead$Distance - d) < band
  dep  <- seq(min(flathead$Depth[near]), 
              max(flathead$Depth[near]), 
              length = 100)
  nd   <- data.frame(Distance = d, 
                     Depth    = dep, 
                     Area     = 1)              # Area = 1: biomass per unit area
  
  mu1     <- predict(fh_tw, newdata = nd, type = "response")
  nd$Area <- area_typ                           # a typical haul, for P(zero)
  muT     <- predict(fh_tw, newdata = nd, type = "response")
  lam     <- muT^(2 - xi_hat) / (phi_hat * (2 - xi_hat))
  data.frame(Depth   = dep, 
             perArea = mu1, 
             Pzero   = exp(-lam))
})

png("Images/FisheriesPrediction.png",
    width  = 7.5, 
    height = 3.25,
    units  = "in",
    res    = 300)
par(mfrow = c(1, 2),
    mar   = c(4.5, 4.5, 3, 1))

### Panel 1: expected biomass per unit area
plot(range(flathead$Depth),
     c(0, max(sapply(pred_list, function(p) max(p$perArea)))),
     ylim = c(0, 4),
     type = "n",
     las  = 1,
     xlab = "Depth (in m)",
     ylab = "Expected biomass per unit area",
     main = "Where are the flathead?")
for (k in seq_along(pred_list)) {
  lines(perArea ~ Depth, 
        data = pred_list[[k]], 
        lwd  = 3, 
        col  = cols[k])
}
#legend("topleft",
#       legend = paste0("Distance = ", round(dist_vals), "m"),
#       col    = cols,
#       lwd    = 3,
#       bty    = "n")
rug(flathead$Depth)


### Panel 2: chance of catching no flathead in a typical haul
plot(range(flathead$Depth), 
     c(0, 1),
     type = "n",
     las  = 1,
     xlab = "Depth (in m)",
     ylab = "Probability",
     main = "Chance of catching no flathead")
for (k in seq_along(pred_list)) {
  lines(Pzero ~ Depth, 
        data = pred_list[[k]], 
        lwd  = 3, 
        col  = cols[k])
}
legend("top",
       legend = paste0("Dist. = ", round(dist_vals / 10, 1), " km"),
       col    = cols,
       lwd    = 3,
       bty    = "n")
rug(flathead$Depth[flathead$Biomass == 0])   # depths of the zero catches

dev.off()
