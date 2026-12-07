
#########################
### CHARLEVILLE RAINFALL
#########################

### Set up data
chRain <- read.csv("./Data/chrain.dat", 
                   sep = "\t") 

### Rain by decade
chRain.decade <- split(chRain, 
                       (chRain$Year %/% 10) * 10)

### Mean and var of Jan rain
ch.Jan.MV <- sapply(chRain.decade, 
                    function(d) c(mean = mean(d$Jan), 
                                  var = var(d$Jan)))

png("Images/CharlevilleJanDecadal.png",
    width = 5, 
    height = 3.5,
    units = "in",
    res = 300)
plot( x <- log(ch.Jan.MV["mean",]), 
      y <- log(ch.Jan.MV["var",]),
      col = plot_colour_light,
      las = 1,
      main = "January rainfall by decade",
      xlab = "log(Mean)",
      ylab = "log(Variance)",
      pch = 19)
abline(Janlm <- lm(y ~ x),
       col = plot_colour,
       lwd = 2)
# print(Janlm)
dev.off()


png("Images/CharlevilleJanMLE.png",
    width = 5, 
    height = 3.25,
    units = "in",
    res = 300)
par(mar = c(5.1, 4.1, 0.1, 0.1))
out <- tweedie_profile( chRain[["Jan"]]~ 1,
                        xi.vec = seq(1.5, 3.5, length = 7),
                        do.plot = TRUE,
                        do.ci = TRUE,
                        line_args = list(lwd = 3,
                                         col = plot_colour),
                        point_args = list(pch = 19,
                                          cex = 1.2,
                                          col = plot_colour_light) 
)

arrows(x0 = out$ci[1],
       x1 = out$ci[2],
       y0 = -848,
       y1 = -848,
       angle = 15,
       length = 0.10,
       code = 3)
abline(v = out$ci,
       col = "grey")
text( x = out$xi.max,
      y = -848,
      pos = 1,
      "95% CI")
# print(out$xi.max)
# print(out$ci)
abline(lm(y ~ x),
       col = plot_colour,
       lwd = 2)
dev.off()




### Mean and var of Feb rain
ch.Apr.MV <- sapply(chRain.decade, 
                    function(d) c(mean = mean(d$Apr), 
                                  var = var(d$Apr)))

png("Images/CharlevilleAprDecadal.png",
    width = 5, 
    height = 3.5,
    units = "in",
    res = 300)
plot( x <- log(ch.Apr.MV["mean",]), 
      y <- log(ch.Apr.MV["var",]),
      col = plot_colour_light,
      las = 1,
      main = "April rainfall by decade",
      xlab = "log(Mean)",
      ylab = "log(Variance)",
      pch = 19)
abline(lm(y ~ x),
       col = plot_colour,
       lwd = 2)
dev.off()

png("Images/CharlevilleAprMLE.png",
    width = 5, 
    height = 3.5,
    units = "in",
    res = 300)
out <- tweedie_profile( chRain[["Apr"]]~ 1,
                        xi.vec = seq(1.4, 1.8, length = 9),
                        do.plot = TRUE,
                        do.ci = TRUE,
                        line_args = list(lwd = 3,
                                         col = plot_colour),
                        point_args = list(pch = 19,
                                          cex = 1.2,
                                          col = plot_colour_light) 
)

arrows(x0 = out$ci[1],
       x1 = out$ci[2],
       y0 = -720,
       y1 = -720,
       angle = 15,
       length = 0.10,
       code = 3)
abline(v = out$ci,
       col = "grey")
text( x = out$xi.max,
      y = -720,
      pos = 1,
      "95% CI")
# print(out$xi.max)
# print(out$ci)
abline(lm(y ~ x),
       col = plot_colour,
       lwd = 2)

dev.off()


###

ch.xi <- ch.mu <- ch.phi <- numeric(12)
ch.exact_zeros <- rep(FALSE, 12)

ch.tp <- vector("list", 12)
for (i in 1:12){
  if( any(chRain[, i+1] == 0 ) ){
    xivec <- seq(1.1, 1.95, 
                 by = 0.05)
    ch.exact_zeros[i] <- TRUE
  } else {
    xivec <- seq(1.2, 2.8, 
                 length = 9)
  }
  out <- tweedie_profile(chRain[, i+1] ~ 1,
                         xi.vec = xivec,
                         fit.glm = TRUE,
                         do.plot = FALSE,
                         do.ci = FALSE)
  ch.tp[[i]] <- out
  
  if (ch.exact_zeros[i]) {
    ch.xi[i]   <- out$xi.max
    ch.phi[i]  <- out$phi.max 
    ch.mu[i]   <- fitted(out$glm.obj)[1]
  } else {
    ch.xi[i]   <- NA
    ch.mu[i]   <- NA 
    ch.phi[i]  <- NA
    
  }
  
  if (i == 4){
    glm.APR <- glm(chRain[, i+1] ~ 1,
                   family = tweedie(var.power = out$xi.max,
                                    link.power = 0))
  }
}
  
ch.xi.rounded <- round(ch.xi, 2)


par( mar = c(5, 4, 4, 2) + 0.1) # Restore defaults








png("Images/CharlevilleDevResids.png",
    width = 5, 
    height = 3.5,
    units = "in",
    res = 300)
qqnorm(resid(glm.APR),
       las = 1,
       col = plot_colour,
       lwd = 2)
qqline(resid(glm.APR))

dev.off()




png("Images/CharlevilleQResids.png",
    width = 5, 
    height = 3.5,
    units = "in",
    res = 300)
qqnorm(qres <- qresid(glm.APR),
       las = 1,
       col = plot_colour,
       lwd = 2)
qqline(qres)
dev.off()




### CHARLEVILLE DECOMPOSITION

### TODO: These are the ROUNDED values from the old table (mu, phi in tenths of mm).
###       Replace with the unrounded fitted values from CharlevilleRain.R
###       (rounding xi to 1 dp changes lambda by up to about 10%).
###       Jan, Nov, Dec omitted: xi-hat > 2, so no Poisson--gamma interpretation.
cv <- data.frame(Month = month.abb,
                 xi    = ch.xi,
                 mu    = ch.mu,
                 phi   = ch.phi)
cv$lambda   <- with(cv, mu^(2 - xi) / (phi * (2 - xi)))
cv$perEvent <- with(cv, phi * (2 - xi) * mu^(xi - 1)) / 10   # mm
cv$Pdry     <- exp(-cv$lambda)


png("Images/CharlevilleDecomposition.png",
    width = 6, 
    height = 2,
    units = "in",
    res = 300)

par(mfrow = c(1, 3),
    mar = c(4, 4.5, 3, 1))
barplot(cv$lambda,
        names.arg = cv$Month,
        las = 2,
        cex.names = 1.2, 
        cex.axis = 1.2, 
        cex.lab = 1.2,
        cex.main = 1.4,
        col = "steelblue",
        main = "How often?",
        ylab = "Mean no. events")
barplot(cv$perEvent,
        names.arg = cv$Month,
        las = 2,
        cex.names = 1.2, 
        cex.axis = 1.2, 
        cex.lab = 1.2,
        cex.main = 1.4,
        col = "steelblue",
        main = "How much?",
        ylab = "Mean rain/event (mm)")
bp <- barplot(cv$Pdry,
              names.arg = cv$Month,
              las = 2,
              cex.names = 1.2, 
              cex.axis = 1.2, 
              cex.lab = 1.2,
              cex.main = 1.4,
              col = "darkorange",
              main = "Chance dry",
              ylab = "Prob.")

exact_zero_proportion <- apply(chRain, 
                               2, 
                               function(x){sum(x==0)/length(x)})
points(x = as.vector(bp),
       y = exact_zero_proportion[cv$Month],
       pch = 19)


if (FALSE){
  n_yrs <- colSums(!is.na(chRain[, month.abb]))[cv$Month]
  p_obs <- exact_zero_proportion[cv$Month]
  se    <- sqrt(p_obs * (1 - p_obs) / n_yrs)
  arrows(x0 = as.vector(bp), 
         y0 = pmax(0, p_obs - 1.96 * se),
         y1 = p_obs + 1.96 * se,
         angle = 90, 
         code = 3, 
         length = 0.03)
}

dev.off()


