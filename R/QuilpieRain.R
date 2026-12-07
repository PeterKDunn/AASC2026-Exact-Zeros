#########################
### QUILPIE RAINFALL
#########################
qRain <- read.csv("Data/quilpie.csv") # Appears to be monthly data from JULYs

# Compute the decade:
qRain$Decade <- (qRain$Year %/% 10) * 10

mn <- tapply(qRain$Rain,
             list(qRain$Decade),
             mean)
vr <- tapply(qRain$Rain,
             list(qRain$Decade),
             var)

png("Images/Quilpie_logplot.png",
    width  = 5, 
    height = 3.5,
    units  = "in",
    res    = 300)
plot(log(vr) ~ log(mn),
     xlab = "Log of mean",
     ylab = "Log of variance",
     main = "Data (grouped by decade)",
     las = 1,
     pch = 19)
abline(lm(log(vr) ~ log(mn) ),
       lwd = 2)
text(x = 3.1,
     y = 5.8,
     cex = 1.25,
     expression(bold(Slope)==1.55))
dev.off()


# coef( lm(log(vr) ~ log(mn) ) )
# (Intercept)     log(mn) 
# 1.345490    1.554453 

png("Images/Quilpie_profileLLH.png",
    width  = 5, 
    height = 3.5,
    units  = "in",
    res    = 300)

out <- tweedie_profile(qRain$Rain ~ 1,
                       do.plot = TRUE,
                       xi.vec = seq(1.2, 1.7, length = 11),
                       point_args = list(col = plot_colour_light,
                                         cex = 1.2),
                       line_args = list(col = plot_colour,
                                        lwd = 3))
title(main = "Profile log-likelihood")
abline(v = out$xi.max,
       lwd = 2,
       lty = 2)
text(x = out$xi.max,
     y = -250,
     pos = 4,
     expression(hat(xi)==1.44)) 
dev.off()
# $xi.max
# [1] 1.444898







#########################
### QUILPIE RAINFALL: WITH COVARIATES
#########################
par( mar = c(5, 4, 4, 2) + 0.1) # Restore defaults

SOI_BOM <- read.csv("./Data/SOI_BoM.csv")


# CONVERT SOI data file: Do once, and save)
fixSOI <- FALSE
if (fixSOI){
  names(SOI_BOM) <- c("YM", 
                      "Value")
  
  SOI_BOM$Year  <- substr(SOI_BOM$YM, 1, 4)
  SOI_BOM$Month <- substr(SOI_BOM$YM, 5, 6)
  
  SOI_BOM <- SOI_BOM[, c("Year", "Month", "Value")]
  
  write.csv(SOI_BOM,
            "./Data/SOI.csv")
}


# ALIGN and COMBINE both files: Do once, and save)
fixAlignment <- FALSE
if (fixAlignment){
  # Reshape
  qRain_long <- reshape(
    qRain,
    direction = "long",
    varying = names(qRain),
    v.names = "Rain",
    timevar = "Month",
    times = 1:12,
    idvar = "Year"
  )
  
  # Add names
  qRain_long$Month <- sprintf("%02d", 
                              qRain_long$Month)
  
  #  # Ensure 2 digits in SOI
  #  SOI$Month <- sprintf("%02d", 
  #                         SOI_BOM$Month)
  
  # Merge
  qSOI <- merge(qRain_long, 
                SOI_BOM, 
                by = c("Year", 
                       "Month"), 
                all = TRUE)
  
  # Now remove bits where Rainfall data is nt available
  omit_Rows <- which(is.na(qSOI$Rain))
  qSOI <- qSOI[ -omit_Rows, ]
  
  write.csv(qSOI,
            "./Data/qSOI.csv")
}


library(statmod)
out <- tweedie_profile(Rain ~ SOI,
                       data = qRain )

png("Images/Quilpie_profile_plot.png",
    width  = 5, 
    height = 3.5,
    units  = "in",
    res    = 300)
out <- tweedie_profile(Rain ~ SOI,
                       data = qRain,
                       #col = plot_colour,
                       do.plot = TRUE)
dev.off()

qmodel <- glm(Rain ~ SOI,
              data = qRain,
              family = tweedie(var.power = 1.44,
                               link.power = 0) )




png("Images/Quilpie_dataplot.png",
    width  = 6, 
    height = 3.5,
    units  = "in",
    res    = 300)

plot(Rain ~ SOI, 
     data = qRain,
     type = "n",
     ylab = "Rainfall (in mm)",
     col = plot_colour,
     lwd = 2,
     cex = 1.25,
     las = 1)
abline(h = 0,
       col = "grey",
       lwd = 2)
# Plot
points(Rain ~ SOI,
       col = ifelse(Rain > 0, 
                    plot_colour, 
                    "darkorange"),
       data = qRain,
       cex = 1.25,
       lwd = 2,
       pch = ifelse(Rain > 0, 
                    19,
                    4)
)
dev.off()



png("Images/Quilpie_dataplot2.png",
    width  = 4, 
    height = 3.5,
    units  = "in",
    res    = 300)

# Fitted values and 95% CI, computed on the link (log) scale, then back-transformed
newSOI  <- data.frame(SOI = seq(min(qRain$SOI), max(qRain$SOI),
                                length = 100) )
pred    <- predict(qmodel,
                   type = "link",
                   newdata = newSOI,
                   se.fit = TRUE)
tcrit   <- qt(0.975, df = qmodel$df.residual)
newRain <- exp(pred$fit)
lower   <- exp(pred$fit - tcrit * pred$se.fit)
upper   <- exp(pred$fit + tcrit * pred$se.fit)

plot(Rain ~ SOI, 
     data = qRain,
     type = "n",
     ylab = "Rainfall (in mm)",
     col = plot_colour,
     lwd = 2,
     cex = 1.25,
     las = 1)
abline(h = 0,
       col = "grey",
       lwd = 2)

# CI band (drawn first, so it sits behind the points)
polygon(x = c(newSOI$SOI, rev(newSOI$SOI)),
        y = c(lower, rev(upper)),
        col = adjustcolor(plot_colour, alpha.f = 0.25),
        border = NA)

# Plot
points(Rain ~ SOI,
       col = ifelse(Rain > 0, 
                    plot_colour, 
                    "darkorange"),
       data = qRain,
       cex = 1.25,
       lwd = 2,
       pch = ifelse(Rain > 0, 
                    19,
                    4)
)
lines(newRain ~ newSOI$SOI,
      col = plot_colour,
      lwd = 3)

dev.off()




png("Images/Quilpie_qresiduals.png",
    width  = 4, 
    height = 3.5,
    units  = "in",
    res    = 300)

qr <- qresid(qmodel)
qqnorm(qr,
       main = "QQ plot of quantile residuals",
       col = plot_colour,
       las = 1,
       pch = 19)
qqline(qr)

dev.off()




png("Images/Quilpie_devresiduals.png",
    width  = 4, 
    height = 3.5,
    units  = "in",
    res    = 300)

dr <- resid(qmodel)
qqnorm(dr,
       main = "QQ plot of DEVIANCE residuals",
       col = plot_colour,
       las = 1,
       pch = 19)
qqline(dr)

dev.off()







###

xi   <- 1.44
phi  <- summary(qmodel)$dispersion
soi  <- seq(-25, 25, length = 101)
mu   <- predict(qmodel, 
                newdata = data.frame(SOI = soi), 
                type = "response")
lam  <- mu^(2 - xi) / (phi * (2 - xi))



png("Images/Quilpie_ProbZero.png",
    width  = 5, 
    height = 3.5,
    units  = "in",
    res    = 300)

plot(exp(-lam) ~ soi,
     type = "l",
     lwd  = 3,
     las  = 1,
     col  = plot_colour,
     ylim = c(0, 1),
     xlab = "SOI",
     ylab = "Prob. of a dry July",
     main = "Quilpie: chance of no rain")
## Observed proportions of dry months, in SOI groups
grp  <- cut(qRain$SOI, 
            breaks = quantile(qRain$SOI, 0:7/7), 
            include.lowest = TRUE)
obs  <- tapply(qRain$Rain == 0, 
               grp, 
               mean)
mids <- tapply(qRain$SOI, 
               grp, 
               mean)
points(obs ~ mids,
       col = plot_colour_light,
       pch = 19,
       cex = 1.5)

dev.off()
