
data("lime")

colN   <- "red"
colGLM <- "green"
colA   <- "blue" 
colB   <- "orange"
colC   <- "purple"

limeN <- subset(lime,
                Origin == "Natural")

newXn <- seq(-10, 40, # For the NAIVE model only
            length = 100)
newX <- seq(0, 40, 
            length = 100)




png("Images/LimeTreePlot.png",
    width = 5, 
    height = 3.25,
    units = "in",
    res = 300)
plot(Foliage ~ DBH, 
     data = limeN,
     xlab = "DBH (in m)",
     ylab = "Foliage biomass (kg)",
     main = "Foliage biomass",
     xlim = c(0, 40),
     col = plot_colour,
     las = 1,
     pch = 19)
dev.off()




## Model 1: Quadratic
generic_quad <- lm( Foliage ~ poly(DBH, 2),
                    data = limeN)
generic_raw <- lm( Foliage ~ poly(DBH, 2, raw = TRUE),
                    data = limeN)


# Plot naive
png("Images/LimeTreePlotNaive.png",
    width = 5, 
    height = 3.75,
    units = "in",
    res = 300)
plot(Foliage ~ DBH, 
     data = limeN,
     xlab = "DBH (in m)",
     ylab = "Foliage biomass (kg)",
     main = "Foliage biomass",
     xlim = c(0, 40),
     col = plot_colour,
     las = 1,
     pch = 19)
yN <- predict(generic_quad,
              newdata = data.frame(DBH = newXn)) 
lines(yN ~ newXn, 
      lwd = 3,
      col = colN)

dev.off()


# Simplistic models


summary(generic_quad)

individual_ratioA <- limeN$Foliage / limeN$DBH^2

ratioA <- mean(individual_ratioA)
ratioB <- mean(limeN$Foliage) / mean(limeN$DBH)^2
ratioC <- mean(limeN$Foliage) / mean(limeN$DBH^2)


# mean(ratioA)
hist(individual_ratioA,
     las  = 1,
     main = expression(Histogram~of~italic(y)/italic(x)^2),
     xlab = "Ratio")
abline(v   = ratioA,
       lwd = 3,
       col = colA)
text(x   = ratioA,
     y   = 80,
     pos = 4,
     cex = 0.9,
     expression(mean:~0.0053) )





### <<GenericLimePlot>>
png("Images/LimeTreePlotThreeModels.png",
    width  = 5, 
    height = 3.75,
    units  = "in",
    res    = 300)
par(mar = c(4, 4.5, 3, 1))
plot(Foliage ~ DBH, 
     data = limeN,
     xlab = expression(italic(x)),
     ylab = expression(italic(y)),
     #     main = "A data set",
     xlim = c(0, 40),
     col  = plot_colour,
     las  = 1,
     pch  = 19)
title(main = "Foliage biomass: three models")


yA <- ratioA * newX^2
yB <- ratioB * newX^2
yC <- ratioC * newX^2 

lines(yN ~ newXn, 
      lwd = 3,
      col = colN)

lines(yA ~ newX, 
      lwd = 3,
      col = colA)
lines(yB ~ newX, 
      lwd = 3,
      col = colB)
lines(yC ~ newX, 
      lwd = 3,
      col = colC)

legend("topleft",
       lwd = 3,
       col = c(colN,
               colA,
               colB,
               colC),
       bty = "n",
       legend = c("Naive",
                  "Model 1",
                  "Model 2",
                  "Model 3")
       
)
dev.off()




### Better model
lime_glm <- glm(Foliage ~ log(DBH),
                data   = limeN,
                family = Gamma(link = "log"))

### Compare models
png("Images/LimeTreePlotCompareGLM.png",
    width  = 5, 
    height = 3.5,
    units  = "in",
    res    = 300)
plot(Foliage ~ DBH, 
     data = subset(lime, Origin=="Natural"),
     xlab = "Diameter (in cm)",
     ylab = "Foliage biomass (in kg)",
     main = "Small-leaved lime trees in Russia",
     xlim = c(0, 40),
     las  = 1,
     pch  = 19
     
)
newYGLM <- predict(lime_glm, 
                type = "response",
                newdata = data.frame( DBH = newX))
lines(newYGLM ~ newX,
      lwd = 3,
      col = colGLM)

lines(yN ~ newXn, 
      lwd = 3,
      col = colN)
lines(yA ~ newX, 
      lwd = 3,
      col = colA)

legend("topleft",
       col = c(colGLM, colN, colA),
       lwd = 3,
       legend = c("GLM", 
                  "Naive",
                  "Model 1"))
dev.off()
