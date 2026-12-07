
PT <- read.csv("./Data/PaperToss.csv")

m1 <- lm(Hits ~ Distance, 
         data = PT)
m2 <- glm( cbind(Hits, 10-Hits) ~ Distance, 
           data = PT,
           family = binomial)
m3 <- lm( Hits ~ poly(Distance, 2), 
          data = PT)
m4 <- lm( Hits ~ poly(Distance, 3), 
          data = PT)
m5 <- nls( Hits ~ a/(Distance + b)+ c, 
           data = PT,
           start = list(a = 1042, 
                        b = -336, 
                        c = 13.6),
           lower = c(1, -5000, -15),
           upper = c(100000, -1, 50),
           algorithm = "port",
           trace = FALSE)


### Models asked to fit

png("Images/BasketBallPoor.png",
    width = 5, 
    height = 5,
    units = "in",
    res = 300)
plot( Hits ~ Distance, 
      data =PT,
      las = 1 ,
      pch = 19, 
      cex = 1.5,
      xlim = c(0, 350),
      ylim = c(-2, 11),
      axes = FALSE,
      xlab = "Distance (in cm)",
      ylab = "Hits out of 10",
      main = "Successful shots at a bin\nout of 10 shots")
abline(h = 0, 
       col = "grey")
abline(h = 10, 
       col = "grey")

axis(side = 1, 
     las = 1)
axis(side = 2, 
     las = 1, 
     at = seq(0, 10, by = 2))
box()

abline( coef(m1), 
        lwd = 2, 
        col = "red")

newD <- seq( 0, 350, length=100)

newH2 <- predict(m2, 
                 newdata = data.frame(Distance = newD), 
                 type = "response") * 10

newH3 <- predict(m3, 
                 newdata = data.frame(Distance = newD), 
                 type = "response")
lines( newH3 ~ newD, 
       lwd = 2, 
       col = "green")

newH4 <- predict(m4, 
                 newdata = data.frame(Distance = newD), 
                 type = "response")
lines( newH4 ~ newD, 
       lwd = 2, 
       col = "orange")

newH5 <- predict(m5, 
                 newdata = data.frame(Distance = newD), 
                 type = "response")
lines( newH5 ~ newD, 
       lwd = 2, 
       col="blue")


legend("topright",
#       bty = "n",
       bg = "white",
       lwd = 2,
       col = c("blue",
               "red", 
               "green", 
               "orange"),
       legend = c("Reciprocal", 
                  "Linear", 
                  "Quadratic", 
                  "Cubic"))
dev.off()


#################

png("Images/BasketBallGood.png",
    width = 5,
    height = 5,
    units = "in",
    res = 300)

plot( Hits ~ Distance, 
      data = PT,
      las = 1 ,
      pch = 19, 
      cex = 1.5,
      xlim = c(0, 350),
      ylim = c(-2, 11),
      axes = FALSE,
      xlab = "Distance (in cm)",
      ylab = "Hits out of 10",
      main = "Successful shots at a bin\nout of 10 shots")
abline(h = 0, 
       col="grey")
abline(h = 10, 
       col="grey")

axis(side = 1, 
     las = 1)
axis(side = 2, 
     las = 1, 
     at = seq(0, 10, by = 2))
box()



lines( newH2 ~ newD, 
       lwd = 3, 
       col = "blue")
dev.off()


