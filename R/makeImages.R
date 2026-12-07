#########################
### ADAPT MODEL 
#########################

par( mar = c(5, 4, 4, 2) + 0.1) # DEFAULT VALUES: restore if changed

# Normal model
mu <- 43
sigma <- 20
zz <- seq(-3.5, 3.5, 
          length = 200)
xx <- zz*sigma + mu
yy <- dnorm( xx, 
             mean = mu, 
             sd = sigma)
xx2 <- xx[xx >= 0]
xx3 <- xx[xx <  0]
yy2 <- dnorm( xx2, 
              mean = mu, 
              sd = sigma)
yy3 <- dnorm( xx3, 
              mean = mu, 
              sd = sigma)


### PLOT 1 ###
png("Images/RainAdapt_plot1.png", 
    width = 9, 
    height = 2.75,
    units = "in",
    res = 300)
plot( yy ~ xx, 
      xlab = "Rainfall (mm)", 
      ylab = "", 
      main = "Normal model for rainfall",
      axes = FALSE, 
      type = "l",
      lwd = 3, 
      las = 2, 
      col = "blue", 
      xlim = range(xx))
axis(side = 1)
dev.off()


### PLOT 2 ###
png("Images/RainAdapt_plot2.png", 
    width = 9, 
    height = 2.75,
    units = "in",
    res = 300)
plot( yy ~ xx, 
      xlab = "Rainfall (mm)", 
      ylab = "", 
      main = "Normal model for rainfall",
      axes = FALSE, 
      type = "l",
      lwd = 3, 
      las = 2, 
      col = "blue", 
      xlim = range(xx))
axis(side = 1)
abline(v = 0, 
       lwd = 3, 
       col = "black")
dev.off()


### PLOT 3 ###
png("Images/RainAdapt_plot3.png", 
    width = 9, 
    height = 2.75,
    units = "in",
    res = 300)
plot( yy2 ~ xx2,
      xlab = "Rainfall (mm)", 
      ylab = "", 
      main = "Normal model for rainfall",
      axes = FALSE, 
      type = "l",
      lwd = 3, 
      las = 2, 
      col = "blue", 
      xlim = range(xx))
lines( yy3 ~ xx3, 
       lwd = 2, 
       lty = 2, 
       col = "darkgrey")

axis(side=1)

abline(v = 0, 
       lwd = 3, 
       col = "black")
dev.off()


### PLOT 4 ###
png("Images/RainAdapt_plot4.png", 
    width = 9, 
    height = 2.75,
    units = "in",
    res = 300)
plot( yy2 ~ xx2, 
      xlab = "Rainfall (mm)", 
      ylab = "", 
      main = "Normal model for rainfall",
      axes = FALSE, 
      type = "l",
      lwd = 3, 
      las = 2, 
      col = "blue", 
      xlim = range(xx))

axis(side=1)

exact.zero <- pnorm( 0, mu, sigma)
points( 0, 
        exact.zero, 
        pch = 19, 
        cex = 1.5,
        col = "blue")

dev.off()



#########################
### TWO-STEP MODEL
#########################

png("Images/TwoStepModel.png", 
    width = 9, 
    height = 2.75,
    units = "in",
    res = 300)

# Define colours

ModelColour <- "slategray2"
RainColour  <- "slategray3"
DayColour   <- "slategray1"

par( mar = c(0.15, 0.15, 0.15, 0.15)) # DEFAULT: c(5, 4, 4, 2) + 0.1.
library(diagram)
diagram::openplotmat(ylim = c(0.15, 0.85),
                     xlim = c(0.05, 0.95) )


# Position of text and boxes
pos <- array(NA, dim = c(5, 2))
pos[1, ] <- c(0.2, 0.5) # Day
pos[2, ] <- c(0.4, 0.5) # Rain?
pos[4, ] <- c(0.8, 0.7) # Binomial GLM
pos[5, ] <- c(0.8, 0.3) # Gamma GLM



# Arrows
curvedarrow(from = pos[1, ],
            to = pos[2, ], 
            curve = 0,
            arr.pos = 0.55,
            lty = 1, 
            lwd = 2)
curvedarrow(from = pos[2, ],
            to = pos[4, ], 
            curve = 0,
            arr.pos = 0.55,
            lty = 1, 
            lwd = 2)
curvedarrow(from = pos[2, ],
            to = pos[5, ], 
            curve = 0,
            arr.pos = 0.55,
            lty = 1, 
            lwd = 2)


# Text
BoxHt <- 0.1
BoxWd <- 0.07
textrect( pos[1, ], 
          lab = c("Rain falls?"), 
          radx = BoxWd, 
          rady = BoxHt, 
          shadow.size = 0,
          box.col = DayColour,
          lcol = DayColour)
textrect( pos[2, ], 
          lab = c("Binomial\nGLM"), 
          radx = BoxWd, 
          rady = BoxHt, 
          shadow.size = 0,
          box.col = RainColour,
          lcol = RainColour)
textrect( pos[4, ], 
          lab = c("Gamma GLM\nfor amount"), 
          radx = BoxWd, 
          rady = BoxHt, 
          shadow.size = 0,
          box.col = ModelColour,
          lcol = ModelColour)
textrect( pos[5, ], 
          lab = c("Zero\nrecorded"), 
          radx = BoxWd, 
          rady = BoxHt, 
          shadow.size = 0,
          box.col = ModelColour,
          lcol = ModelColour)
text(x = 0.6,
     y = 0.6,
     pos = 3,
     "YES")
text(x = 0.6,
     y = 0.4,
     pos = 1,
     "NO")

dev.off()



par( mar = c(5, 4, 4, 2) + 0.1) # Restore defaults





#########################
### TWO-STAGE MODELLING
#########################


# Define colours
StructureTHColour <- "slategray2"
StructureEMColour  <- "slategray3"
ParametersColour   <- "slategray1"
EmphasisColour <- "slategray4"

# Set up
library(diagram)
BoxHt <- 0.1
BoxWd <- 0.07


#
createTwoStage <- function(step = 1, filename = NA){
  
  if ( !is.na(filename)){
    png(filename, 
        width = 7, 
        height = 2.75,
        units = "in",
        res = 300)
  }
  
  par( mar = c(0.15, 0.15, 0.15, 0.15)) # DEFAULT: c(5, 4, 4, 2) + 0.1.
  diagram::openplotmat(xlim = c(0.1, 1),
                       ylim = c(0.18, 1))
  
  # Position of text and boxes
  pos <- array(NA, dim = c(6, 2))
  pos[1, ] <- c(0.3, 0.5) # START
  pos[2, ] <- c(0.5, 0.7) # STRUCTURE: Theoretical
  pos[3, ] <- c(0.5, 0.3) # STRUCTURE: Empirical
  pos[4, ] <- c(0.8, 0.9) # PARAMETERS: Theoretical -> Theoretical
  pos[5, ] <- c(0.8, 0.6) # PARAMETERS: Theoretical -> Empir1cal
  pos[6, ] <- c(0.8, 0.3) # PARAMETERS: Empirical -> Empirical
  
  # Arrows
  # . -> STR
  curvedarrow(from    = pos[1, ],
              to      = pos[2, ], 
              curve   = 0,
              arr.pos = 0.55,
              lty     = 1, 
              lwd     = 2)
  # . -> EMP
  curvedarrow(from    = pos[1, ],
              to      = pos[3, ], 
              curve   = 0,
              arr.pos = 0.55,
              lty     = 1, 
              lwd     = 2)
  
  if (step > 1){
    #EMP -> EMP
    curvedarrow(from    = pos[3, ],
                to      = pos[6, ], 
                curve   = 0,
                arr.pos = 0.55,
                lty     = 1, 
                lwd     = 2)
    if (step > 2){
      # THE-> EMP
      curvedarrow(from    = pos[2, ],
                  to      = pos[4, ], 
                  curve   = 0,
                  arr.pos = 0.55,
                  lty     = 1, 
                  lwd     = 2)
      # THE -> THE
      curvedarrow(from    = pos[2, ],
                  to      = pos[5, ], 
                  curve   = 0,
                  arr.pos = 0.55,
                  lty     = 1, 
                  lwd     = 2)
    }
  }
  
  # Text and boxes
  if (step > 3) {
    textrect( pos[2, ], 
             lab         = c("Structure:\nTheoretical"), 
             radx        = BoxWd, 
             rady        = BoxHt, 
             shadow.size = 0,
             lwd         = 10,
             box.col     = StructureTHColour,
             lcol        = EmphasisColour)
  } else {
    textrect( pos[2, ], 
              lab         = c("Structure:\nTheoretical"), 
              radx        = BoxWd, 
              rady        = BoxHt, 
              shadow.size = 0,
              box.col     = StructureTHColour,
              lcol        = StructureTHColour)
  }
  textrect( pos[3, ], 
              lab         = c("Structure:\nEmpirical"), 
              radx        = BoxWd, 
              rady        = BoxHt, 
              shadow.size = 0,
              box.col     = StructureTHColour,
              lcol        = StructureTHColour)
  if (step > 1){
    if (step > 2) {
      textrect( pos[4, ], 
                lab = c("Parameters:\nTheoretical"), 
                radx = BoxWd, 
                rady = BoxHt, 
                shadow.size = 0,
                box.col = StructureTHColour,
                lcol = StructureTHColour)
      textrect( pos[5, ], 
                lab = c("Parameters:\nEmpirical"), 
                radx = BoxWd, 
                rady = BoxHt, 
                shadow.size = 0,
                box.col = StructureTHColour,
                lcol = StructureTHColour)
    }
    textrect( pos[6, ], 
              lab = c("Parameters:\nEmpirical"), 
              radx = BoxWd, 
              rady = BoxHt, 
              shadow.size = 0,
              box.col = StructureTHColour,
              lcol = StructureTHColour)
  }

  if ( !is.na(filename)){
    dev.off()
  }
}

# Create the two stages
createTwoStage(step = 1, filename = "Images/TwoStageModelling1.png")
createTwoStage(step = 2, filename = "Images/TwoStageModelling2.png")
createTwoStage(step = 3, filename = "Images/TwoStageModelling3.png")
createTwoStage(step = 4, filename = "Images/TwoStageModelling4.png")

    

par( mar = c(5, 4, 4, 2) + 0.1) # Restore defaults




#########################
### TWEEDIE MODELS: MOVIE
#########################

add_xi_slider <- function(xi, xi_min = 1, xi_max = 4){
  top_edge <- 0.55
  bottom_edge <- 0.5
  left_edge <- 2.75
  right_edge <- 4.75
  
  polygon( x = c(left_edge, left_edge, right_edge, right_edge),
           y = c(bottom_edge, top_edge, top_edge, bottom_edge),
           lwd = 2,
           border = "slateblue2",
           col = "white")
  
  xi_to_coordinates <- function(xi){
    (xi - xi_min) / (xi_max - xi_min) * (right_edge - left_edge) + left_edge 
  }
  
  # Moving xi-slider
  segments(x0 = xi_to_coordinates(xi_vec[i]),
           x1 = xi_to_coordinates(xi_vec[i]),
           y0 = bottom_edge,
           y1 = top_edge,
           lwd = 8,
           col = "slateblue4"
  )
  # Indicate xi == 2
  segments(x0 = xi_to_coordinates(2),
           x1 = xi_to_coordinates(2),
           y0 = bottom_edge,
           y1 = top_edge,
           lwd = 4,
           col = "slateblue2"
  )
  
  # Annotations
  text(x = left_edge,
       y = top_edge,
       pos = 3,
       expression(xi==1))
  text(x = right_edge,
       y = top_edge,
       pos = 3,
       expression(xi==4))
  text(x = xi_to_coordinates(2),
       y = top_edge,
       pos = 3,
       expression(xi==2))
  
  text(x = xi_to_coordinates( (xi_max + xi_min) / 2),
       y = bottom_edge,
       pos = 1,
       cex = 1.15,
       bquote(xi==.(formatC(xi_vec[i], format = "f", digits = 2))) )
}




# Generate some Tweedie distributions
mu <- 1
phi <- 1
xi_vec <- c(1.01, 
            1.02,
            1.03,
            1.04,
            1.05,
            seq(1.1, 2,
                by = 0.1),
            seq(2.25, 4,
                by = 0.25)
)

x <- seq(0, 4.5,
         length = 500)
maxy <- 1.2
PlotColour <- "slateblue4"

for (i in 1:length(xi_vec)){
  png(paste0("Images/TweedieDist",i,".png"), 
      width = 6, 
      height = 4,
      units = "in",
      res = 300)
  par( mar = c(5, 5, 4, 2) + 0.1, 
       xpd = NA)
  
  y <- tweedie::dtweedie(x,
                         mu = 1,
                         phi = 1,
                         xi = xi_vec[i])
  if ( xi_vec[i] < 2) {
    plot(y[x > 0] ~ x[x > 0],
         type = "l",
         ylab = "",
         xlab = expression(Values~of~the~variable),
         main = expression( {mean==1}*"; "*{variance==1}),
         col = PlotColour,
         lwd = 4,
         ylim = c(0, maxy),
         axes = FALSE)
    
    points(x = 0,
           y = y[x == 0],
           col = PlotColour,
           cex = 2,
           pch = 19)
    text(x = 0,
         y = y[x == 0],
         pos = 2,
         "Prob. zero")
  } else {
    plot(y[x > 0] ~ x[x > 0],
         type = "l",
         ylim = c(0, maxy),
         ylab = "",
         xlab = expression(Values~of~the~variable),
         main = expression( {mean==1}*"; "*{variance==1}),
         col = PlotColour,
         lwd = 3,
         axes = FALSE)
  }
  
  add_xi_slider(xi = xi_vec[i])
  axis(side = 1)
  
  # AXES
  lines(x = c(0, max(x)),
        y = c(0, 0),
        lwd = 2,
        col = "grey")
  lines(x = c(0, 0),
        y = c(0, maxy),
        lwd = 2,
        col = "grey")
  #  abline(v = 0, 
#         lwd = 2,
#         col = "grey")  
#  abline(h = 0, 
#         lwd = 2,
#         col = "grey")  
  dev.off()
}


# Package as a movie
library(gifski)
cat(getwd())
png_files <- paste0("./Images/",
                    c("TweedieDist1.png",
                      "TweedieDist2.png",
                      "TweedieDist3.png",
                      "TweedieDist4.png",
                      "TweedieDist5.png",
                      "TweedieDist6.png",
                      "TweedieDist7.png",
                      "TweedieDist8.png",
                      "TweedieDist9.png",
                      "TweedieDist10.png",
                      "TweedieDist11.png",
                      "TweedieDist12.png",
                      "TweedieDist13.png",
                      "TweedieDist14.png",
                      "TweedieDist15.png",
                      "TweedieDist16.png",
                      "TweedieDist17.png",
                      "TweedieDist18.png",
                      "TweedieDist19.png",
                      "TweedieDist20.png",
                      "TweedieDist21.png",
                      "TweedieDist22.png",
                      "TweedieDist23.png") )
gifski(png_files, 
       "Images/Tweedie_animation.gif", 
       delay = 0.75)

# Delete those pdf files now
#file.remove(list.files(pattern = "\\.png$"))

# Restore figure defaults
par( mar = c(5, 4, 4, 2) + 0.1) # Restore defaults

graphics.off()


