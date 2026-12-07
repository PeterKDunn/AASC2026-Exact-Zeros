data(FineRoot)

# head(FineRoot, 3)
# tail(FineRoot, 3)


f1 <- cpglmm(RLD ~ Stock + Spacing +  (1|Plant), 
             data = FineRoot)

#coef(f1); fixef(f1); ranef(f1)  #coefficients
#VarCorr(f1)  #variance components


# Add Zone random effect
f2 <- update(f1, . ~ . + (1|Zone))
# test the additional random effect
# anova(f1,f2)



vc_table <- function(fit, digits = 4) {
  vc  <- VarCorr(fit)
  grp <- names(vc)
  v   <- sapply(vc, function(m) m[1, 1])
  sc  <- attr(vc, "sc")
  data.frame(Groups     = c(grp, "Residual"),
             Variance   = round(c(v, sc^2), digits),
             `Std.Dev.` = round(c(sqrt(v), sc), digits),
             check.names = FALSE, row.names = NULL)
}

# Fixed effects
est <- fixef(f2)
se  <- sqrt(diag(vcov(f2)))
fixed_tab <- cbind(Estimate = est, 
                   `Std. Error` = se, 
                   `t value` = est / se)
round(fixed_tab, 4)



# Random effects:
vc_table(f2)


# Predictions
newdata <- expand.grid(
  Stock = levels(FineRoot$Stock),
  Spacing = levels(FineRoot$Spacing)
)
newdata <- expand.grid(
  Stock = levels(FineRoot$Stock),
  Spacing = levels(FineRoot$Spacing),
  Plant = levels(FineRoot$Plant)[1],
  Zone = levels(FineRoot$Zone)[1]
)


y <- FineRoot$RLD
mu <- fitted(f2)
phi <- f2@phi
xi <- f2@p

# This is what qres.tweedie does internally, done manually
u <- ptweedie(y, mu = mu, phi = phi, power = xi)
u <- ifelse(y == 0, runif(sum(y == 0), min = 0, max = u[y == 0]), u)
#qnorm(u)



png("Images/RootStockqres.png",
    width = 5, 
    height = 3.5,
    units = "in",
    res = 300)

  qr <- qnorm(u)
  qqnorm(qr,
         las = 1,
         col = plot_colour,
         main = "QQ plot: quantile residuals")
  qqline(qr)

dev.off()





