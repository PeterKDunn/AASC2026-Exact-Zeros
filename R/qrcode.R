


png("Images/QR-Tweedie-CRAN.png",
    width = 5, 
    height = 5,
    units = "in",
    res = 300)

plot(qrcode::qr_code("https://CRAN.R-project.org/package=tweedie"))

dev.off()

png("Images/QR-Tweedie-Talk.png",
    width = 5, 
    height = 5,
    units = "in",
    res = 300)

plot(qrcode::qr_code("https://github.com/PeterKDunn/AASC2026-Exact-Zeros/blob/main/ContinuousZeros.pdf"))

dev.off()




png("Images/QR-Statmod-CRAN.png",
    width = 5, 
    height = 5,
    units = "in",
    res = 300)

plot(qrcode::qr_code("https://cran.r-project.org/package=statmod"))

dev.off()



