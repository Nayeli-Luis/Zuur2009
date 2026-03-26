# Pelagic bioluminescence
isit <- read.table("data/ISIT.txt", header = TRUE)

#-------Chapter 2. Data exploration-----
library(lattice)
View(isit) # long format

isit$fstation <- factor(isit$Station)

# plot 
xyplot(Sources ~ SampleDepth | fstation, data = isit, 
  xlab = "Sample Depth", ylab = "Sources",
  strip = function(bg = "white", ...)
  strip.default(bg = "white", ...),
  panel = function(x,y){
    panel.grid(h = -1, v =2)
    I1 <- order(x)
    llines(x[I1], y[I1], col = 1)
  }
  )
#-------Chapter 3. Additive modeling GAM--------------

op <- par(mfrow = c(2,2), mar = c(5, 4, 1, 2))

Sources16 <- isit$Sources[isit$Station == 16]
Depth16 <- isit$SampleDepth[isit$Station == 16]

plot(Depth16, Sources16, type = "p")

install.packages("gam")
library(gam)
M1 <- gam(Sources16 ~ lo(Depth16), span = 0.5)
plot(M1, se = TRUE)

M2 <- predict(M1, se = TRUE)

M2$fit
M2$se

plot(Depth16, Sources16, type = "p")
T1 <- order(Depth16)
lines(Depth16[T1], M2$fit[T1], lty =1 )
lines(Depth16[T1], M2$fit[T1] +2 * M2$se[T1], lty =2 )
lines(Depth16[T1], M2$fit[T1] -2 * M2$Se[T1], lty =2 )
par(op)

