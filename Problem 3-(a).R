set.seed(1)
n = 150
X = matrix(runif(n, -1, 1), ncol=1)
ftrue = function(x) sin(2*pi*x) + 0.5*cos(8*pi*x)
y = ftrue(X[,1]) + rnorm(n, sd = 0.1)

# 시각화
plot(X, y,
     col = "gray40", pch = 16,
     main = "Simulated Data and True Function",
     xlab = "X", ylab = "Y")

# True function 그리기
xgrid = seq(-1, 1, length.out = 300)
lines(xgrid, ftrue(xgrid), col = "blue", lwd = 2)
legend("topleft",
       legend = c("Observed y", "True function"),
       col = c("gray40", "blue"),
       pch = c(16, NA), lty = c(NA, 1), lwd = c(NA, 2))