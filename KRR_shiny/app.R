#
# This is a Shiny web application. You can run the application by clicking
# the 'Run App' button above.
#
# Find out more about building applications with Shiny here:
#
#    https://shiny.posit.co/
#

library(shiny)

# KRR function

gaussian_kernel <- function(x, rho = 1) {
  n <- length(x)
  K <- matrix(0, n, n)
  
  for (i in 1:n) {
    for (j in 1:n) {
      diff_sq <- crossprod(x[i] - x[j])
      K[i, j] <- exp(-rho * diff_sq)
    }
  }
  return(K)
}

krr_fit = function(X, y, rho = 1, lambda = 0.0001){
  n = nrow(X)
  K = matrix(0, ncol = n, nrow = n)
  for(i in 1:n)
    for(j in 1:n)
      K[i, j] = exp(- rho * sum((X[i, ]- X[j, ])^2))
  
  coef_hat = solve(K + diag(lambda, n), y)
  
  rslt = list("coefficients" = coef_hat,
              "fitted_values" = K %*% coef_hat,
              "rho" = rho,
              "X" = X,
              "y" = y)
  class(rslt) = "krr"
  
  return(rslt)
}

krr_predict = function(model, X_new, ...){
  X = model$X
  n = nrow(X)
  
  n_new = nrow(X_new)
  K_new = matrix(0, ncol = n, nrow = n_new)
  for(i in 1:n_new)
    for(j in 1:n)
      K_new[i, j] = exp(- model$rho * sum((X_new[i, ]- X[j, ])^2))
  
  pred_values = K_new %*% model$coefficients
  return(pred_values)
}

set.seed(1)
n = 150
X = matrix(runif(n,-1, 1), ncol = 1)
ftrue = function(x) sin(2*pi*x) + 0.5*cos(8*pi*x)
y = ftrue(X[,1]) + rnorm(n, sd = 0.1)


# Define UI for application that draws a histogram
ui <- fluidPage(
  titlePanel("KRR Parameter Exploration"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("rho", "Rho", 
                  min = 0.1, max = 10, value = 2, step = 0.1),
      sliderInput("lambda", "Lambda (penalty)", 
                  min = 0.0001, max = 1, value = 0.01, step = 0.0001)
    ),
    
    mainPanel(
      plotOutput("krrPlot")
    )
  )
)

# Define server logic required to draw a histogram
server <- function(input, output){
  output$krrPlot <- renderPlot({
    rho <- input$rho
    lambda <- input$lambda
    
    fit <- krr_fit(X, y, rho, lambda)
    
    xgrid <- seq(-1, 1, length.out = 300)
    ytrue <- ftrue(xgrid)
    yhat <- krr_predict(fit, X_new = matrix(xgrid, ncol = 1))
    
    plot(X, y, col = "gray60", pch = 16,
         main = paste("KRR Fit (rho =", rho, ", lambda =", lambda, ")"),
         xlab = "X", ylab = "Y")
    lines(xgrid, ytrue, col = "blue", lwd = 2)
    lines(xgrid, yhat, col = "red", lwd = 2)
    legend("topleft", legend = c("Observed", "True f(x)", "KRR fit"),
           col = c("gray60", "blue", "red"), pch = c(16, NA, NA),
           lty = c(NA, 1, 1), lwd = c(NA, 2, 2))
  })
}

# Run the application 
shinyApp(ui = ui, server = server)
