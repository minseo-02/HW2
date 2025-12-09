library(Rcpp)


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

cppFunction('
NumericMatrix gaussian_kernel_Rcpp(NumericVector x, double rho) {
  int n = x.size();
  NumericMatrix K(n, n);

  for(int i = 0; i < n; i++){
    for(int j = 0; j < n; j++){
      double diff = x[i] - x[j];
      double diff_sq = diff * diff;
      K(i, j) = exp(-rho * diff_sq);
    }
  }
  return K;
}
')

library(microbenchmark)

set.seed(1)
n <- 1000
x <- runif(n)
rho <- 1

bench <- microbenchmark(
  R = gaussian_kernel(x, rho = rho),
  Rcpp = gaussian_kernel_Rcpp(x, rho = rho),
  times = 50
)

bench





