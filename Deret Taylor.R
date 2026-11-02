xp_series <- function(x, n) {
  
  result <- 0
  for (k in 0:n) {
    result <- result + x^k / factorial(k)
  }
  return(result)
}
exp_series(0.5,5)
data.frame(
  n = n,
  approximation = approximation
)
x <- 0.5
n <- 0:10
approximation <- sapply(
  n,
  function(k) exsp_series(x, k)
)
x <- 0.5
n <- 0:10
approximation <- sapply(
  n,
  function(k) exp_series(x, k)
)
data.frame(
  n = n,
  approximation = approximation
)

