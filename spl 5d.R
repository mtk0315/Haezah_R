f <- function(x) {
  c(
    x[1]^2 + x[2]^2 -4,
    x[1]^2 - x[2]
  )
}

J <- function(x) {
  matrix(
    c(
      2*x[1], 2*x[2],
      2*x[1], -1
    ),
    nrow = 2,
    byrow = TRUE
  )
}
x <- c(3,3)

f(x)
J(x)

delta <- solve(
  J(x),
  -f(x)
)

delta

x_new <- x + delta

x_new

delta <- solve(J(x), -f(x))
x_new <- x + delta

newton_spnl <- function (f, J, x0,
                         tol = 1e-8,
                         max_iter = 100) {
  x <- x0
  
  for (k in 1:max_iter) {
  
  fx <- f(x)
  Jx <- J(x)
  
  delta <- solve(Jx, -fx)
  
  x_new <- x + delta
  }
  
  if (sqrt(sum(f(x_new)^2)) < tol) {
    
    return(list(
      solution = x_new,
      iterations = k,
      converged = TRUE
    ))
  }
  
  x <- x_new
  
  list(
  solution = x,
  iterations = max_iter,
  converged = FALSE
)
}

hasil <- newton_spnl(
  f = f,
  J = J,
  x0 = c(3, 3)
)

hasil$solution

hasil$iterations

hasil$converged

