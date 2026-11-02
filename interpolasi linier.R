interpolasi_linier <- function(x0,y0,x1,y1,x){
  y<-y0+ 
    (y1 - y0)/(x1-x0)*(x-x0)
  
  return(y)
}
interpolasi_linier(
  x0 = 1,
  y0 = 2,
  x1 = 2,
  y1 = 5,
  x = 1.5
)

x <- c(0,1,2,3)
y <- c(1,2,5,10)

approx(
  x,
  y,
  xout = 1.5
)
