# 1. Definisi fungsi interpolasi linear (wajib ada agar tidak eror)
interpolasi_linear <- function(x0, y0, x1, y1, x) {
  y0 + ((y1 - y0) / (x1 - x0)) * (x - x0)
}

# 2. Definisi fungsi sebenarnya dan data
f <- function(x) x^2

x_data <- c(1, 2)
y_data <- f(x_data)

x_grid <- seq(1, 2, length.out = 200)

y_true <- f(x_grid)

y_interp <- sapply(
  x_grid,
  function(x)
    interpolasi_linear(
      1, 1,
      2, 4,
      x
    )
)

# 3. Plot grafik perbandingan
plot(
  x_grid,
  y_true,
  type = "l",
  lwd = 2,
  xlab = "x",
  ylab = "y",
  main = "Fungsi Sebenarnya dan Interpolasi Linear"
)

lines(
  x_grid,
  y_interp,
  lwd = 2,
  lty = 2
)

points(
  x_data,
  y_data,
  pch = 19
)

legend(
  "topleft",
  legend = c(
    "f(x) = x^2",
    "Interpolasi linear",
    "Data"
  ),
  lty = c(1, 2, NA),
  pch = c(NA, NA, 19)
)
