
options(digits = 7)

# В неинтерактивном режиме (Rscript) график сохраняется в PDF.
# В RStudio строку ниже можно закомментировать, чтобы график отображался в Plots.
if (!interactive()) {
  if (capabilities("cairo")) cairo_pdf("Задание 3.pdf", width = 8, height = 6)
  else pdf("Задание 3.pdf", width = 8, height = 6)
}

cat("=== Задание 3. Оптимизация с ограничениями (L-BFGS-B) ===\n")

V <- 32                 # м^3
p_bottom <- 200         # руб./м^2
p_wall   <- 100         # руб./м^2
lower <- 0.5; upper <- 10

# Целевая функция общих затрат: дно + четыре боковые стенки
C <- function(x, h) p_bottom*x^2 + 4*p_wall*x*h

# Ограничение объёма x^2 * h = V  =>  h = V / x^2
h_of_x <- function(x) V / x^2
Cx <- function(x) C(x, h_of_x(x))   # задача сведена к одной переменной

curve(Cx, from = lower, to = upper, col = "darkgreen", lwd = 2,
      main = "Задание 3: затраты C(x) при x^2·h = 32",
      xlab = "x (сторона основания, м)", ylab = "C, руб.")
abline(v = c(lower, upper), col = "grey60", lty = 3)

# Для сравнения — одномерный optimize()
ref <- optimize(Cx, interval = c(lower, upper), tol = 1e-12)

# Основной метод по заданию — L-BFGS-B с границами x ∈ [0.5; 10]
fit  <- optim(par = 3, fn = Cx, method = "L-BFGS-B",
              lower = lower, upper = upper,
              control = list(factr = 1e-12, pgtol = 1e-12, maxit = 1000))
xopt <- fit$par
hopt <- h_of_x(xopt)

cat(sprintf("L-BFGS-B:  x = %.6f м, h = %.6f м, C = %.2f руб.\n",
            xopt, hopt, fit$value))
cat(sprintf("optimize:  x = %.6f м, C = %.2f руб.\n", ref$minimum, ref$objective))
cat(sprintf("Аналитика: x = h = 32^(1/3) = %.6f м, C = %.2f руб.\n",
            32^(1/3), C(32^(1/3), 32^(1/3))))
cat(sprintf("Проверка объёма: x^2·h = %.6f м^3\n", xopt^2*hopt))
cat("Сходимость (0 = успех):", fit$convergence, "\n")

points(xopt, fit$value, pch = 18, col = "red", cex = 1.8)
text(xopt, fit$value, "минимум", pos = 4, col = "red")

if (!interactive()) invisible(dev.off())
cat("\nГотово. График сохранён в Задание 3.pdf\n")
