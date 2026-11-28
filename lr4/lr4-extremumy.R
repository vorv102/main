###############################################################################
# Лабораторная работа № 4
# «Поиск экстремумов функции и решение задач оптимизации в среде R»
#
# Задание 1: f(x) = x^3 - 6x^2 + 4x + 12, x ∈ [-1; 5]
# Задание 2: g(x, y) = (x-2)^2 + (y+3)^2 + x*y, начальная точка (0; 0)
# Задание 3: V = 32 м^3, квадратное основание x×x, высота h,
#            дно 200 руб./м^2, стенки 100 руб./м^2, x ∈ [0.5; 10]
###############################################################################

options(digits = 7)

# В неинтерактивном режиме (Rscript) графики сохраняются в PDF.
# В RStudio строку ниже можно закомментировать, чтобы видеть графики в окне Plots.
if (!interactive()) {
  # cairo_pdf корректно отображает кириллицу в именах графиков
  if (capabilities("cairo")) cairo_pdf("lr4-plots.pdf", width = 8, height = 6)
  else pdf("lr4-plots.pdf", width = 8, height = 6)
}

## =============================================================================
## ЗАДАНИЕ 1. Одномерная оптимизация
## =============================================================================
cat("\n=== Задание 1. Одномерная оптимизация ===\n")

f   <- function(x) x^3 - 6*x^2 + 4*x + 12   # исходная функция
df  <- function(x) 3*x^2 - 12*x + 4         # первая производная
ddf <- function(x) 6*x - 12                 # вторая производная
a <- -1; b <- 5

# 1) Строим график функции на заданном интервале
curve(f, from = a, to = b, col = "steelblue", lwd = 2,
      main = "Задание 1: f(x) = x^3 - 6x^2 + 4x + 12, x ∈ [-1; 5]",
      xlab = "x", ylab = "f(x)")
abline(h = 0, v = 0, col = "grey75", lty = 3)

# 2) Глобальные минимум и максимум на всём интервале — optimize()
glob_min <- optimize(f, interval = c(a, b), tol = 1e-12)                # минимум (по умолчанию)
glob_max <- optimize(f, interval = c(a, b), maximum = TRUE, tol = 1e-12)
cat(sprintf("Глобальный минимум: x = %.6f, f(x) = %.6f\n",
            glob_min$minimum, glob_min$objective))
cat(sprintf("Глобальный максимум: x = %.6f, f(x) = %.6f\n",
            glob_max$maximum, glob_max$objective))

# 3) Выделяем подынтервалы по смене знака производной и ищем все локальные
#    экстремумы внутри них всё той же функцией optimize().
grid <- seq(a, b, length.out = 1001)
sign_change <- which(df(grid[-1]) * df(grid[-length(grid)]) < 0)
crit <- sort(unique(sapply(sign_change, function(i)
  uniroot(df, interval = c(grid[i], grid[i + 1]))$root)))

cat("Критические точки (корни f'):", sprintf("%.6f", crit), "\n")
cat("Аналитически x = 2 ± 2√6/3 :",
    sprintf("%.6f", c(2 - 2*sqrt(6)/3, 2 + 2*sqrt(6)/3)), "\n")

bounds <- c(a, crit, b)
cat("Подынтервалы:",
    paste(sprintf("[%.4f; %.4f]", head(bounds, -1), tail(bounds, -1)),
          collapse = "  "), "\n")

local_ext <- data.frame(x = numeric(), y = numeric(), type = character())
for (xc in crit) {
  is_min <- ddf(xc) > 0          # f''(xc) > 0 -> минимум, иначе максимум
  w <- 0.25                      # окно вокруг критической точки
  o <- optimize(f, interval = c(xc - w, xc + w), maximum = !is_min,
                tol = 1e-12)
  xstar <- if (is_min) o$minimum else o$maximum
  local_ext <- rbind(local_ext, data.frame(
    x = xstar, y = o$objective,
    type = if (is_min) "минимум" else "максимум"))
}
print(local_ext, row.names = FALSE)

# 4) Наносим найденные точки на график
points(glob_min$minimum, glob_min$objective, pch = 17, col = "blue", cex = 1.6)
points(glob_max$maximum, glob_max$objective, pch = 17, col = "red",  cex = 1.6)
text(glob_min$minimum, glob_min$objective, "глоб. минимум", pos = 4, col = "blue")
text(glob_max$maximum, glob_max$objective, "глоб. максимум", pos = 2, col = "red")
legend("bottomright",
       legend = c("f(x)", "глоб. минимум", "глоб. максимум"),
       col = c("steelblue", "blue", "red"), pch = c(NA, 17, 17),
       lty = c(1, NA, NA), lwd = 2)

## =============================================================================
## ЗАДАНИЕ 2. Многомерная безусловная оптимизация
## =============================================================================
cat("\n=== Задание 2. Многомерная безусловная оптимизация ===\n")

g <- function(v) (v[1] - 2)^2 + (v[2] + 3)^2 + v[1]*v[2]
start <- c(0, 0)

methods <- c("Nelder-Mead", "BFGS")
res <- setNames(lapply(methods, function(m)
  optim(start, g, method = m,
        control = list(reltol = 1e-12, maxit = 1000))), methods)

# Сравнение количества итераций и точности двух методов
cmp <- do.call(rbind, lapply(names(res), function(m) {
  r <- res[[m]]
  data.frame(
    метод = m, x = r$par[1], y = r$par[2], значение = r$value,
    вызовы_функции = r$counts[["function"]],
    вызовы_градиента = r$counts[["gradient"]],
    сходимость = r$convergence)
}))
rownames(cmp) <- NULL
print(cmp, row.names = FALSE)

cat(sprintf("Аналитический минимум: x = %.6f, y = %.6f, g = %.6f\n",
            14/3, -16/3, g(c(14/3, -16/3))))

xmin <- res[["BFGS"]]$par[1]
ymin <- res[["BFGS"]]$par[2]
zmin <- res[["BFGS"]]$value

xs <- seq(-2, 9, length.out = 120)
ys <- seq(-10, 3, length.out = 120)
Z  <- outer(xs, ys, Vectorize(function(x, y) g(c(x, y))))

# Контурный график с отмеченной точкой минимума
filled.contour(xs, ys, Z, color.palette = terrain.colors,
               main = "Задание 2: контуры g(x,y)",
               xlab = "x", ylab = "y",
               plot.axes = {
                 axis(1); axis(2)
                 points(xmin, ymin, pch = 18, col = "white", cex = 1.8)
                 text(xmin, ymin, "минимум", pos = 4, col = "white")
               })

# Трёхмерный график и проекция точки минимума на поверхность
pm <- persp(xs, ys, Z, theta = 35, phi = 25, expand = 0.75,
            col = "lightblue", shade = 0.6, ticktype = "detailed",
            xlab = "x", ylab = "y", zlab = "g(x,y)",
            main = "Задание 2: поверхность g(x,y)")
p <- trans3d(xmin, ymin, zmin, pmat = pm)
points(p$x, p$y, pch = 18, col = "red", cex = 2)

## =============================================================================
## ЗАДАНИЕ 3. Практическая задача с ограничениями (L-BFGS-B)
## =============================================================================
cat("\n=== Задание 3. Оптимизация с ограничениями (L-BFGS-B) ===\n")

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
cat("\nГотово. Графики сохранены в lr4-plots.pdf\n")
