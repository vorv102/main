
options(digits = 7)

# В неинтерактивном режиме (Rscript) график сохраняется в PDF.
if (!interactive()) {
  if (capabilities("cairo")) cairo_pdf("Задание 1.pdf", width = 8, height = 6)
  else pdf("Задание 1.pdf", width = 8, height = 6)
}

cat("=== Задание 1. Одномерная оптимизация ===\n")

f   <- function(x) x^3 - 6*x^2 + 4*x + 12   # исходная функция
df  <- function(x) 3*x^2 - 12*x + 4         # первая производная
ddf <- function(x) 6*x - 12                 # вторая производная
a <- -1; b <- 5

# 1) График функции на заданном интервале
curve(f, from = a, to = b, col = "steelblue", lwd = 2,
      main = "Задание 1: f(x) = x^3 - 6x^2 + 4x + 12, x ∈ [-1; 5]",
      xlab = "x", ylab = "f(x)")
abline(h = 0, v = 0, col = "grey75", lty = 3)

# 2) Поиск критических точек: корни f'(x) на [a; b]
grid <- seq(a, b, length.out = 1001)
sign_change <- which(df(grid[-1]) * df(grid[-length(grid)]) < 0)
crit <- sort(unique(sapply(sign_change, function(i)
  uniroot(df, interval = c(grid[i], grid[i + 1]))$root)))

cat("Критические точки (корни f'):", sprintf("%.6f", crit), "\n")
cat("Аналитически x = 2 ± 2√6/3 :",
    sprintf("%.6f", c(2 - 2*sqrt(6)/3, 2 + 2*sqrt(6)/3)), "\n")

# 3) ГЛОБАЛЬНЫЕ экстремумы на [a; b].
#    Внимание: optimize() надёжен только для унимодальных функций.
#    Наша f(x) на [-1;5] НЕ унимодальна (два локальных экстремума внутри
#    плюс разные значения на концах), поэтому глобальные экстремумы ищем
#    сравнением значений во ВСЕХ кандидатах: концы отрезка + критические точки.
candidates <- c(a, crit, b)
fvals      <- f(candidates)

idx_min <- which.min(fvals)
idx_max <- which.max(fvals)

glob_min <- list(minimum = candidates[idx_min], objective = fvals[idx_min])
glob_max <- list(maximum = candidates[idx_max], objective = fvals[idx_max])

cat(sprintf("Глобальный минимум: x = %.6f, f(x) = %.6f\n",
            glob_min$minimum, glob_min$objective))
cat(sprintf("Глобальный максимум: x = %.6f, f(x) = %.6f\n",
            glob_max$maximum, glob_max$objective))

# Дополнительно: значения optimize() — для сравнения (могут дать локальный экстремум)
o_min <- optimize(f, interval = c(a, b), tol = 1e-12)
o_max <- optimize(f, interval = c(a, b), maximum = TRUE, tol = 1e-12)
cat(sprintf("optimize() min: x = %.6f, f = %.6f\n",
            o_min$minimum, o_min$objective))
cat(sprintf("optimize() max: x = %.6f, f = %.6f  (локальный, не глобальный!)\n",
            o_max$maximum, o_max$objective))

# 4) Локальные экстремумы во внутренних критических точках
bounds <- c(a, crit, b)
cat("Подынтервалы:",
    paste(sprintf("[%.4f; %.4f]", head(bounds, -1), tail(bounds, -1)),
          collapse = "  "), "\n")

local_ext <- data.frame(x = numeric(), y = numeric(), type = character())
for (xc in crit) {
  is_min <- ddf(xc) > 0          # f''(xc) > 0 -> минимум, иначе максимум
  w <- 0.25
  o <- optimize(f, interval = c(xc - w, xc + w), maximum = !is_min, tol = 1e-12)
  xstar <- if (is_min) o$minimum else o$maximum
  local_ext <- rbind(local_ext, data.frame(
    x = xstar, y = o$objective,
    type = if (is_min) "минимум" else "максимум"))
}
print(local_ext, row.names = FALSE)

# 5) Наносим найденные точки на график
points(glob_min$minimum, glob_min$objective, pch = 17, col = "blue",  cex = 1.6)
points(glob_max$maximum, glob_max$objective, pch = 17, col = "red",   cex = 1.6)

# локальные экстремумы — маленькими кружками
points(local_ext$x, local_ext$y, pch = 19, col = "darkgreen", cex = 1.1)

text(glob_min$minimum, glob_min$objective, "глоб. минимум", pos = 4, col = "blue")
text(glob_max$maximum, glob_max$objective, "глоб. максимум", pos = 2, col = "red")

legend("bottomright",
       legend = c("f(x)", "глоб. минимум", "глоб. максимум", "локальные экстремумы"),
       col    = c("steelblue", "blue", "red", "darkgreen"),
       pch    = c(NA, 17, 17, 19),
       lty    = c(1, NA, NA, NA), lwd = 2)

if (!interactive()) invisible(dev.off())
cat("\nГотово. График сохранён в Задание 1.pdf\n")