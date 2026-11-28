

options(digits = 7)

# В неинтерактивном режиме (Rscript) графики сохраняются в PDF.
# В RStudio строку ниже можно закомментировать, чтобы графики отображались в Plots.
if (!interactive()) {
  if (capabilities("cairo")) cairo_pdf("Задание 2.pdf", width = 8, height = 6)
  else pdf("Задание 2.pdf", width = 8, height = 6)
}

cat("=== Задание 2. Многомерная безусловная оптимизация ===\n")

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

if (!interactive()) invisible(dev.off())
cat("\nГотово. Графики сохранены в Задание 2.pdf\n")
