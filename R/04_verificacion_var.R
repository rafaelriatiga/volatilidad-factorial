# Verificación del VaR del lunes 30-nov-2026 con la pérdida real
library(quantmod)

var_lunes <- c(XOM = 38359, AAPL = 32936, NEE = 30916)  # VaR 99 % (USD), Tabla 7
V <- 1e6                                                  # posición (USD)
lunes <- as.Date("2026-11-30")

res <- lapply(names(var_lunes), function(s) {
  p  <- getSymbols(s, src = "yahoo", from = "2026-11-20", to = "2026-12-04",
                   auto.assign = FALSE)
  cl <- Ad(p)                                             # cierre ajustado
  cl <- cl[index(cl) <= lunes]                            # hasta el lunes
  n  <- nrow(cl)
  if (index(cl)[n] != lunes) stop(s, ": no hay precio del lunes 30-nov")
  r  <- as.numeric(log(cl[n])) - as.numeric(log(cl[n - 1]))
  perdida <- V * (1 - exp(r))                             # > 0 = pérdida; < 0 = ganancia
  data.frame(accion      = s,
             desde       = index(cl)[n - 1],
             hasta       = index(cl)[n],
             rend_pct    = round(100 * r, 2),
             perdida_usd = round(perdida),
             var_usd     = var_lunes[[s]],
             supera_var  = perdida > var_lunes[[s]])
})

verificacion <- do.call(rbind, res)
print(verificacion)
write.csv(verificacion, "resultados/tablas/verificacion_var.csv", row.names = FALSE)