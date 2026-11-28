# ============================================================
# APLICACIÓN — VaR al 99 % a un día, como lo haría un banco
# Ilustrativa: usa el modelo de menor QLIKE promedio por sector
# (las diferencias entre modelos NO fueron significativas).
# ============================================================
source("R/funciones.R"); library(dplyr)
POSICION <- 1e6                      # posición de USD 1 millón por acción
z99      <- qnorm(0.99)              # 2.326

desc  <- read.csv("resultados/tablas/descriptivos.csv")
mejor <- desc |> group_by(sector) |> slice_min(media, n = 1) |>
  ungroup() |> dplyr::select(sector, modelo)
acciones <- merge(data.frame(sector = c("Energía", "TI", "Servicios Públicos"),
                             ticker = c("XOM", "AAPL", "NEE")), mejor)

# Pronóstico de la varianza para el PRÓXIMO día hábil
pronostico_siguiente <- function(r, modelo, ventana = 1000) {
  r <- tail(r, ventana)
  if (modelo == "EWMA") return(tail(ewma_pronostico(c(r, 0)), 1))
  espec <- ugarchspec(
    variance.model = list(model = ifelse(modelo == "GARCH", "sGARCH", "gjrGARCH"),
                          garchOrder = c(1, 1)),
    mean.model = list(armaOrder = c(0, 0), include.mean = TRUE),
    distribution.model = "norm")
  ajuste <- ugarchfit(espec, 100 * r, solver = "hybrid")
  as.numeric(sigma(ugarchforecast(ajuste, n.ahead = 1)))^2 / 1e4
}

tabla_var <- bind_rows(lapply(seq_len(nrow(acciones)), function(i) {
  d <- descargar_accion(acciones$ticker[i], "2021-01-01", Sys.Date(),
                        carpeta = "datos/aplicacion")
  h <- pronostico_siguiente(diff(log(d$C)), acciones$modelo[i])
  data.frame(acciones[i, ],
             ultimo_cierre = format(max(d$fecha)),
             vol_diaria    = round(100 * sqrt(h), 2),            # en %
             vol_anual     = round(100 * sqrt(h * 252), 1),      # en %
             VaR99_USD     = round(POSICION * (1 - exp(-z99 * sqrt(h)))))
}))
print(tabla_var)
write.csv(tabla_var, "resultados/tablas/aplicacion_var.csv", row.names = FALSE)

