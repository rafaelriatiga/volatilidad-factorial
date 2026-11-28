library(rugarch)
library(quantmod)

# ------------------------------------------------------------
# Aproximador de la varianza diaria: Garman-Klass + salto nocturno
# Entrada: vectores de precios de apertura (O), máximo (H),
#          mínimo (L) y cierre (C), ordenados por fecha.
# Salida:  vector con la varianza aproximada de cada día.
# ------------------------------------------------------------
aproximador_gk <- function(O, H, L, C) {
  C_ayer <- c(NA, head(C, -1))          # cierre del día anterior
  nocturno <- log(O / C_ayer)^2         # salto entre el cierre de ayer y la apertura de hoy
  gk <- 0.5 * log(H / L)^2 - (2 * log(2) - 1) * log(C / O)^2
  nocturno + gk
}

# ------------------------------------------------------------
# Pérdida QLIKE normalizada (Patton, 2011)
# Entrada: aprox = varianza aproximada (aproximador_gk)
#          pron  = varianza pronosticada por el modelo
# Salida:  pérdida de cada día (>= 0; vale 0 si pron == aprox)
# ------------------------------------------------------------
qlike <- function(aprox, pron) {
  x <- aprox / pron
  x - log(x) - 1
}

# ------------------------------------------------------------
# Pronóstico EWMA (RiskMetrics) de la varianza a un día
# Entrada: r      = retornos logarítmicos diarios (sin NA)
#          lambda = factor de decaimiento (0.94)
#          n_ini  = días usados para el valor inicial
# Salida:  h[t] = varianza pronosticada para el día t,
#          usando SOLO información hasta el día t-1
# ------------------------------------------------------------
ewma_pronostico <- function(r, lambda = 0.94, n_ini = 20) {
  n <- length(r)
  h <- rep(NA_real_, n)
  h[n_ini + 1] <- mean(r[1:n_ini]^2)                 # valor inicial
  for (t in (n_ini + 2):n) {
    h[t] <- lambda * h[t - 1] + (1 - lambda) * r[t - 1]^2
  }
  h
}

# ------------------------------------------------------------
# Pronóstico GARCH(1,1) o GJR-GARCH(1,1) con origen móvil
# Entrada: r       = retornos logarítmicos diarios (sin NA)
#          modelo  = "sGARCH" (GARCH) o "gjrGARCH" (GJR)
#          ventana = días de entrenamiento (1000)
#          n_eval  = días del periodo de evaluación (los últimos de r)
# Salida:  h[t] = varianza pronosticada para el día t, con
#          parámetros estimados solo con los días t-1000 ... t-1
# ------------------------------------------------------------
garch_pronostico <- function(r, modelo = "sGARCH", ventana = 1000, n_eval = 250) {
  n <- length(r)
  inicio <- n - n_eval + 1
  stopifnot(inicio > ventana)                      # debe haber 1000 días antes

  espec <- ugarchspec(
    variance.model = list(model = modelo, garchOrder = c(1, 1)),
    mean.model     = list(armaOrder = c(0, 0), include.mean = TRUE),
    distribution.model = "norm")

  h <- rep(NA_real_, n)
  no_conv <- 0
  coef_prev <- NULL

  for (t in inicio:n) {
    datos <- 100 * r[(t - ventana):(t - 1)]        # ventana móvil, en %
    ajuste <- tryCatch(ugarchfit(espec, datos, solver = "hybrid"),
                       error = function(e) NULL)

    if (!is.null(ajuste) && ajuste@fit$convergence == 0) {
      coef_prev <- coef(ajuste)                    # estimación exitosa
    } else {
      no_conv <- no_conv + 1                       # regla de respaldo
      if (is.null(coef_prev)) next                 # sin parámetros previos: NA
    }

    espec_fija <- espec
    setfixed(espec_fija) <- as.list(coef_prev)
    pron <- ugarchforecast(espec_fija, data = datos, n.ahead = 1)
    h[t] <- as.numeric(sigma(pron))^2 / 1e4        # de % a escala original
  }
  attr(h, "no_convergencias") <- no_conv
  h
}

# ------------------------------------------------------------
# Descarga precios diarios de Yahoo Finance, los ajusta por
# splits y dividendos, y guarda una copia cruda en CSV.
# ------------------------------------------------------------
descargar_accion <- function(ticker, desde, hasta, carpeta = "datos/crudos") {
  x <- getSymbols(ticker, src = "yahoo", from = desde, to = as.Date(hasta) + 1,
                  auto.assign = FALSE)
  x <- adjustOHLC(x, use.Adjusted = TRUE)
  df <- data.frame(fecha = index(x), coredata(x)[, 1:4])
  names(df) <- c("fecha", "O", "H", "L", "C")
  dir.create(carpeta, recursive = TRUE, showWarnings = FALSE)
  write.csv(df, file.path(carpeta, paste0(ticker, ".csv")), row.names = FALSE)
  df
}

# ------------------------------------------------------------
# Variable de respuesta de UNA acción con UN modelo:
# QLIKE promedio sobre los n_eval días que terminan en fin_eval.
# ------------------------------------------------------------
respuesta_accion <- function(df, modelo, fin_eval, n_eval = 250, ventana = 1000) {
  df <- df[df$fecha <= as.Date(fin_eval), ]
  r     <- diff(log(df$C))                              # retornos (pierden el día 1)
  aprox <- aproximador_gk(df$O, df$H, df$L, df$C)[-1]   # mismo largo que r
  fechas <- df$fecha[-1]

  n <- length(r)
  if (n < ventana + n_eval) stop("Historia insuficiente para ", modelo)
  usar <- (n - ventana - n_eval + 1):n                  # solo los días necesarios
  r <- r[usar]; aprox <- aprox[usar]; fechas <- fechas[usar]

  h <- switch(modelo,
    EWMA  = ewma_pronostico(r),
    GARCH = garch_pronostico(r, "sGARCH",   ventana, n_eval),
    GJR   = garch_pronostico(r, "gjrGARCH", ventana, n_eval))

  ev <- (length(r) - n_eval + 1):length(r)              # días de evaluación
  validos <- aprox[ev] > 0                              # QLIKE exige aproximador > 0
  perdidas <- qlike(aprox[ev][validos], h[ev][validos])

  list(y          = mean(perdidas),
       perdidas   = perdidas,
       fechas     = fechas[ev][validos],
       dias_cero  = sum(!validos),
       no_conv    = if (is.null(attr(h, "no_convergencias"))) 0 else attr(h, "no_convergencias"))
}