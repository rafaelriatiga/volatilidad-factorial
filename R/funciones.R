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

