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
