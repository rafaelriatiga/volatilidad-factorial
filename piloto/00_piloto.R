# ============================================================
# ESTUDIO PILOTO — estimación de σ para el cálculo de potencia
# S&P 500, 5 acciones por sector, periodo de evaluación que
# termina el 20-nov-2025 (sin traslape con el experimento).
# Cada acción recibe los tres modelos (el piloto no entra al ANOVA).
# ============================================================
options(repos = c(CRAN = "https://cloud.r-project.org"))
library(rvest); library(dplyr); library(future.apply)
source("R/funciones.R")

FIN_EVAL_PILOTO <- as.Date("2025-11-20")
INICIO_EVAL     <- as.Date("2024-11-20")   # ~250 días hábiles antes
DESDE           <- as.Date("2020-01-01")   # alcanza para 1000 + 250 días
SECTORES        <- c("Information Technology", "Utilities", "Energy")
N_POR_SECTOR    <- 5
SEMILLA_PILOTO  <- 20251120
CARPETA         <- normalizePath("piloto/datos", mustWork = FALSE)

# --- 1. Marco del piloto: S&P 500 con sector GICS ------------
url <- "https://en.wikipedia.org/wiki/List_of_S%26P_500_companies"
tabla <- read_html(url) |> html_element("table#constituents") |> html_table()
marco <- tabla |>
  transmute(ticker = gsub(".", "-", Symbol, fixed = TRUE),   # BRK.B -> BRK-B (Yahoo)
            sector = `GICS Sector`,
            alta   = as.Date(`Date added`)) |>
  filter(sector %in% SECTORES, is.na(alta) | alta <= INICIO_EVAL)
print(table(marco$sector))

# --- 2. Selección aleatoria (con sustitución de inelegibles) --
set.seed(SEMILLA_PILOTO)
dir.create(CARPETA, recursive = TRUE, showWarnings = FALSE)
elegidas <- list()
for (s in SECTORES) {
  candidatos <- sample(marco$ticker[marco$sector == s])     # orden aleatorio
  ok <- character(0)
  for (tk in candidatos) {
    df <- tryCatch(descargar_accion(tk, DESDE, FIN_EVAL_PILOTO, carpeta = CARPETA),
                   error = function(e) NULL)
    if (!is.null(df) && nrow(df) >= 1251) ok <- c(ok, tk)
    if (length(ok) == N_POR_SECTOR) break
  }
  elegidas[[s]] <- ok
}
print(elegidas)

# --- 3. Corridas: 15 acciones x 3 modelos, en paralelo -------
sect  <- data.frame(ticker = unlist(elegidas),
                    sector = rep(names(elegidas), lengths(elegidas)))
tareas <- merge(expand.grid(ticker = sect$ticker,
                            modelo = c("EWMA", "GARCH", "GJR"),
                            stringsAsFactors = FALSE), sect)

plan(multisession, workers = 6)
res <- future_lapply(seq_len(nrow(tareas)), function(i) {
  df <- read.csv(file.path(CARPETA, paste0(tareas$ticker[i], ".csv")))
  df$fecha <- as.Date(df$fecha)
  out <- respuesta_accion(df, tareas$modelo[i], FIN_EVAL_PILOTO)
  c(y = out$y, no_conv = out$no_conv, dias_cero = out$dias_cero)
}, future.seed = TRUE, future.packages = c("rugarch", "quantmod"))
plan(sequential)

tareas <- cbind(tareas, do.call(rbind, res))
write.csv(tareas, "piloto/resultados_piloto.csv", row.names = FALSE)

# --- 4. σ combinado y su límite superior al 80 % -------------
sigma_combinado <- function(v, celda) {
  n_c  <- tapply(v, celda, length)
  s2_c <- tapply(v, celda, var)
  gl   <- sum(n_c - 1)
  s    <- sqrt(sum((n_c - 1) * s2_c) / gl)
  c(sigma = s, sigma_sup80 = sqrt(gl * s^2 / qchisq(0.20, gl)), gl = gl)
}
celda <- paste(tareas$modelo, tareas$sector)
print(rbind(QLIKE     = sigma_combinado(tareas$y, celda),
            log_QLIKE = sigma_combinado(log(tareas$y), celda)))
print(round(tapply(tareas$y, list(tareas$sector, tareas$modelo), mean), 3))
cat("No convergencias totales:", sum(tareas$no_conv),
    "| Días con aproximador = 0:", sum(tareas$dias_cero), "\n")

# --- 5. ¿Qué tan turbulento fue cada periodo? (SPY) ----------
spy <- descargar_accion("SPY", DESDE, "2026-11-20", carpeta = CARPETA)
rs <- diff(log(spy$C)); f <- spy$fecha[-1]
vol_anual <- function(a, b) sd(rs[f > as.Date(a) & f <= as.Date(b)]) * sqrt(252)
print(c(piloto      = vol_anual("2024-11-20", "2025-11-20"),
        experimento = vol_anual("2025-11-20", "2026-11-20")))

