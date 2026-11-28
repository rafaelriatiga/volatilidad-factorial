# ============================================================
# EXPERIMENTO PRINCIPAL — diseño factorial 3 x 3, r = 7
# Modelo (EWMA, GARCH, GJR) x Sector GICS (TI, SP, Energía)
# Periodo de evaluación: 250 días hábiles que terminan el 20-nov-2026
# ============================================================
options(repos = c(CRAN = "https://cloud.r-project.org"))
library(rvest); library(dplyr); library(future.apply); library(progressr)
source("R/funciones.R")

FIN_EVAL <- as.Date("2026-11-20")
DESDE    <- as.Date("2021-01-01")
SECTORES <- c("Information Technology", "Utilities", "Energy")
MODELOS  <- c("EWMA", "GARCH", "GJR")
R_REP    <- 7
N_SECTOR <- 3 * R_REP                      # 21 acciones por sector
SEMILLA  <- 20261120                       # distinta a la del piloto
CARPETA  <- normalizePath("datos/crudos", mustWork = FALSE)
dir.create(CARPETA, recursive = TRUE, showWarnings = FALSE)
dir.create("datos/procesados", recursive = TRUE, showWarnings = FALSE)
URL500 <- "https://en.wikipedia.org/wiki/List_of_S%26P_500_companies"
URL400 <- "https://en.wikipedia.org/wiki/List_of_S%26P_400_companies"

# --- 1. Calendario de referencia y periodo exacto -----------
spy <- descargar_accion("SPY", DESDE, FIN_EVAL, carpeta = CARPETA)
fechas_req  <- tail(spy$fecha[spy$fecha <= FIN_EVAL], 1251)  # 1 + 1000 + 250
INICIO_EVAL <- fechas_req[1002]
cat("Evaluación:", format(INICIO_EVAL), "a", format(FIN_EVAL), "\n")

leer_marco <- function(url, indice) {
  t <- read_html(url) |> html_element("table#constituents") |> html_table()
  alta <- if ("Date added" %in% names(t)) as.Date(t$`Date added`) else as.Date(NA)
  data.frame(ticker = gsub(".", "-", t$Symbol, fixed = TRUE),
             sector = t$`GICS Sector`, alta = alta, indice = indice) |>
    filter(sector %in% SECTORES, is.na(alta) | alta <= INICIO_EVAL)
}

obtener <- function(tk) {                  # usa la copia guardada si ya está completa
  archivo <- file.path(CARPETA, paste0(tk, ".csv"))
  if (file.exists(archivo)) {
    d <- read.csv(archivo); d$fecha <- as.Date(d$fecha)
    if (max(d$fecha) >= FIN_EVAL) return(d)
  }
  tryCatch(descargar_accion(tk, DESDE, FIN_EVAL, carpeta = CARPETA),
           error = function(e) NULL)
}

elegible <- function(d) {                  # todos los días hábiles, sin NA
  if (is.null(d)) return(FALSE)
  v <- d[d$fecha %in% fechas_req, ]
  nrow(v) == length(fechas_req) && !anyNA(v[, c("O", "H", "L", "C")])
}

seleccionar <- function(marco, s) {
  cand <- sample(marco$ticker[marco$sector == s])   # orden aleatorio
  ok <- character(0); fuera <- character(0)
  for (tk in cand) {
    if (elegible(obtener(tk))) ok <- c(ok, tk) else fuera <- c(fuera, tk)
    if (length(ok) == N_SECTOR) break
  }
  list(ok = ok, fuera = fuera)
}

# --- 2. Marco y selección (con la regla automática) ---------
set.seed(SEMILLA)
marco <- leer_marco(URL500, "S&P 500")
print(table(marco$sector))
sel <- lapply(setNames(SECTORES, SECTORES), function(s) seleccionar(marco, s))

if (any(sapply(sel, function(x) length(x$ok)) < N_SECTOR)) {
  cat(">>> Algún sector no alcanza 21 elegibles: se amplía a S&P 500 + MidCap 400\n")
  marco <- bind_rows(marco, leer_marco(URL400, "S&P 400"))
  set.seed(SEMILLA)
  sel <- lapply(setNames(SECTORES, SECTORES), function(s) seleccionar(marco, s))
}
stopifnot(all(sapply(sel, function(x) length(x$ok)) == N_SECTOR))
print(sapply(sel, function(x) c(elegidas = length(x$ok), descartadas = length(x$fuera))))

# --- 3. Asignación aleatoria y orden de corrida -------------
diseno <- bind_rows(lapply(SECTORES, function(s)
  data.frame(ticker = sel[[s]]$ok, sector = s,
             modelo = sample(rep(MODELOS, each = R_REP)))))
diseno$orden_corrida <- sample(nrow(diseno))
diseno <- diseno[order(diseno$orden_corrida), ]
write.csv(diseno, "datos/procesados/diseno.csv", row.names = FALSE)
print(table(diseno$sector, diseno$modelo))

# --- 4. Corridas en paralelo, en el orden aleatorio ---------
handlers("txtprogressbar")
plan(multisession, workers = 6)
t0 <- Sys.time()
res <- with_progress({
  p <- progressor(steps = nrow(diseno))
  future_lapply(seq_len(nrow(diseno)), function(i) {
    d <- read.csv(file.path(CARPETA, paste0(diseno$ticker[i], ".csv")))
    d$fecha <- as.Date(d$fecha)
    out <- respuesta_accion(d, diseno$modelo[i], FIN_EVAL)
    p(); out
  }, future.seed = TRUE, future.packages = c("rugarch", "quantmod"))
})
plan(sequential)
print(Sys.time() - t0)

diseno$y         <- sapply(res, `[[`, "y")
diseno$no_conv   <- sapply(res, `[[`, "no_conv")
diseno$dias_cero <- sapply(res, `[[`, "dias_cero")
write.csv(diseno, "datos/procesados/respuesta.csv", row.names = FALSE)

perdidas <- bind_rows(lapply(seq_len(nrow(diseno)), function(i)
  data.frame(ticker = diseno$ticker[i], sector = diseno$sector[i],
             modelo = diseno$modelo[i], fecha = res[[i]]$fechas,
             perdida = res[[i]]$perdidas)))
write.csv(perdidas, "datos/procesados/perdidas_diarias.csv", row.names = FALSE)
cat("No convergencias:", sum(diseno$no_conv),
    "| Días con aproximador = 0:", sum(diseno$dias_cero),
    "| Filas de pérdidas diarias:", nrow(perdidas), "\n")

