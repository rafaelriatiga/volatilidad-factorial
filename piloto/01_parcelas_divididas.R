# ============================================================
# PILOTO REANALIZADO COMO PARCELAS DIVIDIDAS
# ¿Cuánta precisión se perdió al asignar un solo modelo por acción?
# ============================================================
p <- read.csv("piloto/resultados_piloto.csv")
LAMBDA <- -1.31                                  # misma escala del análisis principal
p$z <- (p$y^LAMBDA - 1) / LAMBDA
p$modelo <- factor(p$modelo); p$sector <- factor(p$sector); p$ticker <- factor(p$ticker)

# --- 1. Como factorial (cada dato tratado como una acción distinta) ---
fact <- summary(aov(z ~ modelo * sector, data = p))[[1]]
rownames(fact) <- trimws(rownames(fact))
mse_fact <- fact["Residuals", "Mean Sq"]

# --- 2. Como parcelas divididas (acción = parcela, modelo = subparcela) ---
pd <- summary(aov(z ~ sector * modelo + Error(ticker), data = p))
print(pd)
dentro <- pd[["Error: Within"]][[1]]; rownames(dentro) <- trimws(rownames(dentro))
mse_pd <- dentro["Residuals", "Mean Sq"]

# --- 3. Eficiencia y potencia con el MISMO número de corridas (63) ---
eficiencia <- mse_fact / mse_pd
cat("\nDesv. del error  factorial:", round(sqrt(mse_fact), 3),
    "| parcelas divididas:", round(sqrt(mse_pd), 3),
    "| eficiencia relativa:", round(eficiencia, 1), "\n")

potencia <- function(D, sigma, gl) {             # interacción, Montgomery, r = 7
  lam <- 7 * (D / sigma)^2 / 2
  1 - pf(qf(0.95, 4, gl), 4, gl, ncp = lam)
}
D <- sqrt(mse_fact)                              # diferencia de 1 sigma (factorial)
cat("Potencia para la interacción con D = 1 sigma:",
    "factorial (63 acciones, 54 gl) =", round(potencia(D, sqrt(mse_fact), 54), 2),
    "| parcelas divididas (21 acciones x 3 modelos, 36 gl) =",
    round(potencia(D, sqrt(mse_pd), 36), 2), "\n")

