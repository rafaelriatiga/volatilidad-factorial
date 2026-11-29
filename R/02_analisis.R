# ============================================================
# ANÁLISIS — ANOVA factorial, supuestos, comparaciones y
# contraste con el análisis ingenuo (pseudorreplicación)
# ============================================================
options(repos = c(CRAN = "https://cloud.r-project.org"))
library(dplyr); library(ggplot2); library(car); library(emmeans); library(MASS)
select <- dplyr::select                       # MASS tapa el select de dplyr
dir.create("resultados/tablas",  recursive = TRUE, showWarnings = FALSE)
dir.create("resultados/figuras", recursive = TRUE, showWarnings = FALSE)
SECT_EN <- c("Energy", "Information Technology", "Utilities")
SECT_ES <- c("Energía", "TI", "Servicios Públicos")

d <- read.csv("datos/procesados/respuesta.csv")
d$modelo <- factor(d$modelo, levels = c("EWMA", "GARCH", "GJR"))
d$sector <- factor(d$sector, levels = SECT_EN, labels = SECT_ES)

# --- 1. Descriptivos -----------------------------------------
desc <- d |> group_by(sector, modelo) |>
  summarise(n = n(), media = mean(y), de = sd(y), .groups = "drop")
print(desc, n = 9)
write.csv(desc, "resultados/tablas/descriptivos.csv", row.names = FALSE)

# --- 2. Escala de análisis (regla fijada antes de ver el ANOVA)
bc  <- boxcox(lm(y ~ modelo * sector, data = d),
              lambda = seq(-2, 2, 0.01), plotit = FALSE)
lam <- bc$x[which.max(bc$y)]
ic  <- range(bc$x[bc$y > max(bc$y) - qchisq(0.95, 1) / 2])
if (ic[1] <= 1 && ic[2] >= 1) {
  d$z <- d$y;                    escala <- "QLIKE (sin transformar)"
} else if (ic[1] <= 0 && ic[2] >= 0) {
  d$z <- log(d$y);               escala <- "log(QLIKE)"
} else {
  d$z <- (d$y^lam - 1) / lam;    escala <- paste0("Box-Cox, lambda = ", round(lam, 2))
}
cat("Box-Cox: lambda =", round(lam, 2), "| IC 95%: [", round(ic, 2), "] ->", escala, "\n")

# --- 3. ANOVA factorial --------------------------------------
ajuste <- aov(z ~ modelo * sector, data = d)
tabla  <- summary(ajuste)[[1]]
rownames(tabla) <- trimws(rownames(tabla))
sc_err <- tabla["Residuals", "Sum Sq"]
tabla$eta2_parcial <- tabla$`Sum Sq` / (tabla$`Sum Sq` + sc_err)
print(tabla)
write.csv(tabla, "resultados/tablas/anova_correcto.csv")

# --- 4. Supuestos --------------------------------------------
e <- residuals(ajuste)
print(shapiro.test(e))
print(leveneTest(z ~ modelo * sector, data = d))        # centro = mediana (Brown-Forsythe)
d_ord <- d[order(d$orden_corrida), ]
set.seed(1)
print(durbinWatsonTest(lm(z ~ modelo * sector, data = d_ord)))
e_ord <- residuals(lm(z ~ modelo * sector, data = d_ord))

png("resultados/figuras/diagnosticos.png", width = 1800, height = 600, res = 150)
par(mfrow = c(1, 3))
qqnorm(e, main = "Q-Q de residuales"); qqline(e)
plot(fitted(ajuste), e, main = "Residuales vs. ajustados",
     xlab = "Ajustados", ylab = "Residuales"); abline(h = 0, lty = 2)
plot(e_ord, type = "b", main = "Residuales vs. orden de corrida",
     xlab = "Orden de corrida", ylab = "Residuales"); abline(h = 0, lty = 2)
dev.off()

# Supuestos en la escala original (para justificar la transformación)
aj_orig <- aov(y ~ modelo * sector, data = d)
print(shapiro.test(residuals(aj_orig)))
print(leveneTest(y ~ modelo * sector, data = d))
set.seed(1)
print(durbinWatsonTest(lm(y ~ modelo * sector, data = d_ord)))

# --- 5. Regla de decisión fijada a priori --------------------
p_int <- tabla["modelo:sector", "Pr(>F)"]
if (p_int < 0.05) {
  cat("\nInteracción significativa -> Tukey dentro de cada sector\n")
  comp <- emmeans(ajuste, pairwise ~ modelo | sector, adjust = "tukey")
} else {
  cat("\nInteracción no significativa -> efectos principales\n")
  comp <- emmeans(ajuste, pairwise ~ modelo, adjust = "tukey")
}
print(comp$contrasts)
write.csv(as.data.frame(comp$contrasts), "resultados/tablas/comparaciones_modelo.csv", row.names = FALSE)
comp_sec <- emmeans(ajuste, pairwise ~ sector, adjust = "tukey")
print(comp_sec$contrasts)
write.csv(as.data.frame(comp_sec$contrasts), "resultados/tablas/comparaciones_sector.csv", row.names = FALSE)

# --- 6. Gráfico de interacción -------------------------------
g <- ggplot(desc, aes(sector, media, colour = modelo, group = modelo)) +
  geom_point(position = position_dodge(0.3), size = 2.5) +
  geom_errorbar(aes(ymin = media - de / sqrt(n), ymax = media + de / sqrt(n)),
                width = 0.15, position = position_dodge(0.3)) +
  geom_line(position = position_dodge(0.3)) +
  labs(x = NULL, y = "QLIKE promedio (media ± EE)", colour = "Modelo") +
  theme_minimal(base_size = 12)
ggsave("resultados/figuras/interaccion.png", g, width = 7, height = 4.5, dpi = 300)

# --- 7. Análisis correcto vs. ingenuo (misma escala: QLIKE) --
p <- read.csv("datos/procesados/perdidas_diarias.csv")
p$modelo <- factor(p$modelo, levels = levels(d$modelo))
p$sector <- factor(p$sector, levels = SECT_EN, labels = SECT_ES)
correcto <- summary(aov(y ~ modelo * sector, data = d))[[1]]
ingenuo  <- summary(aov(perdida ~ modelo * sector, data = p))[[1]]
comparacion <- data.frame(
  fuente     = c("Modelo", "Sector", "Modelo x Sector", "Error"),
  gl_correc  = correcto$Df,  F_correc = round(correcto$`F value`, 2),
  p_correc   = signif(correcto$`Pr(>F)`, 3),
  gl_ingenuo = ingenuo$Df,   F_ingenuo = round(ingenuo$`F value`, 2),
  p_ingenuo  = signif(ingenuo$`Pr(>F)`, 3))
print(comparacion)
write.csv(comparacion, "resultados/tablas/correcto_vs_ingenuo.csv", row.names = FALSE)


