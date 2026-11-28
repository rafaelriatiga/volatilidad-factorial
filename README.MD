# ¿Depende del sector el mejor modelo de volatilidad?

Proyecto final del curso Diseño de Experimentos — Pregrado en Estadística,
Universidad de Antioquia, 2026.

**Autores:** Rafael Alexander Riatiga Durán, Yasleidy Palacios Mosquera

## Qué se estudia

El objetivo será comparar la capacidad de pronóstico de los modelos EWMA, GARCH(1,1) y GJR-GARCH(1,1) sobre la volatilidad diaria de las acciones del S&P 500, para ver si el mejor modelo cambia según el sector e identificar si en algunos sectores es más fácil pronosticar la volatilidad. Por otro lado, se quiere analizar si la conclusión cambia frente al análisis usual, que trata las pérdidas diarias como si fueran réplicas. Se va a aplicar un diseño factorial 3 × 3 con modelo y sector como factores, con 7 acciones por celda (63 en total). La respuesta será la pérdida QLIKE promedio por acción.

## Estructura del repositorio

```
requirements.txt           Versión de R y de cada paquete utilizado

R/
  funciones.R              Funciones: aproximador, QLIKE, pronósticos EWMA/GARCH/GJR,
                           descarga de datos y respuesta por acción
  01_experimento.R         Marco muestral, aleatorización y 63 corridas
  02_analisis.R            Box-Cox, ANOVA factorial, supuestos, Tukey y
                           análisis correcto vs. ingenuo
  03_aplicacion_var.R      Aplicación: VaR al 99 % a un día
piloto/
  00_piloto.R              Estudio piloto para estimar σ (15 acciones x 3 modelos,
                           periodo anterior sin traslape)
  01_parcelas_divididas.R  Reanálisis del piloto como parcelas divididas
  resultados_piloto.csv
  datos/                   Precios descargados para el piloto
datos/
  crudos/                  Precios OHLC descargados de Yahoo Finance (sin modificar)
  procesados/              diseno.csv (asignación y orden de corrida),
                           respuesta.csv (QLIKE promedio por acción),
                           perdidas_diarias.csv (pérdida QLIKE de cada día)
  aplicacion/              Precios usados en la aplicación de VaR
resultados/
  tablas/                  Tablas del análisis (CSV)
  figuras/                 Gráfico de interacción y diagnósticos
  sessionInfo.txt          Versiones de R y de los paquetes usados
```

## Cómo reproducir los resultados

1. Instalar R (la versión indicada en `requirements.txt`) y los paquetes listados allí:
   ```r
   req <- grep("^[^#]", readLines("requirements.txt"), value = TRUE)
   install.packages(sub("==.*", "", req))
   ```
2. Usar la carpeta raíz del repositorio como directorio de trabajo.
3. Ejecutar los scripts en este orden:
   `piloto/00_piloto.R` → `piloto/01_parcelas_divididas.R` →
   `R/01_experimento.R` → `R/02_analisis.R` → `R/03_aplicacion_var.R`

**Notas de reproducibilidad**
- Las semillas están fijadas en cada script (experimento: 20261120; piloto: 20251120).
- `01_experimento.R` reutiliza los precios guardados en `datos/crudos/`. Si se borran,
  se vuelven a descargar de Yahoo Finance, y los precios ajustados podrían cambiar
  levemente por nuevos dividendos o *splits*.
- El marco muestral se lee de Wikipedia, que cambia con el tiempo. La selección y la
  asignación exactas usadas en el trabajo están guardadas en `datos/procesados/diseno.csv`.
- Las corridas tardan unos 25 minutos con 6 núcleos.

## Resultados principales

- **Sector:** efecto significativo (p < 0,001; η² parcial = 0,36). Servicios públicos es el
  sector cuya volatilidad se pronostica mejor y Tecnología de la información el más difícil.
- **Modelo:** sin diferencias significativas (p = 0,43).
- **Interacción modelo × sector:** no significativa al 5 % (p = 0,092; η² parcial = 0,14).
- **Análisis ingenuo** (pérdidas diarias tratadas como réplicas): declara significativa la
  interacción (p = 0,031). El análisis correcto no lo respalda: es un ejemplo de
  pseudorreplicación.
- **Piloto en parcelas divididas:** comparar los modelos dentro de cada acción sería unas
  16 veces más eficiente que el diseño factorial.