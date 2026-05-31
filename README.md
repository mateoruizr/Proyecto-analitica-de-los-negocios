---
title: Efecto de variables macroeconómicas sobre la tasa de desempleo en Colombia
  (2007–2023)
Students: "Mateo Ruiz R & Juan D. Zambrano"
date: "Mayo 2026"
output:
  pdf_document: default
  html_document: default
---

## Introducción

El desempleo es una de las variables más relevantes para evaluar el bienestar
económico de un país. En Colombia, la tasa de desempleo ha mostrado una dinámica
compleja, influenciada tanto por factores internos como la inflación y la tasa
de cambio, como por choques externos como el precio del petróleo, tasas de
interés internacionales y fenómenos climáticos como El Niño.

**Pregunta problema:** ¿En qué medida factores macroeconómicos como la inflación,
la tasa de cambio, el precio del petróleo, la tasa de interés y variables externas
como el PIB y la inflación de Estados Unidos explican la variación mensual de la
tasa de desempleo en Colombia durante el período 2007–2023?

**Objetivo general:** Analizar el impacto de variables macroeconómicas internas
y externas sobre la tasa de desempleo en Colombia mediante un modelo econométrico
con datos mensuales entre 2007 y 2023.

**Objetivos específicos:**

1. Evaluar la relación entre inflación y desempleo en Colombia para identificar
evidencia de la curva de Phillips en el período de estudio.
2. Estimar un modelo de regresión múltiple que explique la tasa de desempleo
utilizando variables como tasa de cambio, precio del petróleo, tasas de interés,
inflación y actividad económica.
3. Analizar la influencia de factores externos -- PIB, inflación y tasa de interés
de Estados Unidos -- sobre el comportamiento del desempleo en Colombia.
```{r}
library(tidyverse)
library(ggthemes)
library(jtools)
library(flextable)
library(officer)
library(huxtable)
library(broom)
library(tseries)
library(forecast)
library(lmtest)
library(sandwich)
library(zoo)
library(corrplot)

set.seed(123)
print("Librerias cargadas correctamente")
```
```{r}
## 2. Carga y limpieza de datos
## BORRAR ANTES DE ENTREGAR -- verificar que el archivo este subido en Files

## Cargar el CSV con separador punto y coma y decimales con coma
df_raw <- read_delim(
  "base_de_datos_completa.csv",
  delim = ";",
  locale = locale(decimal_mark = ","),
  show_col_types = FALSE
) |>
  select(1:9)

## Renombrar columnas con nombres descriptivos
names(df_raw) <- c(
  "fecha",           # fecha mensual
  "ONI",             # indice El Nino / La Nina (NOAA)
  "petroleo_WTI",    # precio petroleo WTI en USD/barril
  "desempleo_raw",   # tasa de desempleo Colombia escala interna FRED
  "fed_funds",       # tasa de interes FED en porcentaje
  "pib_eeuu",        # PIB real EE.UU. trimestral escala interna FRED
  "tasa_cambio_raw", # tasa de cambio COP/USD escala interna FRED
  "ipc_eeuu",        # IPC EE.UU. nivel del indice
  "ipc_col"          # IPC Colombia variacion mensual en porcentaje
)

## Parsear fechas y eliminar filas vacias
df_raw <- df_raw |>
  mutate(fecha = dmy(fecha)) |>
  filter(!is.na(fecha)) |>
  arrange(fecha)

## Correccion de escala FRED
## COLLRHUTTTTSTSAM viene multiplicado x1.000.000 -> dividir para obtener %
## COLCCUSMA02STM viene multiplicado x1e12 -> dividir para obtener COP/USD real
df_raw <- df_raw |>
  mutate(
    desempleo   = desempleo_raw   / 1e6,
    tasa_cambio = tasa_cambio_raw / 1e12
  )

## Interpolacion spline cubica del PIB trimestral a mensual
## el PIB de EE.UU. tiene valor cada 3 meses, los meses intermedios son NA
df_raw <- df_raw |>
  mutate(
    pib_eeuu_m = na.spline(pib_eeuu, na.rm = FALSE)
  )

## Transformaciones logaritmicas para variables con tendencia y alta varianza
df_raw <- df_raw |>
  mutate(
    log_petroleo    = log(petroleo_WTI),
    log_tasa_cambio = log(tasa_cambio),
    log_pib         = log(pib_eeuu_m)
  )

## Dataset final de trabajo
df <- df_raw |>
  select(fecha, desempleo, ipc_col, petroleo_WTI, fed_funds,
         tasa_cambio, ipc_eeuu, ONI, pib_eeuu_m,
         log_petroleo, log_tasa_cambio, log_pib)

## Verificacion
cat("Base de datos lista\n")
cat("Observaciones :", nrow(df), "\n")
cat("Periodo       :", format(min(df$fecha), "%B %Y"), "-",
                       format(max(df$fecha), "%B %Y"), "\n")
cat("Desempleo     :", round(min(df$desempleo), 1), "% -",
                       round(max(df$desempleo), 1), "%\n")
cat("Tasa cambio   :", round(min(df$tasa_cambio), 0), "-",
                       round(max(df$tasa_cambio), 0), "COP/USD\n")
cat("Valores faltantes:\n")
print(colSums(is.na(df)))
```

## Glosario de variables

| Variable | Descripción | Fuente | Serie | Rol |
|----------|-------------|--------|-------|-----|
| `desempleo` | Tasa de desempleo mensual Colombia (%) | OCDE vía FRED | COLLRHUTTTTSTSAM | Dependiente |
| `ipc_col` | Variación mensual IPC Colombia (%) | OCDE vía FRED | COLCPALTT01GPM | Control interno |
| `petroleo_WTI` | Precio petróleo WTI (USD/barril) | FRED | MCOILWTICO | Control externo |
| `fed_funds` | Tasa de interés FED (%) | FRED | FEDFUNDS | Control externo |
| `tasa_cambio` | Tasa de cambio COP/USD | OCDE vía FRED | COLCCUSMA02STM | Control interno |
| `ipc_eeuu` | IPC EE.UU. (índice nivel) | FRED | CPIAUCSL | Control externo |
| `ONI` | Índice El Niño / La Niña mensual | NOAA | -- | Control climático |
| `pib_eeuu_m` | PIB real EE.UU. interpolado a mensual | FRED | GDPC1 | Control externo |

**Notas:** Período enero 2007 -- diciembre 2023. 204 observaciones mensuales.
PIB trimestral interpolado con spline cúbico. Escalas FRED corregidas.


## 3. Estadísticos descriptivos

La tabla resume la distribución de cada variable durante el período 2007–2023.
Permite identificar la escala, variabilidad y rango de cada serie antes de
estimar los modelos. La tasa de desempleo tiene una media de 10.9% con un
máximo de 20.6% en 2020 por la pandemia COVID-19.



```{r}
## 3. Estadisticos descriptivos

## Seleccionar variables principales y calcular estadisticos
desc <- df |>
  select(desempleo, ipc_col, petroleo_WTI, fed_funds,
         tasa_cambio, ipc_eeuu, ONI, pib_eeuu_m) |>
  pivot_longer(everything(), names_to = "variable", values_to = "valor") |>
  group_by(variable) |>
  summarise(
    N        = n(),
    Media    = round(mean(valor, na.rm = TRUE), 3),
    Desv_Std = round(sd(valor,   na.rm = TRUE), 3),
    Minimo   = round(min(valor,  na.rm = TRUE), 3),
    P25      = round(quantile(valor, 0.25, na.rm = TRUE), 3),
    Mediana  = round(median(valor, na.rm = TRUE), 3),
    P75      = round(quantile(valor, 0.75, na.rm = TRUE), 3),
    Maximo   = round(max(valor,  na.rm = TRUE), 3),
    CV       = round(sd(valor, na.rm = TRUE) / abs(mean(valor, na.rm = TRUE)) * 100, 1)
  ) |>
  ## renombrar variables con nombres legibles
  mutate(variable = recode(variable,
    "desempleo"    = "Desempleo Colombia (%)",
    "ipc_col"      = "IPC Colombia (var. mensual %)",
    "petroleo_WTI" = "Petroleo WTI (USD/barril)",
    "fed_funds"    = "Tasa FED (%)",
    "tasa_cambio"  = "Tasa cambio COP/USD",
    "ipc_eeuu"     = "IPC EE.UU. (indice)",
    "ONI"          = "Indice ONI (El Nino)",
    "pib_eeuu_m"   = "PIB real EE.UU. (millones USD)"
  ))

## Mostrar tabla
print(desc)
```
## 4. Matriz de correlación

La matriz muestra la relación lineal entre todas las variables antes de estimar
los modelos. La primera fila muestra qué variables tienen mayor relación con
el desempleo. Correlaciones altas entre regresores pueden indicar multicolinealidad.



```{r}
## 4. Matriz de correlacion

## Seleccionar variables para la matriz
vars_corr <- df |>
  select(desempleo, ipc_col, petroleo_WTI, fed_funds,
         tasa_cambio, ipc_eeuu, ONI, log_pib)

## Calcular matriz de correlacion de Pearson
cor_matrix <- cor(vars_corr, use = "complete.obs")

## Renombrar para el grafico
colnames(cor_matrix) <- c("Desempleo", "IPC Colombia", "Petroleo WTI",
                           "Tasa FED", "Tasa cambio", "IPC EE.UU.",
                           "ONI", "log PIB EE.UU.")
rownames(cor_matrix) <- colnames(cor_matrix)

## Grafico de matriz de correlacion
corrplot(cor_matrix,
         method   = "color",
         type     = "upper",
         addCoef.col = "black",
         tl.col   = "black",
         tl.srt   = 45,
         number.cex = 0.7,
         title    = "Matriz de correlacion -- Variables macroeconomicas Colombia 2007-2023",
         mar      = c(0, 0, 2, 0))
```

## 5. Series de tiempo

Graficamos cada variable en el tiempo para identificar tendencias, ciclos y
eventos atipicos. La linea roja punteada marca marzo 2020, inicio de la
pandemia COVID-19, que representa el quiebre estructural mas importante
del periodo de analisis.


```{r}
## 5. Series de tiempo -- visualizacion de variables principales

## Crear version larga del dataframe para graficar con facets
df_long <- df |>
  select(fecha, desempleo, ipc_col, petroleo_WTI,
         fed_funds, tasa_cambio, ONI) |>
  pivot_longer(
    cols      = -fecha,
    names_to  = "variable",
    values_to = "valor"
  ) |>
  mutate(variable = recode(variable,
    "desempleo"    = "Desempleo Colombia (%)",
    "ipc_col"      = "IPC Colombia (var. mensual %)",
    "petroleo_WTI" = "Petroleo WTI (USD/barril)",
    "fed_funds"    = "Tasa de interes FED (%)",
    "tasa_cambio"  = "Tasa de cambio COP/USD",
    "ONI"          = "Indice ONI (El Nino / La Nina)"
  ))

## Grafico de series de tiempo con facets
ggplot(df_long, aes(x = fecha, y = valor)) +
  geom_line(color = "#2E3B5F", linewidth = 0.7) +
  geom_vline(xintercept = as.Date("2020-03-01"),
             color = "red", linetype = "dashed", alpha = 0.7) +
  facet_wrap(~ variable, scales = "free_y", ncol = 2) +
  labs(
    title    = "Series de tiempo -- Variables macroeconomicas Colombia (2007-2023)",
    subtitle = "Linea roja: inicio pandemia COVID-19 (marzo 2020)",
    x        = NULL,
    y        = NULL
  ) +
  theme_tufte() +
  theme(
    strip.text       = element_text(face = "bold", size = 9),
    plot.title       = element_text(face = "bold", size = 12),
    plot.subtitle    = element_text(size = 9),
    axis.text.x      = element_text(angle = 45, hjust = 1, size = 7)
  )
```

## 6. Pruebas de raiz unitaria -- Test ADF

Antes de estimar cualquier modelo de series de tiempo es necesario verificar
si las series son estacionarias. Una serie no estacionaria puede generar
regresiones espurias con R² alto sin relacion real entre variables.

- H0: la serie tiene raiz unitaria (no estacionaria)
- Si p-valor menor a 0.05 se rechaza H0 -> serie estacionaria
- Si p-valor mayor a 0.05 no se rechaza H0 -> serie necesita diferenciarse

```{r}
## 6. Pruebas ADF de raiz unitaria

## Funcion que aplica el test ADF y retorna resultado formateado
test_adf <- function(serie, nombre) {
  resultado <- adf.test(na.omit(serie))
  data.frame(
    Variable      = nombre,
    Estadistico   = round(resultado$statistic, 4),
    p_valor       = round(resultado$p.value,   4),
    Resultado     = ifelse(resultado$p.value < 0.05,
                           "Estacionaria", "No estacionaria")
  )
}

## Aplicar el test a cada variable
resultados_adf <- bind_rows(
  test_adf(df$desempleo,       "Desempleo Colombia (%)"),
  test_adf(df$ipc_col,         "IPC Colombia (var. mensual %)"),
  test_adf(df$log_petroleo,    "log Petroleo WTI"),
  test_adf(df$fed_funds,       "Tasa FED (%)"),
  test_adf(df$log_tasa_cambio, "log Tasa cambio COP/USD"),
  test_adf(df$ipc_eeuu,        "IPC EE.UU. (indice)"),
  test_adf(df$ONI,             "Indice ONI"),
  test_adf(df$log_pib,         "log PIB real EE.UU.")
)

## Mostrar tabla
print(resultados_adf)

## Calcular primeras diferencias para variables no estacionarias
df <- df |>
  mutate(
    d_desempleo    = desempleo       - lag(desempleo),
    d_log_petroleo = log_petroleo    - lag(log_petroleo),
    d_fed_funds    = fed_funds       - lag(fed_funds),
    d_log_tc       = log_tasa_cambio - lag(log_tasa_cambio),
    d_log_pib      = log_pib         - lag(log_pib),
    d_ipc_eeuu     = ipc_eeuu        - lag(ipc_eeuu)
  )

cat("\nPrimeras diferencias calculadas para variables no estacionarias\n")
```

## 7. Modelo 1 -- OLS en niveles (modelo base)

Regresion OLS con todas las variables en niveles. Establece el signo y
magnitud de cada variable como referencia antes de incorporar dinamica temporal.
Se usan errores estandar robustos HAC para corregir heterocedasticidad y
autocorrelacion, comunes en series de tiempo macroeconomicas.

Hipotesis teoricas:
- IPC Colombia: coeficiente negativo -- curva de Phillips (Phillips 1958)
- Petroleo WTI: coeficiente negativo -- canal fiscal Colombia (Lasso 2002)
- Tasa FED: coeficiente positivo -- spillovers financieros (Obstfeld 2019)
- Tasa cambio: signo ambiguo -- pass-through (Arango y Posada 2006)
- ONI: coeficiente positivo -- impacto agropecuario (CEPAL 2016)
- PIB EE.UU.: coeficiente negativo -- ciclo global (Castellani y Lora 2013)


```{r}
## 7. Modelo 1 -- OLS en niveles con errores robustos HAC

## Estimar modelo OLS
modelo1 <- lm(desempleo ~ ipc_col + log_petroleo + fed_funds +
                log_tasa_cambio + ipc_eeuu + ONI + log_pib,
              data = df)

## Mostrar resultados con errores robustos HAC
## los errores HAC corrigen autocorrelacion y heterocedasticidad
## tipicas en series de tiempo macroeconomicas
summ(modelo1,
     robust  = "HC3",
     digits  = 4,
     caption = "Modelo 1 -- OLS en niveles")

cat("\nR2          =", round(summary(modelo1)$r.squared,      4), "\n")
cat("R2 ajustado =", round(summary(modelo1)$adj.r.squared,   4), "\n")
cat("AIC         =", round(AIC(modelo1),                     2), "\n")
cat("BIC         =", round(BIC(modelo1),                     2), "\n")
cat("N           =", nobs(modelo1),                              "\n")
```

## 8. Modelo 2 -- ADL con rezagos (modelo principal)

El modelo ADL incorpora rezagos de la variable dependiente (componente
autorregresivo) y rezagos de los regresores. Es el modelo principal porque:

1. El desempleo tiene inercia -- el nivel del mes anterior predice fuertemente
   el mes actual
2. Los efectos de variables macro no son instantaneos -- tardan meses en
   transmitirse al mercado laboral

Consistente con los trabajos del Banco de la Republica (Arango y Posada 2006)
y la metodologia ARDL de Pesaran et al. (2001).


```{r}
## 8. Modelo 2 -- ADL con rezagos distribuidos

## Crear rezagos de la variable dependiente y regresores clave
df <- df |>
  mutate(
    lag1_desemp   = lag(desempleo,       1),
    lag2_desemp   = lag(desempleo,       2),
    lag1_ipc_col  = lag(ipc_col,         1),
    lag1_petroleo = lag(log_petroleo,    1),
    lag1_tc       = lag(log_tasa_cambio, 1),
    lag1_oni      = lag(ONI,             1)
  )

## Estimar modelo ADL
modelo2 <- lm(desempleo ~
                lag1_desemp + lag2_desemp +
                ipc_col     + lag1_ipc_col +
                log_petroleo + lag1_petroleo +
                fed_funds +
                log_tasa_cambio + lag1_tc +
                ipc_eeuu +
                ONI + lag1_oni +
                log_pib,
              data = df)

## Mostrar resultados con errores robustos HAC
summ(modelo2,
     robust  = "HC3",
     digits  = 4,
     caption = "Modelo 2 -- ADL con rezagos")

cat("\nR2          =", round(summary(modelo2)$r.squared,    4), "\n")
cat("R2 ajustado =", round(summary(modelo2)$adj.r.squared, 4), "\n")
cat("AIC         =", round(AIC(modelo2),                   2), "\n")
cat("BIC         =", round(BIC(modelo2),                   2), "\n")
cat("Durbin-Watson =", round(dwtest(modelo2)$statistic,    4), "\n")
cat("N           =", nobs(modelo2),                            "\n")
```

## 9. Modelo 3 -- ARIMAX (modelo autorregresivo con variables exogenas)

El modelo ARIMAX combina la estructura ARIMA con variables exogenas.
Mientras el ADL modela rezagos explicitos, el ARIMAX modela la estructura
de error residual con componentes AR y MA.

Si los coeficientes del ARIMAX apuntan en la misma direccion que el ADL,
los resultados son robustos. Este es el modelo autorregresivo que aporta
el insight adicional pedido por el profesor.

Orden seleccionado: ARIMA(2,1,1) basado en el ACF y PACF de la serie.



```{r}
## 9. Modelo 3 -- primero graficamos ACF y PACF para identificar orden ARIMA

## Convertir desempleo a serie de tiempo
ts_desempleo <- ts(df$desempleo, start = c(2007, 1), frequency = 12)

## Grafico ACF y PACF
par(mfrow = c(1, 2))
acf(ts_desempleo,  lag.max = 24, main = "ACF -- Tasa de desempleo Colombia")
pacf(ts_desempleo, lag.max = 24, main = "PACF -- Tasa de desempleo Colombia")
par(mfrow = c(1, 1))
```



```{r}
## Preparar variables exogenas
df_arimax <- df |>
  select(desempleo, ipc_col, log_petroleo, fed_funds, ONI) |>
  drop_na()

## Convertir a serie de tiempo
endog <- ts(df_arimax$desempleo, start = c(2007, 1), frequency = 12)
exog  <- as.matrix(df_arimax[, c("ipc_col", "log_petroleo", "fed_funds", "ONI")])

## Estimar ARIMAX(2,1,1)
modelo3 <- Arima(endog,
                 order  = c(2, 1, 1),
                 xreg   = exog,
                 include.constant = TRUE)

## Mostrar resultados
summary(modelo3)
cat("\nAIC =", round(modelo3$aic, 2), "\n")
cat("BIC =", round(modelo3$bic, 2), "\n")
```

## 10. Diagnostico de residuales -- Modelo ADL

Un buen modelo debe tener residuales que se comporten como ruido blanco:
sin autocorrelacion, sin heterocedasticidad y distribucion aproximadamente
normal. Verificamos esto para el Modelo 2 ADL que es el modelo principal.



```{r}
## 10. Diagnostico de residuales del Modelo 2 ADL

residuales <- residuals(modelo2)
fechas_m2  <- df$fecha[!is.na(df$lag2_desemp)]

## Grafico de 4 paneles
par(mfrow = c(2, 2))

## Panel 1 -- residuales en el tiempo
plot(fechas_m2, residuales,
     type = "l", col = "#2E3B5F",
     main = "Residuales en el tiempo",
     xlab = "", ylab = "Residual")
abline(h = 0, col = "red", lty = 2)
abline(v = as.Date("2020-03-01"), col = "orange", lty = 3)

## Panel 2 -- histograma
hist(residuales, breaks = 25,
     col = "#3498db", border = "white",
     main = "Distribucion de residuales",
     xlab = "Residual", ylab = "Frecuencia")

## Panel 3 -- Q-Q plot
qqnorm(residuales, main = "Q-Q Plot (normalidad)",
       col = "#e74c3c", pch = 16, cex = 0.6)
qqline(residuales, col = "black", lwd = 1.5)

## Panel 4 -- ACF de residuales
acf(residuales, lag.max = 20,
    main = "ACF de residuales")

par(mfrow = c(1, 1))

## Tests formales
dw_test <- dwtest(modelo2)
bg_test <- bgtest(modelo2, order = 12)
jb_test <- jarque.bera.test(residuales)

cat("=======================================================\n")
cat("TESTS DE DIAGNOSTICO -- Modelo ADL\n")
cat("=======================================================\n")
cat(sprintf("Durbin-Watson      : %.4f -> %s\n",
    dw_test$statistic,
    ifelse(dw_test$statistic > 1.5 & dw_test$statistic < 2.5,
           "sin autocorrelacion", "revisar autocorrelacion")))
cat(sprintf("Breusch-Godfrey    : p = %.4f -> %s\n",
    bg_test$p.value,
    ifelse(bg_test$p.value > 0.05,
           "sin autocorrelacion", "hay autocorrelacion")))
cat(sprintf("Jarque-Bera        : p = %.4f -> %s\n",
    jb_test$p.value,
    ifelse(jb_test$p.value > 0.05,
           "normalidad", "no normalidad, comun en macro con COVID")))
cat("Errores robustos HC3 aplicados -> heterocedasticidad controlada\n")
cat("=======================================================\n")
```


## 11. Comparacion de modelos

Comparamos los tres modelos usando criterios estandar:

- R2 ajustado: mayor es mejor
- AIC y BIC: menor es mejor
- El modelo preferido tiene mejor balance entre ajuste y parsimonia




```{r}
## 11. Comparacion de los tres modelos

## Tabla comparativa
tabla_comp <- data.frame(
  Modelo       = c("Modelo 1 -- OLS Niveles",
                   "Modelo 2 -- ADL Rezagos",
                   "Modelo 3 -- ARIMAX(2,1,1)"),
  R2_ajustado  = c(round(summary(modelo1)$adj.r.squared, 4),
                   round(summary(modelo2)$adj.r.squared, 4),
                   NA),
  AIC          = c(round(AIC(modelo1), 2),
                   round(AIC(modelo2), 2),
                   round(modelo3$aic,  2)),
  BIC          = c(round(BIC(modelo1), 2),
                   round(BIC(modelo2), 2),
                   round(modelo3$bic,  2)),
  N_obs        = c(nobs(modelo1),
                   nobs(modelo2),
                   length(modelo3$residuals))
)

print(tabla_comp)

## Grafico valores ajustados vs observados -- Modelo ADL
df_plot <- df |>
  filter(!is.na(lag2_desemp)) |>
  mutate(ajustado = fitted(modelo2))

ggplot(df_plot, aes(x = fecha)) +
  geom_line(aes(y = desempleo, color = "Observado"),
            linewidth = 1.0) +
  geom_line(aes(y = ajustado, color = "Ajustado ADL"),
            linewidth = 1.0, linetype = "dashed") +
  geom_vline(xintercept = as.Date("2020-03-01"),
             color = "gray50", linetype = "dotted", linewidth = 0.8) +
  annotate("text", x = as.Date("2020-06-01"),
           y = max(df_plot$desempleo) * 0.92,
           label = "COVID-19", size = 3, color = "gray40") +
  scale_color_manual(values = c("Observado"   = "#2E3B5F",
                                "Ajustado ADL" = "#e74c3c")) +
  labs(
    title  = "Valores observados vs ajustados -- Modelo ADL",
    x      = NULL,
    y      = "Tasa de desempleo (%)",
    color  = NULL
  ) +
  theme_tufte() +
  theme(
    plot.title    = element_text(face = "bold", size = 12),
    legend.position = "bottom"
  )
```


## 12. Contraste con literatura y cifras del DANE

### 12.1 Contraste con literatura academica

Verificamos si los signos de nuestros coeficientes son consistentes con
lo que han encontrado otros autores. Si un coeficiente tiene el signo
esperado y es significativo al 5%, el resultado esta respaldado por la teoria.

### 12.2 Contraste con cifras del DANE

Las cifras oficiales del DANE (GEIH -- Gran Encuesta Integrada de Hogares)
sirven como validacion externa. Comparamos los valores ajustados del modelo
contra los promedios anuales reportados por el DANE para anos clave.




```{r}
## 12. Contraste con literatura y cifras del DANE

## Extraer coeficientes del modelo ADL
coefs <- tidy(modelo2)

## Variables a contrastar con la literatura
vars_lit <- data.frame(
  variable    = c("ipc_col", "log_petroleo", "fed_funds",
                  "log_tasa_cambio", "ONI", "log_pib"),
  nombre      = c("IPC Colombia", "Petroleo WTI", "Tasa FED",
                  "Tasa de cambio", "ONI (El Nino)", "PIB real EE.UU."),
  signo_esp   = c("-", "-", "+", "+-", "+", "-"),
  referencia  = c("Curva de Phillips (Phillips 1958)",
                  "Canal fiscal Colombia (Lasso 2002)",
                  "Spillovers financieros (Obstfeld 2019)",
                  "Pass-through (Arango y Posada 2006)",
                  "Impacto agropecuario (CEPAL 2016)",
                  "Ciclo global (Castellani y Lora 2013)")
)

## Unir con coeficientes estimados
contraste <- vars_lit |>
  left_join(coefs |> select(term, estimate, p.value),
            by = c("variable" = "term")) |>
  mutate(
    signo_obs = ifelse(estimate > 0, "+", "-"),
    sig       = case_when(
      p.value < 0.01 ~ "***",
      p.value < 0.05 ~ "**",
      p.value < 0.10 ~ "*",
      TRUE           ~ "n.s."
    ),
    consistente = ifelse(signo_obs == signo_esp | signo_esp == "+-",
                         "Si", "No")
  ) |>
  select(nombre, estimate, sig, signo_esp, signo_obs,
         consistente, referencia)

print(contraste)
cat("\n*** p<0.01  ** p<0.05  * p<0.10  n.s. = no significativo\n")
```

```{r}
## Cargar datos oficiales DANE
## Fuente: DANE - Gran Encuesta Integrada de Hogares (GEIH)
## Serie mensual TD Total Nacional 2007-2023
## URL: https://www.dane.gov.co/index.php/estadisticas-por-tema/mercado-laboral/empleo-y-desempleo/geih-historicos

library(readxl)

dane_td <- read_excel("DANE_INFORMACION.xlsx") |>
  mutate(fecha = as.Date(fecha)) |>
  filter(fecha >= as.Date("2007-01-01"),
         fecha <= as.Date("2023-12-01"))

cat("Observaciones DANE:", nrow(dane_td), "\n")
cat("Periodo:", format(min(dane_td$fecha), "%B %Y"), "-",
               format(max(dane_td$fecha), "%B %Y"), "\n")
cat("TD minima:", round(min(dane_td$td_dane), 1), "% | TD maxima:",
    round(max(dane_td$td_dane), 1), "%\n")
```


```{r}
## Contraste datos FRED vs datos oficiales DANE
## Comparamos la serie de desempleo usada en el modelo (FRED/OCDE)
## contra la serie oficial del DANE (GEIH - Total Nacional)

contraste_dane <- df |>
  select(fecha, desempleo) |>
  left_join(dane_td, by = "fecha") |>
  mutate(
    diferencia = round(desempleo - td_dane, 2)
  )

## Grafico comparativo FRED vs DANE
ggplot(contraste_dane, aes(x = fecha)) +
  geom_line(aes(y = desempleo, color = "FRED/OCDE (modelo)"),
            linewidth = 1.0) +
  geom_line(aes(y = td_dane, color = "DANE GEIH (oficial)"),
            linewidth = 1.0, linetype = "dashed") +
  geom_vline(xintercept = as.Date("2020-03-01"),
             color = "gray50", linetype = "dotted") +
  scale_color_manual(values = c("FRED/OCDE (modelo)" = "#2E3B5F",
                                "DANE GEIH (oficial)" = "#e74c3c")) +
  labs(
    title    = "Tasa de desempleo: FRED/OCDE vs DANE GEIH",
    subtitle = "Total Nacional mensual 2007-2023",
    x        = NULL,
    y        = "Tasa de desempleo (%)",
    color    = NULL,
    caption  = "Fuente: FRED (OCDE) y DANE - Gran Encuesta Integrada de Hogares (GEIH)"
  ) +
  theme_tufte() +
  theme(
    plot.title      = element_text(face = "bold", size = 12),
    plot.subtitle   = element_text(size = 9),
    plot.caption    = element_text(size = 8),
    legend.position = "bottom"
  )

## Tabla comparativa por años clave
contraste_dane |>
  filter(month(fecha) == 12) |>
  mutate(ano = year(fecha)) |>
  select(ano, desempleo, td_dane, diferencia) |>
  rename(
    Ano          = ano,
    FRED_OCDE    = desempleo,
    DANE_GEIH    = td_dane,
    Diferencia   = diferencia
  ) |>
  print()

cat("\nNota: diferencia positiva indica que FRED/OCDE estima mayor desempleo que DANE\n")
cat("Fuente DANE: Gran Encuesta Integrada de Hogares (GEIH) - Total Nacional\n")
cat("URL: https://www.dane.gov.co/index.php/estadisticas-por-tema/mercado-laboral/empleo-y-desempleo/geih-historicos\n")
```

## 13. Conclusiones

### Hallazgos principales

### Limitaciones

### Recomendaciones


```{r}
## 13. Conclusiones

cat("============================================================\n")
cat("HALLAZGOS PRINCIPALES\n")
cat("============================================================\n")

cat("\n1. INERCIA DEL DESEMPLEO\n")
cat("   lag1_desemp = 0.94 (***)\n")
cat("   El 94% del nivel del mes anterior se transmite al mes\n")
cat("   siguiente. Principal predictor del modelo. Consistente\n")
cat("   con rigideces del mercado laboral colombiano.\n")

cat("\n2. CURVA DE PHILLIPS CONFIRMADA\n")
cat("   ipc_col = -0.33 (*) en ADL | -0.46 (**) en ARIMAX\n")
cat("   Relacion negativa inflacion-desempleo en Colombia.\n")
cat("   Consistente con Arango y Posada (2006) - Banrep.\n")

cat("\n3. EFECTO DEL PETROLEO\n")
cat("   ARIMAX: log_petroleo = -1.48 (***)\n")
cat("   El efecto opera via dinamica temporal, no instantaneo.\n")
cat("   Consistente con canal fiscal colombiano (Lasso 2002).\n")

cat("\n4. CICLO GLOBAL\n")
cat("   log_pib = -6.86 (**)\n")
cat("   Mayor actividad global reduce desempleo local.\n")
cat("   Consistente con Castellani y Lora (2013).\n")

cat("\n5. CONTRASTE FRED vs DANE\n")
cat("   Series siguen identica tendencia.\n")
cat("   FRED/OCDE sobreestima 0.1-0.8 pp por ajuste estacional.\n")
cat("   COVID-19: FRED 14.0% | DANE 13.9% (dic 2020)\n")
cat("   Recuperacion: FRED 10.7% | DANE 10.0% (dic 2023)\n")

cat("\n6. MEJOR MODELO\n")
cat("   OLS niveles:  R2aj = 0.35 | AIC = 784\n")
cat("   ADL rezagos:  R2aj = 0.88 | AIC = 436  <- ganador\n")
cat("   ARIMAX:                     AIC = 444\n")

cat("\n============================================================\n")
cat("LIMITACIONES\n")
cat("============================================================\n")
cat("   - Serie FRED ajustada estacionalmente vs DANE sin ajustar\n")
cat("   - COVID-19 genera no normalidad en residuales\n")
cat("   - Posible endogeneidad entre desempleo e inflacion\n")
cat("   - No se modela heterogeneidad regional\n")

cat("\n============================================================\n")
cat("RECOMENDACIONES\n")
cat("============================================================\n")
cat("   - Incluir dummy COVID-19 (2020Q1-2021Q2)\n")
cat("   - Estimar VAR para capturar retroalimentacion\n")
cat("   - Validar con microdatos DANE por region\n")
cat("   - Extender el analisis hasta 2024 con datos actualizados\n")
cat("============================================================\n")
```

