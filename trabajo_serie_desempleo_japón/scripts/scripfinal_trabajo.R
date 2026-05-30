# ============================================================
# Trabajo Econometría II
# Metodología Box-Jenkins
# Serie: Tasa de desempleo mensual de Japón 1970-2025
# ============================================================
 

#  0.Preparación del entrorno de trabajo y la serie
# ------------------------------------------------------------
#  0.1 Limpiar entorno
# ------------------------------------------------------------

rm(list = ls())

# ------------------------------------------------------------
#  0.2 Instalar y cargar paquetes
# ------------------------------------------------------------

if (!require("pacman")) install.packages("pacman")

pacman::p_load(
  # Rutas y archivos
  fs, here,
  
  # Lectura y manipulación
  readr, readxl, dplyr, tidyr, tibble, purrr,
  
  # Gráficos
  ggplot2, ggtime,
  
  # Series de tiempo tidyverts
  tsibble, feasts, fable, fabletools, distributional,
  
  # Pruebas econométricas y para vizuAlización de los gráficos
  urca, lmtest, tseries, FinTS, car, grid
  
 


)


# 0.2.1 Función auxiliar para mostrar gráficos en una grilla
# ------------------------------------------------------------

grilla <- function(..., nrow, ncol) {
  
  graficos <- list(...)
  
  if (length(graficos) > nrow * ncol) {
    stop("La cantidad de gráficos supera el tamaño de la grilla.")
  }
  
  grid::grid.newpage()
  grid::pushViewport(
    grid::viewport(
      layout = grid::grid.layout(nrow = nrow, ncol = ncol)
    )
  )
  
  for (i in seq_along(graficos)) {
    
    fila <- ceiling(i / ncol)
    columna <- ((i - 1) %% ncol) + 1
    
    print(
      graficos[[i]],
      vp = grid::viewport(
        layout.pos.row = fila,
        layout.pos.col = columna
      )
    )
  }
  
  grid::popViewport()
}

fable::ARIMA()



# ------------------------------------------------------------
# 0.3 Rutas relativas del proyecto
# ------------------------------------------------------------

# IMPORTANTE:
# El script debe estar guardado en la carpeta scripts/
# dentro de la carpeta raíz del proyecto.
here::i_am("scripts/scripfinal_trabajo.R")

cat("Carpeta raíz del proyecto:\n")
print(here::here())

# Directorios principales
directorio_data    <- fs::path(here::here(), "data")
directorio_outputs <- fs::path(here::here(), "outputs")
directorio_figures <- fs::path(here::here(), "figures")
directorio_poster  <- fs::path(here::here(), "poster")

# Crear carpetas si no existen
fs::dir_create(c(
  directorio_data,
  directorio_outputs,
  directorio_figures,
  directorio_poster
))

# Ruta de la base
ruta_desempleo <- fs::path(directorio_data, "desempleo_japón.xlsx")

if (!fs::file_exists(ruta_desempleo)) {
  stop("No se encontró desempleo_japón.xlsx en la carpeta data/. Revise el nombre o la ubicación.")
}

cat("\nRuta de la base de datos:\n")
print(ruta_desempleo)


# ============================================================
# 0.4. Cargar y preparar la serie
# ============================================================

# Ver hojas del Excel
cat("Hojas disponibles:\n")
print(readxl::excel_sheets(ruta_desempleo))

# Leer base
desempleo_base <- readxl::read_excel(
  path = ruta_desempleo,
  sheet = "Datos"
)

cat("\nPrimeras observaciones de la base original:\n")
print(head(desempleo_base))

cat("\nÚltimas observaciones de la base original:\n")
print(tail(desempleo_base))

# ------------------------------------------------------------
# 1.1 Crear tsibble mensual
# ------------------------------------------------------------

desempleo_serie <- desempleo_base |>
  dplyr::select(
    fecha_original = 1,
    tasa_desempleo = 2
  ) |>
  dplyr::mutate(
    fecha_diaria = as.Date(fecha_original),
    fecha = tsibble::yearmonth(fecha_diaria),
    tasa_desempleo = as.numeric(tasa_desempleo)
  ) |>
  dplyr::filter(
    !is.na(fecha),
    !is.na(tasa_desempleo),
    fecha >= tsibble::yearmonth("1970 Jan"),
    fecha <= tsibble::yearmonth("2025 Dec")
  ) |>
  dplyr::select(fecha, tasa_desempleo) |>
  tsibble::as_tsibble(index = fecha)

# Verificaciones
cat("\nClase del objeto:\n")
print(class(desempleo_serie))

cat("\n¿Hay datos faltantes?\n")
print(any(is.na(desempleo_serie$tasa_desempleo)))

cat("\n¿Hay huecos en la serie mensual?\n")
print(tsibble::has_gaps(desempleo_serie))

cat("\nNúmero de observaciones:\n")
print(nrow(desempleo_serie))


# ------------------------------------------------------------
# 0.4.1 Estadísticas descriptivas básicas
# ------------------------------------------------------------

summary(desempleo_serie$tasa_desempleo)


# ------------------------------------------------------------
# 3.5. Guardar la serie limpia
# ------------------------------------------------------------

readr::write_csv(
  as.data.frame(desempleo_serie),
  fs::path(directorio_outputs, "desempleo_japon_serie_limpia_1970_2020.csv")
)

#######################################################################
#  METODOLOGIA BOX JENKINS
# =========================================================
# 1. Identificación ***
# ==========================================================



===============================================================
# 1.1 Gráfica de la serie original
# ===========================================================

# ------------------------------------------------------------
# Crear gráfico de la serie original
# ------------------------------------------------------------




grafico_serie_original <- ggtime::autoplot(
  desempleo_serie,
  tasa_desempleo,
  linewidth = 0.7
) +
  ggplot2::ggtitle(
    "Tasa de desempleo mensual de Japón, 1970-2025"
  ) +
  ggplot2::xlab("Fecha") +
  ggplot2::ylab("Tasa de desempleo (%)") +
  ggplot2::theme_light()

# ------------------------------------------------------------
#  Mostrar gráfico
# ------------------------------------------------------------

print(grafico_serie_original)

# ------------------------------------------------------------
#  Guardar gráfico en la carpeta figures
# ------------------------------------------------------------

ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "grafico_serie_original_tasa_desempleo_japon.png"
  ),
  plot = grafico_serie_original,
  width = 10,
  height = 5,
  dpi = 300
)

# ============================================================
#  1.2 FAC y FACP de la serie original
# Serie: Tasa de desempleo mensual de Japón
# ============================================================

# ------------------------------------------------------------
# 1.2.1 FAC de la serie original
# ------------------------------------------------------------

grafico_fac_original <- desempleo_serie |>
  feasts::ACF(
    tasa_desempleo,
    lag_max = 60
  ) |>
  ggtime::autoplot() +
  ggplot2::ggtitle("FAC de la tasa de desempleo original") +
  ggplot2::xlab("Rezago mensual") +
  ggplot2::ylab("Autocorrelación") +
  ggplot2::coord_cartesian(ylim = c(-1, 1)) +
  ggplot2::theme_light()

# ------------------------------------------------------------
# 1.2.2 FACP de la serie original
# ------------------------------------------------------------

grafico_facp_original <- desempleo_serie |>
  feasts::PACF(
    tasa_desempleo,
    lag_max = 60
  ) |>
  ggtime::autoplot() +
  ggplot2::ggtitle("FACP de la tasa de desempleo original") +
  ggplot2::xlab("Rezago mensual") +
  ggplot2::ylab("Autocorrelación parcial") +
  ggplot2::coord_cartesian(ylim = c(-1, 1)) +
  ggplot2::theme_light()

# ------------------------------------------------------------
# Mostrar FAC y FACP juntas
# ------------------------------------------------------------

grilla(
  grafico_fac_original,
  grafico_facp_original,
  nrow = 1,
  ncol = 2
)

# ------------------------------------------------------------
#  Guardar gráficos en figures
# ------------------------------------------------------------

ggplot2::ggsave(
  filename = fs::path(directorio_figures, "fac_serie_original_tasa_desempleo.png"),
  plot = grafico_fac_original,
  width = 10,
  height = 5,
  dpi = 300
)

ggplot2::ggsave(
  filename = fs::path(directorio_figures, "facp_serie_original_tasa_desempleo.png"),
  plot = grafico_facp_original,
  width = 10,
  height = 5,
  dpi = 300
)


# ============================================================
#  1.3 Pruebas de raíz unitaria: ADF y KPSS
# Serie: tasa de desempleo mensual de Japón
# ============================================================

# Crear vector numérico sin datos faltantes
serie_original <- desempleo_serie$tasa_desempleo
serie_original <- stats::na.omit(serie_original)

# ============================================================
# 1.3.1.ADF y KPSS SIN tendencia clara
# ============================================================

# ------------------------------------------------------------
# ADF con deriva
# H0: la serie tiene raíz unitaria, es decir, no es estacionaria
# H1: la serie no tiene raíz unitaria, es decir, es estacionaria
# ------------------------------------------------------------

adf_drift <- urca::ur.df(
  serie_original,
  type = "drift",
  selectlags = "AIC"
)

cat("\n========================================\n")
cat("ADF CON DERIVA - SIN TENDENCIA CLARA\n")
cat("========================================\n\n")

print(summary(adf_drift))

adf_drift_stat <- adf_drift@teststat[1, "tau2"]
adf_drift_critico_5 <- adf_drift@cval["tau2", "5pct"]


cat("\nEstadístico ADF tau2:", adf_drift_stat, "\n")

cat("Valor crítico 5%:", adf_drift_critico_5, "\n\n")

if (adf_drift_stat < adf_drift_critico_5) {
  cat("ADF con deriva: Rechazamos H0. La serie es estacionaria.\n")
} else {
  cat("ADF con deriva: No rechazamos H0. La serie no es estacionaria.\n")
}

# ------------------------------------------------------------
# KPSS con constante
# H0: la serie es estacionaria
# H1: la serie no es estacionaria
# ------------------------------------------------------------

kpss_mu <- urca::ur.kpss(
  serie_original,
  type = "mu",
  lags = "short"
)

cat("\n========================================\n")
cat("KPSS CON CONSTANTE - SIN TENDENCIA CLARA\n")
cat("========================================\n\n")

print(summary(kpss_mu))

kpss_mu_stat <- kpss_mu@teststat[1]
kpss_mu_critico_5 <- kpss_mu@cval["critical values", "5pct"]

cat("\nEstadístico KPSS:", kpss_mu_stat, "\n")
cat("Valor crítico 5%:", kpss_mu_critico_5, "\n\n")

if (kpss_mu_stat > kpss_mu_critico_5) {
  cat("KPSS con constante: Rechazamos H0. La serie no es estacionaria.\n")
} else {
  cat("KPSS con constante: No rechazamos H0. La serie es estacionaria.\n")
}


# ============================================================
# 1.3.2 ADF y KPSS CON tendencia clara
# ============================================================

# ------------------------------------------------------------
# ADF con tendencia
# H0: la serie tiene raíz unitaria
# H1: la serie es estacionaria alrededor de tendencia determinística
# ------------------------------------------------------------

adf_trend <- urca::ur.df(
  serie_original,
  type = "trend",
  selectlags = "AIC"
)

cat("\n========================================\n")
cat("ADF CON TENDENCIA - TENDENCIA CLARA\n")
cat("========================================\n\n")

print(summary(adf_trend))

adf_trend_stat <- adf_trend@teststat[1, "tau3"]
adf_trend_critico_5 <- adf_trend@cval["tau3", "5pct"]

cat("\nEstadístico ADF tau3:", adf_trend_stat, "\n")
cat("Valor crítico 5%:", adf_trend_critico_5, "\n\n")

if (adf_trend_stat < adf_trend_critico_5) {
  cat("ADF con tendencia: Rechazamos H0. La serie es estacionaria alrededor de tendencia.\n")
} else {
  cat("ADF con tendencia: No rechazamos H0. La serie no es estacionaria.\n")
}

# ------------------------------------------------------------
# KPSS con tendencia
# H0: la serie es estacionaria alrededor de tendencia
# H1: la serie no es estacionaria
# ------------------------------------------------------------

kpss_tau <- urca::ur.kpss(
  serie_original,
  type = "tau",
  lags = "short"
)

cat("\n========================================\n")
cat("KPSS CON TENDENCIA - TENDENCIA CLARA\n")
cat("========================================\n\n")

print(summary(kpss_tau))

kpss_tau_stat <- kpss_tau@teststat[1]
kpss_tau_critico_5 <- kpss_tau@cval["critical values", "5pct"]

cat("\nEstadístico KPSS:", kpss_tau_stat, "\n")
cat("Valor crítico 5%:", kpss_tau_critico_5, "\n\n")

if (kpss_tau_stat > kpss_tau_critico_5) {
  cat("KPSS con tendencia: Rechazamos H0. La serie no es estacionaria.\n")
} else {
  cat("KPSS con tendencia: No rechazamos H0. La serie es estacionaria alrededor de tendencia.\n")
}

#========================================================
# 1.4 Primera diferencia
# ============================================================
#  Aplicar primera diferencia a la tasa de desempleo
# Serie: tasa de desempleo mensual de Japón
# ============================================================

# ------------------------------------------------------------
#  Crear la primera diferencia
# ------------------------------------------------------------

desempleo_serie <- desempleo_serie |>
  dplyr::mutate(
    diff_desempleo = difference(tasa_desempleo)
  )

cat("\nPrimeras observaciones con primera diferencia:\n")
print(head(desempleo_serie))

cat("\nÚltimas observaciones con primera diferencia:\n")
print(tail(desempleo_serie))


# ------------------------------------------------------------
#  1.5 Gráfica de la serie diferenciada
# ------------------------------------------------------------

grafico_diff_desempleo <- desempleo_serie |>
  dplyr::filter(!is.na(diff_desempleo)) |>
  ggtime::autoplot(
    diff_desempleo,
    linewidth = 0.7
  ) +
  ggplot2::ggtitle(
    "Primera diferencia de la tasa de desempleo de Japón"
  ) +
  ggplot2::xlab("Fecha") +
  ggplot2::ylab("Primera diferencia") +
  ggplot2::theme_light()

# Mostrar gráfico
print(grafico_diff_desempleo)


# ------------------------------------------------------------
# Guardar gráfico
# ------------------------------------------------------------

ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "grafico_primera_diferencia_desempleo_japon.png"
  ),
  plot = grafico_diff_desempleo,
  width = 10,
  height = 5,
  dpi = 300
)

# ============================================================
# 1.6 FAC y FACP de la primera diferencia
# Serie: tasa de desempleo mensual de Japón
# ============================================================

# ------------------------------------------------------------
#  FAC de la primera diferencia
# ------------------------------------------------------------

grafico_fac_diff <- desempleo_serie |>
  dplyr::filter(!is.na(diff_desempleo)) |>
  feasts::ACF(
    diff_desempleo,
    lag_max = 100
  ) |>
  ggtime::autoplot() +
  ggplot2::ggtitle("FAC de la primera diferencia") +
  ggplot2::xlab("Rezago mensual") +
  ggplot2::ylab("Autocorrelación") +
  ggplot2::coord_cartesian(ylim = c(-0.35, 0.35)) +
  ggplot2::theme_light()


# ------------------------------------------------------------
# .FACP de la primera diferencia
# ------------------------------------------------------------

grafico_facp_diff <- desempleo_serie |>
  dplyr::filter(!is.na(diff_desempleo)) |>
  feasts::PACF(
    diff_desempleo,
    lag_max = 100
  ) |>
  ggtime::autoplot() +
  ggplot2::ggtitle("FACP de la primera diferencia") +
  ggplot2::xlab("Rezago mensual") +
  ggplot2::ylab("Autocorrelación parcial") +
  ggplot2::coord_cartesian(ylim = c(-0.35, 0.35)) +
  ggplot2::theme_light()


# ------------------------------------------------------------
#  Mostrar FAC y FACP juntas
# ------------------------------------------------------------

grilla(
  grafico_fac_diff,
  grafico_facp_diff,
  nrow = 1,
  ncol = 2
)


# ------------------------------------------------------------
#  Guardar FAC en la carpeta figures
# ------------------------------------------------------------

ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "fac_primera_diferencia_tasa_desempleo.png"
  ),
  plot = grafico_fac_diff,
  width = 10,
  height = 5,
  dpi = 300
)


# ------------------------------------------------------------
# Guardar FACP en la carpeta figures
# ------------------------------------------------------------

ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "facp_primera_diferencia_tasa_desempleo.png"
  ),
  plot = grafico_facp_diff,
  width = 10,
  height = 5,
  dpi = 300
)


# ============================================================
#  1.7 Pruebas ADF y KPSS sobre la primera diferencia
# Serie: primera diferencia de la tasa de desempleo de Japón
# ============================================================

# Crear vector numérico sin NA
serie_diff <- desempleo_serie |>
  dplyr::filter(!is.na(diff_desempleo)) |>
  dplyr::pull(diff_desempleo)

serie_diff <- stats::na.omit(serie_diff)


# ============================================================
# 1.7.1 ADF sobre la primera diferencia
# ============================================================

# H0: la serie tiene raíz unitaria, es decir, no es estacionaria
# H1: la serie no tiene raíz unitaria, es decir, es estacionaria

adf_diff <- urca::ur.df(
  serie_diff,
  type = "drift",
  selectlags = "AIC"
)

cat("\n========================================\n")
cat("ADF - PRIMERA DIFERENCIA\n")
cat("========================================\n\n")

print(summary(adf_diff))

adf_diff_stat <- adf_diff@teststat[1, "tau2"]
adf_diff_critico_5 <- adf_diff@cval["tau2", "5pct"]

cat("\nEstadístico ADF tau2:", adf_diff_stat, "\n")
cat("Valor crítico 5%:", adf_diff_critico_5, "\n\n")

if (adf_diff_stat < adf_diff_critico_5) {
  cat("ADF: Rechazamos H0. La primera diferencia es estacionaria.\n")
} else {
  cat("ADF: No rechazamos H0. La primera diferencia no es estacionaria.\n")
}


# ============================================================
# 1.7.2 KPSS sobre la primera diferencia
# ============================================================

# H0: la serie es estacionaria
# H1: la serie no es estacionaria

kpss_diff <- urca::ur.kpss(
  serie_diff,
  type = "mu",
  lags = "short"
)

cat("\n========================================\n")
cat("KPSS - PRIMERA DIFERENCIA\n")
cat("========================================\n\n")

print(summary(kpss_diff))

kpss_diff_stat <- kpss_diff@teststat[1]
kpss_diff_critico_5 <- kpss_diff@cval["critical values", "5pct"]

cat("\nEstadístico KPSS:", kpss_diff_stat, "\n")
cat("Valor crítico 5%:", kpss_diff_critico_5, "\n\n")

if (kpss_diff_stat > kpss_diff_critico_5) {
  cat("KPSS: Rechazamos H0. La primera diferencia no es estacionaria.\n")
} else {
  cat("KPSS: No rechazamos H0. La primera diferencia es estacionaria.\n")
}



  # ================================================================
# 2.  ESTIMACIÓN: SARIMAS CANDIDATOS Y ELECCIÓN POR MENOR BIC
# Serie: tasa de desempleo mensual de Japón
# ================================================================

cat("\n========================================\n")
cat("ESTIMACIÓN DE MODELOS SARIMA CANDIDATOS\n")
cat("========================================\n\n")

# IMPORTANTE:
# Se estima sobre tasa_desempleo, NO sobre diff_desempleo,
# porque el componente d = 1 ya está incluido dentro de pdq(p, 1, q).

fit_sarima_desempleo_candidatos <- desempleo_serie |>
  fabletools::model(
    
    `SARIMA(1,1,1)(0,0,1)[12]` =
      fable::ARIMA(
        tasa_desempleo ~ pdq(1, 1, 1) + PDQ(0, 0, 1, period = 12)
      ),
    
    `SARIMA(1,1,2)(0,0,1)[12]` =
      fable::ARIMA(
        tasa_desempleo ~ pdq(1, 1, 2) + PDQ(0, 0, 1, period = 12)
      ),
    
    `SARIMA(1,1,3)(0,0,1)[12]` =
      fable::ARIMA(
        tasa_desempleo ~ pdq(1, 1, 3) + PDQ(0, 0, 1, period = 12)
      ),
    
    `SARIMA(1,1,1)(0,0,2)[12]` =
      fable::ARIMA(
        tasa_desempleo ~ pdq(1, 1, 1) + PDQ(0, 0, 2, period = 12)
      ),
    
    `SARIMA(1,1,3)(0,0,2)[12]` =
      fable::ARIMA(
        tasa_desempleo ~ pdq(1, 1, 3) + PDQ(0, 0, 2, period = 12)
      ),
    
    `SARIMA(2,1,0)(0,0,2)[12]` =
      fable::ARIMA(
        tasa_desempleo ~ pdq(2, 1, 0) + PDQ(0, 0, 2, period = 12)
      )
  )

cat("\nModelos SARIMA estimados:\n")
print(fit_sarima_desempleo_candidatos)


# ================================================================
# Comparación de modelos por criterios de información
# ================================================================

tabla_comparacion_sarima_desempleo <- fit_sarima_desempleo_candidatos |>
  fabletools::glance() |>
  dplyr::arrange(BIC)

cat("\n========================================\n")
cat("COMPARACIÓN DE MODELOS SARIMA POR BIC\n")
cat("========================================\n\n")

print(
  tabla_comparacion_sarima_desempleo,
  n = Inf,
  width = Inf
)


# ================================================================
# 3.  Elegir el modelo con menor BIC
# ================================================================

mejor_modelo_nombre <- tabla_comparacion_sarima_desempleo$.model[1]
mejor_modelo_bic <- tabla_comparacion_sarima_desempleo$BIC[1]

cat("\n========================================\n")
cat("MODELO SELECCIONADO POR MENOR BIC\n")
cat("========================================\n\n")

cat("El modelo con menor BIC es:", mejor_modelo_nombre, "\n")
cat("BIC mínimo:", mejor_modelo_bic, "\n\n")


# Extraer el mejor modelo del objeto estimado
mejor_modelo_sarima <- fit_sarima_desempleo_candidatos |>
  dplyr::select(dplyr::all_of(mejor_modelo_nombre))

cat("\nResumen del mejor modelo SARIMA:\n")
print(mejor_modelo_sarima)

cat("\nReporte del mejor modelo SARIMA:\n")
fabletools::report(mejor_modelo_sarima)


# ================================================================
# Guardar tabla de comparación
# ================================================================

readr::write_csv(
  tabla_comparacion_sarima_desempleo,
  fs::path(
    directorio_outputs,
    "comparacion_sarima_candidatos_bic.csv"
  )
)

cat("\nTabla de comparación guardada en outputs/comparacion_sarima_candidatos_bic.csv\n")


#============================================================
# 4. VALIDACIÓN DE SUPUESTOS
# ================================================================
# 4.1 VALIDACIÓN DEL SUPUESTO DE NO CORRELACIÓN
# Mejor modelo SARIMA seleccionado por menor BIC
# ================================================================

cat("\n========================================\n")
cat("VALIDACIÓN DEL SUPUESTO DE NO CORRELACIÓN\n")
cat("========================================\n\n")

# ------------------------------------------------------------
#  Verificar que exista el mejor modelo
# ------------------------------------------------------------

if (!exists("mejor_modelo_sarima")) {
  stop("No existe el objeto mejor_modelo_sarima. Primero debe ejecutar la selección del modelo por menor BIC.")
}

if (!exists("mejor_modelo_nombre")) {
  mejor_modelo_nombre <- tabla_comparacion_sarima_desempleo$.model[1]
}

cat("Modelo evaluado:", mejor_modelo_nombre, "\n\n")


# ------------------------------------------------------------
# 2. Residuales del mejor modelo SARIMA
# ------------------------------------------------------------
# IMPORTANTE:
# No usar fabletools::residuals()
# Se usa residuals() directamente.

residuales_tbl <- mejor_modelo_sarima |>
  residuals() |>
  dplyr::filter(!is.na(.resid))

residuales <- residuales_tbl$.resid

cat("\nClase del objeto de residuales:\n")
print(class(residuales))

cat("\nResumen descriptivo de los residuales:\n")
print(summary(residuales))


# ------------------------------------------------------------
# 3. Gráfica de los residuales
# ------------------------------------------------------------

grafico_residuales_sarima <- residuales_tbl |>
  ggtime::autoplot(.resid, linewidth = 0.7) +
  ggplot2::ggtitle(
    paste("Residuales del modelo", mejor_modelo_nombre)
  ) +
  ggplot2::xlab("Fecha") +
  ggplot2::ylab("Residual") +
  ggplot2::theme_light()

print(grafico_residuales_sarima)

ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "grafico_residuales_mejor_modelo_sarima.png"
  ),
  plot = grafico_residuales_sarima,
  width = 10,
  height = 5,
  dpi = 300
)

# ------------------------------------------------------------
# FAC y FACP de los residuales
# ------------------------------------------------------------

grafico_fac_residuales <- residuales_tbl |>
  feasts::ACF(.resid, lag_max = 36) |>
  ggtime::autoplot() +
  ggplot2::ggtitle(
    paste("FAC de los residuales -", mejor_modelo_nombre)
  ) +
  ggplot2::xlab("Rezago mensual") +
  ggplot2::ylab("Autocorrelación") +
  ggplot2::coord_cartesian(ylim = c(-1, 1)) +
  ggplot2::theme_light()

grafico_facp_residuales <- residuales_tbl |>
  feasts::PACF(.resid, lag_max = 36) |>
  ggtime::autoplot() +
  ggplot2::ggtitle(
    paste("FACP de los residuales -", mejor_modelo_nombre)
  ) +
  ggplot2::xlab("Rezago mensual") +
  ggplot2::ylab("Autocorrelación parcial") +
  ggplot2::coord_cartesian(ylim = c(-1, 1)) +
  ggplot2::theme_light()

grilla(
  grafico_fac_residuales,
  grafico_facp_residuales,
  nrow = 1,
  ncol = 2
)
# ------------------------------------------------------------
# Guardar FAC de los residuales
# ------------------------------------------------------------

ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "fac_residuales_mejor_modelo_sarima.png"
  ),
  plot = grafico_fac_residuales,
  width = 10,
  height = 5,
  dpi = 300
)

cat("\nFAC de los residuales guardada en figures/fac_residuales_mejor_modelo_sarima.png\n")


# ------------------------------------------------------------
# Guardar FACP de los residuales
# ------------------------------------------------------------

ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "facp_residuales_mejor_modelo_sarima.png"
  ),
  plot = grafico_facp_residuales,
  width = 10,
  height = 5,
  dpi = 300
)

cat("\nFACP de los residuales guardada en figures/facp_residuales_mejor_modelo_sarima.png\n")


# ------------------------------------------------------------
#  Grados de libertad para Ljung-Box
# ------------------------------------------------------------
# fitdf = p + q + P + Q
# No se suman d ni D.

tabla_fitdf_sarima <- tibble::tibble(
  .model = c(
    "SARIMA(1,1,1)(0,0,1)[12]",
    "SARIMA(1,1,2)(0,0,1)[12]",
    "SARIMA(1,1,3)(0,0,1)[12]",
    "SARIMA(1,1,1)(0,0,2)[12]",
    "SARIMA(1,1,3)(0,0,2)[12]",
    "SARIMA(2,1,0)(0,0,2)[12]"
  ),
  fitdf = c(
    1 + 1 + 0 + 1,
    1 + 2 + 0 + 1,
    1 + 3 + 0 + 1,
    1 + 1 + 0 + 2,
    1 + 3 + 0 + 2,
    2 + 0 + 0 + 2
  )
)

fitdf_ljung_box <- tabla_fitdf_sarima |>
  dplyr::filter(.model == mejor_modelo_nombre) |>
  dplyr::pull(fitdf)

cat("\nGrados de libertad descontados en Ljung-Box:", fitdf_ljung_box, "\n")


# ------------------------------------------------------------
# Prueba Ljung-Box
# ------------------------------------------------------------
# H0: no hay autocorrelación en los residuales.
# H1: hay autocorrelación en los residuales.
#
# Si p-value > 0.05, no se rechaza H0.
# Si p-value <= 0.05, se rechaza H0.

cat("\n========================================\n")
cat("PRUEBA LJUNG-BOX PARA RESIDUALES\n")
cat("========================================\n\n")

rezagos_ljung_box <- c( 12, 24, 36, 48)

prueba_ljung_box <- lapply(rezagos_ljung_box, function(lag) {
  
  prueba <- stats::Box.test(
    residuales,
    lag = lag,
    type = "Ljung-Box",
    fitdf = fitdf_ljung_box
  )
  
  data.frame(
    lag = lag,
    lb_stat = as.numeric(prueba$statistic),
    lb_pvalue = prueba$p.value
  )
}) |>
  dplyr::bind_rows()

cat("\nResultados de la prueba Ljung-Box:\n")
print(round(prueba_ljung_box, 12))






# ================================================================
# 4.3 Validación de Normalidad
# ================================================================

cat("\n========================================\n")
cat("VALIDACIÓN DE NORMALIDAD Y HETEROCEDASTICIDAD\n")
cat("========================================\n\n")

# ------------------------------------------------------------
#  Verificar que exista el objeto residuales
# ------------------------------------------------------------

if (!exists("residuales")) {
  stop("No existe el objeto residuales. Primero debe calcular los residuales del mejor modelo SARIMA.")
}

# Eliminar posibles valores NA
residuales <- stats::na.omit(residuales)

cat("\nResumen de los residuales:\n")
print(summary(residuales))


# ================================================================
#  Prueba Jarque-Bera de normalidad
# ================================================================
# H0: los residuales siguen una distribución normal.
# H1: los residuales no siguen una distribución normal.
#
# Si p-value > 0.05, no se rechaza H0.
# Si p-value <= 0.05, se rechaza H0.

cat("\n========================================\n")
cat("PRUEBA JARQUE-BERA DE NORMALIDAD\n")
cat("========================================\n\n")

prueba_jarque_bera <- tseries::jarque.bera.test(residuales)

print(prueba_jarque_bera)



# ================================================================
#  Histograma de los residuales
# ================================================================

residuales_df <- data.frame(
  residuales = as.numeric(residuales)
)

media_residuales <- mean(residuales_df$residuales)
desviacion_residuales <- sd(residuales_df$residuales)

grafico_histograma_residuales <- ggplot2::ggplot(
  residuales_df,
  ggplot2::aes(x = residuales)
) +
  ggplot2::geom_histogram(
    ggplot2::aes(y = after_stat(density)),
    bins = 30,
    color = "black",
    fill = "gray80"
  ) +
  ggplot2::stat_function(
    fun = stats::dnorm,
    args = list(
      mean = media_residuales,
      sd = desviacion_residuales
    ),
    linewidth = 1
  ) +
  ggplot2::ggtitle(
    paste("Histograma de los residuales -", mejor_modelo_nombre)
  ) +
  ggplot2::xlab("Residuales") +
  ggplot2::ylab("Densidad") +
  ggplot2::theme_light()

print(grafico_histograma_residuales)

# Guardar histograma
ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "histograma_residuales_mejor_modelo_sarima.png"
  ),
  plot = grafico_histograma_residuales,
  width = 10,
  height = 5,
  dpi = 300
)

cat("\nHistograma guardado en figures/histograma_residuales_mejor_modelo_sarima.png\n")


# ================================================================
# Q-Q plot de los residuales
# ================================================================
# Si los puntos se ubican cerca de la línea recta,
# hay evidencia visual a favor de normalidad.

grafico_qqplot_residuales <- ggplot2::ggplot(
  residuales_df,
  ggplot2::aes(sample = residuales)
) +
  ggplot2::stat_qq() +
  ggplot2::stat_qq_line() +
  ggplot2::ggtitle(
    paste("Q-Q plot de los residuales -", mejor_modelo_nombre)
  ) +
  ggplot2::xlab("Cuantiles teóricos") +
  ggplot2::ylab("Cuantiles muestrales de los residuales") +
  ggplot2::theme_light()

print(grafico_qqplot_residuales)

# Guardar Q-Q plot
ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "qqplot_residuales_mejor_modelo_sarima.png"
  ),
  plot = grafico_qqplot_residuales,
  width = 10,
  height = 5,
  dpi = 300
)

cat("\nQ-Q plot guardado en figures/qqplot_residuales_mejor_modelo_sarima.png\n")


# ================================================================
#  Q-Q plot usando car::qqPlot
# ================================================================
# Este gráfico es el del paquete car, parecido al script del profesor.
# Como car::qqPlot no es un objeto ggplot, se guarda con png() y dev.off().

grDevices::png(
  filename = fs::path(
    directorio_figures,
    "qqplot_car_residuales_mejor_modelo_sarima.png"
  ),
  width = 1000,
  height = 700,
  res = 120
)

car::qqPlot(
  residuales,
  main = paste("Q-Q plot de los residuales -", mejor_modelo_nombre),
  xlab = "Cuantiles teóricos",
  ylab = "Residuales"
)

grDevices::dev.off()

cat("\nQ-Q plot de car guardado en figures/qqplot_car_residuales_mejor_modelo_sarima.png\n")


# ================================================================
# 4.3  Validación de Homoceasticidad
# ================================================================
# H0: no hay efectos ARCH.
# H1: hay efectos ARCH.
#
# Si p-value > 0.05, no se rechaza H0.
# Si p-value <= 0.05, se rechaza H0.

cat("\n========================================\n")
cat("PRUEBA ARCH DE HETEROCEDASTICIDAD\n")
cat("========================================\n\n")

arch_test <- FinTS::ArchTest(
  residuales,
  lags = 12
)

print(arch_test)



# ================================================================
#  Guardar resultados de pruebas en archivo TXT
# ================================================================

sink(
  fs::path(
    directorio_outputs,
    "pruebas_normalidad_heterocedasticidad_residuales.txt"
  )
)

cat("VALIDACIÓN DE NORMALIDAD Y HETEROCEDASTICIDAD\n")
cat("Modelo evaluado:", mejor_modelo_nombre, "\n\n")

cat("========================================\n")
cat("Prueba Jarque-Bera de normalidad\n")
cat("========================================\n")
print(prueba_jarque_bera)

cat("\n========================================\n")
cat("Prueba ARCH de heterocedasticidad\n")
cat("========================================\n")
print(arch_test)

sink()

cat("\nResultados guardados en outputs/pruebas_normalidad_heterocedasticidad_residuales.txt\n")



# ================================================================
# GUARDAR RESULTADOS DE LAS PRUEBAS EN ARCHIVO TXT
# ================================================================

sink(
  fs::path(
    directorio_outputs,
    "resultados_pruebas_residuales_mejor_modelo_sarima.txt"
  )
)

cat("================================================\n")
cat("RESULTADOS DE VALIDACIÓN DE SUPUESTOS\n")
cat("MEJOR MODELO SARIMA\n")
cat("================================================\n\n")

cat("Modelo evaluado:", mejor_modelo_nombre, "\n\n")


# ------------------------------------------------------------
# 1. Prueba Ljung-Box
# ------------------------------------------------------------

cat("================================================\n")
cat("1. PRUEBA LJUNG-BOX\n")
cat("================================================\n\n")

cat("H0: No hay autocorrelación en los residuales.\n")
cat("H1: Hay autocorrelación en los residuales.\n\n")

print(prueba_ljung_box)

cat("\nInterpretación:\n")

if (all(prueba_ljung_box$lb_pvalue > 0.05)) {
  cat("Todos los p-value son mayores a 0.05.\n")
  cat("No se rechaza H0.\n")
  cat("Conclusión: no hay evidencia de autocorrelación en los residuales.\n\n")
} else {
  cat("Al menos un p-value es menor o igual a 0.05.\n")
  cat("Se rechaza H0 en al menos un rezago.\n")
  cat("Conclusión: hay evidencia de autocorrelación en los residuales.\n\n")
}


# ------------------------------------------------------------
# 2. Prueba Jarque-Bera
# ------------------------------------------------------------

cat("================================================\n")
cat("2. PRUEBA JARQUE-BERA DE NORMALIDAD\n")
cat("================================================\n\n")

cat("H0: Los residuales siguen una distribución normal.\n")
cat("H1: Los residuales no siguen una distribución normal.\n\n")

print(prueba_jarque_bera)

cat("\nInterpretación:\n")

if (prueba_jarque_bera$p.value > 0.05) {
  cat("El p-value es mayor a 0.05.\n")
  cat("No se rechaza H0.\n")
  cat("Conclusión: los residuales pueden considerarse normales.\n\n")
} else {
  cat("El p-value es menor o igual a 0.05.\n")
  cat("Se rechaza H0.\n")
  cat("Conclusión: los residuales no siguen una distribución normal.\n\n")
}


# ------------------------------------------------------------
# 3. Prueba ARCH
# ------------------------------------------------------------

cat("================================================\n")
cat("3. PRUEBA ARCH DE HETEROCEDASTICIDAD\n")
cat("================================================\n\n")

cat("H0: No hay efectos ARCH.\n")
cat("H1: Hay efectos ARCH.\n\n")

print(arch_test)

cat("\nInterpretación:\n")

if (arch_test$p.value > 0.05) {
  cat("El p-value es mayor a 0.05.\n")
  cat("No se rechaza H0.\n")
  cat("Conclusión: no hay evidencia de heterocedasticidad condicional.\n\n")
} else {
  cat("El p-value es menor o igual a 0.05.\n")
  cat("Se rechaza H0.\n")
  cat("Conclusión: hay evidencia de efectos ARCH o heterocedasticidad condicional.\n\n")
}


cat("================================================\n")
cat("FIN DEL REPORTE\n")
cat("================================================\n")

sink()

cat("\nArchivo TXT guardado en outputs/resultados_pruebas_residuales_mejor_modelo_sarima.txt\n")







# ================================================================
# 5. PRONÓSTICO 10 PASOS ADELANTE
# Mejor modelo SARIMA seleccionado por menor BIC
# ================================================================

cat("\n========================================\n")
cat("PRONÓSTICO 10 PASOS ADELANTE\n")
cat("========================================\n\n")

# ------------------------------------------------------------
# Verificar que exista el mejor modelo
# ------------------------------------------------------------

if (!exists("mejor_modelo_sarima")) {
  stop("No existe el objeto mejor_modelo_sarima. Primero debe ejecutar la selección del modelo por menor BIC.")
}

if (!exists("mejor_modelo_nombre")) {
  mejor_modelo_nombre <- tabla_comparacion_sarima_desempleo$.model[1]
}

cat("Modelo usado para pronosticar:", mejor_modelo_nombre, "\n\n")


# ------------------------------------------------------------
# Pronóstico 10 pasos adelante
# ------------------------------------------------------------

pronostico_sarima <- mejor_modelo_sarima |>
  fabletools::forecast(h = 10)

cat("\nPronóstico generado:\n")
print(pronostico_sarima)


# ------------------------------------------------------------
#  Pronóstico puntual
# ------------------------------------------------------------

tabla_pronostico <- pronostico_sarima |>
  dplyr::as_tibble() |>
  dplyr::select(fecha, .mean) |>
  dplyr::rename(
    pronostico = .mean
  )


# ------------------------------------------------------------
# Intervalos de predicción al 95%
# ------------------------------------------------------------

intervalos <- pronostico_sarima |>
  fabletools::hilo(level = 95) |>
  fabletools::unpack_hilo(`95%`) |>
  dplyr::as_tibble() |>
  dplyr::select(fecha, `95%_lower`, `95%_upper`) |>
  dplyr::rename(
    limite_inferior = `95%_lower`,
    limite_superior = `95%_upper`
  )


# ------------------------------------------------------------
#  Unir pronóstico puntual e intervalos
# ------------------------------------------------------------

tabla_pronostico <- dplyr::left_join(
  tabla_pronostico,
  intervalos,
  by = "fecha"
)

cat("\nTabla de pronóstico 10 pasos adelante:\n")
print(tabla_pronostico, n = Inf, width = Inf)


# ------------------------------------------------------------
#  Guardar tabla de pronóstico en outputs
# ------------------------------------------------------------

readr::write_csv(
  tabla_pronostico,
  fs::path(
    directorio_outputs,
    "pronostico_10_pasos_mejor_modelo_sarima.csv"
  )
)

cat("\nTabla de pronóstico guardada en outputs/pronostico_10_pasos_mejor_modelo_sarima.csv\n")


# ------------------------------------------------------------
# Gráfica del pronóstico
# ------------------------------------------------------------

grafico_pronostico_sarima <- ggtime::autoplot(
  desempleo_serie,
  tasa_desempleo
) +
  ggtime::autolayer(
    pronostico_sarima,
    level = 95
  ) +
  ggplot2::ggtitle(
    paste("Pronóstico 10 pasos adelante -", mejor_modelo_nombre)
  ) +
  ggplot2::xlab("Fecha") +
  ggplot2::ylab("Tasa de desempleo (%)") +
  ggplot2::theme_light()

print(grafico_pronostico_sarima)
# ------------------------------------------------------------
# Guardar tabla de pronósticos en outputs
# ------------------------------------------------------------

readr::write_csv(
  tabla_pronostico,
  fs::path(
    directorio_outputs,
    "tabla_pronostico_10_pasos_mejor_modelo_sarima.csv"
  )
)

cat("\nTabla de pronóstico guardada en outputs/tabla_pronostico_10_pasos_mejor_modelo_sarima.csv\n")

# ------------------------------------------------------------
# Guardar gráfico del pronóstico
# ------------------------------------------------------------

ggplot2::ggsave(
  filename = fs::path(
    directorio_figures,
    "pronostico_10_pasos_mejor_modelo_sarima.png"
  ),
  plot = grafico_pronostico_sarima,
  width = 10,
  height = 5,
  dpi = 300
)

cat("\nGráfico de pronóstico guardado en figures/pronostico_10_pasos_mejor_modelo_sarima.png\n")
