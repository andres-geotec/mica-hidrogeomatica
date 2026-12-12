# Carga sf para leer y proyectar el límite de la cuenca.
library(sf)
# Carga terra para calcular pendientes y recortar los rásteres al polígono.
library(terra)
# Carga ggplot2 para generar el mapa de pendientes y la curva hipsométrica.
library(ggplot2)

# Fija la carpeta raíz del proyecto para hacer reproducibles las rutas de entrada y salida.
setwd("/Users/geotec/school/CentroGeo/MCIG/4cuatri/Hidrogeomatica/proyecto/")
# Define la carpeta de datos procesados del análisis D8 y topográfico.
carpeta_procesada <- "./data_procesada/d8_lerma1"
# Define la carpeta donde se guardarán las figuras del análisis de pendiente.
carpeta_figuras <- "./img/02-delimitacion"
# Crea la carpeta de figuras si todavía no existe.
dir.create(carpeta_figuras, recursive = TRUE, showWarnings = FALSE)
# Define la ruta del DEM acondicionado que será analizado dentro de la cuenca.
archivo_dem <- file.path(carpeta_procesada, "dem_acondicionado.tif")
# Define la ruta del ráster de pendiente que se exportará.
archivo_pendiente <- file.path(carpeta_procesada, "pendiente_porcentual_lerma1.tif")
# Define la ruta del CSV que resume clases de relieve e indicadores hipsométricos.
archivo_tabla <- file.path(carpeta_procesada, "analisis_relieve_lerma1.csv")
# Define la ruta del CSV con el perfil hipsométrico normalizado.
archivo_hipsometrico <- file.path(carpeta_procesada, "curva_hipsometrica_lerma1.csv")
# Define la ruta del archivo LaTeX que se incorporará al informe.
archivo_tabla_latex <- "./docs/02-delimitacion-pendiente-tabla.tex"
# Define la clave única de la cuenca objeto de estudio.
id_cuenca_objetivo <- 1201

# Comprueba que el DEM acondicionado exista antes de iniciar el análisis.
if (!file.exists(archivo_dem)) stop(paste("No se encontró el DEM acondicionado:", archivo_dem))
# Lee el DEM acondicionado utilizado en los cálculos D8 anteriores.
dem <- terra::rast(archivo_dem)
# Comprueba que el DEM tenga una proyección espacial definida.
if (is.na(terra::crs(dem)) || !nzchar(terra::crs(dem))) stop("El DEM no tiene un sistema de coordenadas definido.")
# Lee la capa vectorial de cuencas hidrológicas.
cuencas <- sf::st_read("./data_original/cuencas2020.gpkg", quiet = TRUE)
# Selecciona exclusivamente la cuenca Río Lerma 1.
cuenca <- cuencas[cuencas$id_cuenca == id_cuenca_objetivo, ]
# Detiene el análisis si la clave no identifica exactamente una cuenca.
if (nrow(cuenca) != 1L) stop("Se esperaba exactamente una cuenca con id_cuenca = 1201.")
# Reproyecta el límite de la cuenca al CRS métrico del DEM.
cuenca <- sf::st_transform(cuenca, sf::st_crs(terra::crs(dem)))
# Convierte el límite vectorial al formato SpatVector requerido por terra.
cuenca_vect <- terra::vect(cuenca)
# Recorta y enmascara el DEM al interior exacto del polígono seleccionado.
dem_cuenca <- terra::mask(terra::crop(dem, cuenca_vect), cuenca_vect)
# Detiene el análisis si el recorte no contiene elevaciones válidas.
if (all(is.na(terra::values(dem_cuenca, mat = FALSE)))) stop("El DEM no contiene celdas válidas dentro de la cuenca.")

# Calcula el porcentaje de pendiente a partir de elevaciones vecinas en metros.
pendiente <- terra::terrain(dem_cuenca, v = "slope", unit = "degrees")
# Convierte la pendiente angular a porcentaje mediante su tangente.
pendiente_porcentaje <- 100 * tan(pendiente * pi / 180)
# Conserva solo pendientes finitas y no negativas como valores físicos válidos.
pendiente_porcentaje <- terra::clamp(pendiente_porcentaje, lower = 0, upper = 1000)
# Exporta el ráster de pendiente porcentual para reutilización posterior.
terra::writeRaster(pendiente_porcentaje, archivo_pendiente, overwrite = TRUE)

# Extrae los valores válidos de pendiente para las estadísticas de la cuenca.
valores_pendiente <- terra::values(pendiente_porcentaje, mat = FALSE)
# Elimina valores ausentes antes de calcular medias y cuantiles.
valores_pendiente <- valores_pendiente[is.finite(valores_pendiente)]
# Detiene el flujo si no quedaron celdas válidas para analizar.
if (length(valores_pendiente) == 0L) stop("No hay celdas válidas de pendiente dentro de la cuenca.")
# Calcula la pendiente media aritmética de las celdas de la cuenca.
pendiente_media <- mean(valores_pendiente)
# Calcula la mediana para describir el centro de la distribución inclinada.
pendiente_mediana <- stats::median(valores_pendiente)
# Calcula la desviación estándar como medida de heterogeneidad topográfica.
pendiente_desviacion <- stats::sd(valores_pendiente)
# Obtiene los cuantiles que permiten resumir la variabilidad del relieve.
cuantiles_pendiente <- stats::quantile(valores_pendiente, probs = c(0, 0.25, 0.5, 0.75, 1), names = FALSE)

# Define la clase de relieve plana para pendientes de 0 a menos de 3 por ciento.
pendiente_clase <- cut(valores_pendiente,
  breaks = c(-Inf, 3, 7, 12, 20, 50, Inf),
  labels = c("Plano", "Suave", "Moderado", "Accidentado", "Escarpado", "Muy escarpado"),
  right = FALSE)
# Cuenta el número de celdas incluidas en cada clase de pendiente.
conteo_clases <- table(pendiente_clase)
# Calcula el porcentaje de área aproximado de cada clase por conteo de celdas.
porcentaje_clases <- 100 * conteo_clases / sum(conteo_clases)
# Obtiene el tipo dominante como el primero de la tabla de frecuencias.
clase_dominante <- names(conteo_clases)[which.max(conteo_clases)]

# Convierte el conteo y porcentaje en una tabla ordenada por clase.
tabla_relieve <- data.frame(
  clase = names(conteo_clases),
  intervalo_pct = c("0 a <3", "3 a <7", "7 a <12", "12 a <20", "20 a <50", ">=50"),
  celdas = as.integer(conteo_clases),
  porcentaje_area = as.numeric(porcentaje_clases),
  stringsAsFactors = FALSE)
# Renombra el porcentaje con precisión para facilitar su lectura y exportación.
tabla_relieve$porcentaje_area <- round(tabla_relieve$porcentaje_area, 2)

# Extrae las elevaciones válidas dentro de la cuenca para calcular el perfil hipsométrico.
valores_elevacion <- terra::values(dem_cuenca, mat = FALSE)
# Elimina elevaciones ausentes o no finitas.
valores_elevacion <- valores_elevacion[is.finite(valores_elevacion)]
# Detiene el flujo si no quedó elevación válida dentro del polígono.
if (length(valores_elevacion) == 0L) stop("No hay celdas válidas de elevación dentro de la cuenca.")
# Calcula la elevación mínima y máxima observadas en la cuenca.
elevacion_minima <- min(valores_elevacion)
# Calcula el máximo de elevación dentro del polígono.
elevacion_maxima <- max(valores_elevacion)
# Evita una división por cero si el DEM fuera completamente plano.
if (elevacion_maxima == elevacion_minima) stop("El DEM no tiene rango altitudinal suficiente para calcular una curva hipsométrica.")
# Normaliza cada elevación entre cero y uno para comparar la forma hipsométrica.
elevacion_relativa <- (valores_elevacion - elevacion_minima) / (elevacion_maxima - elevacion_minima)
# Calcula la integral hipsométrica como el promedio de elevación relativa.
integral_hipsometrica <- mean(elevacion_relativa)
# Clasifica el estado erosivo según los límites establecidos en el material de clase.
estado_evolutivo <- if (integral_hipsometrica > 0.60) {
  "Juventud"
} else if (integral_hipsometrica >= 0.30) {
  "Madurez"
} else {
  "Vejez o fase de monadnock"
}

# Genera una secuencia regular de elevación relativa para muestrear la distribución acumulada.
cuantiles_altitud_relativa <- seq(0, 1, length.out = 101)
# Interpola la fracción acumulada correspondiente a elevaciones relativas uniformes.
fraccion_acumulada <- stats::ecdf(elevacion_relativa)(cuantiles_altitud_relativa)
# Construye la tabla del perfil hipsométrico normalizado.
tabla_hipsometrica <- data.frame(
  elevacion_relativa = cuantiles_altitud_relativa,
  fraccion_acumulada = fraccion_acumulada,
  elevacion_msnm = elevacion_minima + cuantiles_altitud_relativa * (elevacion_maxima - elevacion_minima))
# Exporta el perfil en CSV para reproducir la curva con cualquier herramienta.
utils::write.csv(tabla_hipsometrica, archivo_hipsometrico, row.names = FALSE, fileEncoding = "UTF-8")

# Resume los indicadores de pendiente y evolución hipsométrica en una tabla CSV.
tabla_indicadores <- data.frame(
  id_cuenca = id_cuenca_objetivo,
  cuenca = as.character(cuenca$nom_cuenca),
  pendiente_media_pct = pendiente_media,
  pendiente_mediana_pct = pendiente_mediana,
  pendiente_desv_pct = pendiente_desviacion,
  pendiente_min_pct = cuantiles_pendiente[1],
  pendiente_q1_pct = cuantiles_pendiente[2],
  pendiente_q2_pct = cuantiles_pendiente[3],
  pendiente_q3_pct = cuantiles_pendiente[4],
  pendiente_max_pct = cuantiles_pendiente[5],
  elevacion_min_m = elevacion_minima,
  elevacion_max_m = elevacion_maxima,
  integral_hipsometrica = integral_hipsometrica,
  estado_evolutivo = estado_evolutivo,
  clase_relieve_dominante = clase_dominante,
  stringsAsFactors = FALSE)
# Redondea las cifras decimales para facilitar su consulta sin cambiar los cálculos originales.
tabla_indicadores$pendiente_media_pct <- round(tabla_indicadores$pendiente_media_pct, 2)
# Redondea la mediana exportada al formato del informe.
tabla_indicadores$pendiente_mediana_pct <- round(tabla_indicadores$pendiente_mediana_pct, 2)
# Redondea la desviación estándar exportada.
tabla_indicadores$pendiente_desv_pct <- round(tabla_indicadores$pendiente_desv_pct, 2)
# Redondea los cuantiles de pendiente para el resumen reproducible.
tabla_indicadores[c("pendiente_desv_pct", "pendiente_min_pct", "pendiente_q1_pct",
                    "pendiente_q2_pct", "pendiente_q3_pct", "pendiente_max_pct")] <-
  lapply(tabla_indicadores[c("pendiente_desv_pct", "pendiente_min_pct",
                             "pendiente_q1_pct", "pendiente_q2_pct",
                             "pendiente_q3_pct", "pendiente_max_pct")],
         function(x) round(x, 2))
# Redondea las cotas mínima y máxima a metros enteros.
tabla_indicadores$elevacion_min_m <- round(tabla_indicadores$elevacion_min_m, 0)
# Redondea la cota máxima a metros enteros.
tabla_indicadores$elevacion_max_m <- round(tabla_indicadores$elevacion_max_m, 0)
# Redondea la integral hipsométrica a cuatro decimales.
tabla_indicadores$integral_hipsometrica <- round(tabla_indicadores$integral_hipsometrica, 4)

# Une las filas de clases de pendiente con los indicadores generales para exportar una sola tabla.
tabla_exportacion <- cbind(
  data.frame(id_cuenca = id_cuenca_objetivo, cuenca = as.character(cuenca$nom_cuenca), stringsAsFactors = FALSE),
  tabla_relieve,
  data.frame(pendiente_media_pct = tabla_indicadores$pendiente_media_pct,
             integral_hipsometrica = tabla_indicadores$integral_hipsometrica,
             estado_evolutivo = tabla_indicadores$estado_evolutivo,
             stringsAsFactors = FALSE))
# Guarda el análisis de relieve y la integral hipsométrica en formato CSV.
utils::write.csv(tabla_exportacion, archivo_tabla, row.names = FALSE, fileEncoding = "UTF-8")
# Imprime los indicadores principales para revisar el resultado en consola.
print(tabla_indicadores, row.names = FALSE)
# Imprime la distribución de áreas por clase de pendiente.
print(tabla_relieve, row.names = FALSE)

# Convierte los valores de pendiente en tabla espacial para ggplot2.
pendiente_df <- as.data.frame(pendiente_porcentaje, xy = TRUE, na.rm = TRUE)
# Asigna el nombre pendiente_pct a la tercera columna de la tabla ráster.
names(pendiente_df)[3] <- "pendiente_pct"
# Convierte el valor continuo de pendiente a clases para mostrar categorías claras.
pendiente_df$clase <- cut(pendiente_df$pendiente_pct,
  breaks = c(-Inf, 3, 7, 12, 20, 50, Inf),
  labels = c("Plano", "Suave", "Moderado", "Accidentado", "Escarpado", "Muy escarpado"),
  right = FALSE)
# Define una paleta secuencial que identifica de plano a muy escarpado.
paleta_relieve <- c("Plano" = "#D9F0A3", "Suave" = "#78C679", "Moderado" = "#41AB5D",
  "Accidentado" = "#FEEEAA", "Escarpado" = "#FCA55D", "Muy escarpado" = "#A50026")
# Construye el mapa discreto de pendientes dentro de la cuenca.
mapa_pendiente <- ggplot2::ggplot() +
  ggplot2::geom_raster(data = pendiente_df, ggplot2::aes(x = x, y = y, fill = clase)) +
  ggplot2::scale_fill_manual(values = paleta_relieve, name = "Pendiente", drop = FALSE, na.translate = FALSE) +
  ggplot2::geom_sf(data = cuenca, fill = NA, color = "#202020", linewidth = 0.55) +
  ggplot2::coord_sf(crs = sf::st_crs(terra::crs(dem)), datum = NA, expand = FALSE) +
  ggplot2::labs(title = "Pendiente de la cuenca Río Lerma 1", subtitle = "Clasificación geomórfica de pendientes", x = NULL, y = NULL) +
  ggplot2::theme_minimal() +
  ggplot2::theme(panel.grid = ggplot2::element_blank())
# Guarda el mapa de pendientes en resolución suficiente para el documento.
ggplot2::ggsave(file.path(carpeta_figuras, "pendiente_relieve_lerma1.png"), mapa_pendiente, width = 9, height = 8, dpi = 300, bg = "white")

# Construye la curva hipsométrica acumulada solicitada mediante ECDF.
grafica_hipsometrica <- ggplot2::ggplot(data.frame(elevacion_msnm = valores_elevacion), ggplot2::aes(x = elevacion_msnm)) +
  ggplot2::stat_ecdf(color = "#2C6E49", linewidth = 1.1) +
  ggplot2::geom_hline(yintercept = c(0.30, 0.60), linetype = "dashed", color = "grey55") +
  ggplot2::scale_y_continuous(labels = scales::percent_format(accuracy = 1), limits = c(0, 1)) +
  ggplot2::labs(title = "Curva hipsométrica — Río Lerma 1",
    subtitle = paste0("Integral hipsométrica: ", sprintf("%.1f", 100 * integral_hipsometrica), "%; estado interpretado: ", estado_evolutivo),
    x = "Elevación (m s. n. m.)", y = "Fracción acumulada del área") +
  ggplot2::theme_minimal()
# Guarda la curva hipsométrica en PNG para incluirla en el informe.
ggplot2::ggsave(file.path(carpeta_figuras, "curva_hipsometrica_lerma1.png"), grafica_hipsometrica, width = 9, height = 5.5, dpi = 300, bg = "white")

# Formatea cifras con separadores españoles para las filas LaTeX.
formatear_numero <- function(x, digitos = 2) formatC(x, format = "f", digits = digitos, big.mark = ".", decimal.mark = ",")
# Construye las filas de distribución de pendientes para la tabla LaTeX.
filas_relieve <- vapply(seq_len(nrow(tabla_relieve)), function(i) {
  paste0(tabla_relieve$clase[i], " & ", tabla_relieve$intervalo_pct[i], " & ",
         formatear_numero(tabla_relieve$porcentaje_area[i]), " \\\\ \\hline")
}, character(1))
# Construye las filas de indicadores generales que acompañan a las clases.
filas_indicadores <- c(
  paste0("Pendiente media & ", formatear_numero(pendiente_media), "\\% \\\\ \\hline"),
  paste0("Pendiente mediana & ", formatear_numero(pendiente_mediana), "\\% \\\\ \\hline"),
  paste0("Pendiente mínima--máxima & ", formatear_numero(cuantiles_pendiente[1]), "--", formatear_numero(cuantiles_pendiente[5]), "\\% \\\\ \\hline"),
  paste0("Elevación mínima--máxima & ", formatear_numero(elevacion_minima, 0), "--", formatear_numero(elevacion_maxima, 0), " m \\\\ \\hline"),
  paste0("Integral hipsométrica & ", formatear_numero(100 * integral_hipsometrica), "\\% \\\\ \\hline"),
  paste0("Estado evolutivo/erosivo & ", estado_evolutivo, " \\\\ \\hline"))
# Compone las tablas LaTeX de distribución de relieve e indicadores hipsométricos.
lineas_latex <- c(
  "\\begin{table}[H]",
  "\\centering",
  "\\small",
  "\\begin{tabular}{|l|r|r|}",
  "\\hline",
  "\\textbf{Tipo de terreno} & \\textbf{Pendiente (\\%)} & \\textbf{Área aproximada (\\%)} \\\\ \\hline",
  paste0(filas_relieve, collapse = "\n"),
  "\\end{tabular}",
  "\\caption{Distribución de pendientes y clases de relieve de la cuenca Río Lerma 1.}",
  "\\label{tab:pendiente_relieve_lerma1}",
  "\\end{table}",
  "\\begin{table}[H]",
  "\\centering",
  "\\small",
  "\\begin{tabular}{|l|r|}",
  "\\hline",
  "\\textbf{Indicador} & \\textbf{Resultado} \\\\ \\hline",
  paste0(filas_indicadores, collapse = "\n"),
  "\\end{tabular}",
  "\\caption{Resumen estadístico del relieve y el estado hipsométrico de la cuenca Río Lerma 1.}",
  "\\label{tab:resumen_relieve_lerma1}",
  "\\end{table}")
# Escribe las tablas LaTeX que se insertarán en el texto principal.
writeLines(lineas_latex, archivo_tabla_latex, useBytes = TRUE)
