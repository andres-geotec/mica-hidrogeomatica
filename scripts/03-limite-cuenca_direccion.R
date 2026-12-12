# Carga sf para leer la cuenca y calcular su área y su zona de contexto.
library(sf)
# Carga terra para procesar, recortar, resumir y graficar los rásteres.
library(terra)
# Carga elevatr para descargar el modelo digital de elevación.
library(elevatr)
# Carga ggplot2 para crear mapas y gráficas interpretables.
library(ggplot2)
# Fija la carpeta raíz del proyecto para que las rutas relativas sean estables.
setwd("/Users/geotec/school/CentroGeo/MCIG/4cuatri/Hidrogeomatica/proyecto/")
# Define dónde se guardarán los DEM y resultados intermedios de Whitebox.
carpeta_procesada <- "./data_procesada/d8_lerma1"
# Crea la carpeta de procesamiento si aún no existe.
dir.create(carpeta_procesada, recursive = TRUE, showWarnings = FALSE)
# Define la carpeta de figuras referenciada en el documento del límite de cuenca.
carpeta_figuras <- "./img/03-limite"
# Crea la carpeta de figuras si aún no existe.
dir.create(carpeta_figuras, recursive = TRUE, showWarnings = FALSE)
# Activa WhiteboxTools para ejecutar las operaciones hidrológicas.
whitebox::wbt_init()

# Lee la capa de cuencas de INEGI.
cuencas <- sf::st_read("./data_original/cuencas2020.gpkg", quiet = TRUE)
# Selecciona solo el polígono hidrológico Río Lerma 1.
cuenca <- cuencas[cuencas$id_cuenca == 1201, ]
# Detiene el script si la clave no identifica exactamente una cuenca.
if (nrow(cuenca) != 1L) stop("Se esperaba exactamente una cuenca con id_cuenca = 1201.")
# Define el área real del polígono en kilómetros cuadrados para las estadísticas.
area_cuenca_km2 <- as.numeric(sf::st_area(cuenca)) / 1e6
# Añade un buffer de 10 km para que el flujo que entra a la cuenca tenga terreno aguas arriba.
zona_dem <- sf::st_buffer(cuenca, dist = 10000)
# Define la ruta del DEM con contexto, almacenando el archivo para poder repetir el análisis.
archivo_dem <- file.path(carpeta_procesada, "dem_contexto_lerma1.tif")
# Descarga el DEM del área con buffer solo si aún no existe una copia local.
if (!file.exists(archivo_dem)) {
  # Obtiene elevación a nivel de detalle 10 y conserva el rectángulo de la zona de contexto.
  dem_descargado <- elevatr::get_elev_raster(zona_dem, z = 10, clip = "bbox")
  # Informa claramente si elevatr no pudo devolver los datos de elevación.
  if (is.null(dem_descargado)) stop("No se pudo obtener el DEM de contexto; revisa la conexión.")
  # Convierte el ráster devuelto por elevatr al formato terra.
  dem_descargado <- terra::rast(dem_descargado)
  # Escribe el DEM descargado como GeoTIFF para reutilizarlo en ejecuciones posteriores.
  terra::writeRaster(dem_descargado, archivo_dem, overwrite = TRUE)
}
# Abre el DEM de contexto que será utilizado por Whitebox.
dem <- terra::rast(archivo_dem)
# Comprueba que el DEM tenga proyección métrica para los parámetros y áreas.
if (is.na(terra::crs(dem)) || !nzchar(terra::crs(dem))) stop("El DEM no tiene un sistema de coordenadas definido.")
# Transforma el límite seleccionado al CRS del DEM para recortar las salidas.
cuenca_vect <- terra::project(terra::vect(cuenca), terra::crs(dem))
# Comprueba que exista elevación válida dentro del polígono seleccionado.
dem_cuenca <- terra::mask(terra::crop(dem, cuenca_vect), cuenca_vect)
# Detiene el flujo si no se descargaron celdas del DEM dentro de la cuenca.
if (all(is.na(terra::values(dem_cuenca, mat = FALSE)))) stop("El DEM no contiene celdas válidas dentro de la cuenca.")

# Define el archivo para el DEM tras rellenar celdas sin dato.
dem_sin_vacios <- file.path(carpeta_procesada, "dem_sin_vacios.tif")
# Rellena vacíos del DEM siguiendo la preparación descrita en los materiales de clase.
whitebox::wbt_fill_missing_data(input = archivo_dem, output = dem_sin_vacios)
# Detiene el flujo si Whitebox no generó el ráster esperado.
if (!file.exists(dem_sin_vacios)) stop("Whitebox no generó dem_sin_vacios.tif.")
# Define el archivo para corregir pozos de una sola celda.
dem_sin_pozos <- file.path(carpeta_procesada, "dem_sin_pozos.tif")
# Rellena pozos de una celda antes de crear la red de flujo.
whitebox::wbt_fill_single_cell_pits(dem = dem_sin_vacios, output = dem_sin_pozos)
# Verifica que la corrección de pozos haya producido un archivo.
if (!file.exists(dem_sin_pozos)) stop("Whitebox no generó dem_sin_pozos.tif.")
# Define el archivo del DEM acondicionado mediante breaching de depresiones.
dem_acondicionado <- file.path(carpeta_procesada, "dem_acondicionado.tif")
# Brecha depresiones con distancia 3 y un pequeño incremento para resolver áreas planas, como en clase.
whitebox::wbt_breach_depressions_least_cost(dem = dem_sin_pozos, output = dem_acondicionado, dist = 3, flat_increment = 0.0002)
# Verifica que el DEM acondicionado exista antes de calcular D8.
if (!file.exists(dem_acondicionado)) stop("Whitebox no generó dem_acondicionado.tif.")
# Abre los tres DEM intermedios para comparar el efecto del acondicionamiento.
dem_sin_vacios_r <- terra::rast(dem_sin_vacios)
# Abre el DEM con pozos de una celda corregidos.
dem_sin_pozos_r <- terra::rast(dem_sin_pozos)
# Abre el DEM final con depresiones brechadas.
dem_acondicionado_r <- terra::rast(dem_acondicionado)
# Calcula el cambio de elevación producido al rellenar los vacíos.
cambio_vacios <- dem_sin_vacios_r - dem
# Calcula el cambio de elevación producido al corregir pozos de una celda.
cambio_pozos <- dem_sin_pozos_r - dem_sin_vacios_r
# Calcula el cambio de elevación producido al brechar depresiones.
cambio_brecha <- dem_acondicionado_r - dem_sin_pozos_r
# Oculta las celdas sin cambio para que las modificaciones sean visibles en el diagnóstico.
cambio_pozos_visible <- terra::ifel(cambio_pozos == 0, NA, cambio_pozos)
# Oculta las celdas sin cambio en la etapa de breaching.
cambio_brecha_visible <- terra::ifel(cambio_brecha == 0, NA, cambio_brecha)
# Cuenta las celdas que cambiaron durante el rellenado de vacíos.
celdas_vacios_rellenadas <- sum(terra::values(cambio_vacios, mat = FALSE) != 0, na.rm = TRUE)
# Cuenta las celdas que cambiaron durante la corrección de pozos.
celdas_pozos_corregidas <- sum(terra::values(cambio_pozos, mat = FALSE) != 0, na.rm = TRUE)
# Cuenta las celdas modificadas por el breaching de depresiones.
celdas_brecha <- sum(terra::values(cambio_brecha, mat = FALSE) != 0, na.rm = TRUE)
# Abre el dispositivo PNG para documentar las etapas de acondicionamiento del relieve.
grDevices::png(file.path(carpeta_figuras, "acondicionamiento_dem_d8_lerma1.png"), width = 3000, height = 2200, res = 300)
# Organiza los mapas de diagnóstico en dos filas y dos columnas.
graphics::par(mfrow = c(2, 2), mar = c(3, 3, 3, 5))
# Muestra el DEM descargado que sirve como dato de entrada.
terra::plot(dem, main = "DEM de entrada")
# Anota que el proceso no cambió elevaciones, pues el DEM no tiene vacíos internos que rellenar.
graphics::plot.new()
# Titula el panel de revisión de celdas sin dato.
graphics::title("Relleno de vacíos")
# Explica por qué el relleno de vacíos no produjo diferencias.
graphics::text(0.5, 0.55, "No se detectaron vacíos internos\nque requirieran relleno", cex = 1.1)
# Muestra las elevaciones modificadas al rellenar pozos de una celda.
terra::plot(cambio_pozos_visible, main = "Cambio: pozos de una celda", col = hcl.colors(100, "YlOrRd"))
# Muestra las elevaciones modificadas al brechar depresiones.
terra::plot(cambio_brecha_visible, main = "Cambio: breaching de depresiones", col = hcl.colors(100, "Blue-Red 3"))
# Cierra el dispositivo PNG del diagnóstico de acondicionamiento.
grDevices::dev.off()

# Define la salida ráster de la dirección de flujo D8.
archivo_direccion <- file.path(carpeta_procesada, "direccion_d8_lerma1.tif")
# Calcula el puntero D8 con codificación ESRI para identificar explícitamente sus ocho direcciones.
whitebox::wbt_d8_pointer(dem = dem_acondicionado, output = archivo_direccion, esri_pntr = TRUE)
# Verifica que Whitebox haya creado el ráster de dirección.
if (!file.exists(archivo_direccion)) stop("Whitebox no generó direccion_d8_lerma1.tif.")
# Define la salida ráster de acumulación como número de celdas contribuyentes.
archivo_acumulacion <- file.path(carpeta_procesada, "acumulacion_d8_lerma1.tif")
# Cuenta celdas aguas arriba usando el puntero D8 ESRI calculado anteriormente.
whitebox::wbt_d8_flow_accumulation(input = archivo_direccion, output = archivo_acumulacion, out_type = "cells", log = FALSE, pntr = TRUE, esri_pntr = TRUE)
# Verifica que Whitebox haya creado el ráster de acumulación.
if (!file.exists(archivo_acumulacion)) stop("Whitebox no generó acumulacion_d8_lerma1.tif.")

# Define la salida ráster de los cauces derivados de acumulación.
archivo_cauces <- file.path(carpeta_procesada, "cauces_d8_umbral100.tif")
# Extrae cauces donde al menos 100 celdas contribuyen al flujo, usando el umbral del material de clase.
whitebox::wbt_extract_streams(flow_accum = archivo_acumulacion, output = archivo_cauces, threshold = 100)
# Verifica que Whitebox haya creado la red de cauces.
if (!file.exists(archivo_cauces)) stop("Whitebox no generó cauces_d8_umbral100.tif.")

# Abre en terra el ráster de dirección creado por Whitebox.
direccion <- terra::rast(archivo_direccion)
# Abre en terra el ráster de acumulación creado por Whitebox.
acumulacion <- terra::rast(archivo_acumulacion)
# Abre en terra el ráster binario de cauces extraído con el umbral seleccionado.
cauces <- terra::rast(archivo_cauces)
# Recorta las direcciones al límite de la cuenca para presentarlas en el mapa final.
direccion_cuenca <- terra::mask(terra::crop(direccion, cuenca_vect), cuenca_vect)
# Recorta la acumulación al límite de la cuenca manteniendo los aportes calculados en el buffer.
acumulacion_cuenca <- terra::mask(terra::crop(acumulacion, cuenca_vect), cuenca_vect)
# Recorta los cauces al límite de la cuenca para cartografiar solo los tramos internos.
cauces_cuenca <- terra::mask(terra::crop(cauces, cuenca_vect), cuenca_vect)
# Convierte el fondo cero de la red a NA para que solo se dibujen las celdas de cauce.
cauces_visibles <- terra::ifel(cauces_cuenca == 0, NA, cauces_cuenca)
# Obtiene el tamaño de celda del DEM para describir la resolución y estimar longitudes.
resolucion_m <- terra::res(dem)[1]
# Define el umbral de acumulación aplicado para obtener la red.
umbral_celdas <- 100
# Traduce los códigos ESRI del puntero D8 a las direcciones cardinales y diagonales.
tabla_direcciones <- data.frame(codigo_d8 = c(1, 2, 4, 8, 16, 32, 64, 128), direccion = c("Este", "Sureste", "Sur", "Suroeste", "Oeste", "Noroeste", "Norte", "Noreste"))
# Cuenta cuántas celdas de la cuenca conducen a cada dirección.
frecuencia_direcciones <- as.data.frame(terra::freq(direccion_cuenca, digits = 0))
# Conserva el valor de dirección y el conteo, descartando el identificador de capa.
frecuencia_direcciones <- frecuencia_direcciones[, c("value", "count")]
# Renombra las columnas con etiquetas claras para unir los códigos a su dirección.
names(frecuencia_direcciones) <- c("codigo_d8", "celdas")
# Añade el nombre de la dirección correspondiente a cada código ESRI.
frecuencia_direcciones <- merge(tabla_direcciones, frecuencia_direcciones, by = "codigo_d8", all.x = TRUE)
# Reemplaza con cero las direcciones no observadas en el área de estudio.
frecuencia_direcciones$celdas[is.na(frecuencia_direcciones$celdas)] <- 0
# Calcula el porcentaje de las celdas válidas que fluye en cada dirección.
frecuencia_direcciones$porcentaje <- round(frecuencia_direcciones$celdas / sum(frecuencia_direcciones$celdas) * 100, 2)
# Cuenta las celdas válidas del ráster de acumulación dentro de la cuenca.
acumulacion_valida <- terra::values(acumulacion_cuenca, mat = FALSE)
# Cuenta las celdas marcadas como cauce dentro de la cuenca.
celdas_cauce <- sum(terra::values(cauces_visibles, mat = FALSE) > 0, na.rm = TRUE)
# Aproxima la longitud de cauces multiplicando sus celdas por el tamaño de píxel.
longitud_cauces_km <- celdas_cauce * resolucion_m / 1000
# Resume extensión, elevación, acumulación y red de drenaje en una tabla.
resumen_hidrologico <- data.frame(id_cuenca = 1201, cuenca = "Río Lerma 1", area_km2 = round(area_cuenca_km2, 2), resolucion_dem_m = round(resolucion_m, 2), elevacion_min_m = round(min(terra::values(dem_cuenca), na.rm = TRUE), 2), elevacion_max_m = round(max(terra::values(dem_cuenca), na.rm = TRUE), 2), celdas_vacios_rellenadas = celdas_vacios_rellenadas, celdas_pozos_corregidas = celdas_pozos_corregidas, celdas_brecha = celdas_brecha, acumulacion_max_celdas = max(acumulacion_valida, na.rm = TRUE), umbral_cauces_celdas = umbral_celdas, celdas_cauce = celdas_cauce, longitud_cauces_aprox_km = round(longitud_cauces_km, 2), densidad_drenaje_aprox_km_km2 = round(longitud_cauces_km / area_cuenca_km2, 3))
# Guarda las estadísticas de la cuenca en formato CSV.
utils::write.csv(resumen_hidrologico, file.path(carpeta_procesada, "resumen_d8_lerma1.csv"), row.names = FALSE)
# Guarda la distribución de los ocho códigos de dirección en formato CSV.
utils::write.csv(frecuencia_direcciones, file.path(carpeta_procesada, "frecuencia_direcciones_d8_lerma1.csv"), row.names = FALSE)
# Imprime el resumen del análisis para facilitar su revisión en consola.
print(resumen_hidrologico, row.names = FALSE)
# Imprime la distribución de direcciones D8 para apoyar la interpretación del relieve.
print(frecuencia_direcciones, row.names = FALSE)

# Convierte un SpatRaster de una capa a una tabla para dibujarlo con ggplot2.
raster_a_tabla <- function(raster, nombre) {
  # Conserva coordenadas de celda y valores válidos para crear el mapa.
  tabla <- as.data.frame(raster, xy = TRUE, na.rm = TRUE)
  # Asigna un nombre estable a la columna de valores del ráster.
  names(tabla)[3] <- nombre
  # Devuelve la tabla de coordenadas y valores para la capa.
  tabla
}
# Convierte los códigos D8 a una tabla espacial para su mapa categórico.
tabla_d8 <- raster_a_tabla(direccion_cuenca, "codigo")
# Convierte los valores de acumulación a una escala logarítmica legible.
tabla_acumulacion <- raster_a_tabla(log1p(acumulacion_cuenca), "log_celdas")
# Convierte las celdas de cauce en una tabla para su mapa.
tabla_cauces <- raster_a_tabla(cauces_visibles, "cauce")
# Define una paleta reproducible para los ocho códigos ESRI.
colores_d8 <- c("1" = "#1B9E77", "2" = "#66A61E", "4" = "#A6D854", "8" = "#E6AB02", "16" = "#D95F02", "32" = "#E7298A", "64" = "#7570B3", "128" = "#1F78B4")
# Construye el mapa categórico de direcciones de flujo D8.
mapa_direccion <- ggplot2::ggplot() +
  # Colorea cada celda según su código ESRI de dirección.
  ggplot2::geom_raster(data = tabla_d8, ggplot2::aes(x = x, y = y, fill = factor(codigo))) +
  # Aplica colores discretos y una leyenda con los códigos D8.
  ggplot2::scale_fill_manual(values = colores_d8, name = "Código D8") +
  # Superpone el límite de la cuenca para mostrar el área analizada.
  ggplot2::geom_sf(data = cuenca, fill = NA, color = "black", linewidth = 0.45) +
  # Conserva la proyección espacial y ajusta la extensión a la cuenca.
  ggplot2::coord_sf(crs = sf::st_crs(terra::crs(dem)), datum = NA, expand = FALSE) +
  # Añade un título y unidades geográficas al mapa de direcciones.
  ggplot2::labs(title = "Dirección de flujo D8 — Río Lerma 1", subtitle = "Codificación ESRI; cada código representa una de ocho direcciones", x = NULL, y = NULL) +
  # Usa un tema limpio para facilitar la lectura de la leyenda.
  ggplot2::theme_minimal()
# Exporta el mapa de dirección de flujo a PNG.
ggplot2::ggsave(file.path(carpeta_figuras, "direccion_flujo_d8_lerma1.png"), mapa_direccion, width = 9, height = 8, dpi = 300, bg = "white")

# Construye el mapa de acumulación, usando log(1 + celdas) para destacar los cauces.
mapa_acumulacion <- ggplot2::ggplot() +
  # Colorea las celdas por logaritmo natural de su acumulación aguas arriba.
  ggplot2::geom_raster(data = tabla_acumulacion, ggplot2::aes(x = x, y = y, fill = log_celdas)) +
  # Usa una escala continua de alto contraste para la acumulación.
  ggplot2::scale_fill_viridis_c(name = "ln(1 + celdas)") +
  # Superpone el contorno del área de estudio.
  ggplot2::geom_sf(data = cuenca, fill = NA, color = "white", linewidth = 0.7) +
  # Mantiene el CRS del ráster y enfoca la vista en la cuenca.
  ggplot2::coord_sf(crs = sf::st_crs(terra::crs(dem)), datum = NA, expand = FALSE) +
  # Describe el significado de la acumulación de celdas.
  ggplot2::labs(title = "Acumulación de flujo D8 — Río Lerma 1", subtitle = "Más celdas contribuyentes indican mayor concentración potencial del escurrimiento", x = NULL, y = NULL) +
  # Aplica el tema cartográfico común.
  ggplot2::theme_minimal()
# Exporta el mapa de acumulación de flujo a PNG.
ggplot2::ggsave(file.path(carpeta_figuras, "acumulacion_flujo_d8_lerma1.png"), mapa_acumulacion, width = 9, height = 8, dpi = 300, bg = "white")

# Construye el histograma de acumulación en escala logarítmica para mostrar su distribución sesgada.
grafica_acumulacion <- ggplot2::ggplot(tabla_acumulacion, ggplot2::aes(x = log_celdas)) +
  # Resume el número de celdas de la cuenca según su acumulación de flujo.
  ggplot2::geom_histogram(bins = 50, fill = "#3977A8", color = "white") +
  # Añade títulos y explica la transformación usada en el eje horizontal.
  ggplot2::labs(title = "Distribución de acumulación D8", x = "ln(1 + celdas contribuyentes)", y = "Número de celdas") +
  # Aplica un tema simple a la gráfica de distribución.
  ggplot2::theme_minimal()
# Exporta el histograma de acumulación a PNG.
ggplot2::ggsave(file.path(carpeta_figuras, "distribucion_acumulacion_d8_lerma1.png"), grafica_acumulacion, width = 8, height = 5, dpi = 300, bg = "white")

# Construye el mapa de cauces delineados con el umbral de 100 celdas.
mapa_cauces <- ggplot2::ggplot() +
  # Muestra solo las celdas identificadas como cauce por Whitebox.
  ggplot2::geom_raster(data = tabla_cauces, ggplot2::aes(x = x, y = y), fill = "#1976D2") +
  # Traza el límite de la cuenca sobre la red de cauces.
  ggplot2::geom_sf(data = cuenca, fill = NA, color = "grey20", linewidth = 0.45) +
  # Ajusta la extensión y conserva el sistema de coordenadas del DEM.
  ggplot2::coord_sf(crs = sf::st_crs(terra::crs(dem)), datum = NA, expand = FALSE) +
  # Documenta el umbral usado para extraer la red.
  ggplot2::labs(title = "Red de drenaje derivada con D8 — Río Lerma 1", subtitle = paste0("Umbral: ", umbral_celdas, " celdas contribuyentes; longitud y densidad aproximadas"), x = NULL, y = NULL) +
  # Usa un tema cartográfico limpio.
  ggplot2::theme_minimal()
# Exporta el mapa de cauces a PNG.
ggplot2::ggsave(file.path(carpeta_figuras, "red_drenaje_d8_lerma1.png"), mapa_cauces, width = 9, height = 8, dpi = 300, bg = "white")

# Combina los ocho códigos de dirección, representando las direcciones con mayor frecuencia.
grafica_direcciones <- ggplot2::ggplot(frecuencia_direcciones, ggplot2::aes(x = reorder(direccion, celdas), y = porcentaje)) +
  # Dibuja la frecuencia porcentual de las celdas por dirección D8.
  ggplot2::geom_col(fill = "#3977A8") +
  # Orienta las barras y etiqueta cada categoría cardinal.
  ggplot2::coord_flip() +
  # Añade títulos, nombres de ejes y porcentaje de celdas.
  ggplot2::labs(title = "Distribución de direcciones de flujo D8", x = "Dirección", y = "Celdas válidas (%)") +
  # Aplica un tema simple a la gráfica de frecuencias.
  ggplot2::theme_minimal()
# Guarda la gráfica de frecuencia de direcciones en PNG.
ggplot2::ggsave(file.path(carpeta_figuras, "frecuencia_direcciones_d8_lerma1.png"), grafica_direcciones, width = 8, height = 5, dpi = 300, bg = "white")

# Reúne las tres capas cartográficas en una figura compuesta para el informe.
figura_d8 <- patchwork::wrap_plots(mapa_direccion, mapa_acumulacion, mapa_cauces, nrow = 1) +
  # Añade un título general a la composición de mapas de flujo.
  patchwork::plot_annotation(title = "Dirección y acumulación de flujo en la cuenca Río Lerma 1")
# Exporta la composición para insertar los tres mapas en el documento.
ggplot2::ggsave(file.path(carpeta_figuras, "mapas_direccion_acumulacion_d8_lerma1.png"), figura_d8, width = 18, height = 7, dpi = 300, bg = "white")
