# Carga sf para leer, recortar, medir y exportar geometrías vectoriales.
library(sf)
# Carga terra para leer los rásteres D8, calcular pendientes y preparar el sombreado.
library(terra)
# Carga whitebox para extraer cauces y calcular su orden de Strahler.
library(whitebox)
# Carga tmap para producir los mapas temáticos de la red de drenaje.
library(tmap)

# Fija la raíz del proyecto para que las rutas relativas sean reproducibles.
setwd("/Users/geotec/school/CentroGeo/MCIG/4cuatri/Hidrogeomatica/proyecto/")
# Define la carpeta de los insumos y resultados del procesamiento D8.
carpeta_procesada <- "./data_procesada/d8_lerma1"
# Define la carpeta de las figuras que se insertarán en el informe.
carpeta_figuras <- "./img/02-delimitacion"
# Crea la carpeta de figuras si todavía no existe.
dir.create(carpeta_figuras, recursive = TRUE, showWarnings = FALSE)
# Define la ruta de la cuenca hidrológica original.
archivo_cuencas <- "./data_original/cuencas2020.gpkg"
# Define la ruta del DEM acondicionado utilizado para obtener el flujo.
archivo_dem <- file.path(carpeta_procesada, "dem_acondicionado.tif")
# Define la ruta del puntero de dirección D8 con codificación ESRI.
archivo_direccion <- file.path(carpeta_procesada, "direccion_d8_lerma1.tif")
# Define la ruta de la acumulación D8 expresada en celdas contribuyentes.
archivo_acumulacion <- file.path(carpeta_procesada, "acumulacion_d8_lerma1.tif")
# Define el ráster binario de cauces que se generará con el umbral de clase.
archivo_cauces <- file.path(carpeta_procesada, "cauces_d8_umbral100.tif")
# Define el ráster con el orden de Strahler de cada celda de cauce.
archivo_ordenes <- file.path(carpeta_procesada, "ordenes_strahler_d8_lerma1.tif")
# Define el vector de segmentos con su atributo de orden de Strahler.
archivo_red_vector <- file.path(carpeta_procesada, "red_drenaje_strahler_d8_lerma1.shp")
# Define la clave de la cuenca Río Lerma 1.
id_cuenca_objetivo <- 1201
# Define el umbral de acumulación que se aplicará para delinear los cauces.
umbral_celdas <- 100
# Inicializa WhiteboxTools antes de ejecutar sus algoritmos hidrológicos.
whitebox::wbt_init()

# Comprueba que existan el DEM y los rásteres D8 producidos por el flujo anterior.
insumos_requeridos <- c(archivo_dem, archivo_direccion, archivo_acumulacion)
# Detiene el script con una lista explícita si falta algún insumo.
if (any(!file.exists(insumos_requeridos))) stop(paste("Faltan insumos D8:", paste(insumos_requeridos[!file.exists(insumos_requeridos)], collapse = ", ")))
# Comprueba que el GeoPackage de cuencas esté disponible.
if (!file.exists(archivo_cuencas)) stop(paste("No se encontró la capa de cuencas:", archivo_cuencas))
# Lee el límite de cuenca desde el GeoPackage de INEGI.
cuencas <- sf::st_read(archivo_cuencas, quiet = TRUE)
# Selecciona únicamente la cuenca Río Lerma 1.
cuenca <- cuencas[cuencas$id_cuenca == id_cuenca_objetivo, ]
# Verifica que la clave corresponda exactamente a una entidad espacial.
if (nrow(cuenca) != 1L) stop("Se esperaba exactamente una cuenca con id_cuenca = 1201.")
# Calcula el área de la cuenca en kilómetros cuadrados para la densidad de drenaje.
area_cuenca_km2 <- as.numeric(sf::st_area(cuenca)) / 1e6
# Abre el DEM acondicionado utilizado como fondo topográfico.
dem <- terra::rast(archivo_dem)
# Comprueba que el DEM tenga un sistema de coordenadas definido.
if (is.na(terra::crs(dem)) || !nzchar(terra::crs(dem))) stop("El DEM acondicionado no tiene un sistema de coordenadas definido.")
# Transforma el límite de la cuenca al sistema de coordenadas del DEM.
cuenca <- sf::st_transform(cuenca, sf::st_crs(terra::crs(dem)))
# Calcula el área de contribución aproximada asociada a cada celda del umbral.
area_celda_km2 <- prod(terra::res(dem)) / 1e6
# Convierte el umbral de 100 celdas a kilómetros cuadrados de área contribuyente.
area_umbral_km2 <- umbral_celdas * area_celda_km2

# Extrae las celdas de cauce que superan el umbral de acumulación definido.
whitebox::wbt_extract_streams(flow_accum = archivo_acumulacion, output = archivo_cauces, threshold = umbral_celdas)
# Detiene el flujo si Whitebox no generó el ráster binario esperado.
if (!file.exists(archivo_cauces)) stop("Whitebox no generó el ráster binario de cauces.")
# Calcula el orden jerárquico de Strahler usando el puntero D8 ESRI y los cauces extraídos.
whitebox::wbt_strahler_stream_order(d8_pntr = archivo_direccion, streams = archivo_cauces, output = archivo_ordenes, esri_pntr = TRUE)
# Verifica que Whitebox haya creado el ráster de órdenes de Strahler.
if (!file.exists(archivo_ordenes)) stop("Whitebox no generó el ráster de órdenes de Strahler.")
# Vectoriza los segmentos ordenados siguiendo la dirección del flujo D8.
whitebox::wbt_raster_streams_to_vector(streams = archivo_ordenes, d8_pntr = archivo_direccion, output = archivo_red_vector, esri_pntr = TRUE)
# Comprueba que la red vectorial requerida para medir longitudes se haya escrito.
if (!file.exists(archivo_red_vector)) stop("Whitebox no generó la red vectorial de drenaje.")

# Abre el ráster de acumulación para validar la orientación de los segmentos vectoriales.
acumulacion <- terra::rast(archivo_acumulacion)
# Lee el vector de cauces que conserva el orden de Strahler en el campo STRM_VAL.
red_completa <- sf::st_read(archivo_red_vector, quiet = TRUE)
# Asigna al vector el CRS del ráster si Whitebox no escribió la proyección en el shapefile.
if (is.na(sf::st_crs(red_completa))) red_completa <- sf::st_set_crs(red_completa, sf::st_crs(terra::crs(dem)))
# Detiene el análisis si el orden de Strahler no está disponible en la salida de Whitebox.
if (!"STRM_VAL" %in% names(red_completa)) stop("El vector de cauces no contiene el campo STRM_VAL con el orden de Strahler.")
# Recorta las corrientes al límite de la cuenca para medir únicamente los tramos internos.
red <- sf::st_intersection(red_completa, sf::st_geometry(cuenca))
# Extrae las geometrías lineales si el recorte produjo colecciones geométricas.
red <- sf::st_collection_extract(red, "LINESTRING", warn = FALSE)
# Divide las multilíneas en segmentos simples que pueda representar la red dirigida.
red <- sf::st_cast(red, "LINESTRING", warn = FALSE)
# Elimina geometrías vacías que no aportan longitud a la red.
red <- red[!sf::st_is_empty(red), ]
# Detiene el flujo si no se encontraron cauces dentro de la cuenca.
if (nrow(red) == 0L) stop("No se encontraron segmentos de drenaje dentro de la cuenca seleccionada.")
# Mide cada segmento en kilómetros usando el CRS proyectado del DEM.
red$longitud_km <- as.numeric(sf::st_length(red)) / 1000
# Descarta cualquier segmento de longitud nula resultante del recorte espacial.
red <- red[red$longitud_km > 0, ]
# Verifica que los extremos de cada línea permanezcan orientados aguas abajo según la acumulación D8.
inicio_red <- sf::st_as_sf(lwgeom::st_startpoint(sf::st_geometry(red)))
# Verifica los valores de acumulación en el extremo aguas arriba de cada segmento.
acumulacion_inicio <- terra::extract(acumulacion, terra::vect(inicio_red))[, 2]
# Obtiene el extremo aguas abajo de cada segmento vectorial.
fin_red <- sf::st_as_sf(lwgeom::st_endpoint(sf::st_geometry(red)))
# Verifica los valores de acumulación en el extremo aguas abajo de cada segmento.
acumulacion_fin <- terra::extract(acumulacion, terra::vect(fin_red))[, 2]
# Detiene el análisis si la orientación D8 no permite validar los segmentos vectoriales.
if (anyNA(acumulacion_inicio) || anyNA(acumulacion_fin) || any(acumulacion_fin <= acumulacion_inicio)) stop("La orientación de la red vectorial no coincide con la acumulación D8.")

# Suma la longitud de los segmentos vectoriales internos para cada orden de Strahler.
longitud_por_orden <- aggregate(red$longitud_km, by = list(orden = red$STRM_VAL), FUN = sum)
# Asigna un nombre claro a la longitud agregada.
names(longitud_por_orden)[2] <- "longitud_km"
# Cuenta los segmentos vectoriales distintos de cada orden dentro de la cuenca.
segmentos_por_orden <- aggregate(red$FID, by = list(orden = red$STRM_VAL), FUN = function(x) length(unique(x)))
# Asigna un nombre que aclara que se cuentan segmentos/tributarios vectorizados.
names(segmentos_por_orden)[2] <- "n_segmentos"
# Une la longitud y el número de segmentos en una tabla única por orden.
tabla_ordenes <- merge(segmentos_por_orden, longitud_por_orden, by = "orden", all = TRUE)
# Calcula la proporción de longitud aportada por cada orden.
tabla_ordenes$longitud_pct <- 100 * tabla_ordenes$longitud_km / sum(tabla_ordenes$longitud_km)
# Ordena las filas para presentar primero los cauces de menor jerarquía.
tabla_ordenes <- tabla_ordenes[order(tabla_ordenes$orden), ]
# Determina el orden máximo presente en la cuenca.
orden_maximo <- max(tabla_ordenes$orden)
# Suma las longitudes vectoriales para obtener la longitud total de corrientes.
longitud_total_km <- sum(tabla_ordenes$longitud_km)
# Suma los segmentos únicos de todos los órdenes.
numero_segmentos <- length(unique(red$FID))
# Calcula la densidad de drenaje como longitud total dividida por el área de cuenca.
densidad_drenaje_km_km2 <- longitud_total_km / area_cuenca_km2

# Construye una red de grafo dirigida respetando el sentido aguas abajo de las líneas Whitebox.
red_grafo <- sfnetworks::as_sfnetwork(red[, c("FID", "STRM_VAL", "longitud_km")], directed = TRUE)
# Convierte la red espacial a un grafo de igraph para resolver la trayectoria más larga.
grafo <- igraph::as.igraph(red_grafo)
# Comprueba que la red dirigida no contenga ciclos que invaliden una ruta aguas abajo.
if (!igraph::is_dag(grafo)) stop("La red dirigida contiene ciclos; no se puede calcular una trayectoria principal fiable.")
# Obtiene el orden topológico de los nodos, desde aguas arriba hacia aguas abajo.
orden_topologico <- as.integer(igraph::topo_sort(grafo, mode = "out"))
# Obtiene los extremos inicial y final de cada segmento de la red.
extremos_aristas <- igraph::ends(grafo, igraph::E(grafo), names = FALSE)
# Asigna a cada nodo su posición en el orden topológico.
rango_topologico <- integer(igraph::vcount(grafo))
# Guarda las posiciones calculadas para validar el sentido de las aristas.
rango_topologico[orden_topologico] <- seq_along(orden_topologico)
# Detiene el análisis si alguna arista contradice el orden de flujo aguas abajo.
if (any(rango_topologico[extremos_aristas[, 1]] >= rango_topologico[extremos_aristas[, 2]])) stop("El orden topológico no coincide con el sentido de la red.")
# Recupera la longitud en kilómetros de cada segmento del grafo.
pesos_aristas <- igraph::edge_attr(grafo, "longitud_km")
# Inicializa la distancia acumulada para la trayectoria más larga que llega a cada nodo.
distancia_maxima <- numeric(igraph::vcount(grafo))
# Ordena las aristas por la posición topológica de su nodo aguas arriba.
aristas_topologicas <- order(rango_topologico[extremos_aristas[, 1]])
# Propaga la distancia máxima por cada arista para obtener la ruta conectada más larga.
for (i in aristas_topologicas) distancia_maxima[extremos_aristas[i, 2]] <- max(distancia_maxima[extremos_aristas[i, 2]], distancia_maxima[extremos_aristas[i, 1]] + pesos_aristas[i])
# Obtiene la longitud del cauce principal como la trayectoria conectada de mayor longitud.
longitud_cauce_principal_km <- max(distancia_maxima)

# Resume los indicadores principales de la red y la resolución del modelo de elevación.
resumen_red <- data.frame(id_cuenca = id_cuenca_objetivo, cuenca = as.character(cuenca$nom_cuenca), area_km2 = area_cuenca_km2, resolucion_dem_m = terra::res(dem)[1], umbral_celdas = umbral_celdas, area_umbral_km2 = area_umbral_km2, orden_maximo = orden_maximo, numero_segmentos = numero_segmentos, longitud_total_km = longitud_total_km, longitud_cauce_principal_km = longitud_cauce_principal_km, densidad_drenaje_km_km2 = densidad_drenaje_km_km2, stringsAsFactors = FALSE)
# Guarda la distribución por orden para reutilizarla en el informe y otros análisis.
utils::write.csv(tabla_ordenes, file.path(carpeta_procesada, "longitud_por_orden_strahler_d8_lerma1.csv"), row.names = FALSE, fileEncoding = "UTF-8")
# Guarda los indicadores agregados de la red de drenaje de la cuenca.
utils::write.csv(resumen_red, file.path(carpeta_procesada, "resumen_red_drenaje_lerma1.csv"), row.names = FALSE, fileEncoding = "UTF-8")
# Copia la red de salida para evitar que el atributo FID del shapefile colisione con el FID interno del GeoPackage.
red_exportacion <- red
# Renombra la clave del shapefile como identificador de segmento fuente en el GeoPackage.
names(red_exportacion)[names(red_exportacion) == "FID"] <- "id_tramo_fuente"
# Guarda las líneas recortadas y su orden en un GeoPackage con CRS explícito.
sf::st_write(red_exportacion, file.path(carpeta_procesada, "red_drenaje_strahler_lerma1.gpkg"), layer = "segmentos_strahler", delete_dsn = TRUE, quiet = TRUE)
# Imprime el resumen numérico para revisar el análisis al ejecutar el script.
print(resumen_red, row.names = FALSE)
# Imprime la distribución de longitud y segmentos para cada orden de Strahler.
print(tabla_ordenes, row.names = FALSE)

# Formatea las cantidades decimales para las tablas del informe en español.
formatear_numero <- function(x, digitos = 2) formatC(x, format = "f", digits = digitos, big.mark = ".", decimal.mark = ",")
# Construye una fila LaTeX con número de orden, segmentos, longitud y proporción.
filas_tabla <- vapply(seq_len(nrow(tabla_ordenes)), function(i) paste0(tabla_ordenes$orden[i], " & ", tabla_ordenes$n_segmentos[i], " & ", formatear_numero(tabla_ordenes$longitud_km[i]), " & ", formatear_numero(tabla_ordenes$longitud_pct[i]), " \\\\ \\hline"), character(1))
# Añade la fila total que resume la cantidad de tramos y la longitud de la red.
fila_total <- paste0("\\textbf{Total} & \\textbf{", numero_segmentos, "} & \\textbf{", formatear_numero(longitud_total_km), "} & \\textbf{100,00} \\\\ \\hline")
# Prepara el entorno LaTeX para insertar la distribución de longitudes en el documento.
lineas_tabla_latex <- c("\\begin{table}[H]", "\\centering", "\\small", "\\begin{tabular}{|r|r|r|r|}", "\\hline", "\\textbf{Orden Strahler} & \\textbf{Segmentos/tributarios} & \\textbf{Longitud (km)} & \\textbf{Longitud de la red (\\%)} \\\\ \\hline", filas_tabla, fila_total, "\\end{tabular}", "\\caption{Distribución de segmentos y longitud por orden de Strahler en la cuenca Río Lerma 1.}", "\\label{tab:ordenes_strahler_lerma1}", "\\end{table}")
# Escribe la tabla generada en el archivo que se incorpora al informe.
writeLines(lineas_tabla_latex, "./docs/02-delimitacion-red_drenaje-tabla.tex", useBytes = TRUE)

# Calcula la pendiente en radianes requerida para generar el sombreado del relieve.
pendiente <- terra::terrain(dem, v = "slope", unit = "radians")
# Calcula la orientación de las laderas en radianes para el sombreado.
aspecto <- terra::terrain(dem, v = "aspect", unit = "radians")
# Genera el hillshade con iluminación desde el noroeste y elevación solar de 40 grados.
sombreado <- terra::shade(pendiente, aspecto, angle = 40, direction = 315)
# Recorta el sombreado al entorno inmediato de la cuenca para centrar los mapas.
sombreado_mapa <- terra::crop(sombreado, terra::vect(sf::st_buffer(cuenca, dist = 2000)))
# Oculta la leyenda continua del sombreado porque funciona como fondo cartográfico.
leyenda_sombreado <- tmap::tm_legend(show = FALSE)
# Define un dispositivo PNG nativo de macOS para evitar dependencias de Cairo/X11.
dispositivo_png <- function(filename, width, height, units, res, ...) grDevices::png(filename = filename, width = width, height = height, units = units, res = res, type = "quartz")
# Prepara el mapa contextual de la red de drenaje sobre el relieve sombreado.
mapa_red <- tmap::tm_shape(sombreado_mapa) +
  tmap::tm_raster(col.scale = tmap::tm_scale_continuous(values = grDevices::gray.colors(100)), col.legend = leyenda_sombreado) +
  tmap::tm_shape(cuenca) +
  tmap::tm_borders(col = "#202020", lwd = 1.1) +
  tmap::tm_shape(red) +
  tmap::tm_lines(col = "#1878A8", lwd = 0.8) +
  tmap::tm_title("Red de drenaje — Río Lerma 1") +
  tmap::tm_layout(frame = FALSE)
# Exporta el mapa contextual de la red de drenaje en alta resolución.
tmap::tmap_save(mapa_red, filename = file.path(carpeta_figuras, "red_drenaje_d8_lerma1.png"), width = 9, height = 8, units = "in", dpi = 300, device = dispositivo_png)
# Detiene el flujo si el archivo cartográfico no se creó.
if (!file.exists(file.path(carpeta_figuras, "red_drenaje_d8_lerma1.png"))) stop("No se pudo guardar el mapa contextual de la red de drenaje.")

# Convierte el orden numérico a factor para mostrar una leyenda discreta y ordenada.
red$orden_factor <- factor(red$STRM_VAL, levels = seq_len(orden_maximo))
# Define una paleta contrastante que distingue los seis órdenes de cauce.
colores_orden <- c("#9CCAE2", "#4D9BCB", "#246B9E", "#E6B84A", "#E77732", "#A82D2D")
# Construye el mapa de orden Strahler sobre el relieve sombreado de la cuenca.
mapa_ordenes <- tmap::tm_shape(sombreado_mapa) +
  tmap::tm_raster(col.scale = tmap::tm_scale_continuous(values = grDevices::gray.colors(100)), col.legend = leyenda_sombreado) +
  tmap::tm_shape(cuenca) +
  tmap::tm_borders(col = "#202020", lwd = 1.1) +
  tmap::tm_shape(red) +
  tmap::tm_lines(col = "orden_factor", col.scale = tmap::tm_scale_categorical(values = colores_orden), col.legend = tmap::tm_legend(title = "Orden de Strahler"), lwd = 1.0) +
  tmap::tm_title("Jerarquía de drenaje — método de Strahler") +
  tmap::tm_layout(frame = FALSE, legend.outside = TRUE)
# Exporta el mapa categórico de órdenes de drenaje en alta resolución.
tmap::tmap_save(mapa_ordenes, filename = file.path(carpeta_figuras, "ordenes_strahler_d8_lerma1.png"), width = 9, height = 8, units = "in", dpi = 300, device = dispositivo_png)
# Comprueba que el mapa de orden de drenaje esté disponible para el informe.
if (!file.exists(file.path(carpeta_figuras, "ordenes_strahler_d8_lerma1.png"))) stop("No se pudo guardar el mapa de órdenes de Strahler.")
