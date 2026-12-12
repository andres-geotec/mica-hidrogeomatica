# Carga sf para leer y reproyectar el límite de la cuenca.
library(sf)
# Carga terra para procesar rásteres y extraer estadísticas zonales.
library(terra)
# Carga ecmwfr para solicitar y descargar productos ERA5-Land del CDS.
library(ecmwfr)
# Carga ggplot2 para crear las gráficas de series temporales.
library(ggplot2)
# Carga tidyr para organizar los flujos mensuales en formato largo.
library(tidyr)

# Fija la raíz del proyecto para resolver rutas de entrada y salida.
setwd("/Users/geotec/school/CentroGeo/MCIG/4cuatri/Hidrogeomatica/proyecto/")
# Lee la variable KEY_CDS del archivo local, que está excluido del control de versiones.
readRenviron("./scripts/.env")
# Obtiene la credencial sin imprimirla en la consola ni incluirla en el script.
cds_key <- Sys.getenv("KEY_CDS")
# Detiene el proceso con un mensaje claro si no se configuró la credencial.
if (!nzchar(cds_key)) stop("Configura KEY_CDS en scripts/.env antes de solicitar ERA5-Land.")
# Registra la credencial en el almacén local que utiliza ecmwfr.
ecmwfr::wf_set_key(key = cds_key)
# Elimina la copia temporal de la variable para reducir su permanencia en memoria.
rm(cds_key)

# Define el año de análisis, siguiendo el ejemplo anual del material de clase.
anio <- "2020"
# Genera los doce meses en el formato de dos dígitos requerido por el CDS.
meses <- sprintf("%02d", 1:12)
# Define la carpeta de archivos intermedios y resultados tabulares.
carpeta_salida <- "./data_procesada"
# Crea la carpeta de salida si todavía no existe.
dir.create(carpeta_salida, showWarnings = FALSE, recursive = TRUE)
# Crea una carpeta separada para la respuesta descargada del CDS.
carpeta_descarga <- file.path(carpeta_salida, paste0("era5_lerma1_", anio))
# Crea la carpeta de descarga sin borrar archivos existentes.
dir.create(carpeta_descarga, showWarnings = FALSE, recursive = TRUE)
# Crea la carpeta de mapas si todavía no existe.
dir.create("./imgs", showWarnings = FALSE, recursive = TRUE)

# Lee la capa de cuencas de la base de datos geográfica del proyecto.
cuencas <- sf::st_read("./data_original/cuencas2020.gpkg", quiet = TRUE)
# Selecciona exclusivamente la cuenca Río Lerma 1 solicitada.
cuenca <- cuencas[cuencas$id_cuenca == 1201, ]
# Comprueba que la clave identifique exactamente un polígono.
if (nrow(cuenca) != 1L) stop("Se esperaba exactamente una cuenca con id_cuenca = 1201.")
# Reproyecta el polígono a coordenadas geográficas para definir el área del CDS.
cuenca_wgs84 <- sf::st_transform(cuenca, 4326)
# Calcula la extensión geográfica del polígono.
limites_wgs84 <- sf::st_bbox(cuenca_wgs84)
# Expande el área a décimas de grado y añade un margen para incluir las celdas limítrofes.
area_cds <- c(ceiling(limites_wgs84[["ymax"]] * 10) / 10 + 0.1, floor(limites_wgs84[["xmin"]] * 10) / 10 - 0.1, floor(limites_wgs84[["ymin"]] * 10) / 10 - 0.1, ceiling(limites_wgs84[["xmax"]] * 10) / 10 + 0.1)

# Define la solicitud de medias mensuales ERA5-Land para radiación y flujos de calor.
solicitud <- list(
  # Indica el conjunto de datos de medias mensuales ERA5-Land.
  dataset_short_name = "reanalysis-era5-land-monthly-means",
  # Solicita el producto de análisis mensual promedio.
  product_type = "monthly_averaged_reanalysis",
  # Pide radiación neta de onda corta, radiación neta de onda larga y flujos H y LE.
  variable = c("surface_net_solar_radiation", "surface_net_thermal_radiation", "surface_sensible_heat_flux", "surface_latent_heat_flux"),
  # Limita la solicitud al año de referencia.
  year = anio,
  # Incluye los doce meses del año.
  month = meses,
  # Usa la hora exigida por el formulario para el promedio mensual.
  time = "00:00",
  # Limita la descarga a un rectángulo cercano a la cuenca, en orden N, W, S, E.
  area = unname(area_cds),
  # Solicita los datos en formato NetCDF.
  data_format = "netcdf",
  # Define el nombre del archivo destino esperado por el CDS.
  target = paste0("era5_land_lerma1_", anio, ".nc")
)

# Busca primero un NetCDF descargado en una ejecución anterior.
archivos_netcdf <- list.files(carpeta_descarga, pattern = "\\.nc$", recursive = TRUE, full.names = TRUE)
# Envía la solicitud autenticada únicamente si todavía no existe un NetCDF local.
if (length(archivos_netcdf) == 0L) {
  # Envía la solicitud y descarga la respuesta en la carpeta intermedia.
  archivo_descargado <- ecmwfr::wf_request(
    # Usa la solicitud ERA5-Land definida arriba.
    request = solicitud,
    # Pide transferir el archivo al terminar el procesamiento del CDS.
    transfer = TRUE,
    # Guarda la respuesta dentro de la carpeta de descarga del proyecto.
    path = carpeta_descarga,
    # Permite hasta treinta minutos para que el CDS prepare el producto.
    time_out = 1800,
    # Consulta el estado del procesamiento cada treinta segundos.
    retry = 30
  )
  # Detiene el análisis si el cliente no produjo un archivo descargado.
  if (length(archivo_descargado) != 1L || !file.exists(archivo_descargado)) stop("La solicitud ERA5-Land no produjo un archivo descargado.")
  # Descomprime la respuesta cuando el CDS la entrega como archivo ZIP.
  if (grepl("\\.zip$", archivo_descargado, ignore.case = TRUE)) utils::unzip(archivo_descargado, exdir = carpeta_descarga)
  # Vuelve a localizar el NetCDF descargado o extraído.
  archivos_netcdf <- list.files(carpeta_descarga, pattern = "\\.nc$", recursive = TRUE, full.names = TRUE)
}
# Exige un único NetCDF para evitar analizar una respuesta ambigua.
if (length(archivos_netcdf) != 1L) stop("Se esperaba exactamente un archivo NetCDF en la respuesta ERA5-Land.")

# Abre el NetCDF como un cubo de capas espaciales y temporales.
era5 <- terra::rast(archivos_netcdf[[1]])
# Obtiene los nombres de las capas recibidas para identificar cada variable.
nombres_capas <- names(era5)
# Encuentra las doce capas mensuales de radiación neta de onda corta.
indices_ssr <- grep("^ssr_", nombres_capas)
# Encuentra las doce capas mensuales de radiación neta de onda larga.
indices_str <- grep("^str_", nombres_capas)
# Encuentra las doce capas mensuales de flujo de calor sensible.
indices_sshf <- grep("^sshf_", nombres_capas)
# Encuentra las doce capas mensuales de flujo de calor latente.
indices_slhf <- grep("^slhf_", nombres_capas)
# Verifica que el producto contenga doce meses de cada una de las cuatro variables.
if (!identical(lengths(list(indices_ssr, indices_str, indices_sshf, indices_slhf)), rep(12L, 4L))) stop("El NetCDF no contiene doce capas para cada variable ssr, str, sshf y slhf.")

# Convierte la acumulación diaria de radiación de J/m²/día a W/m².
ssr_mensual <- era5[[indices_ssr]] / 86400
# Convierte la acumulación diaria de radiación térmica de J/m²/día a W/m².
str_mensual <- era5[[indices_str]] / 86400
# Convierte el flujo sensible de J/m²/día a W/m² e invierte el signo de ECMWF.
H_mensual <- -era5[[indices_sshf]] / 86400
# Convierte el flujo latente de J/m²/día a W/m² e invierte el signo de ECMWF.
LE_mensual <- -era5[[indices_slhf]] / 86400
# Calcula la radiación neta como suma de los componentes netos de onda corta y larga.
Rn_mensual <- ssr_mensual + str_mensual
# Asigna nombres de mes legibles a las capas de radiación neta.
names(Rn_mensual) <- paste0("Rn_", meses)
# Asigna nombres de mes legibles a las capas de calor sensible.
names(H_mensual) <- paste0("H_", meses)
# Asigna nombres de mes legibles a las capas de calor latente.
names(LE_mensual) <- paste0("LE_", meses)

# Convierte la cuenca al CRS del NetCDF para recortar las capas con su geometría.
cuenca_vect <- terra::project(terra::vect(cuenca), terra::crs(era5))
# Recorta un ráster a la extensión y forma exactas de la cuenca.
recortar_cuenca <- function(raster) terra::mask(terra::crop(raster, cuenca_vect), cuenca_vect)
# Conserva los valores de radiación neta únicamente dentro de la cuenca.
Rn_mensual <- recortar_cuenca(Rn_mensual)
# Conserva los valores de calor sensible únicamente dentro de la cuenca.
H_mensual <- recortar_cuenca(H_mensual)
# Conserva los valores de calor latente únicamente dentro de la cuenca.
LE_mensual <- recortar_cuenca(LE_mensual)
# Excluye valores de calor latente demasiado pequeños para evitar razones inestables.
LE_valido <- terra::ifel(LE_mensual < 2, NA, LE_mensual)
# Calcula la razón de Bowen mensual como H dividido por LE válido.
beta_mensual <- H_mensual / LE_valido
# Asigna nombres mensuales a las capas de la razón de Bowen.
names(beta_mensual) <- paste0("Bowen_", meses)

# Calcula la media anual espacial de la radiación neta.
Rn_anual <- terra::app(Rn_mensual, fun = mean, na.rm = TRUE)
# Calcula la media anual espacial del calor sensible.
H_anual <- terra::app(H_mensual, fun = mean, na.rm = TRUE)
# Calcula la media anual espacial del calor latente.
LE_anual <- terra::app(LE_mensual, fun = mean, na.rm = TRUE)
# Calcula la razón de Bowen anual usando los flujos anuales medios.
beta_anual <- H_anual / terra::ifel(LE_anual < 2, NA, LE_anual)
# Asigna nombres descriptivos a los cuatro productos anuales.
names(Rn_anual) <- "Rn_W_m2"
# Asigna nombre descriptivo al producto anual de calor sensible.
names(H_anual) <- "H_W_m2"
# Asigna nombre descriptivo al producto anual de calor latente.
names(LE_anual) <- "LE_W_m2"
# Asigna nombre descriptivo al producto anual de la razón de Bowen.
names(beta_anual) <- "Bowen"

# Guarda el ráster anual de radiación neta en formato GeoTIFF.
terra::writeRaster(Rn_anual, file.path(carpeta_salida, "Rn_anual_cuenca_lerma1.tif"), overwrite = TRUE)
# Guarda el ráster anual de calor sensible en formato GeoTIFF.
terra::writeRaster(H_anual, file.path(carpeta_salida, "H_anual_cuenca_lerma1.tif"), overwrite = TRUE)
# Guarda el ráster anual de calor latente en formato GeoTIFF.
terra::writeRaster(LE_anual, file.path(carpeta_salida, "LE_anual_cuenca_lerma1.tif"), overwrite = TRUE)
# Guarda el ráster anual de la razón de Bowen en formato GeoTIFF.
terra::writeRaster(beta_anual, file.path(carpeta_salida, "Bowen_anual_cuenca_lerma1.tif"), overwrite = TRUE)

# Extrae la media espacial ponderada por la fracción de cada celda dentro de la cuenca.
extraer_media <- function(raster) as.numeric(terra::extract(raster, cuenca_vect, fun = mean, na.rm = TRUE, exact = TRUE)[1, -1, drop = TRUE])
# Crea la secuencia de fechas que representa el primer día de cada mes analizado.
fechas <- seq(as.Date(paste0(anio, "-01-01")), by = "month", length.out = 12)
# Construye la tabla temporal de flujos y Bowen medios dentro de la cuenca.
tabla_mensual <- data.frame(fecha = fechas, Rn_W_m2 = extraer_media(Rn_mensual), H_W_m2 = extraer_media(H_mensual), LE_W_m2 = extraer_media(LE_mensual), Bowen = extraer_media(beta_mensual))
# Calcula el resumen anual de flujos y la razón Bowen a partir de las medias anuales.
tabla_anual <- data.frame(anio = as.integer(anio), Rn_W_m2 = mean(tabla_mensual$Rn_W_m2, na.rm = TRUE), H_W_m2 = mean(tabla_mensual$H_W_m2, na.rm = TRUE), LE_W_m2 = mean(tabla_mensual$LE_W_m2, na.rm = TRUE), Bowen = mean(tabla_mensual$H_W_m2, na.rm = TRUE) / mean(tabla_mensual$LE_W_m2, na.rm = TRUE))
# Redondea los resultados a dos decimales para facilitar su lectura.
tabla_mensual[-1] <- lapply(tabla_mensual[-1], round, digits = 2)
# Redondea las estadísticas anuales a dos decimales.
tabla_anual[-1] <- lapply(tabla_anual[-1], round, digits = 2)
# Escribe la tabla mensual como CSV para análisis posterior.
utils::write.csv(tabla_mensual, file.path(carpeta_salida, paste0("balance_hidroclimatico_mensual_lerma1_", anio, ".csv")), row.names = FALSE)
# Escribe la tabla anual como CSV para documentar los valores medios del período.
utils::write.csv(tabla_anual, file.path(carpeta_salida, paste0("balance_hidroclimatico_anual_lerma1_", anio, ".csv")), row.names = FALSE)
# Imprime en consola el resumen anual calculado para la cuenca.
print(tabla_anual, row.names = FALSE)
# Imprime en consola la serie mensual calculada para la cuenca.
print(tabla_mensual, row.names = FALSE)

# Define una rutina para exportar los cuatro mapas anuales en una imagen compuesta.
guardar_mapa_balance <- function() {
  # Abre un PNG de alta resolución para los mapas anuales.
  grDevices::png(paste0("./imgs/mapas_balance_energia_cuenca_lerma1_", anio,".png"), width = 3000, height = 2400, res = 300)
  # Cierra el dispositivo gráfico incluso si ocurre un error durante el trazado.
  on.exit(grDevices::dev.off(), add = TRUE)
  # Organiza los cuatro mapas en dos filas y dos columnas.
  graphics::par(mfrow = c(2, 2), mar = c(3, 3, 3, 5))
  # Dibuja el mapa anual de radiación neta en W/m².
  terra::plot(Rn_anual, main = paste0("Radiación neta Rn (W/m²), ", anio), col = hcl.colors(100, "Inferno"))
  # Delimita el borde de la cuenca sobre el mapa de radiación neta.
  terra::plot(cuenca_vect, add = TRUE, col = NA, border = "black", lwd = 1.2)
  # Dibuja el mapa anual de calor sensible en W/m².
  terra::plot(H_anual, main = paste0("Calor sensible H (W/m²), ", anio), col = hcl.colors(100, "YlOrRd"))
  # Delimita el borde de la cuenca sobre el mapa de calor sensible.
  terra::plot(cuenca_vect, add = TRUE, col = NA, border = "black", lwd = 1.2)
  # Dibuja el mapa anual de calor latente en W/m².
  terra::plot(LE_anual, main = paste0("Calor latente LE (W/m²), ", anio), col = hcl.colors(100, "YlGnBu"))
  # Delimita el borde de la cuenca sobre el mapa de calor latente.
  terra::plot(cuenca_vect, add = TRUE, col = NA, border = "black", lwd = 1.2)
  # Dibuja el mapa anual de Bowen con un máximo visual de cinco para mejorar la interpretación.
  terra::plot(beta_anual, main = paste0("Razón de Bowen β, ", anio), range = c(0, 5), col = hcl.colors(100, "Inferno"))
  # Delimita el borde de la cuenca sobre el mapa de Bowen.
  terra::plot(cuenca_vect, add = TRUE, col = NA, border = "black", lwd = 1.2)
}
# Ejecuta y guarda la figura compuesta de los cuatro mapas anuales.
guardar_mapa_balance()

# Convierte los datos mensuales de energía a formato largo para graficar cada flujo.
tabla_energia_larga <- tidyr::pivot_longer(tabla_mensual, cols = c("Rn_W_m2", "H_W_m2", "LE_W_m2"), names_to = "flujo", values_to = "W_m2")
# Define nombres legibles para identificar cada componente en la gráfica.
tabla_energia_larga$flujo <- factor(tabla_energia_larga$flujo, levels = c("Rn_W_m2", "H_W_m2", "LE_W_m2"), labels = c("Radiación neta Rn", "Calor sensible H", "Calor latente LE"))
# Crea las series mensuales de energía con paneles independientes por componente.
grafica_flujos <- ggplot2::ggplot(tabla_energia_larga, ggplot2::aes(x = fecha, y = W_m2, color = flujo, group = flujo)) +
  # Une los promedios mensuales para mostrar la variación estacional.
  ggplot2::geom_line(linewidth = 0.8) +
  # Marca cada promedio mensual observado.
  ggplot2::geom_point(size = 2) +
  # Separa los componentes para leer sus magnitudes sin compartir escalas.
  ggplot2::facet_wrap(~ flujo, scales = "free_y", ncol = 1) +
  # Añade títulos y unidades a la figura de flujos.
  ggplot2::labs(title = paste0("Balance de energía superficial, cuenca Río Lerma 1 (", anio, ")"), x = "Mes", y = "Flujo (W/m²)", color = "Componente") +
  # Aplica un tema limpio y legible.
  ggplot2::theme_minimal() +
  # Oculta la leyenda redundante porque cada panel ya identifica su componente.
  ggplot2::theme(legend.position = "none")
# Exporta la gráfica de series mensuales de energía.
ggplot2::ggsave(paste0("./imgs/series_flujos_energia_cuenca_lerma1_", anio, ".png"), grafica_flujos, width = 9, height = 9, dpi = 300, bg = "white")

# Crea la serie mensual de Bowen para identificar períodos secos y húmedos.
grafica_bowen <- ggplot2::ggplot(tabla_mensual, ggplot2::aes(x = fecha, y = Bowen)) +
  # Une los promedios mensuales de la razón de Bowen.
  ggplot2::geom_line(color = "#6A3D9A", linewidth = 0.8) +
  # Marca los valores mensuales de Bowen.
  ggplot2::geom_point(color = "#6A3D9A", size = 2) +
  # Añade líneas guía para las interpretaciones de Bowen menor, igual y mayor que uno.
  ggplot2::geom_hline(yintercept = c(0, 1, 3), linetype = c("solid", "dashed", "dotted"), color = "grey40") +
  # Añade títulos y etiqueta los umbrales de referencia.
  ggplot2::labs(title = paste0("Razón de Bowen mensual, cuenca Río Lerma 1 (", anio, ")"), subtitle = "β < 1: predomina LE; β ≈ 1: partición similar; β > 1: predomina H", x = "Mes", y = "β = H / LE") +
  # Aplica un tema limpio y legible.
  ggplot2::theme_minimal()
# Exporta la gráfica de Bowen mensual.
ggplot2::ggsave(paste0("./imgs/serie_bowen_cuenca_lerma1_", anio, ".png"), grafica_bowen, width = 9, height = 5, dpi = 300, bg = "white")
