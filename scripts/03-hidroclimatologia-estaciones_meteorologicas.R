# Carga sf para recortar municipios, medir distancias y crear el mapa de estaciones.
library(sf)
# Carga rvest para extraer las estaciones de los catálogos HTML del SMN.
library(rvest)
# Carga stringr para limpiar nombres, reconocer campos y preparar las URL.
library(stringr)
# Carga ggplot2 para elaborar el mapa de distribución de estaciones.
library(ggplot2)
# Carga zoo para interpolar faltantes de las series mensuales por calendario.
library(zoo)
# Fija la carpeta raíz del proyecto para que las rutas relativas sean estables.
setwd("/Users/geotec/school/CentroGeo/MCIG/4cuatri/Hidrogeomatica/proyecto/")
# Define el área de trabajo, los archivos originales descargados y las salidas procesadas.
carpeta_procesada <- "./data_procesada/smn_lerma1"
# Define el subdirectorio donde se conservará una copia de cada archivo mensual del SMN.
carpeta_originales <- file.path(carpeta_procesada, "mensuales_originales")
# Define el subdirectorio para organizar los archivos originales por clave estatal del SMN.
carpeta_figuras <- "./img/03-hidroclimatologia"
# Crea los directorios de resultados si todavía no existen.
dir.create(carpeta_procesada, recursive = TRUE, showWarnings = FALSE)
# Crea el directorio de descargas originales si todavía no existe.
dir.create(carpeta_originales, recursive = TRUE, showWarnings = FALSE)
# Crea el directorio de mapas si todavía no existe.
dir.create(carpeta_figuras, recursive = TRUE, showWarnings = FALSE)
# Aumenta el tiempo máximo de espera para las descargas del sitio del SMN.
options(timeout = max(300, getOption("timeout")))

# Lee la capa municipal de INEGI para acotar la búsqueda de estaciones.
municipios <- sf::st_read("./data_original/municipios2020.gpkg", quiet = TRUE)
# Lee la capa de cuencas de INEGI para seleccionar Río Lerma 1.
cuencas <- sf::st_read("./data_original/cuencas2020.gpkg", quiet = TRUE)
# Selecciona exclusivamente el polígono con id_cuenca igual a 1201.
cuenca <- cuencas[cuencas$id_cuenca == 1201, ]
# Detiene el análisis si la clave no identifica exactamente una cuenca.
if (nrow(cuenca) != 1L) stop("Se esperaba exactamente una cuenca con id_cuenca = 1201.")
# Repara geometrías inválidas de la cuenca antes de crear el buffer de búsqueda.
cuenca <- sf::st_make_valid(cuenca)
# Proyecta el polígono a UTM 14N para medir distancias en metros.
cuenca_utm <- sf::st_transform(cuenca, 32614)
# Define el radio de búsqueda alrededor del límite de la cuenca, en metros.
radio_busqueda_m <- 50000
# Crea un buffer de 50 km que delimita el área para localizar estaciones candidatas.
buffer_busqueda <- sf::st_buffer(cuenca_utm, dist = radio_busqueda_m)
# Repara las geometrías municipales para evitar errores en las intersecciones espaciales.
municipios_utm <- sf::st_transform(sf::st_make_valid(municipios), 32614)
# Identifica los municipios que intersectan la cuenca o su buffer de búsqueda.
municipios_candidatos <- lengths(sf::st_intersects(municipios_utm, buffer_busqueda)) > 0
# Conserva los nombres de entidad y municipio necesarios para cruzar con los catálogos del SMN.
municipios_candidatos <- sf::st_drop_geometry(municipios_utm[municipios_candidatos, c("nom_ent", "nom_mun")])
# Normaliza textos para comparar nombres con diferencias de mayúsculas, acentos o puntuación.
normalizar_texto <- function(texto) {
  # Translitera caracteres acentuados y elimina espacios y signos para hacer la comparación.
  texto_ascii <- iconv(as.character(texto), from = "UTF-8", to = "ASCII//TRANSLIT")
  # Devuelve una clave minúscula sin caracteres que puedan variar entre fuentes.
  stringr::str_replace_all(stringr::str_to_lower(stringr::str_squish(texto_ascii)), "[^a-z0-9]", "")
}
# Define la equivalencia entre los nombres de entidad de INEGI y las claves de catálogo del SMN.
claves_estado <- c("Ciudad de México" = "df", "Guerrero" = "gro", "Hidalgo" = "hgo", "México" = "mex", "Michoacán de Ocampo" = "mich", "Morelos" = "mor")
# Obtiene las entidades presentes en el buffer y limita la consulta a sus catálogos.
entidades_busqueda <- unique(as.character(municipios_candidatos$nom_ent))
# Verifica que cada entidad próxima a la cuenca tenga una clave conocida del SMN.
entidades_sin_clave <- setdiff(entidades_busqueda, names(claves_estado))
# Detiene el proceso si una entidad del área no puede vincularse con el catálogo estatal del SMN.
if (length(entidades_sin_clave) > 0L) stop(paste("Falta asociar clave SMN para:", paste(entidades_sin_clave, collapse = ", ")))
# Conserva en el orden de la lista solo las claves estatales necesarias para el área de búsqueda.
claves_estado <- claves_estado[names(claves_estado) %in% entidades_busqueda]
# Define la página oficial desde la que se enlazan los catálogos estatales del SMN.
url_catalogo_estatal <- "https://smn.conagua.gob.mx/es/climatologia/informacion-climatologica/normales-climatologicas-por-estado"
# Descarga la página de selección de estados usando rvest.
pagina_estados <- rvest::read_html(url_catalogo_estatal)
# Extrae las opciones estatales disponibles en la página principal.
opciones_estado <- rvest::html_attr(rvest::html_elements(pagina_estados, "option"), "value")
# Recupera las claves estatales incluidas en las URL de las opciones.
claves_disponibles <- stringr::str_match(opciones_estado, "estado=([^&]+)")[, 2]
# Detiene el proceso si el sitio dejó de publicar alguna clave estatal requerida.
if (!all(unname(claves_estado) %in% claves_disponibles)) stop("El catálogo estatal del SMN no contiene todas las claves requeridas.")
# Define la dirección base de los catálogos con las estaciones y sus enlaces mensuales.
url_catalogos <- "https://smn.conagua.gob.mx/tools/RESOURCES/Normales_Climatologicas/catalogo/cat_"
# Define la expresión para reconocer las claves de estación escritas con cuatro o cinco dígitos.
patron_clave_estacion <- "^[0-9]{4,5}$"
# Prepara una lista vacía para reunir estaciones candidatas de las entidades cercanas.
catalogos_estaciones <- vector("list", length(claves_estado))
# Asigna nombres a los elementos de la lista para conservar la clave de cada entidad.
names(catalogos_estaciones) <- unname(claves_estado)
# Recorre los catálogos de las entidades que intersectan el buffer de búsqueda.
for (i in seq_along(claves_estado)) {
  # Obtiene el nombre oficial de la entidad y la clave usada por el SMN.
  entidad_actual <- names(claves_estado)[i]
  # Obtiene la clave corta del estado para construir las rutas del catálogo.
  clave_actual <- unname(claves_estado[i])
  # Construye la URL del catálogo HTML estatal.
  url_actual <- paste0(url_catalogos, clave_actual, ".html")
  # Descarga el catálogo estatal para extraer sus filas y enlaces.
  pagina_catalogo <- rvest::read_html(url_actual)
  # Convierte las tablas HTML a data frames y verifica que exista una tabla de estaciones.
  tablas_catalogo <- rvest::html_table(pagina_catalogo, fill = TRUE)
  # Detiene el proceso si el catálogo dejó de incluir su tabla de estaciones.
  if (length(tablas_catalogo) == 0L) stop(paste("No se encontró la tabla de estaciones en", url_actual))
  # Conserva la primera tabla que contiene clave, nombre, municipio y situación de estación.
  tabla_catalogo <- as.data.frame(tablas_catalogo[[1]], stringsAsFactors = FALSE)
  # Selecciona las filas de estaciones y descarta las dos filas de encabezados del sitio.
  filas_estacion <- stringr::str_detect(stringr::str_trim(as.character(tabla_catalogo[[1]])), patron_clave_estacion)
  # Obtiene las claves de estación publicadas como enlaces a archivos mensuales.
  enlaces_mensuales <- rvest::html_attr(rvest::html_elements(pagina_catalogo, "a[href*='Mensuales']"), "href")
  # Extrae las claves que aparecen en los nombres de los archivos mensuales enlazados.
  claves_mensuales <- stringr::str_match(enlaces_mensuales, "mes([0-9]{4,5})\\.txt")[, 2]
  # Rellena con ceros a la izquierda para que las claves de cuatro dígitos coincidan con el archivo.
  claves_mensuales <- stringr::str_pad(claves_mensuales[!is.na(claves_mensuales)], width = 5, side = "left", pad = "0")
  # Construye las claves normalizadas de todas las estaciones visibles en la tabla.
  claves_tabla <- stringr::str_pad(stringr::str_trim(as.character(tabla_catalogo[[1]][filas_estacion])), width = 5, side = "left", pad = "0")
  # Conserva estaciones cuyo municipio intersecta el buffer y que cuentan con archivo mensual.
  filas_candidatas <- which(filas_estacion)[
    normalizar_texto(tabla_catalogo[[3]][filas_estacion]) %in%
      normalizar_texto(municipios_candidatos$nom_mun[municipios_candidatos$nom_ent == entidad_actual]) &
      claves_tabla %in% claves_mensuales
  ]
  # Registra las estaciones candidatas con campos de catálogo y su clave estatal.
  catalogos_estaciones[[i]] <- data.frame(
    nsta = claves_tabla[match(filas_candidatas, which(filas_estacion))],
    nombre = stringr::str_squish(as.character(tabla_catalogo[[2]][filas_candidatas])),
    municipio = stringr::str_squish(as.character(tabla_catalogo[[3]][filas_candidatas])),
    situacion = stringr::str_squish(as.character(tabla_catalogo[[4]][filas_candidatas])),
    entidad = entidad_actual,
    clave_estado = clave_actual,
    stringsAsFactors = FALSE
  )
  # Informa cuántas estaciones de esta entidad cumplen el filtro municipal y tienen archivo mensual.
  message(sprintf("%s: %d estaciones candidatas", entidad_actual, nrow(catalogos_estaciones[[i]])))
}
# Une las estaciones candidatas de las entidades cercanas en una sola tabla.
catalogo_candidatas <- do.call(rbind, catalogos_estaciones)
# Detiene el proceso si la consulta no identificó estaciones descargables en el buffer.
if (is.null(catalogo_candidatas) || nrow(catalogo_candidatas) == 0L) stop("No se encontraron estaciones candidatas con archivo mensual en el buffer de búsqueda.")
# Elimina registros repetidos si el sitio incluyó una clave en más de una fila.
catalogo_candidatas <- catalogo_candidatas[!duplicated(catalogo_candidatas$nsta), , drop = FALSE]
# Define el URL base de los archivos de estadística mensual del SMN.
url_mensuales <- "https://smn.conagua.gob.mx/tools/RESOURCES/Normales_Climatologicas/Mensuales"
# Valida que un archivo local contenga la cabecera de identificación de una estación SMN.
archivo_mensual_valido <- function(ruta) {
  # Rechaza archivos que no existen o tienen tamaño cero.
  if (!file.exists(ruta) || is.na(file.info(ruta)$size) || file.info(ruta)$size == 0) return(FALSE)
  # Lee solo el encabezado para comprobar que la descarga sea un archivo mensual y no una página de error.
  lineas_iniciales <- readLines(ruta, n = 30, warn = FALSE, encoding = "UTF-8")
  # Devuelve TRUE únicamente si el encabezado incluye el campo de número de estación.
  any(stringr::str_detect(lineas_iniciales, stringr::regex("^\\s*ESTACI[ÓO]N\\s*:", ignore_case = TRUE)))
}
# Prepara el subdirectorio estatal donde se almacenarán los archivos originales.
for (clave_actual in unique(catalogo_candidatas$clave_estado)) {
  # Crea el directorio estatal si todavía no existe.
  dir.create(file.path(carpeta_originales, clave_actual), recursive = TRUE, showWarnings = FALSE)
}
# Reserva una tabla para registrar cada intento de descarga y su resultado.
manifiesto_descargas <- data.frame(nsta = catalogo_candidatas$nsta, entidad = catalogo_candidatas$entidad, url = NA_character_, archivo = NA_character_, estado = NA_character_, detalle = NA_character_, stringsAsFactors = FALSE)
# Recorre las estaciones candidatas para descargar o reutilizar cada archivo mensual.
for (i in seq_len(nrow(catalogo_candidatas))) {
  # Informa periódicamente el avance del proceso de descargas.
  if (i == 1L || i %% 25L == 0L || i == nrow(catalogo_candidatas)) message(sprintf("Revisando archivos mensuales: %d de %d", i, nrow(catalogo_candidatas)))
  # Obtiene los datos de identificación de la estación actual.
  estacion_actual <- catalogo_candidatas[i, ]
  # Construye la URL del archivo mensual con la clave estatal y el número de estación.
  url_actual <- paste0(url_mensuales, "/", estacion_actual$clave_estado, "/mes", estacion_actual$nsta, ".txt")
  # Define la ruta local organizada por clave estatal y número de estación.
  ruta_local <- file.path(carpeta_originales, estacion_actual$clave_estado, paste0("mes", estacion_actual$nsta, ".txt"))
  # Registra las rutas de origen y destino en el manifiesto.
  manifiesto_descargas$url[i] <- url_actual
  # Guarda el nombre local que permitirá reproducir y revisar la descarga.
  manifiesto_descargas$archivo[i] <- ruta_local
  # Reutiliza una descarga local válida para no volver a consultar el servidor.
  if (archivo_mensual_valido(ruta_local)) {
    # Registra que el archivo ya existía y pasó la validación del encabezado.
    manifiesto_descargas$estado[i] <- "reutilizado"
    # Registra que no fue necesaria una nueva descarga.
    manifiesto_descargas$detalle[i] <- "Archivo local válido"
  } else {
    # Elimina únicamente un archivo previo incompleto o inválido de esta estación.
    if (file.exists(ruta_local)) file.remove(ruta_local)
    # Intenta descargar con download.file y valida que el contenido corresponda a una estación.
    error_descarga <- tryCatch({
      # Descarga el archivo binario para conservar íntegra la codificación de texto del SMN.
      codigo_descarga <- utils::download.file(url_actual, destfile = ruta_local, mode = "wb", quiet = TRUE, method = "libcurl")
      # Detiene esta descarga si download.file devuelve un código distinto de cero.
      if (codigo_descarga != 0) stop(paste("download.file devolvió el código", codigo_descarga))
      # Rechaza una respuesta vacía o que no contenga el encabezado de estación esperado.
      if (!archivo_mensual_valido(ruta_local)) stop("La respuesta no contiene un archivo mensual SMN válido.")
      # Devuelve NULL cuando la descarga termina y el encabezado se valida correctamente.
      NULL
    }, error = function(error) {
      # Devuelve el motivo concreto para registrarlo y comunicarlo sin ocultar el fallo.
      conditionMessage(error)
    })
    # Registra el resultado de la descarga o el error producido por la URL.
    if (is.null(error_descarga)) {
      # Marca el archivo recién descargado como disponible.
      manifiesto_descargas$estado[i] <- "descargado"
      # Deja constancia de que el encabezado fue validado.
      manifiesto_descargas$detalle[i] <- "Descarga y encabezado validados"
    } else {
      # Elimina únicamente el archivo parcial o inválido de esta estación.
      if (file.exists(ruta_local)) file.remove(ruta_local)
      # Marca la descarga como fallida para excluirla del procesamiento.
      manifiesto_descargas$estado[i] <- "fallido"
      # Conserva el mensaje original de error para que se pueda investigar o reintentar.
      manifiesto_descargas$detalle[i] <- error_descarga
      # Informa de forma explícita cada estación cuyo archivo no se pudo descargar.
      message(sprintf("No se descargó la estación %s (%s): %s", estacion_actual$nsta, estacion_actual$entidad, error_descarga))
    }
    # Espera un intervalo aleatorio para reducir la frecuencia de solicitudes al servidor.
    Sys.sleep(stats::runif(1, min = 1, max = 1.5))
  }
}
# Guarda el manifiesto para documentar qué archivos se descargaron, reutilizaron o no estuvieron disponibles.
utils::write.csv(manifiesto_descargas, file.path(carpeta_procesada, "manifiesto_descargas_smn_lerma1.csv"), row.names = FALSE, fileEncoding = "UTF-8")
# Conserva solo las estaciones con archivos mensuales descargados o previamente validados.
descargas_validas <- manifiesto_descargas$estado %in% c("descargado", "reutilizado")
# Detiene el proceso si no hay archivos mensuales válidos que puedan procesarse.
if (!any(descargas_validas)) stop("No se obtuvo ningún archivo mensual válido; consulta el manifiesto de descargas.")
# Advierte si algunas estaciones no pudieron descargarse y señala el manifiesto con sus errores.
if (any(manifiesto_descargas$estado == "fallido")) warning("Algunas estaciones no se descargaron; revisa manifiesto_descargas_smn_lerma1.csv.", call. = FALSE)
# Define los ocho campos climatológicos que aparecen en los archivos mensuales del SMN.
campos_climaticos <- c(
  lluvia_max_24h_mm = "LLUVIA MÁXIMA 24 H.",
  lluvia_mensual_mm = "LLUVIA TOTAL MENSUAL",
  evaporacion_mensual_mm = "EVAPORACIÓN MENSUAL",
  temp_max_promedio_c = "TEMPERATURA MÁXIMA PROMEDIO",
  temp_max_extrema_c = "TEMPERATURA MÁXIMA EXTREMA",
  temp_min_promedio_c = "TEMPERATURA MÍNIMA PROMEDIO",
  temp_min_extrema_c = "TEMPERATURA MÍNIMA EXTREMA",
  temp_media_mensual_c = "TEMPERATURA MEDIA MENSUAL"
)
# Define los nombres de los meses tal como los maneja el material de estructuración de clase.
meses <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
# Extrae el contenido de un campo de identificación del encabezado de una estación.
extraer_metadato <- function(lineas, etiqueta) {
  # Encuentra la primera línea cuyo nombre de campo coincide con la etiqueta solicitada.
  indice <- which(stringr::str_detect(lineas, stringr::regex(paste0("^\\s*", etiqueta, "\\s*:"), ignore_case = TRUE)))
  # Devuelve NA si el archivo no contiene el campo de metadatos esperado.
  if (length(indice) == 0L) return(NA_character_)
  # Extrae el texto posterior a los dos puntos sin conservar unidades ni espacios exteriores.
  valor <- stringr::str_match(lineas[indice[1]], ":\\s*(.*?)\\s*$")[1, 2]
  # Devuelve el valor limpio del encabezado.
  stringr::str_trim(valor)
}
# Convierte un valor de coordenada o elevación del encabezado a número.
extraer_numero <- function(texto) {
  # Reconoce el primer número con signo y parte decimal si está presente.
  numero <- stringr::str_extract(texto, "[-+]?[0-9]+(?:\\.[0-9]+)?")
  # Devuelve NA cuando el campo no contenía un número interpretable.
  if (is.na(numero)) return(NA_real_)
  # Convierte la representación decimal del SMN a un valor numérico.
  as.numeric(numero)
}
# Convierte una línea de un año a sus doce valores mensuales numéricos.
parsear_fila_mensual <- function(linea, archivo, campo) {
  # Divide la fila por tabuladores para conservar las columnas mensuales vacías.
  partes <- strsplit(linea, "\t", fixed = TRUE)[[1]]
  # Completa una fila corta con campos vacíos antes de extraer año y meses.
  partes <- c(partes, rep("", max(0L, 13L - length(partes))))
  # Obtiene el año reportado en la primera columna.
  anio <- suppressWarnings(as.integer(stringr::str_trim(partes[1])))
  # Detiene el procesamiento si una línea reconocida como año no contiene un año válido.
  if (is.na(anio)) stop(sprintf("Año no válido en %s, campo %s: %s", archivo, campo, linea))
  # Recupera las doce celdas que corresponden a enero-diciembre.
  valores_texto <- stringr::str_trim(partes[2:13])
  # Marca las representaciones textuales de dato ausente como NA.
  valores_texto[stringr::str_to_upper(valores_texto) %in% c("", "-", "NA", "N/A", "NULO", "S/D")] <- NA_character_
  # Normaliza la coma decimal por si el archivo contiene un valor con formato local.
  valores_texto <- stringr::str_replace_all(valores_texto, ",", ".")
  # Valida que los valores mensuales restantes sean numéricos antes de convertirlos.
  valores_numericos <- stringr::str_detect(valores_texto, "^[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)$")
  # Detiene el procesamiento ante tokens mensuales desconocidos para no convertirlos silenciosamente.
  if (any(!is.na(valores_texto) & !valores_numericos)) stop(sprintf("Valor mensual no numérico en %s, campo %s, año %s.", archivo, campo, anio))
  # Convierte los doce valores mensuales, manteniendo los faltantes como NA.
  valores <- rep(NA_real_, 12)
  # Convierte únicamente las celdas mensuales que pasaron la validación numérica.
  valores[!is.na(valores_texto)] <- as.numeric(valores_texto[!is.na(valores_texto)])
  # Devuelve el año y la fila de valores mensuales en una estructura uniforme.
  list(anio = anio, valores = valores)
}
# Extrae una variable climatológica mensual de un bloque de texto del SMN.
extraer_campo_mensual <- function(lineas, titulo, nombre_campo, archivo) {
  # Normaliza todas las líneas y títulos para encontrar el encabezado sin depender de acentos.
  lineas_normalizadas <- normalizar_texto(lineas)
  # Localiza la línea del título de la variable en el archivo descargado.
  indice_titulo <- which(lineas_normalizadas == normalizar_texto(titulo))
  # Devuelve NULL cuando el archivo de la estación no reporta este campo.
  if (length(indice_titulo) == 0L) return(NULL)
  # Usa la primera aparición del título como inicio de la tabla mensual.
  inicio <- indice_titulo[1]
  # Identifica el siguiente título climatológico para no mezclar tablas consecutivas.
  siguientes_titulos <- which(seq_along(lineas_normalizadas) > inicio & lineas_normalizadas %in% normalizar_texto(unname(campos_climaticos)))
  # Define el final del bloque como la línea anterior al siguiente campo o el final del archivo.
  fin <- if (length(siguientes_titulos) > 0L) min(siguientes_titulos) - 1L else length(lineas)
  # Obtiene las líneas del bloque posterior al título actual.
  bloque <- lineas[seq.int(inicio + 1L, fin)]
  # Selecciona las filas que comienzan con un año de cuatro dígitos.
  filas_anuales <- bloque[stringr::str_detect(bloque, "^\\s*[0-9]{4}(\\t|\\s)")]
  # Devuelve NULL si el campo existe como encabezado pero no contiene años mensuales.
  if (length(filas_anuales) == 0L) return(NULL)
  # Parsea cada fila anual conservando los valores vacíos por mes.
  filas_parseadas <- lapply(filas_anuales, parsear_fila_mensual, archivo = archivo, campo = nombre_campo)
  # Reúne los años reportados en el orden original del archivo.
  anios <- vapply(filas_parseadas, `[[`, integer(1), "anio")
  # Reúne las doce columnas mensuales de todos los años en una matriz.
  valores <- do.call(rbind, lapply(filas_parseadas, `[[`, "valores"))
  # Convierte la matriz anual a registros año-mes y nombra el campo de salida.
  data.frame(yr = rep(anios, each = 12), mth = rep(meses, times = length(anios)), valor = as.vector(t(valores)), stringsAsFactors = FALSE)
}
# Lee los metadatos y estructura todas las variables mensuales de una estación.
procesar_archivo_estacion <- function(ruta, nsta, entidad, nombre_catalogo, municipio_catalogo, situacion_catalogo) {
  # Lee el archivo mensual del SMN como líneas de texto en UTF-8.
  lineas <- readLines(ruta, warn = FALSE, encoding = "UTF-8")
  # Extrae la clave de estación escrita dentro del encabezado del archivo.
  clave_archivo <- stringr::str_extract(extraer_metadato(lineas, "ESTACI[ÓO]N"), "[0-9]{4,5}")
  # Completa la clave de estación con ceros a la izquierda para conservar su formato de cinco dígitos.
  clave_archivo <- stringr::str_pad(clave_archivo, width = 5, side = "left", pad = "0")
  # Detiene el proceso si la clave del archivo no corresponde a la estación solicitada.
  if (is.na(clave_archivo) || clave_archivo != nsta) stop(sprintf("La clave del archivo %s no coincide con la estación %s.", ruta, nsta))
  # Extrae latitud, longitud y altitud de los metadatos del archivo mensual.
  latitud <- extraer_numero(extraer_metadato(lineas, "LATITUD"))
  # Extrae la longitud de la estación en grados decimales.
  longitud <- extraer_numero(extraer_metadato(lineas, "LONGITUD"))
  # Extrae la altitud de la estación en metros sobre el nivel del mar.
  altitud <- extraer_numero(extraer_metadato(lineas, "ALTITUD"))
  # Extrae todas las variables climatológicas encontradas en el archivo.
  campos_estacion <- lapply(names(campos_climaticos), function(nombre_campo) {
    # Obtiene la serie mensual del campo actual usando el título original publicado por el SMN.
    serie_campo <- extraer_campo_mensual(lineas, campos_climaticos[[nombre_campo]], nombre_campo, ruta)
    # Devuelve NULL si esta variable no está incluida en el archivo de la estación.
    if (is.null(serie_campo)) return(NULL)
    # Renombra la columna de valores con el nombre claro y estable del CSV.
    names(serie_campo)[3] <- nombre_campo
    # Devuelve la tabla de año, mes y variable para integrar con las otras series.
    serie_campo
  })
  # Descarta los campos que no están presentes en el archivo de la estación.
  campos_estacion <- Filter(Negate(is.null), campos_estacion)
  # Detiene el proceso si el archivo no contiene ninguna de las variables mensuales esperadas.
  if (length(campos_estacion) == 0L) stop(sprintf("No se encontraron variables climatológicas en %s.", ruta))
  # Combina todas las variables por año y mes, conservando registros faltantes.
  serie <- Reduce(function(x, y) merge(x, y, by = c("yr", "mth"), all = TRUE, sort = FALSE), campos_estacion)
  # Agrega columnas NA para variables no reportadas en esta estación y conserva el esquema común.
  for (nombre_campo in names(campos_climaticos)) {
    # Crea como faltante la variable ausente para mantener el mismo formato en todos los archivos.
    if (!nombre_campo %in% names(serie)) serie[[nombre_campo]] <- NA_real_
  }
  # Ordena los datos cronológicamente por año y calendario mensual.
  serie <- serie[order(serie$yr, match(serie$mth, meses)), , drop = FALSE]
  # Añade los metadatos y datos espaciales a cada registro mensual.
  serie$nsta <- nsta
  # Añade el nombre de la estación tomado del catálogo del SMN.
  serie$nombre <- nombre_catalogo
  # Añade la entidad federativa de la estación.
  serie$entidad <- entidad
  # Añade el municipio de la estación tomado del catálogo del SMN.
  serie$municipio <- municipio_catalogo
  # Añade la situación operativa publicada en el catálogo del SMN.
  serie$situacion <- situacion_catalogo
  # Añade la latitud decimal de la estación.
  serie$lat <- latitud
  # Añade la longitud decimal de la estación.
  serie$lon <- longitud
  # Añade la elevación de la estación en metros.
  serie$alt <- altitud
  # Reordena las columnas según el esquema solicitado de estación, coordenadas, fecha y variables.
  serie <- serie[, c("nsta", "nombre", "entidad", "municipio", "situacion", "lat", "lon", "alt", "yr", "mth", names(campos_climaticos))]
  # Devuelve la serie estructurada y los metadatos espaciales de la estación.
  list(serie = serie, estacion = data.frame(nsta = nsta, nombre = nombre_catalogo, entidad = entidad, municipio = municipio_catalogo, situacion = situacion_catalogo, lat = latitud, lon = longitud, alt = altitud, stringsAsFactors = FALSE))
}
# Obtiene las rutas de los archivos que pasaron la descarga o la validación local.
archivos_validos <- manifiesto_descargas[descargas_validas, , drop = FALSE]
# Reserva listas para las series mensuales y metadatos extraídos de cada archivo.
series_estaciones <- vector("list", nrow(archivos_validos))
# Reserva una lista paralela para los metadatos espaciales de cada estación.
metadatos_estaciones <- vector("list", nrow(archivos_validos))
# Procesa todos los archivos mensuales válidos en el área de búsqueda.
for (i in seq_len(nrow(archivos_validos))) {
  # Encuentra los datos del catálogo que corresponden a la clave de estación actual.
  indice_catalogo <- match(archivos_validos$nsta[i], catalogo_candidatas$nsta)
  # Procesa metadatos y tablas mensuales con el lector estructurado.
  resultado_estacion <- procesar_archivo_estacion(
    ruta = archivos_validos$archivo[i],
    nsta = archivos_validos$nsta[i],
    entidad = catalogo_candidatas$entidad[indice_catalogo],
    nombre_catalogo = catalogo_candidatas$nombre[indice_catalogo],
    municipio_catalogo = catalogo_candidatas$municipio[indice_catalogo],
    situacion_catalogo = catalogo_candidatas$situacion[indice_catalogo]
  )
  # Conserva la serie año-mes y sus variables para unirlas al finalizar el recorrido.
  series_estaciones[[i]] <- resultado_estacion$serie
  # Conserva las coordenadas y elevación de la estación para el análisis espacial.
  metadatos_estaciones[[i]] <- resultado_estacion$estacion
  # Informa el avance del procesamiento sin imprimir todas las filas de la serie.
  message(sprintf("Procesada estación %s (%d de %d)", archivos_validos$nsta[i], i, nrow(archivos_validos)))
}
# Une las series mensuales de todos los archivos válidos en una sola tabla.
series_candidatas <- do.call(rbind, series_estaciones)
# Reinicia los números de fila después de unir las tablas.
rownames(series_candidatas) <- NULL
# Une los metadatos espaciales de todas las estaciones procesadas.
estaciones_candidatas <- do.call(rbind, metadatos_estaciones)
# Reinicia los números de fila de la tabla de metadatos.
rownames(estaciones_candidatas) <- NULL
# Detiene el proceso si una clave de estación se repitió y podría duplicar sus series.
if (anyDuplicated(estaciones_candidatas$nsta)) stop("Se encontraron claves de estación duplicadas al procesar los archivos.")
# Identifica estaciones con coordenadas ausentes o fuera de los rangos geográficos válidos.
coordenadas_validas <- !is.na(estaciones_candidatas$lat) & !is.na(estaciones_candidatas$lon) &
  is.finite(estaciones_candidatas$lat) & is.finite(estaciones_candidatas$lon) &
  estaciones_candidatas$lat >= -90 & estaciones_candidatas$lat <= 90 &
  estaciones_candidatas$lon >= -180 & estaciones_candidatas$lon <= 180
# Advierte explícitamente si alguna estación no puede ubicarse por metadatos espaciales faltantes o inválidos.
if (any(!coordenadas_validas)) warning(sprintf("%d estaciones no tienen coordenadas válidas y no pueden clasificarse espacialmente.", sum(!coordenadas_validas)), call. = FALSE)
# Conserva únicamente las estaciones con coordenadas utilizables para el mapa y la distancia.
estaciones_geograficas <- estaciones_candidatas[coordenadas_validas, , drop = FALSE]
# Detiene el proceso si ningún archivo aportó una ubicación espacial válida.
if (nrow(estaciones_geograficas) == 0L) stop("No hay estaciones con coordenadas válidas para el análisis espacial.")
# Convierte las coordenadas WGS84 de las estaciones en puntos sf.
puntos_estaciones <- sf::st_as_sf(estaciones_geograficas, coords = c("lon", "lat"), crs = 4326, remove = FALSE)
# Proyecta los puntos al sistema métrico usado para el buffer de 50 km.
puntos_estaciones_utm <- sf::st_transform(puntos_estaciones, sf::st_crs(cuenca_utm))
# Identifica las estaciones que se encuentran dentro o en el límite de la cuenca.
dentro_cuenca <- lengths(sf::st_covered_by(puntos_estaciones_utm, cuenca_utm)) > 0
# Calcula la distancia de cada estación al polígono de la cuenca en metros.
distancia_cuenca_km <- as.numeric(sf::st_distance(puntos_estaciones_utm, cuenca_utm)) / 1000
# Añade la clasificación espacial a los puntos para compartirla entre mapa y tabla.
puntos_estaciones_utm$clasificacion <- ifelse(dentro_cuenca, "Dentro", "Cercana")
# Añade la distancia al polígono en kilómetros a cada punto espacial.
puntos_estaciones_utm$distancia_km <- round(distancia_cuenca_km, 3)
# Selecciona puntos interiores y estaciones ubicadas a no más de 50 km del límite de la cuenca.
seleccion_estaciones <- dentro_cuenca | distancia_cuenca_km <= radio_busqueda_m / 1000
# Detiene el proceso si ninguna estación quedó dentro del alcance de búsqueda definido.
if (!any(seleccion_estaciones)) stop("No se encontraron estaciones dentro de la cuenca ni a 50 km de su límite.")
# Conserva las estaciones seleccionadas y agrega clase espacial y distancia al límite.
tabla_estaciones <- sf::st_drop_geometry(puntos_estaciones_utm[seleccion_estaciones, ])
# Marca como Dentro las estaciones interiores y como Cercana las que están fuera del polígono.
tabla_estaciones$clasificacion <- ifelse(dentro_cuenca[seleccion_estaciones], "Dentro", "Cercana")
# Agrega la distancia mínima al polígono en kilómetros.
tabla_estaciones$distancia_km <- round(distancia_cuenca_km[seleccion_estaciones], 3)
# Ordena primero las estaciones dentro y después las cercanas de menor a mayor distancia.
tabla_estaciones <- tabla_estaciones[order(match(tabla_estaciones$clasificacion, c("Dentro", "Cercana")), tabla_estaciones$distancia_km, tabla_estaciones$nsta), , drop = FALSE]
# Guarda el inventario completo con nombre, situación, entidad, municipio, coordenadas, altitud y distancia.
utils::write.csv(tabla_estaciones, file.path(carpeta_procesada, "estaciones_smn_lerma1_50km.csv"), row.names = FALSE, fileEncoding = "UTF-8")
# Conserva en la serie mensual solo las estaciones incluidas en el inventario espacial.
series_smn <- series_candidatas[series_candidatas$nsta %in% tabla_estaciones$nsta, , drop = FALSE]
# Ordena las series seleccionadas por estación, año y orden de mes.
series_smn <- series_smn[order(series_smn$nsta, series_smn$yr, match(series_smn$mth, meses)), , drop = FALSE]
# Detiene el proceso si la tabla contiene más de un registro para estación-año-mes.
if (anyDuplicated(series_smn[c("nsta", "yr", "mth")])) stop("La serie estructurada contiene duplicados de estación, año y mes.")
# Guarda la serie original con las variables climatológicas del SMN en columnas separadas.
utils::write.csv(series_smn, file.path(carpeta_procesada, "series_mensuales_smn_lerma1_originales.csv"), row.names = FALSE, fileEncoding = "UTF-8")
# Reserva un contenedor para las series con columnas interpoladas y conserva los valores originales.
series_interpoladas <- series_smn
# Reserva una tabla para resumir los faltantes e imputaciones por variable.
resumen_imputacion <- data.frame(variable = names(campos_climaticos), faltantes_originales = NA_integer_, valores_interpolados = NA_integer_, faltantes_restantes = NA_integer_, stringsAsFactors = FALSE)
# Agrupa índices por estación y mes para interpolar cada variable únicamente entre años del mismo mes.
grupos_estacion_mes <- split(seq_len(nrow(series_smn)), interaction(series_smn$nsta, series_smn$mth, drop = TRUE, lex.order = TRUE))
# Recorre las variables climatológicas para crear una columna interpolada por cada una.
for (j in seq_along(names(campos_climaticos))) {
  # Obtiene el nombre de la variable original que se interpolará.
  variable_actual <- names(campos_climaticos)[j]
  # Define un nombre distinto para conservar tanto el valor fuente como el interpolado.
  nombre_interpolado <- paste0(variable_actual, "_interp")
  # Copia los valores originales antes de rellenar huecos.
  valores_interpolados <- series_smn[[variable_actual]]
  # Recorre cada grupo de estación y mes del calendario.
  for (indices_grupo in grupos_estacion_mes) {
    # Ordena los registros del grupo por año antes de interpolar.
    indices_ordenados <- indices_grupo[order(series_smn$yr[indices_grupo])]
    # Obtiene las observaciones originales de la variable para este mes y estación.
    valores_grupo <- series_smn[[variable_actual]][indices_ordenados]
    # Aplica interpolación lineal solo si hay al menos dos observaciones no ausentes.
    if (sum(!is.na(valores_grupo)) >= 2L) {
      # Estima huecos interiores usando el año como eje y deja sin extrapolar los extremos.
      valores_interpolados[indices_ordenados] <- zoo::na.approx(valores_grupo, x = series_smn$yr[indices_ordenados], na.rm = FALSE, rule = 1)
    }
  }
  # Añade la columna interpolada sin reemplazar los valores originales.
  series_interpoladas[[nombre_interpolado]] <- valores_interpolados
  # Cuenta los faltantes que había en los datos recibidos del SMN.
  resumen_imputacion$faltantes_originales[j] <- sum(is.na(series_smn[[variable_actual]]))
  # Cuenta los valores que la interpolación logró completar.
  resumen_imputacion$valores_interpolados[j] <- sum(is.na(series_smn[[variable_actual]]) & !is.na(valores_interpolados))
  # Cuenta los faltantes que permanecen, por ejemplo, en extremos de serie sin extrapolación.
  resumen_imputacion$faltantes_restantes[j] <- sum(is.na(valores_interpolados))
}
# Guarda la serie con datos fuente y columnas interpoladas por mes en un CSV separado.
utils::write.csv(series_interpoladas, file.path(carpeta_procesada, "series_mensuales_smn_lerma1_imputadas.csv"), row.names = FALSE, fileEncoding = "UTF-8")
# Guarda el diagnóstico de faltantes antes y después de la interpolación por variable.
utils::write.csv(resumen_imputacion, file.path(carpeta_procesada, "resumen_imputacion_smn_lerma1.csv"), row.names = FALSE, fileEncoding = "UTF-8")
# Convierte las estaciones seleccionadas en datos espaciales para graficar la distribución.
puntos_mapa <- puntos_estaciones_utm[seleccion_estaciones, ]
# Construye el mapa con el buffer de búsqueda, el límite de cuenca y las estaciones.
mapa_estaciones <- ggplot2::ggplot() +
  # Dibuja el área de búsqueda de 50 km con relleno suave para distinguirla de la cuenca.
  ggplot2::geom_sf(data = buffer_busqueda, fill = "#E8F0F7", color = "#6B879B", linetype = "dashed", linewidth = 0.45) +
  # Resalta el polígono de la cuenca Río Lerma 1.
  ggplot2::geom_sf(data = cuenca_utm, fill = "#F3D36B", color = "#6F5411", linewidth = 0.65) +
  # Muestra estaciones interiores y cercanas con símbolos de distinto color.
  ggplot2::geom_sf(data = puntos_mapa, ggplot2::aes(color = clasificacion), size = 2.1, alpha = 0.9) +
  # Distingue en la leyenda las estaciones dentro de la cuenca y las ubicadas fuera.
  ggplot2::scale_color_manual(values = c("Dentro" = "#B2182B", "Cercana" = "#2166AC"), breaks = c("Dentro", "Cercana"), name = "Ubicación") +
  # Ajusta la vista al buffer y mantiene las distancias en el sistema UTM 14N.
  ggplot2::coord_sf(crs = sf::st_crs(cuenca_utm), datum = NA, expand = FALSE) +
  # Explica el alcance espacial y el sistema de coordenadas del mapa.
  ggplot2::labs(title = "Estaciones meteorológicas SMN — Río Lerma 1", subtitle = "Estaciones dentro de la cuenca y hasta 50 km de su límite", x = "Este UTM 14N (m)", y = "Norte UTM 14N (m)") +
  # Aplica un tema simple que mantiene legibles el polígono, buffer y puntos.
  ggplot2::theme_minimal()
# Exporta el mapa de distribución de estaciones en alta resolución.
ggplot2::ggsave(file.path(carpeta_figuras, "estaciones_smn_cuenca_lerma1.png"), mapa_estaciones, width = 9, height = 8, dpi = 300, bg = "white")
# Escapa caracteres especiales para poder insertar nombres de estación en un archivo LaTeX.
escapar_latex <- function(texto) {
  # Define las representaciones LaTeX para los caracteres especiales habituales.
  especiales <- c("&" = "\\&", "%" = "\\%", "$" = "\\$", "#" = "\\#", "_" = "\\_", "{" = "\\{", "}" = "\\}", "~" = "\\textasciitilde{}", "^" = "\\textasciicircum{}")
  # Escapa cada nombre conservando caracteres acentuados que admite el documento UTF-8.
  vapply(as.character(texto), function(valor) {
    # Devuelve una marca para valores ausentes y evita crear una celda vacía.
    if (is.na(valor) || !nzchar(valor)) return("--")
    # Divide el texto por caracteres para reemplazar especiales de forma literal.
    caracteres <- strsplit(enc2utf8(valor), "", fixed = TRUE)[[1]]
    # Sustituye cada especial por su representación y conserva el resto del nombre.
    paste0(vapply(caracteres, function(caracter) if (caracter %in% names(especiales)) unname(especiales[caracter]) else caracter, character(1)), collapse = "")
  }, character(1), USE.NAMES = FALSE)
}
# Prepara las filas de la tabla imprimible con distancia, ubicación administrativa y coordenadas.
filas_tabla <- vapply(seq_len(nrow(tabla_estaciones)), function(i) {
  # Une municipio y entidad para identificar claramente las estaciones cercanas.
  ubicacion <- paste(tabla_estaciones$municipio[i], tabla_estaciones$entidad[i], sep = " / ")
  # Formatea elevación en metros sin decimales y sustituye los faltantes por una marca.
  altitud_texto <- if (is.na(tabla_estaciones$alt[i])) "--" else formatC(tabla_estaciones$alt[i], format = "f", digits = 0)
  # Devuelve una fila LaTeX con clave, nombre, localización, distancia, coordenadas y altitud.
  paste(escapar_latex(tabla_estaciones$nsta[i]), escapar_latex(tabla_estaciones$nombre[i]), escapar_latex(ubicacion), escapar_latex(tabla_estaciones$clasificacion[i]), formatC(tabla_estaciones$distancia_km[i], format = "f", digits = 2), formatC(tabla_estaciones$lat[i], format = "f", digits = 4), formatC(tabla_estaciones$lon[i], format = "f", digits = 4), escapar_latex(altitud_texto), sep = " & ", collapse = "")
}, character(1))
# Añade el terminador de fila y la línea horizontal a cada registro de la tabla.
filas_tabla <- paste0(filas_tabla, " \\\\ \\hline")
# Define una fila explícita si el filtro espacial no produjera estaciones.
if (length(filas_tabla) == 0L) filas_tabla <- "\\multicolumn{8}{c}{No hay estaciones dentro del radio de búsqueda.} \\\\"
# Construye una tabla larga con encabezado repetido para las páginas siguientes.
lineas_tabla_latex <- c(
  "\\begingroup",
  "\\scriptsize",
  # Reduce el espacio entre columnas para que la tabla quepa dentro del ancho de página.
  "\\setlength{\\tabcolsep}{4pt}",
  "\\begin{longtable}{|r|p{2.6cm}|p{3.4cm}|l|r|r|r|r|}",
  "\\caption{Estaciones meteorológicas del SMN dentro de la cuenca y hasta 50 km de su límite.}\\label{tab:estaciones_smn_lerma1} \\\\",
  "\\hline",
  "\\textbf{Clave} & \\textbf{Estación} & \\textbf{Municipio / entidad} & \\textbf{Ubicación} & \\textbf{Dist. (km)} & \\textbf{Latitud} & \\textbf{Longitud} & \\textbf{Altitud (m)} \\\\ \\hline",
  "\\endfirsthead",
  "\\multicolumn{8}{r}{\\footnotesize\\textit{Continuación de la Tabla \\thetable}} \\\\ \\hline",
  "\\textbf{Clave} & \\textbf{Estación} & \\textbf{Municipio / entidad} & \\textbf{Ubicación} & \\textbf{Dist. (km)} & \\textbf{Latitud} & \\textbf{Longitud} & \\textbf{Altitud (m)} \\\\ \\hline",
  "\\endhead",
  "\\hline",
  "\\multicolumn{8}{r}{\\footnotesize\\textit{La Tabla \\thetable\\ continúa en la siguiente página...}} \\\\",
  "\\endfoot",
  "\\hline",
  "\\endlastfoot",
  filas_tabla,
  "\\end{longtable}",
  "\\endgroup"
)
# Escribe la tabla de estaciones que se insertará en el documento principal.
writeLines(lineas_tabla_latex, "./docs/03-hidroclimatologia-estaciones-tabla.tex", useBytes = TRUE)
# Resume el número de estaciones dentro y fuera de la cuenca que quedaron en el área de búsqueda.
resumen_estaciones <- as.data.frame(table(factor(tabla_estaciones$clasificacion, levels = c("Dentro", "Cercana"))), stringsAsFactors = FALSE)
# Asigna nombres claros a las columnas del resumen espacial.
names(resumen_estaciones) <- c("clasificacion", "numero_estaciones")
# Guarda el conteo de estaciones por ubicación para reproducir la interpretación del informe.
utils::write.csv(resumen_estaciones, file.path(carpeta_procesada, "resumen_estaciones_smn_lerma1.csv"), row.names = FALSE, fileEncoding = "UTF-8")
# Imprime el número de estaciones incluidas en cada categoría espacial.
print(resumen_estaciones, row.names = FALSE)
# Imprime el resumen del proceso de imputación de faltantes.
print(resumen_imputacion, row.names = FALSE)
# Informa las rutas principales de los archivos y el mapa que se generaron.
message("Tabla detallada: data_procesada/smn_lerma1/estaciones_smn_lerma1_50km.csv")
# Informa la ruta de la serie mensual estructurada sin modificar.
message("Series originales: data_procesada/smn_lerma1/series_mensuales_smn_lerma1_originales.csv")
# Informa la ruta de la serie con columnas interpoladas.
message("Series interpoladas: data_procesada/smn_lerma1/series_mensuales_smn_lerma1_imputadas.csv")
# Informa la ruta del mapa de distribución de estaciones.
message("Mapa: img/03-hidroclimatologia/estaciones_smn_cuenca_lerma1.png")
