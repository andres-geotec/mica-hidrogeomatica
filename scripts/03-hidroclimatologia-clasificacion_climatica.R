# Fija la raíz del proyecto para que las rutas relativas de entrada y salida sean reproducibles.
setwd("/Users/geotec/school/CentroGeo/MCIG/4cuatri/Hidrogeomatica/proyecto/")
# Define el inventario de estaciones filtrado a 5 km de la cuenca.
archivo_estaciones <- "./data_procesada/smn_lerma1/estaciones_smn_lerma1_5km.csv"
# Define el archivo de observaciones originales para evitar clasificar valores imputados.
archivo_series <- "./data_procesada/smn_lerma1/series_mensuales_smn_lerma1_originales.csv"
# Define el archivo de salida con las normales mensuales calculadas.
archivo_normales <- "./data_procesada/smn_lerma1/normales_climatologicas_15203_1991_2020.csv"
# Define el archivo de salida con los indicadores y la fórmula climática final.
archivo_resultado <- "./data_procesada/smn_lerma1/clasificacion_climatica_15203_1991_2020.csv"
# Define el archivo LaTeX con las tablas que se insertan en el informe.
archivo_tabla_latex <- "./docs/03-hidroclimatologia-clasificacion-climatica-tabla.tex"
# Selecciona la estación Calixtlahuaca, ubicada dentro de la cuenca Río Lerma 1.
clave_estacion <- "15203"
# Define el periodo climatológico estándar de treinta años usado en este ejercicio.
periodo_climatologico <- 1991:2020
# Define las claves mensuales tal como aparecen en la serie SMN.
meses_codigo <- c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
# Define los nombres de meses en español para presentar las tablas.
meses_espanol <- c("Enero", "Febrero", "Marzo", "Abril", "Mayo", "Junio", "Julio", "Agosto", "Septiembre", "Octubre", "Noviembre", "Diciembre")
# Define el conjunto de meses invernales noviembre-marzo descrito por la guía de INEGI.
meses_invierno <- c("Nov", "Dec", "Jan", "Feb", "Mar")
# Define el periodo mayo-octubre para reconocer el régimen de lluvias de verano.
meses_verano <- c("May", "Jun", "Jul", "Aug", "Sep", "Oct")
# Define las equivalencias de mes para generar expresiones legibles en el informe.
nombre_mes <- stats::setNames(meses_espanol, meses_codigo)
# Detiene el análisis si falta el inventario de estaciones generado por el flujo SMN.
if (!file.exists(archivo_estaciones)) stop(paste("No se encontró el inventario:", archivo_estaciones))
# Detiene el análisis si falta la serie mensual original generada por el flujo SMN.
if (!file.exists(archivo_series)) stop(paste("No se encontró la serie mensual:", archivo_series))
# Lee el inventario con los datos espaciales y administrativos de las estaciones.
estaciones <- utils::read.csv(archivo_estaciones, stringsAsFactors = FALSE, na.strings = c("", "NA"))
# Lee la serie mensual original que conserva los valores publicados por el SMN.
series <- utils::read.csv(archivo_series, stringsAsFactors = FALSE, na.strings = c("", "NA"))
# Verifica que el inventario contenga los campos requeridos para identificar la estación.
if (!all(c("nsta", "nombre", "entidad", "municipio", "lat", "lon", "alt", "clasificacion") %in% names(estaciones))) stop("El inventario no contiene todos los campos de estación requeridos.")
# Verifica que la serie incluya año, mes, precipitación mensual y temperatura media mensual.
if (!all(c("nsta", "yr", "mth", "lluvia_mensual_mm", "temp_media_mensual_c") %in% names(series))) stop("La serie no contiene los campos climatológicos requeridos.")
# Busca la estación seleccionada usando su clave SMN como texto.
estacion <- estaciones[as.character(estaciones$nsta) == clave_estacion, , drop = FALSE]
# Detiene el análisis si la clave no aparece exactamente una vez en el inventario.
if (nrow(estacion) != 1L) stop(sprintf("Se esperaba una estación %s en el inventario.", clave_estacion))
# Filtra las observaciones originales de la estación dentro del periodo climatológico.
datos_periodo <- series[as.character(series$nsta) == clave_estacion & series$yr %in% periodo_climatologico, , drop = FALSE]
# Define el número esperado de registros mensuales en treinta años.
registros_esperados <- length(periodo_climatologico) * length(meses_codigo)
# Detiene el análisis si faltan meses o existen registros fuera del esquema mensual esperado.
if (nrow(datos_periodo) != registros_esperados) stop(sprintf("La estación %s tiene %d registros en el periodo; se esperaban %d.", clave_estacion, nrow(datos_periodo), registros_esperados))
# Detiene el análisis si hay más de un registro para el mismo año y mes.
if (anyDuplicated(datos_periodo[c("yr", "mth")])) stop("La serie contiene registros duplicados de año y mes para la estación seleccionada.")
# Detiene el análisis si un mes del periodo no está reconocido en el calendario.
if (any(!datos_periodo$mth %in% meses_codigo)) stop("La serie contiene claves de mes que no reconoce el calendario.")
# Detiene el análisis si los datos originales de precipitación o temperatura tienen faltantes.
if (anyNA(datos_periodo[c("lluvia_mensual_mm", "temp_media_mensual_c")])) stop("La estación tiene faltantes en precipitación o temperatura originales durante 1991-2020; seleccione otra estación o documente una imputación.")
# Ordena los registros por año y calendario para que la revisión sea reproducible.
datos_periodo <- datos_periodo[order(datos_periodo$yr, match(datos_periodo$mth, meses_codigo)), , drop = FALSE]
# Calcula precipitación media y temperatura media para cada mes a lo largo del periodo.
normales <- do.call(rbind, lapply(seq_along(meses_codigo), function(i) {
  # Guarda la clave del mes que se está resumiendo.
  mes_actual <- meses_codigo[i]
  # Selecciona los treinta registros originales del mes actual.
  datos_mes <- datos_periodo[datos_periodo$mth == mes_actual, , drop = FALSE]
  # Devuelve la normal mensual y el número de años disponibles para ese mes.
  data.frame(mes_codigo = mes_actual, mes = nombre_mes[[mes_actual]], anios = length(unique(datos_mes$yr)), precipitacion_mm = mean(datos_mes$lluvia_mensual_mm), temperatura_c = mean(datos_mes$temp_media_mensual_c), stringsAsFactors = FALSE)
}))
# Detiene el análisis si una normal mensual no representa los treinta años completos.
if (nrow(normales) != 12L || any(normales$anios != length(periodo_climatologico))) stop("No se pudieron calcular doce normales mensuales con treinta años de datos.")
# Calcula la temperatura media anual como promedio de las doce temperaturas normales.
temperatura_anual_c <- mean(normales$temperatura_c)
# Calcula la precipitación anual como suma de las doce normales mensuales en milímetros.
precipitacion_anual_mm <- sum(normales$precipitacion_mm)
# Convierte la precipitación anual de milímetros a centímetros para aplicar las fórmulas.
precipitacion_anual_cm <- precipitacion_anual_mm / 10
# Identifica el mes con la temperatura media normal más baja.
mes_mas_frio <- normales[which.min(normales$temperatura_c), , drop = FALSE]
# Identifica el mes con la temperatura media normal más alta.
mes_mas_calido <- normales[which.max(normales$temperatura_c), , drop = FALSE]
# Calcula la oscilación térmica anual entre las temperaturas medias mensuales extremas.
oscilacion_termica_c <- max(normales$temperatura_c) - min(normales$temperatura_c)
# Suma la precipitación normal de noviembre a marzo para obtener la lluvia invernal.
precipitacion_invernal_mm <- sum(normales$precipitacion_mm[normales$mes_codigo %in% meses_invierno])
# Calcula el porcentaje de precipitación invernal respecto a la precipitación anual.
porcentaje_invernal <- 100 * precipitacion_invernal_mm / precipitacion_anual_mm
# Encuentra el mes con menor precipitación normal.
mes_mas_seco <- normales[which.min(normales$precipitacion_mm), , drop = FALSE]
# Encuentra el mes con la máxima precipitación normal de todo el año.
mes_mas_lluvioso_anual <- normales[which.max(normales$precipitacion_mm), , drop = FALSE]
# Separa las normales de precipitación del periodo de lluvias de verano.
normales_verano <- normales[normales$mes_codigo %in% meses_verano, , drop = FALSE]
# Encuentra el mes más lluvioso entre mayo y octubre.
mes_mas_lluvioso_verano <- normales_verano[which.max(normales_verano$precipitacion_mm), , drop = FALSE]
# Encuentra el mes más lluvioso entre noviembre y marzo.
normales_invierno <- normales[normales$mes_codigo %in% meses_invierno, , drop = FALSE]
# Encuentra la máxima precipitación dentro del periodo noviembre-marzo.
mes_mas_lluvioso_invierno <- normales_invierno[which.max(normales_invierno$precipitacion_mm), , drop = FALSE]
# Comprueba que el máximo anual caiga en mayo-octubre y sea diez veces el mes más seco.
es_regimen_verano <- mes_mas_lluvioso_anual$mes_codigo %in% meses_verano && mes_mas_lluvioso_anual$precipitacion_mm >= 10 * mes_mas_seco$precipitacion_mm
# Comprueba que el máximo anual caiga en noviembre-marzo y sea tres veces el mes más seco.
es_regimen_invierno <- mes_mas_lluvioso_anual$mes_codigo %in% meses_invierno && mes_mas_lluvioso_anual$precipitacion_mm >= 3 * mes_mas_seco$precipitacion_mm
# Asigna el régimen de lluvias de verano, invierno o repartidas durante el año.
regimen_lluvias <- if (es_regimen_verano) "verano" else if (es_regimen_invierno) "invierno" else "todo_el_ano"
# Calcula el umbral anual de humedad con la fórmula correspondiente al régimen de lluvia.
umbral_humedad_cm <- switch(regimen_lluvias, verano = 2 * temperatura_anual_c + 28, todo_el_ano = 2 * temperatura_anual_c + 14, invierno = 2 * temperatura_anual_c)
# Determina el grupo seco B antes de clasificar los grupos húmedos por temperatura.
es_grupo_seco <- precipitacion_anual_cm < umbral_humedad_cm
# Asigna el grupo principal con precipitación y los umbrales de temperatura de la guía.
grupo_principal <- if (es_grupo_seco) "B" else if (mes_mas_frio$temperatura_c > 18) "A" else if (mes_mas_calido$temperatura_c < 6.5) "E" else if (mes_mas_frio$temperatura_c >= -3 && mes_mas_frio$temperatura_c <= 18) "C" else stop("Los datos no cumplen los umbrales implementados para A, B, C o E.")
# Inicializa el subgrupo térmico, que se define para los grupos A y C.
subgrupo <- grupo_principal
# Clasifica los climas A cálidos y semicálidos por temperatura media anual.
if (grupo_principal == "A") subgrupo <- if (temperatura_anual_c > 22) "A" else if (temperatura_anual_c >= 18) "A(C)" else stop("El grupo A no cumple el umbral anual mínimo de temperatura de la guía.")
# Clasifica los climas C templados, semicálidos o semifríos por temperatura media anual.
if (grupo_principal == "C") subgrupo <- if (temperatura_anual_c > 18 && temperatura_anual_c <= 22) "(A)C" else if (temperatura_anual_c >= 12 && temperatura_anual_c <= 18) "C" else if (temperatura_anual_c >= 5 && temperatura_anual_c < 12) "C(E)" else stop("El grupo C no cae en los subgrupos térmicos implementados.")
# Calcula el cociente precipitación-temperatura usado por los subtipos de climas B y C.
cociente_pt <- precipitacion_anual_mm / temperatura_anual_c
# Asigna el símbolo de oscilación isotermal menor de cinco grados.
simbolo_oscilacion <- if (oscilacion_termica_c < 5) "i" else if (oscilacion_termica_c < 7) "i'" else if (oscilacion_termica_c <= 14) "e" else "e'"
# Inicializa el tipo de lluvia y el símbolo térmico específico del grupo seco.
tipo_lluvias <- NA_character_
# Inicializa el símbolo de temperatura de climas B para no aplicarlo a grupos A, C o E.
simbolo_temperatura_seco <- NA_character_
# Asigna el código de lluvia para climas secos con régimen de verano.
if (grupo_principal == "B" && regimen_lluvias == "verano") tipo_lluvias <- if (porcentaje_invernal < 5) "w(w)" else if (porcentaje_invernal <= 10.2) "w" else "w(x')"
# Asigna el código de lluvia para climas secos con régimen de invierno.
if (grupo_principal == "B" && regimen_lluvias == "invierno") tipo_lluvias <- if (porcentaje_invernal > 36) "s" else "s(x')"
# Asigna el código de lluvia seca repartida en el año cuando el porcentaje invernal cumple el criterio de INEGI.
if (grupo_principal == "B" && regimen_lluvias == "todo_el_ano" && porcentaje_invernal > 18) tipo_lluvias <- "x'"
# Detiene el análisis si no se puede asignar un régimen de precipitación seca documentado por la guía.
if (grupo_principal == "B" && is.na(tipo_lluvias)) stop("No se encontró un símbolo de régimen de lluvia B aplicable en los criterios implementados.")
# Asigna h', (h')h, h'(h), h, k, k' o k'' según los umbrales térmicos del grupo B.
if (grupo_principal == "B") simbolo_temperatura_seco <- if (temperatura_anual_c > 22 && mes_mas_frio$temperatura_c > 18) "(h')" else if (temperatura_anual_c > 22) "(h')h" else if (temperatura_anual_c > 18 && mes_mas_frio$temperatura_c > 18) "h'(h)" else if (temperatura_anual_c > 18) "h" else if (temperatura_anual_c >= 12 && mes_mas_calido$temperatura_c > 18) "k" else if (temperatura_anual_c >= 12 && temperatura_anual_c <= 18) "k'" else if (temperatura_anual_c >= 5) "k''" else stop("No se encontró un símbolo de temperatura B aplicable en los criterios implementados.")
# Identifica el tipo de lluvia de los climas C templados húmedos con régimen de verano.
if (grupo_principal == "C" && regimen_lluvias == "verano" && mes_mas_seco$precipitacion_mm < 40 && cociente_pt > 55) tipo_lluvias <- if (porcentaje_invernal < 5) "(m)(w)" else "(m)"
# Identifica el tipo de lluvia de los climas C templados con lluvias repartidas todo el año.
if (grupo_principal == "C" && mes_mas_seco$precipitacion_mm >= 40) tipo_lluvias <- if (porcentaje_invernal > 18) "(f)" else "(fm)"
# Asigna los símbolos de lluvia subhúmeda C a partir de P/T y del porcentaje invernal.
if (grupo_principal == "C" && is.na(tipo_lluvias) && regimen_lluvias == "verano") {
  # Determina el subíndice w2, w1 o w0 del subtipo subhúmedo según la guía.
  indice_subhumedad <- if (cociente_pt > 55) "w2" else if (cociente_pt >= 43.2) "w1" else "w0"
  # Determina el sufijo de lluvia de verano según el porcentaje de precipitación invernal.
  sufijo_subhumedad <- if (porcentaje_invernal > 10.2) "(x')" else if (porcentaje_invernal >= 5) "" else "(w)"
  # Construye el símbolo subhúmedo compuesto para el grupo C.
  tipo_lluvias <- paste0("(", indice_subhumedad, ")", sufijo_subhumedad)
}
# Asigna los tipos C de lluvia invernal o repartida cuando no corresponde verano.
if (grupo_principal == "C" && is.na(tipo_lluvias) && regimen_lluvias == "invierno") tipo_lluvias <- if (porcentaje_invernal > 36) "s" else "s(x')"
# Asigna x' a los climas C con lluvias escasas repartidas cuando el mes seco es menor de 40 mm.
if (grupo_principal == "C" && is.na(tipo_lluvias) && regimen_lluvias == "todo_el_ano") tipo_lluvias <- "x'"
# Detiene el análisis si los datos de un clima C no permiten obtener un tipo de lluvia reconocido.
if (grupo_principal == "C" && is.na(tipo_lluvias)) stop("No se pudo asignar un tipo de lluvia C con los criterios implementados.")
# Conserva un identificador de grupo E sin inferir su variante altitudinal, no requerida para la estación seleccionada.
if (grupo_principal == "E") tipo_lluvias <- "tipo E de altura por determinar"
# Construye la fórmula B con tipo seco, temperatura, lluvia y oscilación térmica.
if (grupo_principal == "B") formula_climatica <- paste0(if (precipitacion_anual_cm < umbral_humedad_cm / 2) "BW" else if (cociente_pt > 22.9) "BS_1" else "BS_0", simbolo_temperatura_seco, tipo_lluvias, "(", simbolo_oscilacion, ")")
# Construye la fórmula C con subgrupo, tipo de lluvia y oscilación térmica.
if (grupo_principal == "C") formula_climatica <- paste0(subgrupo, tipo_lluvias, "(", simbolo_oscilacion, ")")
# Construye la fórmula A con subgrupo y oscilación térmica cuando el grupo es cálido.
if (grupo_principal == "A") formula_climatica <- paste0(subgrupo, "(", simbolo_oscilacion, ")")
# Construye el código principal E sin asignar un subtipo de altura fuera del alcance de este ejercicio.
if (grupo_principal == "E") formula_climatica <- "E"
# Convierte apóstrofos de símbolos climáticos a primas matemáticas seguras para LaTeX.
formula_climatica_latex <- gsub("'", "^{\\prime}", formula_climatica, fixed = TRUE)
# Convierte números al formato decimal español para las tablas y el informe.
formatear_numero <- function(valor, digitos = 2) formatC(valor, format = "f", digits = digitos, decimal.mark = ",")
# Evita que LaTeX interprete la coma decimal como puntuación dentro de expresiones matemáticas.
formatear_numero_latex <- function(valor, digitos = 2) gsub(",", "{,}", formatear_numero(valor, digitos), fixed = TRUE)
# Prepara las filas con las normales mensuales de temperatura y precipitación.
filas_mensuales <- vapply(seq_len(nrow(normales)), function(i) paste0(normales$mes[i], " & ", formatear_numero(normales$precipitacion_mm[i]), " & ", formatear_numero(normales$temperatura_c[i]), " & ", normales$anios[i], " \\\\ \\hline"), character(1))
# Prepara una fila para cada paso de cálculo y la decisión climática correspondiente.
filas_desarrollo <- c(
  paste0("Temperatura media anual $T$ & $(", paste(formatear_numero_latex(normales$temperatura_c), collapse = " + "), ")/12 = ", formatear_numero_latex(temperatura_anual_c), "\\,^{\\circ}\\mathrm{C}$ & ", if (grupo_principal == "C") "$12 \\leq T \\leq 18$; subgrupo C" else paste("Grupo", grupo_principal), " \\\\ \\hline"),
  paste0("Precipitación anual $P$ & $", formatear_numero_latex(precipitacion_anual_mm), "\\,\\mathrm{mm}/10 = ", formatear_numero_latex(precipitacion_anual_cm), "\\,\\mathrm{cm}$ & Suma de las 12 normales mensuales \\\\ \\hline"),
  paste0("Régimen de lluvia & Máximo de verano: ", nombre_mes[[mes_mas_lluvioso_verano$mes_codigo]], " (", formatear_numero(mes_mas_lluvioso_verano$precipitacion_mm), " mm); razón máximo/seco = ", formatear_numero(mes_mas_lluvioso_verano$precipitacion_mm / mes_mas_seco$precipitacion_mm), " & ", if (regimen_lluvias == "verano") "Verano (\\textgreater 10)" else regimen_lluvias, " \\\\ \\hline"),
  paste0("Umbral de humedad & $P_{\\mathrm{lim}}=2T+28=2(", formatear_numero_latex(temperatura_anual_c), ")+28=", formatear_numero_latex(umbral_humedad_cm), "\\,\\mathrm{cm}$ & ", if (es_grupo_seco) paste0("$P<P_{\\mathrm{lim}}$: grupo B; límite BW = ", formatear_numero_latex(umbral_humedad_cm / 2), "\\,\\mathrm{cm}$") else paste0("$P \\geq P_{\\mathrm{lim}}$: no es B"), " \\\\ \\hline"),
  paste0("Mes más frío / cálido & ", nombre_mes[[mes_mas_frio$mes_codigo]], ": $", formatear_numero_latex(mes_mas_frio$temperatura_c), "\\,^{\\circ}\\mathrm{C}$; ", nombre_mes[[mes_mas_calido$mes_codigo]], ": $", formatear_numero_latex(mes_mas_calido$temperatura_c), "\\,^{\\circ}\\mathrm{C}$ & ", if (grupo_principal == "C") "Mes frío entre $-3$ y $18\\,^{\\circ}\\mathrm{C}$: grupo C" else paste("Grupo", grupo_principal), " \\\\ \\hline"),
  paste0("Lluvia invernal & $(", paste(formatear_numero_latex(normales$precipitacion_mm[normales$mes_codigo %in% meses_invierno]), collapse = " + "), ")/", formatear_numero_latex(precipitacion_anual_mm), "\\times100=", formatear_numero_latex(porcentaje_invernal), "\\%$ (noviembre-marzo) & Tipo de lluvia ", tipo_lluvias, " \\\\ \\hline"),
  paste0("Oscilación térmica & $", formatear_numero_latex(max(normales$temperatura_c)), "-", formatear_numero_latex(min(normales$temperatura_c)), "=", formatear_numero_latex(oscilacion_termica_c), "\\,^{\\circ}\\mathrm{C}$ & ", if (simbolo_oscilacion == "i") "$<5$: i" else if (simbolo_oscilacion == "i'") "$5$--$7$: i'" else if (simbolo_oscilacion == "e") "$7$--$14$: e" else "$>14$: e'", " \\\\ \\hline"),
  paste0("Fórmula climática & $", formula_climatica_latex, "$ & Clasificación de Enriqueta García \\\\ \\hline")
)
# Prepara el encabezado, los datos de estación y el periodo de análisis para LaTeX.
filas_estacion <- c(
  paste0("Clave SMN & ", clave_estacion, " \\\\ \\hline"),
  paste0("Estación & ", estacion$nombre, " \\\\ \\hline"),
  paste0("Municipio / entidad & ", estacion$municipio, " / ", estacion$entidad, " \\\\ \\hline"),
  paste0("Coordenadas & ", formatear_numero(estacion$lat, 5), "$^{\\circ}$ N, ", formatear_numero(abs(estacion$lon), 5), "$^{\\circ}$ O; altitud ", formatear_numero(estacion$alt, 0), " m \\\\ \\hline"),
  paste0("Periodo y cobertura & 1991--2020; 360 registros originales completos \\\\ \\hline")
)
# Construye el contenido LaTeX con datos de estación, normales mensuales y desarrollo climático.
lineas_latex <- c(
  "\\begin{table}[H]",
  "\\centering",
  "\\small",
  "\\begin{tabular}{|l|p{9cm}|}",
  "\\hline",
  "\\textbf{Dato de estación} & \\textbf{Valor} \\\\ \\hline",
  filas_estacion,
  "\\end{tabular}",
  "\\caption{Estación meteorológica y periodo usados para la clasificación climática.}",
  "\\label{tab:estacion_clasificacion_15203}",
  "\\end{table}",
  "\\begin{table}[H]",
  "\\centering",
  "\\small",
  "\\begin{tabular}{|l|r|r|r|}",
  "\\hline",
  "\\textbf{Mes} & \\textbf{Precipitación (mm)} & \\textbf{Temperatura media ($^{\\circ}$C)} & \\textbf{Años} \\\\ \\hline",
  filas_mensuales,
  paste0("\\textbf{Anual / media} & ", formatear_numero(precipitacion_anual_mm), " & ", formatear_numero(temperatura_anual_c), " & 30 \\\\ \\hline"),
  "\\end{tabular}",
  "\\caption{Normales mensuales de temperatura media y precipitación total de Calixtlahuaca, 1991--2020.}",
  "\\label{tab:normales_climatologicas_15203}",
  "\\end{table}",
  "\\begin{table}[H]",
  "\\centering",
  "\\scriptsize",
  "\\setlength{\\tabcolsep}{3pt}",
  "\\begin{tabular}{|p{3.1cm}|p{8.0cm}|p{4.2cm}|}",
  "\\hline",
  "\\textbf{Criterio} & \\textbf{Cálculo} & \\textbf{Resultado} \\\\ \\hline",
  filas_desarrollo,
  "\\end{tabular}",
  "\\caption{Desarrollo de la fórmula climática para la estación Calixtlahuaca.}",
  "\\label{tab:desarrollo_clasificacion_15203}",
  "\\end{table}"
)
# Escribe las tablas generadas para que el informe reproduzca los cálculos del script.
writeLines(lineas_latex, archivo_tabla_latex, useBytes = TRUE)
# Guarda las doce normales mensuales en CSV para reutilizarlas en análisis posteriores.
utils::write.csv(normales, archivo_normales, row.names = FALSE, fileEncoding = "UTF-8")
# Resume los indicadores anuales y la fórmula de clasificación en un registro CSV.
resultado <- data.frame(clave_estacion = clave_estacion, nombre = estacion$nombre, periodo = "1991-2020", temperatura_media_anual_c = temperatura_anual_c, precipitacion_anual_mm = precipitacion_anual_mm, precipitacion_anual_cm = precipitacion_anual_cm, mes_mas_frio = nombre_mes[[mes_mas_frio$mes_codigo]], temperatura_mes_mas_frio_c = mes_mas_frio$temperatura_c, mes_mas_calido = nombre_mes[[mes_mas_calido$mes_codigo]], temperatura_mes_mas_calido_c = mes_mas_calido$temperatura_c, precipitacion_invernal_pct = porcentaje_invernal, grupo = grupo_principal, subgrupo = subgrupo, tipo_lluvias = tipo_lluvias, oscilacion_termica_c = oscilacion_termica_c, simbolo_oscilacion = simbolo_oscilacion, formula_climatica = formula_climatica, stringsAsFactors = FALSE)
# Guarda el resumen reproducible de la clasificación climática de la estación.
utils::write.csv(resultado, archivo_resultado, row.names = FALSE, fileEncoding = "UTF-8")
# Imprime en consola las normales mensuales usadas en la clasificación.
print(normales, row.names = FALSE)
# Imprime el resumen anual y la fórmula climática obtenida.
print(resultado, row.names = FALSE)
# Informa la ruta de las normales mensuales exportadas.
message("Normales mensuales: ", archivo_normales)
# Informa la ruta del resumen de clasificación.
message("Resultado climático: ", archivo_resultado)
# Informa la ruta de las tablas que se incluyen en el documento.
message("Tablas para el informe: ", archivo_tabla_latex)
