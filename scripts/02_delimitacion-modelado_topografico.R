library(sf)
library(terra)
library(elevatr)
library(ggplot2)

setwd("/Users/geotec/school/CentroGeo/MCIG/4cuatri/Hidrogeomatica/proyecto/")

cuencas <- st_read("./data_original/cuencas2020.gpkg", quiet = TRUE)
cuenca_zoom <- cuencas[cuencas$id_cuenca == 1201, ]
if (nrow(cuenca_zoom) != 1L) {
  stop("Se esperaba exactamente una cuenca con id_cuenca = 1201.")
}

dem_descarga <- elevatr::get_elev_raster(
  locations = cuenca_zoom,
  z = 10,
  clip = "locations"
)
if (is.null(dem_descarga)) {
  stop("No se pudo descargar el DEM. Verifica la conexión y vuelve a intentarlo.")
}

dir.create("./data_procesada", showWarnings = FALSE, recursive = TRUE)
dem <- terra::rast(dem_descarga)
terra::writeRaster(
  dem,
  filename = "./data_procesada/dem_cuenca_lerma1.tif",
  overwrite = TRUE
)

pendiente <- terra::terrain(dem, v = "slope", unit = "radians")
aspecto <- terra::terrain(dem, v = "aspect", unit = "radians")
hillshade <- terra::shade(
  pendiente,
  aspecto,
  angle = 45,
  direction = 45
)
terra::writeRaster(
  hillshade,
  filename = "./data_procesada/hillshade_cuenca_lerma1.tif",
  overwrite = TRUE
)

hillshade_df <- as.data.frame(hillshade, xy = TRUE, na.rm = TRUE)
names(hillshade_df)[3] <- "hillshade"
limites_zoom <- st_bbox(cuenca_zoom)

mapa_topografico <- ggplot() +
  geom_raster(
    data = hillshade_df,
    aes(x = x, y = y, fill = hillshade)
  ) +
  scale_fill_gradient(
    name = "Sombreado",
    low = "grey10",
    high = "grey95"
  ) +
  geom_sf(
    data = cuenca_zoom,
    fill = NA,
    color = "#D73027",
    linewidth = 0.8
  ) +
  coord_sf(
    xlim = c(limites_zoom[["xmin"]], limites_zoom[["xmax"]]),
    ylim = c(limites_zoom[["ymin"]], limites_zoom[["ymax"]]),
    expand = FALSE
  ) +
  labs(
    title = "Modelo topográfico de la cuenca Río Lerma 1",
    subtitle = "Hillshade derivado del DEM",
    x = NULL,
    y = NULL
  ) +
  theme_minimal()

ggsave(
  filename = "./imgs/hillshade_cuenca_lerma1.png",
  plot = mapa_topografico,
  width = 10,
  height = 8,
  dpi = 300,
  bg = "white"
)

print(mapa_topografico)
