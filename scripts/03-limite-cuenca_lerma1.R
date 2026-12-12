library(sf)
library(ggplot2)

setwd("/Users/geotec/school/CentroGeo/MCIG/4cuatri/Hidrogeomatica/proyecto/")

cuencas <- st_read("./data_original/cuencas2020.gpkg")
ents <- st_read("./data_original/estados2020.gpkg")
muns <- st_read("./data_original/municipios2020.gpkg")

cuenca_zoom <- cuencas[cuencas$id_cuenca == 1201, ]
muns <- st_transform(muns, st_crs(cuencas))
muns_en_cuenca <- muns[lengths(st_intersects(muns, cuenca_zoom)) > 0, ]
muns_en_cuenca <- st_make_valid(muns_en_cuenca)
municipios_intersectan <- unique(
  st_drop_geometry(muns_en_cuenca)[c("cve_mun", "nom_mun", "nom_ent")]
)
cat("\nMunicipios que intersectan con id_cuenca = 1201:\n")
print(municipios_intersectan, row.names = FALSE)

muns_en_cuenca <- st_intersection(muns_en_cuenca["nom_mun"], cuenca_zoom)
muns_etiquetas <- aggregate(
  muns_en_cuenca,
  by = list(nom_mun = muns_en_cuenca$nom_mun),
  FUN = function(x) x[1]
)
muns_etiquetas <- st_point_on_surface(muns_etiquetas)

limites_zoom <- st_bbox(cuenca_zoom)
margen_x <- (limites_zoom[["xmax"]] - limites_zoom[["xmin"]]) * 0.15
margen_y <- (limites_zoom[["ymax"]] - limites_zoom[["ymin"]]) * 0.10

mapa_cuenca_lerma1 <- ggplot() +
  geom_sf(
    data = cuencas,
    aes(fill = factor(id_rha)),
    color = "grey65",
    linewidth = 0.01
  ) +
  geom_sf(data = ents, fill = NA, color = "black", linewidth = 0.55) +
  geom_sf(data = muns, fill = NA, color = "grey35", linewidth = 0.12) +
  geom_sf(
    data = cuenca_zoom,
    fill = "#FF2C2C",
    color = "#C62828",
    alpha = 0.45,
    linewidth = 1,
    inherit.aes = FALSE
  ) +
  geom_sf_label(
    data = muns_etiquetas,
    aes(label = nom_mun),
    color = "black",
    fill = "#FFFFFFE6",
    label.padding = grid::unit(0.08, "lines"),
    linewidth = 0,
    fontface = "bold",
    size = 2.5
  ) +
  scale_fill_viridis_d(name = "RHA", option = "mako") +
  coord_sf(
    xlim = c(limites_zoom[["xmin"]] - margen_x, limites_zoom[["xmax"]] + margen_x),
    ylim = c(limites_zoom[["ymin"]] - margen_y, limites_zoom[["ymax"]] + margen_y),
    expand = FALSE
  ) +
  labs(
    title = "Municipios de la cuenca Río Lerma 1",
    # subtitle = "Municipios que intersectan la cuenca"
  ) +
  theme_minimal()

ggsave(
  filename = "./imgs/mapa_cuenca_lerma1.png",
  plot = mapa_cuenca_lerma1,
  width = 10,
  height = 8,
  dpi = 300,
  bg = "white"
)

print(mapa_cuenca_lerma1)

