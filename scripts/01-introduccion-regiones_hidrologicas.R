library(sf)
library(ggplot2)

setwd("/Users/geotec/school/CentroGeo/MCIG/4cuatri/Hidrogeomatica/proyecto/")

cuencas=st_read("./data_original/cuencas2020.gpkg")
ents=st_read("./data_original/estados2020.gpkg")

estado_zoom <- ents[ents$cve_ent == "15", ]
cuenca_destacada <- cuencas[cuencas$id_cuenca == 1201, ]
limites_zoom <- st_bbox(estado_zoom)
cuencas_en_zoom <- cuencas[
  lengths(st_intersects(cuencas, estado_zoom)) > 0,
  c("id_rha", "nom_rha")
]
cuencas_en_zoom <- st_intersection(cuencas_en_zoom, estado_zoom["cve_ent"])
regiones_intersectan <- unique(
  st_drop_geometry(cuencas_en_zoom)[c("id_rha", "nom_rha")]
)
cat("\nRegiones hidrológicas que intersectan con cve_ent = \"15\":\n")
print(regiones_intersectan, row.names = FALSE)

cuencas_etiquetas <- aggregate(
  cuencas_en_zoom,
  by = list(id_rha = cuencas_en_zoom$id_rha),
  FUN = function(x) x[1]
)
cuencas_etiquetas <- st_point_on_surface(cuencas_etiquetas)

mapa_regiones_hidrologicas <- ggplot() +
  geom_sf(
    data = cuencas,
    aes(fill = factor(id_rha)),
    color = "grey65",
    linewidth = 0.01
  ) +
  geom_sf(data = ents, fill = NA, color = "black", linewidth = 0.55) +
  geom_sf(
    data = cuenca_destacada,
    fill = "#FF2C2C",
    color = "#C62828",
    alpha = 0.45,
    linewidth = 1,
    inherit.aes = FALSE
  ) +
  geom_sf_label(
    data = cuencas_etiquetas,
    aes(label = nom_rha),
    color = "black",
    fill = "#FFFFFFE6",
    label.padding = grid::unit(0.08, "lines"),
    linewidth = 0,
    fontface = "bold",
    size = 3
  ) +
  scale_fill_viridis_d(name = "RHA", option = "mako") +
  coord_sf(
    xlim = c(limites_zoom[["xmin"]], limites_zoom[["xmax"]]),
    ylim = c(limites_zoom[["ymin"]], limites_zoom[["ymax"]]),
    expand = FALSE
  ) +
  labs(
    title = "Regiones hidrológicas del Estado de México",
    # subtitle = "Municipios que intersectan con el estado"
  ) +
  theme_minimal()

ggsave(
  filename = "./img/01-introduccion/mapa_regiones_hidrologicas.png",
  plot = mapa_regiones_hidrologicas,
  width = 10,
  height = 8,
  dpi = 300,
  bg = "white"
)

print(mapa_regiones_hidrologicas)
