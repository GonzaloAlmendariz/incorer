# Construye data/peru_mapa.rda con los límites de Natural Earth (dominio público).
#
# Archivo: "Admin 1 - States, Provinces", sin lagos, escala 1:10 millones, de
# https://www.naturalearthdata.com/downloads/10m-cultural-vectors/
# Uso: Rscript data-raw/peru_mapa.R ruta/ne_10m_admin_1_states_provinces_lakes.shp

library(sf)
archivo <- commandArgs(trailingOnly = TRUE)[1]
limites <- read_sf(archivo)
limites <- limites[limites$adm0_a3 == "PER", ]

# "Lima*" reúne la provincia de Lima y el Callao, como en el INCORE.
region <- limites$name
region[region == "Lima"] <- "Lima Provincias"
region[region %in% c("Lima Province", "Callao")] <- "Lima*"
nombres <- sort(unique(region))
stopifnot(length(nombres) == 25)

sf_use_s2(FALSE)
peru_mapa <- st_sf(
  region = nombres,
  geometry = do.call(c, lapply(nombres, function(r) {
    st_cast(st_union(st_geometry(limites)[region == r]), "MULTIPOLYGON")
  }))
)
save(peru_mapa, file = "data/peru_mapa.rda", compress = "xz")
