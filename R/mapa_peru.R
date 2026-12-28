#' Descargar el mapa de las regiones
#'
#' Los gráficos usan [peru_mapa], que ya viene en el paquete y no necesita
#' descarga. Esta función construye un mapa con las mismas regiones a partir de los
#' límites de GADM, que tienen más detalle.
#'
#' GADM admite el uso académico y no comercial. Redistribuir sus límites o usarlos
#' con fines comerciales necesita su permiso (<https://gadm.org/license.html>).
#'
#' @param path Carpeta donde se guarda la descarga.
#' @param version Versión de GADM.
#' @param simplificar Tolerancia para simplificar los límites, en grados. Con 0
#'   no se simplifican.
#' @param refresh_cache Si es `TRUE`, vuelve a construir el mapa guardado.
#' @param nombre_lima_star Nombre de la región que reúne Lima y Callao.
#' @return Un objeto `sf` con las columnas `region` y `geometry`.
#' @family regiones
#' @examples
#' \dontrun{
#' general_mapa(2025, mapa_sf = mapa_peru())
#' }
#' @export
mapa_peru <- function(path = NULL,
                      version = "4.1",
                      simplificar = 0,
                      refresh_cache = FALSE,
                      nombre_lima_star = "Lima*") {
  .requiere("geodata", "descargar los límites de GADM")
  if (is.null(path)) path <- .carpeta_cache()
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  archivo <- file.path(path, sprintf(
    "mapa_peru_gadm%s_s%g_%s.rds", version, simplificar,
    gsub("[^A-Za-z0-9]+", "_", nombre_lima_star)
  ))
  if (file.exists(archivo) && !isTRUE(refresh_cache)) return(readRDS(archivo))

  limites <- geodata::gadm("PER", level = 2, path = path, version = version)
  limites <- sf::st_as_sf(limites)
  dep <- .simplificar(limites$NAME_1)
  prov <- .simplificar(limites$NAME_2)
  dic <- catalogo_region()
  region <- dic$nombre[match(dep, .simplificar(dic$nombre))]
  region[dep == "lima"] <- "Lima Provincias"
  region[dep == "callao" | (dep == "lima" & prov == "lima")] <- nombre_lima_star
  # GADM 4.1 puede listar la provincia de Lima como un departamento aparte.
  region[dep == "lima province"] <- nombre_lima_star
  if (anyNA(region)) {
    stop("GADM contiene departamentos no previstos: ",
         paste(unique(limites$NAME_1[is.na(region)]), collapse = ", "), ".",
         call. = FALSE)
  }

  nombres <- sort(unique(region))
  geometria <- do.call(c, lapply(nombres, function(r) {
    sf::st_union(sf::st_geometry(limites)[region == r])
  }))
  mapa <- sf::st_sf(region = nombres, geometry = geometria)
  if (simplificar > 0) {
    mapa <- .simplificar_mapa(mapa, simplificar)
  }
  mapa <- sf::st_make_valid(mapa)
  saveRDS(mapa, archivo)
  mapa
}
