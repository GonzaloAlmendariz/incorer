#' Descargar y preparar el mapa sf de regiones del Perú para INCORE (con caché)
#'
#' Crea un `sf` con una fila por región INCORE, incluyendo:
#' - Regiones estándar (Amazonas, Arequipa, ...),
#' - **Lima Provincias** (departamento de Lima sin la Provincia de Lima),
#' - **Lima*** (Provincia de Lima + Callao).
#'
#' @param path Carpeta de caché para los archivos GADM/resultado. Por defecto,
#'   se usa `tools::R_user_dir("incorer","cache")`.
#' @param version Versión de GADM (p. ej. "4.1").
#' @param simplificar Tolerancia de simplificación (0 = sin simplificar).
#' @param refresh_cache Logical. Si `TRUE`, ignora/elimina el RDS cacheado.
#' @param nombre_lima_star Nombre a usar para Lima* (default "Lima*").
#' @return Objeto `sf` con columnas `region` y `geometry`.
#' @export
mapa_peru <- function(path = NULL,
                      version = "4.1",
                      simplificar = 0,
                      refresh_cache = FALSE,
                      nombre_lima_star = "Lima*") {

  if (!requireNamespace("geodata", quietly = TRUE)) stop("Falta 'geodata'.")
  if (!requireNamespace("sf", quietly = TRUE))       stop("Falta 'sf'.")
  if (!requireNamespace("dplyr", quietly = TRUE))    stop("Falta 'dplyr'.")
  if (!requireNamespace("stringr", quietly = TRUE))  stop("Falta 'stringr'.")

  # --- Carpeta y clave de caché ---
  cache_dir <- if (is.null(path)) {
    if (requireNamespace("tools", quietly = TRUE)) tools::R_user_dir("incorer", which = "cache") else tempdir()
  } else path
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

  cache_key <- sprintf("mapa_peru_gadm%s_s%g_v3_%s.rds", version, simplificar, gsub("[^A-Za-z0-9]+","_", nombre_lima_star))
  cache_rds <- file.path(cache_dir, cache_key)

  if (isTRUE(refresh_cache) && file.exists(cache_rds)) {
    try(unlink(cache_rds, force = TRUE), silent = TRUE)
  }
  if (file.exists(cache_rds)) {
    mapa_sf <- readRDS(cache_rds)
    if (!inherits(mapa_sf, "sf")) stop("El RDS de caché no es un objeto sf.")
    return(mapa_sf)
  }

  # --- Descargar/leer GADM (nivel 2) ---
  gadm2 <- geodata::gadm(country = "PER", level = 2, path = cache_dir,
                         version = version, geometry = "sf")
  if (inherits(gadm2, "SpatVector")) gadm2 <- sf::st_as_sf(gadm2)

  gadm2 <- dplyr::mutate(
    gadm2,
    dep_raw  = stringr::str_squish(.data$NAME_1),
    prov_raw = stringr::str_squish(.data$NAME_2)
  )

  # --- Piezas especiales para Lima ---
  # Provincia de Lima (capital)
  prov_lima <- gadm2 |>
    dplyr::filter(.data$dep_raw == "Lima", .data$prov_raw == "Lima") |>
    dplyr::summarise(geometry = sf::st_union(.data$geometry), .groups = "drop")

  # Callao (región constitucional)
  callao <- gadm2 |>
    dplyr::filter(.data$dep_raw == "Callao") |>
    dplyr::summarise(geometry = sf::st_union(.data$geometry), .groups = "drop")

  if (nrow(prov_lima) == 0L) stop("No se encontró la Provincia de Lima en GADM.")
  if (nrow(callao)   == 0L)  stop("No se encontró Callao en GADM.")

  # Lima* = Provincia de Lima + Callao
  lima_star <- sf::st_make_valid(sf::st_union(prov_lima$geometry, callao$geometry))
  lima_star <- sf::st_as_sf(
    data.frame(region = nombre_lima_star, geometry = lima_star),
    crs = sf::st_crs(gadm2)
  )

  # Lima Provincias = Dpto. Lima - Prov. Lima
  lima_provincias <- gadm2 |>
    dplyr::filter(.data$dep_raw == "Lima", .data$prov_raw != "Lima") |>
    dplyr::summarise(geometry = sf::st_union(.data$geometry), .groups = "drop")

  if (nrow(lima_provincias) == 0L) {
    # geom vacío válido (no debería ocurrir)
    lima_provincias <- sf::st_as_sf(
      data.frame(region = "Lima Provincias", geometry = sf::st_sfc(sf::st_polygon())),
      crs = sf::st_crs(gadm2)
    )
  } else {
    lima_provincias <- sf::st_as_sf(
      data.frame(region = "Lima Provincias",
                 geometry = sf::st_make_valid(lima_provincias$geometry)),
      crs = sf::st_crs(gadm2)
    )
  }

  # --- Resto de departamentos (excluye Lima y Callao por completo) ---
  otros <- gadm2 |>
    dplyr::filter(!.data$dep_raw %in% c("Lima", "Callao")) |>
    dplyr::group_by(.data$dep_raw) |>
    dplyr::summarise(geometry = sf::st_union(.data$geometry), .groups = "drop") |>
    dplyr::rename(region = .data$dep_raw)

  # Homologación de nombres con acentos
  otros$region <- dplyr::recode(
    otros$region,
    "Ancash"     = "Áncash",
    "Apurimac"   = "Apurímac",
    "Huanuco"    = "Huánuco",
    "Junin"      = "Junín",
    "San Martin" = "San Martín"
  )

  # --- Ensamble final (NO incluir "Lima Province") ---
  mapa_sf <- dplyr::bind_rows(otros, lima_star, lima_provincias) |>
    dplyr::mutate(region = stringr::str_squish(.data$region)) |>
    dplyr::arrange(.data$region)

  # Simplificación opcional
  if (is.numeric(simplificar) && simplificar > 0) {
    mapa_sf <- sf::st_simplify(mapa_sf, dTolerance = simplificar, preserveTopology = TRUE)
  }
  mapa_sf <- sf::st_make_valid(mapa_sf)

  saveRDS(mapa_sf, cache_rds)
  mapa_sf
}