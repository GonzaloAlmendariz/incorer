.par_indicadores <- function(edicion, ind_x, ind_y, regiones, usar_codigos,
                             incluir_peru) {
  x <- .un_indicador(ind_x, usar_codigos, nombre = "ind_x")
  y <- .un_indicador(ind_y, usar_codigos, nombre = "ind_y")
  if (x == y) {
    stop("`ind_x` e `ind_y` son el mismo indicador.", call. = FALSE)
  }
  df <- .datos("valor", edicion, NULL, c(x, y), regiones, usar_codigos,
               incluir_peru)
  list(x = x, y = y, datos = df)
}

# 1 si el dato está por encima de sus vecinos en la serie y -1 si está por debajo.
.lado_rotulo <- function(x) {
  n <- length(x)
  if (n < 2) return(rep(1, n))
  vecinos <- rowMeans(cbind(c(NA, x[-n]), c(x[-1], NA)), na.rm = TRUE)
  ifelse(x >= vecinos, 1, -1)
}
