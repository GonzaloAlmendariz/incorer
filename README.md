
<!-- README.md se genera a partir de README.Rmd. Edita este archivo. -->

# incorer <img src="man/figures/logo.svg" align="right" height="110" alt="Logo de IncoreR" />

incorer es un paquete de R para consultar y comparar las regiones del Perú con los datos
del Índice de Competitividad Regional (INCORE). Genera tablas, rankings, mapas, series y un
informe por región.

El INCORE es elaborado cada año por el Instituto Peruano de Economía (IPE). Resume 42
indicadores en seis pilares: entorno económico, laboral, infraestructura, salud, educación e
instituciones. Cada una de las 25 regiones recibe un puntaje de 0 a 10. El paquete trabaja
con esos puntajes y también con el valor de cada indicador en su unidad original, como el
porcentaje de niños con anemia.

Puede servir para el diagnóstico de una región en un gobierno regional o local, para
compararla con otras o para los gráficos de una investigación.

## Formas de consulta

- **Sin usar R:** [IncoreR Web](https://gonzaloalmendariz.github.io/ladatafora/incorer-web.html)
  muestra los mismos datos en el navegador.
- **Con R:** se instala el paquete, como se indica a continuación. El
  [manual](https://gonzaloalmendariz.github.io/ladatafora/manual-incorer.html) contiene un
  ejemplo de cada función.

## Instalación

``` r
# install.packages("remotes")
remotes::install_github("GonzaloAlmendariz/incorer", dependencies = TRUE)
```

La base se descarga del sitio del IPE la primera vez que se usa y queda guardada
en el equipo.

## Uso

``` r
library(incorer)
#> Los datos del INCORE son del Instituto Peruano de Economía (IPE).
#> La cita se obtiene con citar_incore().

general_barras(2025, resaltar = c("Arequipa", "Cusco", "Loreto"))
```

<img src="man/figures/README-barras-1.png" alt="Barras con el puntaje general de las 25 regiones en 2025. Se destacan Arequipa, Cusco y Loreto." width="100%" />

``` r
valor_mapa(2025, "SAL2")
```

<img src="man/figures/README-mapa-1.png" alt="Mapa del Perú con el porcentaje de niños con anemia en cada región, edición 2025." width="100%" />

``` r
general_tabla(2023:2025, regiones = c("gr_sur", "-Ica"))
#> # A tibble: 7 × 4
#>   region   puntaje_2023 puntaje_2024 puntaje_2025
#>   <chr>           <dbl>        <dbl>        <dbl>
#> 1 Apurímac         4.8          5            5.1 
#> 2 Arequipa         6.59         6.63         6.91
#> 3 Ayacucho         4.35         4.61         4.85
#> 4 Cusco            5.08         5.5          5.76
#> 5 Moquegua         7.22         7.37         7.38
#> 6 Puno             3.77         4.04         4.21
#> 7 Tacna            6.27         6.29         6.43
```

Los gráficos de esta página usan las letras del paquete, que se activan con
`letras_incore()`.

### Ficha de una región

``` r
ficha_region("Cusco", 2025)
```

<img src="man/figures/README-ficha-1.png" alt="Ficha de Cusco: puntaje y puesto en 2025, puntaje por pilar, evolución e indicadores en los primeros y en los últimos puestos." width="100%" />

`informe_region("Cusco", 2025)` genera un documento HTML o de Word con el detalle
de los 42 indicadores.

### Cambio de una región

Puntos que aportó cada pilar al cambio del puntaje general de Puno entre dos
ediciones. Con `pilar = "SAL"`, el gráfico muestra los indicadores de Salud:

``` r
general_aportes(2024, 2025, "Puno")
```

<img src="man/figures/README-aportes-1.png" alt="Aporte de cada pilar al cambio del puntaje general de Puno de 2024 a 2025. Entorno económico y Educación suman, e Instituciones, Laboral y Salud restan." width="100%" />

### Simulación

Puntaje y puesto de Puno si la anemia bajara a 35 % y el acceso a saneamiento
subiera a 70 %, con todo lo demás igual:

``` r
simular_puntaje(2025, "Puno", c(SAL2 = 35, INF2 = 70)) |>
  dplyr::select(nombre, puntaje_actual, puntaje_simulado,
                puesto_actual, puesto_simulado)
#> # A tibble: 5 × 5
#>   nombre           puntaje_actual puntaje_simulado puesto_actual puesto_simulado
#>   <chr>                     <dbl>            <dbl>         <int>           <int>
#> 1 Anemia infantil           0.277             5.28            25              10
#> 2 Hogares con acc…          3.43              5.60            24              18
#> 3 Infraestructura           3.99              4.30            25              24
#> 4 Salud                     5.02              5.74            21              20
#> 5 Índice de Compe…          4.21              4.38            23              20
```

### Peso de los pilares

En el INCORE los seis pilares pesan lo mismo. La franja muestra los puestos que
alcanza cada región con otros pesos. Cuando las franjas de dos regiones se
superponen, su orden puede depender de los pesos:

``` r
general_ponderacion(2025, resaltar = "Madre de Dios")
```

<img src="man/figures/README-ponderacion-1.png" alt="Rango de puestos de cada región si cambia el peso de los pilares. Madre de Dios va del 9 al 19." width="100%" />

### Brecha entre regiones

La franja va del puntaje promedio de las cinco regiones más bajas al de las cinco más
altas. De 2016 a 2025 la brecha se redujo en Infraestructura y aumentó en Salud. La
línea discontinua es una región, en este caso Puno:

``` r
general_brechas(2016:2025, region = "Puno")
```

<img src="man/figures/README-brechas-1.png" alt="Evolución de la brecha entre las cinco regiones más altas y las cinco más bajas en cada pilar, de 2016 a 2025, con la posición de Puno." width="100%" />

### IncoreR Web

``` r
explorar_incore()
```

Abre en el navegador una página con el mapa, los puestos, el perfil de cada región y las
comparaciones. De cada región se obtiene un resumen en una página, para imprimirlo o
compartirlo. El menú “Análisis” reúne la matriz, la relación entre indicadores, las
brechas, el simulador y el peso de los pilares, cada uno con una explicación animada. Cada
pantalla muestra el código de R que produce el mismo resultado.

![Pantalla de inicio de IncoreR Web](man/figures/explorador.png)

La página es un solo archivo HTML y funciona sin conexión. Se puede guardar con
`explorar_incore("incorer-web.html")`.

## Funciones

| Familia | Contenido |
|----|----|
| `general_*` | Puntaje general y puntaje de los pilares |
| `indc_*` | Puntaje de cada indicador, de 0 a 10 |
| `valor_*` | Valor de cada indicador en su unidad original |
| `bivalor_*` | Relación entre dos o más indicadores |
| `*_cambio`, `general_puestos` | Comparación entre ediciones |
| `ficha_region`, `informe_region` | Resumen y detalle de una región |
| `informe_edicion` | Resultados de las 25 regiones en una edición |
| `simular_puntaje`, `regiones_similares` | Escenarios y regiones con un perfil parecido |
| `rango_puestos`, `general_ponderacion`, `ponderar_pilares` | Puestos con otros pesos para los pilares |
| `brecha_regiones`, `general_brechas` | Distancia entre las regiones más altas y las más bajas |
| `diferencia_regiones`, `general_diferencia` | Aporte de cada pilar e indicador a la diferencia entre dos regiones |
| `cambio_region`, `general_aportes` | Aporte de cada pilar e indicador al cambio de una región entre dos ediciones |
| `cambio_indicadores` | Aporte de cada indicador al cambio del promedio de las regiones |
| `comparar_metodos`, `general_metodos` | Puestos con otros métodos de cálculo |
| `consistencia_pilares` | Relación entre los indicadores de un mismo pilar |
| `letras_incore`, `tema_incore` | Letras y tema de los gráficos |
| `explorar_incore` | Página interactiva |
| `leer_*`, `incore_*` | Lectura y elección de la base |
| `fuentes_indicadores`, `citar_incore` | Fuentes, notas del IPE y cita de los datos |
| `catalogo_*` | Códigos de pilares, indicadores y regiones |

Las regiones se escriben por nombre (`"Arequipa"`), código (`"AQP"`) o grupo
(`"gr_costa"`), y un guion delante las excluye (`"-Lima*"`). Los indicadores se
buscan con `buscar_indicador("agua")` y la lista completa está en
`catalogo_indicadores()`.

El código del manual está en [manual/manual-incorer.qmd](manual/manual-incorer.qmd).

## Otras ediciones

La base por defecto es la del INCORE 2025, con las ediciones de 2016 a 2025. Para
usar otra, descarga el archivo desde el
[banco de datos del IPE](https://incoreperu.pe/recursos/banco-datos) e indica su
ruta:

``` r
incore_base("ruta/del/archivo.xlsx")
```

## Fuentes y condiciones de uso

Los datos y el índice son del Instituto Peruano de Economía. En todo trabajo que los
use corresponde citar esta fuente:

> Instituto Peruano de Economía. (2025). Índice de Competitividad Regional (INCORE)
> 2025 \[Base de datos\]. <https://incoreperu.pe>

`citar_incore()` devuelve la cita, también en BibTeX. Los gráficos, las tablas con formato,
la ficha y los informes incluyen la fuente. `fuentes_indicadores()` devuelve las notas del
IPE sobre cada indicador.

Los
[términos del IPE](https://incoreperu.pe/terminos-y-politica-de-privacidad) admiten el uso
con fines informativos y educativos, y prohíben la reproducción, modificación o
distribución con fines comerciales sin autorización. El paquete es independiente
del IPE y no incluye la base.

El mapa proviene de [Natural Earth](https://www.naturalearthdata.com/about/terms-of-use/),
que es de dominio público. El código tiene licencia MIT.
