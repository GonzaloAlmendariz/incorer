# incorer 0.15.0

* "Panorama", "Brechas", "Matriz" y "Datos" muestran los niveles del índice en orden: puntaje
  general, pilares e indicadores. Cada nivel es el promedio del que tiene debajo, y el pilar elegido
  se abre hacia sus indicadores. Es el mismo orden de las funciones `general_`, `indc_` y `valor_`.
* "Inicio" presenta el puntaje general y sus seis pilares, con acceso a cada uno.
* Cada pilar tiene un icono, el mismo en todas las pantallas, en los gráficos y en el resumen en una
  página.
* En "Ponderación", dos regiones empatadas ocupan renglones distintos del gráfico.

# incorer 0.14.0

* Las cinco pantallas de "Análisis" empiezan con una explicación: la definición y una figura
  animada de tres a cinco pasos, con los datos de la región elegida. Se puede repetir, ver un paso
  a la vez u ocultar.
* "Análisis" muestra menos datos al abrir. "Matriz" empieza con los seis pilares y agrega su
  lectura en palabras, "Simulador" empieza con los tres indicadores de menor puntaje, y el resto
  pasa a "Más detalle".
* "Ponderación" incluye un gráfico que une el puesto publicado de cada región con el que resulta
  de los pesos elegidos. El rango de puestos pasa a "Más detalle".
* El menú "Análisis" e "Inicio" incluyen una figura y una descripción de cada pantalla.

# incorer 0.13.0

* "Comparación" empieza con dos regiones: puntaje y puesto de cada una, el pilar en el que más se
  diferencian y los seis indicadores que más pesan en la diferencia. La evolución y las tablas
  pasan a "Más detalle". Se pueden agregar hasta cinco regiones.
* Cada región tiene su propia dirección, como `#/cusco` o `#/lima-provincias`. "Región" incluye un
  botón para copiarla o compartirla.
* Los indicadores destacados de "Región" se comparan con el valor nacional que publica el IPE, en
  lugar del promedio simple de las regiones. En pantalla son tres por lista, y cinco en el resumen
  en una página.
* El resumen en una página indica los empates y los puestos de la base que no siguen el orden de
  sus puntajes. "Acerca del índice" los enumera.

# incorer 0.12.0

* "Región" incluye el botón "Resumen en una página": puntaje, pilares, evolución e indicadores con
  mejor y peor puesto en una hoja A4, con la fuente. Se imprime, se guarda en PDF, se descarga como
  imagen o se comparte desde el teléfono. Reemplaza a "Copiar resumen" e "Imprimir".
* "Inicio" incluye una lista para elegir la región y nombra los seis pilares.
* Los indicadores con mejor y peor puesto de "Región" muestran su definición, el valor de la
  región y el promedio de las regiones.
* El recorrido de las ediciones en "Inicio" es más fluido en teléfonos de pocos recursos.

# incorer 0.11.0

* Cada pantalla muestra primero lo principal. El cambio por indicador, las tablas, los otros
  métodos de cálculo y las medidas adicionales se abren con el botón "Más detalle". Al imprimir
  se incluye todo.
* El menú reúne en "Análisis" las pantallas de uso menos frecuente, cada una con su descripción.
* "Relación" describe en una oración la correlación entre los dos indicadores.
* La lista de puestos de "Inicio" usa una barra por región, con el puntaje general.
* "Inicio" explica qué mide el INCORE y quién lo elabora.
* Los indicadores por habitante muestran su base en "Región", como "por habitante adulto", y el PBI,
  su equivalente en millones de soles.
* "Comparación" indica que la diferencia se calcula con todos los decimales.

# incorer 0.10.0

* IncoreR Web tiene un aspecto nuevo. El menú pasa a la parte superior y el contenido usa todo
  el ancho. El rojo queda reservado para la región elegida.
* Una regla de 0 a 10 con un trazo por región reemplaza las barras de puntaje: muestra el
  puntaje y la posición frente a las demás regiones.
* "Inicio" reúne el mapa, los puestos y la región elegida. "Región" muestra la posición de la
  región entre las 25.
* Los botones, las pestañas y los accesos tienen forma de botón en todas las pantallas.
* Los cinco colores de "Comparación" se distinguen también con daltonismo.
* Logo nuevo: el mapa del Perú con un cuadro por región.
* Los gráficos, los informes, las tablas y el manual usan los mismos colores que IncoreR Web. El
  rojo señala lo que se elige o se resalta, el verde petróleo un aumento y el ocre una
  reducción. Para usar otros colores están los argumentos de siempre.
* Los mapas marcan el contorno del Perú y los límites entre regiones con una línea oscura. La
  escala de colores es más breve, para que la línea se vea también en los puntajes altos.
* `letras_incore()` activa la letra Archivo en lugar de Inter y Literata.
* `ficha_region()` y `informe_region()` muestran la posición de la región entre las 25 en cada
  pilar. El informe la muestra también en cada indicador.

# incorer 0.9.0

Cambio de una región entre dos ediciones:

* `cambio_region()` reparte el cambio del puntaje general entre los pilares y los
  indicadores, y `general_aportes()` lo dibuja. Los aportes suman el cambio exacto.
  El efecto de los indicadores que el IPE agregó entre las dos ediciones va en una
  fila aparte.
* La columna `situacion` señala los indicadores sin medición nueva, en los que todas
  las regiones repiten el valor anterior, y los que ya tenían el puntaje mínimo o
  máximo.
* `cambio_indicadores()` hace el mismo reparto con el promedio de las regiones: el aporte de
  cada indicador y en cuántas regiones subió o bajó. También está en `informe_edicion()` y en
  "Panorama" de IncoreR Web.
* IncoreR Web muestra ese reparto en "Región", con los cinco indicadores que más
  sumaron y los cinco que más restaron. La pantalla tiene un recorrido de ayuda.

Dependencia del método de cálculo:

* `comparar_metodos()` calcula el puesto de cada región con otras decisiones: media
  geométrica, puntuación z, mínimo y máximo, orden, y sin cada uno de los
  indicadores. `general_metodos()` dibuja el rango de puestos. En IncoreR Web está al
  final de "Ponderación".
* `consistencia_pilares()` indica si los indicadores de un pilar se correlacionan entre
  sí, con el alfa de Cronbach y la correlación de cada indicador con su pilar.

Funciones de tablas y gráficos:

* `resaltar` está en todos los gráficos que muestran regiones: también en los mapas,
  los mapas de calor, las distribuciones, las diferencias con el promedio, los cambios
  entre ediciones y `bivalor_dispersion()`.
* `regiones` y `resaltar` aceptan también una tabla con la columna `region`, por ejemplo la de
  `general_tabla()` después de filtrarla.
* `indc_tabla()` y `valor_tabla()` reúnen indicadores de varios pilares si se omite `pilar`.
  `general_tabla()` acepta `largo = TRUE`, como las demás tablas.
* `valor_media()` compara cada región con el promedio en la unidad original.
* `label_indicador` elige entre el nombre y el código del indicador en todas las
  funciones. Los argumentos `subtitulo_nombre`, `facet_label_nombre`,
  `etiquetas_indicadores` y `highlight_regiones` siguen funcionando.
* `general_heatmap()` acepta un pilar, o los seis en una edición con
  `modo = "pilares"`. `general_tabla()` acepta `pilar`. `indc_heatmap()` acepta la
  edición como primer argumento.
* Una región tiene el mismo color en las dispersiones, las series y los radares, según
  el orden en que se pide. Es también el color que tiene en IncoreR Web.
* En las dispersiones, los puntos resaltados con casi el mismo dato se separan para que
  uno no tape al otro.
* `bivalor_dispersion()` dibuja la recta de regresión con `mostrar_recta = TRUE`.
* `valor_dispersion()` puede marcar el promedio de las regiones, como
  `indc_dispersion()`.
* `pilar` es ahora el segundo argumento de `general_mapa()`, e `indicadores`, el
  tercero de `indc_dispersion()` y `valor_dispersion()`, igual que en el resto de su
  familia. El código que los usaba por posición debe nombrarlos.
* Cada función está en un archivo con su nombre. Las partes comunes están en los
  archivos `g_*.R` y `*_helpers.R`.

IncoreR Web, además:

* "Ponderación" incluye la consistencia de los pilares, con el alfa de Cronbach y los
  indicadores que se correlacionan de forma negativa con el puntaje general.
* "Relación" muestra la correlación de Spearman junto a la de Pearson.
* "Relación" permite elegir la región y muestra la estimación de la recta para ella.
* En "Comparación", las regiones con casi el mismo puntaje en un pilar ya no se tapan.
* En Firefox, los valores del simulador se escribían con coma decimal. Ahora llevan punto,
  como el resto de la página.
* "Matriz" muestra las cifras de un pilar también en el teléfono y los nombres completos
  de los indicadores.

Informe y manual:

* `informe_region()` incluye el cambio desde la edición anterior: los indicadores que
  más sumaron y restaron, y los que no tienen una medición nueva.
* `informe_edicion()` genera un documento, en HTML o en Word, con los resultados de las
  25 regiones en una edición: mapa, puestos, pilares, cambio desde la edición anterior,
  brecha y puestos con otras ponderaciones.
* Cada página de ayuda enlaza las funciones relacionadas, y `?incorer` las reúne según la
  consulta.
* El manual explica el cambio de una región, los otros métodos de cálculo y la
  consistencia de los pilares.

Lectura de los valores en IncoreR Web:

* El PBI está en logaritmos en la base. "Panorama" y "Simulador" muestran también su
  equivalente en millones de soles.
* Los valores por habitante llevan su base, por ejemplo "8.6 por 10,000 personas". La
  resolución de expedientes judiciales se muestra como porcentaje, también en R.

Accesibilidad:

* Los gráficos llevan un texto alternativo con su tipo, su título y las regiones con el
  dato más alto y más bajo. Quarto y R Markdown lo incluyen en las páginas web, para los
  lectores de pantalla. Se reemplaza con `labs(alt = "...")`.
* El color de la cuarta región en "Comparación" se distingue del de la primera también con
  daltonismo. IncoreR Web se revisó con axe-core en sus once pantallas.
* Las tablas de los informes se recorren con el teclado cuando no caben en la pantalla.

Correcciones:

* Con `options(incorer.base = "archivo.xlsx")` un archivo del equipo es la base de todas las
  sesiones. `citar_incore()` ya no necesita descargar la base.
* La fuente de `general_aportes()` y `general_diferencia()` es la base en uso, como en los
  demás gráficos. Las ediciones anteriores de la base están actualizadas por el IPE y sus
  puestos pueden diferir de los del informe de cada año. Se explica en `incore_base()`,
  en el manual, en los informes y en "Acerca del índice".
* Si un indicador no tiene dato en la edición pedida, el error indica en cuáles lo tiene.
* Con una ruta relativa, como `incore_base("INCORE_2026.xlsx")`, los informes no encontraban
  la base.
* En un mapa de menos de 4 pulgadas de alto, como los de un documento de Quarto en PDF, la
  escala de color cubría parte de Loreto.
* Una tabla con `gt = TRUE` impedía generar un documento de Quarto en el formato Typst.
* `informe_region()` e `informe_edicion()` se pueden usar dentro de un documento de Quarto o R
  Markdown, por ejemplo para generar los informes de varias regiones.
* `incore_actualizar()` borraba la copia guardada antes de descargar la nueva. Ahora la
  reemplaza solo si la descarga termina, y sin conexión la conserva.
* Una selección de regiones vacía, como la de un filtro sin resultados, incluía a las
  25. Ahora es un error.
* Si una región o un pilar se escribe en el lugar de la edición, el error indica cómo
  pasarlo, por ejemplo `region = "Puno"`. Los argumentos que faltan y los archivos que no
  son de Excel tienen también un mensaje en español.
* Un indicador escrito en el lugar del pilar tiene la misma indicación, por ejemplo
  `indicadores = "SAL2"`.
* `traducir_codigo()` traduce códigos de regiones, pilares e indicadores sin indicar el
  catálogo.
* Al unir los archivos de dos años, las ediciones que están en ambos aparecían dos veces y las
  tablas fallaban. Ahora se usa la primera fila de cada dato, con un aviso.
* En un gráfico pequeño, como el del panel de RStudio, los nombres de las 25 regiones, los puntos y
  los valores de `*_media()` y `*_cambio()` ya no se superponen.
* Los valores escritos como texto se leen también con separador de miles o con "%", y un
  texto que no es un número produce un aviso. Antes quedaba como dato que falta, sin avisar.
* Los mensajes avisan cuando se escribe un código con `usar_codigos = FALSE`.
* `pilar = "GEN"` equivale a omitir el pilar también en las brechas, los aportes y las
  diferencias.
* Un gráfico con la leyenda oculta podía mostrarla si sus rótulos eran largos.
* Los ejes de `general_diferencia()` redondeaban marcas como 0.025 a 0.03.
* La documentación atribuía el mapa del paquete a GADM. Sus límites son de Natural
  Earth, de dominio público, y se pueden redistribuir. `data-raw/peru_mapa.R`
  permite reconstruirlo. `mapa_peru()` sí descarga los límites de GADM, que no se
  pueden redistribuir sin permiso.
* Con la opción de movimiento reducido del equipo, los gráficos de IncoreR Web
  aparecen sin animación de entrada.

# incorer 0.8.0

Brecha entre regiones:

* `brecha_regiones()` compara en cada edición el puntaje de las regiones más altas
  con el de las más bajas, en el índice, los pilares o los indicadores.
  `general_brechas()` dibuja su evolución. El cálculo usa solo los indicadores con
  dato en todas las ediciones elegidas y una misma escala.
  Con `region` se agrega una región y su distancia a las más altas.
* IncoreR Web tiene la pantalla "Brechas", con la evolución, las regiones de cada
  grupo y el cambio por pilar o indicador.
  También indica cuánto le falta a la región elegida para alcanzar el promedio de las
  de mayor puntaje. "Región" tiene un acceso directo.

Diferencia entre dos regiones:

* `diferencia_regiones()` reparte la diferencia del puntaje general entre los pilares
  y los indicadores, y `general_diferencia()` lo dibuja. Los aportes suman la
  diferencia exacta.
* IncoreR Web muestra ese reparto en "Comparación", con los indicadores que más
  favorecen a cada región. En el teléfono, la tabla de tres regiones cabe completa.
  La tarjeta se descarga como imagen.

Uso sin indicar la edición:

* `edicion` y `ediciones` se pueden omitir. `general_barras()` usa la más reciente de
  la base y `general_largo()`, todas. `general_cambio(2021)` compara con la más
  reciente. Las llamadas que ya indicaban la edición no cambian.

Ediciones nuevas del INCORE:

* Los indicadores se reconocen por su nombre. Antes valía el número, y si el IPE
  retiraba uno y renumeraba el resto, el paquete comparaba indicadores distintos.
* Un indicador nuevo recibe el código siguiente de su pilar, por ejemplo `LAB8`, y
  aparece en las tablas, los gráficos, el informe e IncoreR Web.
* `incore_base()` lee la base en el momento e informa qué indicadores son nuevos,
  cambiaron de nombre o ya no tienen dato. Un archivo que no es del INCORE no
  reemplaza la base en uso.
* La lectura admite otros encabezados, títulos sobre la tabla, los datos en otra
  hoja y números con coma decimal.

Manual:

* Pesa la mitad (8 MB en lugar de 17). En el teléfono el código se lee completo y los
  gráficos se amplían al tocarlos. Todas las imágenes tienen texto alternativo.

Informe:

* Empieza con un resumen escrito de la región, igual al de IncoreR Web.
* Incluye la brecha entre regiones, con la distancia de la región a las de mayor
  puntaje y su evolución por pilar.
* En el teléfono, el nombre del indicador ocupa todo el ancho y el gráfico de rangos
  tiene letra más grande.
* En la primera edición, donde no hay evolución, la ficha y el informe muestran el
  puntaje de la región entre las demás.
* En Word, las tablas ya no se dividen entre páginas ni se separan de su título.
* Cada página lleva la fuente y su número al pie, y las imágenes tienen texto
  alternativo. Los puestos sin dato aparecen como "s. d.".

Mapas:

* En `general_mapa()`, `indc_mapa()` y `valor_mapa()`, todas las regiones llevan su
  nombre completo. Los rótulos que no entran en la región van a la izquierda del
  mapa, con una línea que los une a ella. Ya no se usan códigos al pie.
* La escala de color va arriba a la izquierda, donde no tapa los rótulos.

Tamaño de los gráficos:

* El título, el subtítulo y la fuente se reparten en renglones según el ancho real.
  Antes se cortaban en un panel pequeño, como el de RStudio.
* Los nombres de las regiones y los títulos de ejes y paneles se reducen cuando no
  hay espacio suficiente, para que no se superpongan.
* En un gráfico con menos área que 5.8 por 5.2 pulgadas, la letra, los puntos y las
  líneas se reducen en la misma proporción. Los datos conservan su espacio en el
  panel de RStudio de una laptop.
  Si hay demasiados paneles para el alto disponible, un aviso indica el recomendado.
* En `valor_largo()` las líneas ya no se cortan en el borde de su panel y los ejes
  llevan menos marcas.
* En un gráfico angosto, la leyenda se reparte en filas, y los nombres y valores junto
  a los datos se reducen. Antes se cortaban en el borde.
* En un mapa pequeño, los nombres se reducen con él y no salen de su región.
* `ficha_region()` se reduce completa en un espacio menor que el recomendado. Antes
  sus textos se superponían.

Mensajes de error:

* `indc_barras()` y `valor_barras()` aceptan el indicador en segundo lugar, como
  `indc_barras(2025, "SAL2")`. Antes respondían que no era un pilar.
* Los errores sugieren el indicador con su código, el grupo de regiones y la parte de
  Lima que corresponde.

Gráficos por indicador:

* En `indc_largo()`, `valor_largo()`, `indc_distribucion()`, `valor_distribucion()` e
  `indc_radar()`, `pilar` se puede omitir si `indicadores` los nombra.
* `indc_tabla()` y `valor_tabla()` también deducen el pilar. Con `gt = TRUE`, el valor
  que no muestra su unidad la lleva al pie. La nota nombra cada fuente una vez.
* En los gráficos de cambio, una diferencia que se escribe como cero aparece como
  "Sin cambio". Antes se pintaba como mejora o retroceso.
* Los ejes usan el mismo separador de miles que los datos.
* Las unidades que la base termina con un punto se muestran sin él.
* Si falta un argumento, el mensaje dice cuál y da un ejemplo.

Navegación en IncoreR Web:

* "Ir al contenido" lleva al contenido de la pantalla. Antes abría Inicio.
* Al volver atrás o recargar, la página queda en el mismo lugar.
* Después de buscar una región, el teclado sigue desde su contenido y no desde el menú.

IncoreR Web, en "Matriz" y "Relación":

* La matriz de un pilar ocupa todo el ancho, con los nombres de los indicadores en
  horizontal. En pantallas angostas siguen en vertical, sin espacio vacío.
* "Relación" indica la región que más influye en la correlación y su valor sin ella.
* "Acerca del índice" enumera los cálculos propios, que no son del IPE.
* En tabletas y teléfonos el encabezado muestra "INCORE" y su edición junto al IPE.

IncoreR Web, al elegir un indicador en "Panorama":

* Qué mide y en qué sentido da más puntaje aparece debajo de los filtros.
* El panel de la región muestra su valor, el cambio desde la edición anterior y los
  demás indicadores del pilar.
* Si no tiene dato en la edición elegida, un solo aviso lleva a la más cercana.
* La imagen del mapa incluye la lista de regiones con su código, puesto y dato.
* Al imprimir, los gráficos se ajustan a la hoja, "Datos" incluye las 25 regiones y cada página indica la edición.
* "Región" y el informe distinguen los datos del IPE de los cálculos propios.
* En "Inicio", los rótulos del gráfico acompañan a la línea y muestran el valor de la
  edición que se ve. Antes mostraban siempre el de la última.
* En el teléfono, "Datos" muestra tres columnas a la vez.
* Los gráficos de evolución rotulan siempre la primera y la última edición.
* En el teléfono, las listas largas de "Región" muestran cinco indicadores y un botón
  para ver el resto.

IncoreR Web, en "Simulador" y "Ponderación":

* En el teléfono y en pantallas bajas, el puntaje y el puesto siguen a la vista
  mientras se mueven los controles.

# incorer 0.7.0

Peso de los pilares:

* `rango_puestos()` calcula el mejor puesto y el más bajo que alcanza cada región
  cuando cambia el peso de los pilares, y en qué proporción de las combinaciones
  conserva el puesto publicado. `general_ponderacion()` dibuja los rangos.
* `ponderar_pilares()` calcula el puntaje general y el puesto con los pesos que se
  indiquen.
* IncoreR Web tiene la pantalla "Ponderación", con un control por pilar y el rango
  de puestos de las regiones. El resumen de "Región" también incluye el rango.
* `informe_region()` agrega una sección con el rango de la región.

Gráficos:

* En `valor_dispersion()` y `valor_distribucion()`, la unidad de cada indicador ya
  no se superpone con los datos.
* `indc_radar()` muestra por defecto el nombre de los indicadores. Los códigos se
  obtienen con `etiquetas_indicadores = "codigo"`.
* `general_heatmap()` ordena por defecto las regiones por la última edición. El
  orden alfabético se obtiene con `ordenar = "ninguno"`.
* En `bivalor_largo()`, los datos no se cruzan con la línea.
* La nota de la fuente ya no repite "Cálculos IPE" en los indicadores de
  medicamentos y camas hospitalarias.

# incorer 0.6.0

Uso de los datos:

* La fuente aparece primero en todas las salidas. Los gráficos de valores indican el
  INCORE, el IPE y la institución que produce el dato. El informe la muestra en la
  cabecera, y al cargar el paquete se indica cómo citarla.
* `fuentes_indicadores()` reúne la unidad, la fuente, el año del dato y las notas
  del IPE sobre cada indicador, e indica las ediciones que repiten el dato de la
  anterior.
* `citar_incore()` devuelve la referencia de los datos como texto, nota de un
  gráfico o BibTeX. `citation("incorer")` devuelve la de los datos y la
  del paquete.
* Los nombres de los indicadores se toman de la edición más reciente de la base en
  uso, porque pueden cambiar de una edición a otra.
* Los códigos de las publicaciones del IPE también se aceptan: `"SA2"` equivale a
  `"SAL2"`.

IncoreR Web:

* `explorar_incore()` puede abrir la página en una región, un indicador, una
  edición o una pantalla. En RStudio también se abre desde el menú "Addins".
* "Panorama" muestra la nota del IPE sobre el indicador elegido e indica si la
  edición repite los valores de la anterior.
* "Acerca del índice" incluye los usos del índice, las condiciones del IPE y la
  cita de los datos, que se puede copiar.
* El encabezado de cada pantalla muestra la fuente y abre la cita. Las imágenes, el
  CSV y el resumen que se copia también la incluyen.
* El menú agrupa las pantallas en consulta, análisis y referencia.
* En "Simulador", los indicadores se distribuyen en dos columnas y el resultado
  queda siempre al lado.

Manual:

* Se organiza en seis partes numeradas, con el contenido a la izquierda y un índice
  de todas las funciones. En pantallas anchas, el código va al lado de su gráfico.

Gráficos, ficha e informe. Los datos y los cálculos no cambian:

* `letras_incore()` activa las letras Inter y Literata, que vienen con el paquete.
  Sin esa llamada, los gráficos siguen con la letra del sistema.
* Todos los gráficos tienen una paleta y un tema comunes con IncoreR Web. La
  leyenda se alinea con el título, y las regiones que no se destacan van en un
  azul claro en las barras.
* Los mapas ocupan más espacio y muestran por defecto el nombre y el dato de cada
  región. Antes mostraban solo el dato, que se obtiene con `etiquetas = "repel"`.
  Los códigos que aparecen en el mapa se explican al pie.
* La escala de color del puntaje mantiene los límites 0 y 10, con más diferencia
  de tono entre 3 y 8.
* Las series y los gráficos de puntos con el puntaje ajustan el eje a los datos,
  en números enteros. Las barras empiezan en 0.
* Las series con regiones destacadas muestran el último dato junto al nombre.
* `valor_dispersion()` y `valor_distribucion()` separan el nombre del indicador de
  su unidad.
* `ficha_region()` tiene una cabecera con las cifras principales y la ubicación de
  la región. El tamaño recomendado es de 10 por 8.6 pulgadas.
* `informe_region()` tiene un diseño nuevo en HTML, que se adapta al teléfono y a
  la impresión, y una plantilla propia en Word.

# incorer 0.5.0

IncoreR Web:

* Cada gráfico se descarga como imagen PNG, con título, leyenda y fuente.
* "Región" incluye un resumen escrito que se puede copiar.
* En el teléfono, al tocar un mapa o una línea aparece el dato de esa región.
* La portada y el mapa de "Panorama" caben enteros en la pantalla de una laptop.
* El gráfico de cambios y "Relación" muestran el nombre de todas las regiones.
* En "Región", con la primera edición elegida, el cambio del puntaje se calcula
  hacia la edición siguiente.
* En una tableta, "Panorama" muestra el mapa y el resumen de la región junto a la
  lista.

# incorer 0.4.0

IncoreR Web:

* Las pantallas ocupan todo el ancho de la ventana.
* En Inicio, el mapa y la lista de puestos recorren las ediciones al abrir la
  página, de la primera a la más reciente. El botón "Recorrer ediciones" se
  retira. En la línea de ediciones se puede pulsar un año o arrastrar.
* Inicio tiene una portada de ancho completo, con el resumen de la región elegida
  por pilar y un gráfico del cambio de cada región desde la edición anterior.
* Los colores, los títulos y las superficies son los de la página web de IncoreR.
* En el teléfono, la línea de ediciones es un solo control que se desliza y las
  tablas mantienen fija la primera columna.
* La pantalla "Matriz" muestra el puntaje de las 25 regiones en todos los pilares
  e indicadores, y ordena las regiones por cualquiera de ellos.
* En "Región", el cambio del puntaje general entre dos ediciones se descompone en
  el aporte de cada pilar.
* En "Panorama", el gráfico de evolución puede mostrar el puesto.
* En "Simulador", "Puesto siguiente" indica el valor que necesita cada indicador
  para superar a la región que está encima.

# incorer 0.3.0

* La página de `explorar_incore()` pasa a llamarse IncoreR Web y tiene una
  pantalla de inicio, con buscador, mapa, resumen de una región y accesos a las
  demás.
* El mapa recorre las ediciones con el botón "Recorrer ediciones".
* La pantalla "Acerca del índice" describe el cálculo, las regiones, las fuentes
  y sus condiciones de uso.
* La dirección terminada en `#/muestra` abre una vista breve, sin menú, para
  insertarla en otra página.

# incorer 0.2.0

Se conservan todas las funciones de la versión anterior, con sus argumentos en el
mismo orden. Los argumentos nuevos van al final.

## Resultados que cambian

* `valor_dispersion()` y `valor_distribucion()` promediaban el valor original de
  cada indicador con su puntaje de 0 a 10. Los gráficos hechos con la versión
  anterior muestran cifras incorrectas y conviene volver a generarlos.
* `bivalor_correlaciones()` calculaba la correlación con los puntajes. Ahora usa
  los valores originales, como indica su documentación.
* `leer_incore()` y `leer_total()` devolvían todas las ediciones cuando se pedía
  una inexistente. Ahora producen un error con las ediciones disponibles.
* `indc_media()` rotulaba como promedio nacional el promedio de las regiones
  elegidas. El rótulo indica ahora de qué regiones se trata, y el argumento
  `promedio_nacional` permite comparar con las 25.
* `ind_tabla(modo = "pilares")` incluía la fila Perú sin que se pidiera. Ahora se
  agrega con `incluir_peru = TRUE`.
* `bivalor_dispersion()` no tomaba en cuenta `incluir_peru`.
* `indc_largo(facetear = FALSE)` unía indicadores distintos en una misma línea.

## Funciones nuevas

* `explorar_incore()` genera una página web para consultar el índice sin escribir
  código, con mapa y gráficos interactivos, comparaciones, un simulador y la
  descarga de datos. Es un solo archivo HTML, que funciona sin conexión y sin R.
* `ficha_region()` resume una región en una imagen, e `informe_region()` genera un
  documento HTML o de Word con sus 42 indicadores.
* `simular_puntaje()` calcula el puntaje y el puesto de una región si cambiara el
  valor de sus indicadores.
* `general_cambio()`, `indc_cambio()` y `valor_cambio()` comparan dos ediciones.
* `general_puestos()` muestra la evolución de los puestos.
* `regiones_similares()` busca las regiones con un perfil parecido.
* `buscar_indicador()` encuentra indicadores por palabra.
* `escala_indicadores()` muestra los valores que reciben los puntajes 0 y 10.
* `verificar_base()` vuelve a calcular los puntajes y señala los que no coinciden
  con los publicados.

## Datos

* La base se descarga una sola vez y se guarda en el equipo. Antes se descargaba
  en cada tabla o gráfico. `incore_actualizar()` borra la copia guardada.
* `incore_base()` permite usar otra edición, un archivo de Excel o un data frame.
* Los indicadores se reconocen por código (`"EDU2"`), número (`"5.2"`) o nombre.
* Se aceptan también las etiquetas de región que usa la base, como `"LBY"`.

## Gráficos

* Nuevo estilo común, disponible como `tema_incore()`. Con la paleta por defecto,
  el color solo distingue lo que se destaca.
* Nuevo argumento `resaltar` en los gráficos de barras, de series y de dispersión.
* Los títulos y los ejes usan el nombre de los indicadores y su unidad, y la
  fuente figura al pie.
* Los gráficos `valor_*` de varios indicadores usan un panel con escala propia
  para cada uno, porque sus unidades son distintas.
* `bivalor_largo()` usa dos paneles en lugar de un doble eje vertical.
* `valor_ridgeline()` compara la distribución entre ediciones.
* `general_mapa()` acepta un pilar.

## Mapas

* Los mapas usan el mapa incluido en el paquete. `indc_mapa()` y `valor_mapa()`
  descargaban otro en cada sesión, y `general_mapa()` fallaba si el paquete no
  estaba cargado con `library()`.

## Instalación

* Se declaran todas las dependencias. Faltaban ggrepel y ggridges, y sin ellas
  los mapas salían sin etiquetas.
* Se añaden pruebas automáticas.
