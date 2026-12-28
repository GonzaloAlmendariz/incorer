// Los recorridos son datos: cada paso señala un elemento con data-ayuda
const RECORRIDOS = {
  panorama: [
    { en: "niveles", titulo: "Niveles del índice", texto: "Los indicadores forman los pilares, y los pilares, el puntaje general. Al pulsar un nivel, el mapa y la lista muestran ese dato." },
    { en: "cifras", titulo: "Resumen de la edición", texto: "Promedio de las regiones, puntaje más alto y más bajo. En el promedio todas las regiones cuentan igual, sin importar su población." },
    { en: "mapa", titulo: "Mapa", texto: "El tono indica el puntaje o el valor. Al pulsar una región queda elegida en toda la pantalla." },
    { en: "lista", titulo: "Lista de regiones", texto: "Ordenada por puntaje, con el puesto y los puestos que cada región ganó o perdió desde la edición anterior." },
    { en: "panel", titulo: "Región elegida", texto: "Resumen de sus seis pilares. Al pulsar un pilar, el mapa y la lista cambian a ese dato." },
    { en: "evolucion", titulo: "Evolución", texto: "La región elegida aparece resaltada sobre las demás. El cursor muestra el nombre y el dato de cada línea." },
  ],
  region: [
    { en: "portada", titulo: "Resumen de la región", texto: "Puntaje y puesto, y el promedio de las regiones." },
    { en: "posicion", titulo: "Posición entre las regiones", texto: "Cada trazo es una región, ubicada según su puntaje. El trazo rojo es la elegida. Los trazos juntos son regiones con puntajes casi iguales, aunque tengan puestos distintos." },
    { en: "pilares", titulo: "Pilares e indicadores", texto: "Al pulsar un pilar, la tabla muestra el valor, el puntaje y el puesto de sus indicadores." },
    { en: "mas", titulo: "Más detalle", texto: "Al pulsar se abren el aporte de cada pilar e indicador al cambio del puntaje, el puesto por año y las cinco regiones con el perfil más parecido." },
    { en: "hoja", titulo: "Resumen en una página", texto: "Reúne lo principal de la región para imprimirlo, guardarlo en PDF o compartirlo como imagen." },
  ],
  comparacion: [
    { en: "regiones", titulo: "Regiones elegidas", texto: "Cada región se cambia en su lista. Con \"Agregar región\" se comparan hasta cinco, y cada una conserva su color." },
    { en: "diferencias", titulo: "Diferencia principal", texto: "Puntaje y puesto de las dos regiones, y el pilar en el que más se diferencian." },
    { en: "perfil", titulo: "Puntaje por pilar", texto: "Cada punto es una región elegida. La línea gris va del menor al mayor puntaje de las 25 regiones y la marca es el promedio." },
    { en: "indicadores", titulo: "Indicadores que más las diferencian", texto: "Los seis que más pesan en la diferencia del puntaje general, con el valor y el puesto de cada región." },
    { en: "mas", titulo: "Más detalle", texto: "Al pulsar se abren la evolución, la diferencia repartida por pilar e indicador, y la tabla con todos los datos." },
  ],
  matriz: [
    { en: "explicacion", titulo: "Explicación", texto: "Muestra por pasos cómo se lee la pantalla, con los datos de la región elegida. Al pulsar un número se ve ese paso." },
    { en: "matriz", titulo: "Matriz", texto: "Al pulsar una celda se abre su mapa. Al pulsar el nombre de una columna, las regiones se ordenan por ella." },
    { en: "lectura", titulo: "Lectura", texto: "Lo más alto y lo más bajo de la región elegida, y las columnas con el promedio más bajo y con más diferencia." },
    { en: "mas", titulo: "Más detalle", texto: "Al pulsar se abre la matriz completa, con todos los indicadores de cada pilar." },
  ],
  relacion: [
    { en: "explicacion", titulo: "Explicación", texto: "Muestra por pasos cómo se lee la pantalla, con los datos de la región elegida. Al pulsar un número se ve ese paso." },
    { en: "ejes", titulo: "Datos comparados", texto: "Se elige un dato para cada eje. También se puede limitar el cálculo a un grupo de regiones." },
    { en: "nube", titulo: "Gráfico", texto: "Cada punto es una región. Al pulsarlo queda elegida." },
    { en: "lectura", titulo: "Lectura", texto: "La relación en palabras y el coeficiente que la mide." },
  ],
  brechas: [
    { en: "explicacion", titulo: "Explicación", texto: "Muestra por pasos cómo se calcula la brecha del dato elegido. Al pulsar un número se ve ese paso." },
    { en: "brecha", titulo: "Evolución de la brecha", texto: "La franja va del puntaje promedio de las cinco regiones más bajas al de las cinco más altas. Si se angosta, la brecha se reduce." },
    { en: "mas", titulo: "Más detalle", texto: "Al pulsar se abren las regiones de cada grupo, la distancia de la región elegida y la brecha de cada dato." },
  ],
  ponderacion: [
    { en: "explicacion", titulo: "Explicación", texto: "Muestra por pasos el efecto de duplicar el peso de un pilar. Al pulsar un número se ve ese paso." },
    { en: "pesos", titulo: "Peso de los pilares", texto: "Cada control va de 0, que deja fuera el pilar, a 3. El porcentaje es su parte en el puntaje general." },
    { en: "elegida", titulo: "Región elegida", texto: "Puntaje y puesto con los pesos de arriba, junto a los publicados. También se elige una región al pulsar su línea en el gráfico." },
    { en: "puestos", titulo: "Puestos", texto: "Cada línea une el puesto publicado con el que resulta de los pesos elegidos." },
    { en: "mas", titulo: "Más detalle", texto: "Al pulsar se abren el rango de puestos de cada región, otros métodos de cálculo y la correlación entre los indicadores de cada pilar." },
  ],
  simulador: [
    { en: "explicacion", titulo: "Explicación", texto: "Muestra por pasos cómo el cambio de un indicador llega al puntaje general. Al pulsar un número se ve ese paso." },
    { en: "controles", titulo: "Valores de los indicadores", texto: "Cada control va del valor que recibe 0 puntos al que recibe 10. La marca indica el valor publicado." },
    { en: "resultado", titulo: "Resultado", texto: "El puntaje general, el puesto y el pilar se calculan con cada cambio, como en simular_puntaje()." },
    { en: "mas", titulo: "Más detalle", texto: "Al pulsar se abren el valor que necesita cada indicador para superar a la región que está encima y el puntaje de los seis pilares." },
    { en: "codigo", titulo: "Código de R", texto: "La instrucción que produce el mismo resultado en R, con los valores modificados." },
  ],
};
const aLaVista = (en) => [...document.querySelectorAll(`[data-ayuda="${en}"]`)].find((e) => e.getClientRects().length);

function iniciarRecorrido(pasos = []) {
  const lista = pasos.filter((p) => aLaVista(p.en)), m = 8;
  if (!lista.length) return;
  const d = document.createElement("dialog");
  d.className = "recorrido";
  d.setAttribute("aria-labelledby", "recorrido-titulo");
  d.innerHTML = `<div class="recorrido__foco"></div>
    <section class="recorrido__globo">
      <div aria-live="polite"><h2 id="recorrido-titulo"></h2><p></p></div>
      <footer><span></span><button type="button" data-ir="-1">Anterior</button><button type="button" data-ir="1"></button></footer>
      <button type="button" class="recorrido__cerrar" aria-label="Cerrar la ayuda">×</button>
    </section>`;
  const $ = (s) => d.querySelector(s);
  const [foco, globo, atras, sigue] = [$(".recorrido__foco"), $(".recorrido__globo"), $('[data-ir="-1"]'), $('[data-ir="1"]')];
  let i = 0;
  const ubicar = () => {
    const r = aLaVista(lista[i].en)?.getBoundingClientRect(), alto = globo.offsetHeight, ancho = globo.offsetWidth;
    if (!r) return;
    const x1 = Math.max(4, r.left - m), y1 = Math.max(4, r.top - m), x2 = Math.min(innerWidth - 4, r.right + m), y2 = Math.min(innerHeight - 4, r.bottom + m);
    Object.assign(foco.style, { left: `${x1}px`, top: `${y1}px`, width: `${x2 - x1}px`, height: `${y2 - y1}px` });
    const x = Math.max(m, Math.min(x1, innerWidth - ancho - m)), y = Math.max(m, Math.min(y1, innerHeight - alto - m));
    const cabe = ([a, b]) => a >= m && b >= m && a + ancho <= innerWidth - m && b + alto <= innerHeight - m;
    const lugares = [[x, y2 + m], [x, y1 - m - alto], [x2 + m, y], [x1 - m - ancho, y]]; // debajo, encima, derecha, izquierda
    const [gx, gy] = lugares.find(cabe) ?? [x, innerHeight - alto - m];
    Object.assign(globo.style, { left: `${gx}px`, top: `${gy}px` });
  };
  const mostrar = (n) => {
    if (n >= lista.length) return d.close();
    i = Math.max(0, n);
    const el = aLaVista(lista[i].en);
    el?.scrollIntoView({ block: el.offsetHeight > innerHeight * 0.6 ? "start" : "center" });
    $("h2").textContent = lista[i].titulo;
    $("p").textContent = lista[i].texto;
    $("footer span").textContent = `Paso ${i + 1} de ${lista.length}`;
    atras.style.visibility = i ? "visible" : "hidden";
    sigue.textContent = i === lista.length - 1 ? "Terminar" : "Siguiente";
    ubicar();
    if (!i) sigue.focus();
  };
  d.addEventListener("click", (e) => {
    if (e.target.closest(".recorrido__cerrar")) d.close();
    const ir = e.target.closest("[data-ir]");
    if (ir) mostrar(i + Number(ir.dataset.ir));
  });
  d.addEventListener("keydown", (e) => { if (e.key === "ArrowRight") mostrar(i + 1); if (e.key === "ArrowLeft") mostrar(i - 1); });
  addEventListener("resize", ubicar);
  d.addEventListener("close", () => { removeEventListener("resize", ubicar); d.remove(); }); // el foco vuelve solo al botón "?"
  document.body.append(d);
  d.showModal();
  mostrar(0);
}

