// Los recorridos son datos: cada paso señala un elemento con data-ayuda
const RECORRIDOS = {
  panorama: [
    { en: "cifras", titulo: "Resumen de la edición", texto: "Promedio de las regiones y extremos del dato elegido arriba. El promedio es simple, sin ponderar por población." },
    { en: "mapa", titulo: "Mapa", texto: "El tono indica el puntaje o el valor. Al pulsar una región queda elegida en toda la pantalla." },
    { en: "lista", titulo: "Lista de regiones", texto: "Ordenada por puntaje, con el puesto y los puestos que cada región ganó o perdió desde la edición anterior." },
    { en: "panel", titulo: "Región elegida", texto: "Resumen de sus seis pilares. Al pulsar un pilar, el mapa y la lista cambian a ese dato." },
    { en: "evolucion", titulo: "Evolución", texto: "La región elegida aparece resaltada sobre las demás. El cursor muestra el nombre y el dato de cada línea." },
  ],
  region: [
    { en: "portada", titulo: "Resumen de la región", texto: "Puntaje y puesto publicados, con un resumen escrito que se puede copiar." },
    { en: "posicion", titulo: "Posición entre las regiones", texto: "Cada trazo es una región, ubicada según su puntaje. El trazo rojo es la elegida. Los trazos juntos son regiones con puntajes casi iguales, aunque tengan puestos distintos." },
    { en: "pilares", titulo: "Pilares e indicadores", texto: "Al pulsar un pilar, la tabla muestra el valor, el puntaje y el puesto de sus indicadores." },
    { en: "cambio", titulo: "Cambio del puntaje general", texto: "Reparte el cambio entre dos ediciones entre los pilares y los indicadores. La edición de comparación se elige arriba a la derecha." },
    { en: "similares", titulo: "Regiones con un perfil similar", texto: "Las cinco con los puntajes por pilar más cercanos. Al pulsar una, toda la pantalla cambia a esa región." },
  ],
  comparacion: [
    { en: "regiones", titulo: "Regiones elegidas", texto: "Hasta cinco. Cada una conserva su color en toda la pantalla." },
    { en: "perfil", titulo: "Puntaje por pilar", texto: "Cada punto es una región elegida. La línea gris va del menor al mayor puntaje de las 25 regiones y la marca es el promedio." },
    { en: "diferencia", titulo: "Diferencia entre dos regiones", texto: "Reparte la diferencia del puntaje general entre los pilares y los indicadores. El color indica a qué región favorece cada uno." },
    { en: "detalle", titulo: "Detalle", texto: "Puntaje, valor y puesto de cada dato. Se elige un pilar para ver sus indicadores." },
  ],
  brechas: [
    { en: "brecha", titulo: "Evolución de la brecha", texto: "La franja va del puntaje promedio de las cinco regiones más bajas al de las cinco más altas. Las líneas grises son las regiones." },
    { en: "grupos", titulo: "Regiones de cada grupo", texto: "Las cinco de cada extremo en la primera y en la última edición. Al pulsar una región queda elegida y se resalta en el gráfico." },
    { en: "comparadas", titulo: "Brecha de cada dato", texto: "Círculo vacío: primera edición. Círculo lleno: última. Al pulsar una fila, el gráfico de arriba cambia a ese dato." },
  ],
  ponderacion: [
    { en: "rangos", titulo: "Rango de puestos", texto: "La franja va del mejor puesto al más bajo que alcanza cada región cuando cambian los pesos. Una franja ancha indica un puesto que depende de los pesos." },
    { en: "pesos", titulo: "Peso de los pilares", texto: "Cada control va de 0, que deja fuera el pilar, a 3. El porcentaje es su parte en el puntaje general." },
    { en: "elegida", titulo: "Región elegida", texto: "Puntaje y puesto con los pesos de arriba, junto a los publicados. También se elige una región al pulsar su fila en el gráfico." },
    { en: "metodos", titulo: "Otros métodos de cálculo", texto: "Cada fila cambia una sola decisión del índice y muestra el puesto que tendría la región elegida." },
    { en: "consistencia", titulo: "Consistencia de los pilares", texto: "El alfa de Cronbach indica cuánto se correlacionan los indicadores de cada pilar. Al pulsar un pilar se abre su matriz." },
  ],
  simulador: [
    { en: "controles", titulo: "Valores de los indicadores", texto: "Cada control va del valor que recibe 0 puntos al que recibe 10. La marca indica el valor publicado." },
    { en: "resultado", titulo: "Resultado", texto: "El puntaje general, el puesto y los pilares se calculan con cada cambio, como en simular_puntaje()." },
    { en: "siguiente", titulo: "Puesto siguiente", texto: "Valor que necesita cada indicador del pilar, por sí solo, para superar a la región que está encima. Al pulsarlo pasa al simulador." },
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

