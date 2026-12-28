// Resumen de una región en una página A4. El mismo dibujo se ve en pantalla, se imprime y se
// descarga como imagen, por lo que los estilos van en cada elemento.

const HOJA = { w: 794, h: 1123, m: 48 };
const ANCHO_HOJA = HOJA.w - HOJA.m * 2;

const textoHoja = (x, y, texto, px, { peso = 400, color = "#13201f", lado = "start", ancho = 100 } = {}) =>
  `<text x="${x}" y="${y}" text-anchor="${lado}" style="font-family:Archivo,sans-serif;font-size:${px}px;font-weight:${peso};font-stretch:${ancho}%;fill:${color}">${texto}</text>`;
const lineaHoja = (y, x0 = HOJA.m, x1 = HOJA.w - HOJA.m, color = "#13201f") => `<path d="M${x0} ${y}H${x1}" stroke="${color}" stroke-width="1"/>`;
const GRIS = "#41514f", ROJO = "#c22f12";

function mapaHoja(r, x, y, alto) {
  const k = alto / D.mapa.alto, orden = D.regiones.map((_, i) => i).sort((a, b) => (D.regiones[a].c === r) - (D.regiones[b].c === r));
  return `<g transform="translate(${x - D.mapa.ancho * k} ${y}) scale(${k})" stroke="#0a2b2e" stroke-width="${0.6 / k}" stroke-linejoin="round">${orden.map((i) => `<path d="${D.mapa.trazos[i]}" fill="${D.regiones[i].c === r ? ROJO : "#cfe0dc"}"/>`).join("")}</g>`;
}

function pilaresHoja(e, j, y) {
  const x0 = HOJA.m + 160, x1 = HOJA.w - HOJA.m - 160, x = (v) => x0 + (v / 10) * (x1 - x0);
  return I.pilares.map((p, i) => {
    const f = I.fila(p, "puntaje", e), b = y + i * 29, prom = x(I.promedio(f));
    return `<g transform="translate(${HOJA.m} ${b - 14}) scale(.75)" fill="none" stroke="#10474a" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="${zonas[p]}" fill="#10474a" stroke="none" opacity=".22"/><path d="${trazos[p]}"/></g>${textoHoja(HOJA.m + 26, b, I.nombre(p), 14, { peso: 600 })}
      <path d="M${x0} ${b + 3}H${x1}" stroke="#7f8d8b" stroke-width="1"/><path d="${f.filter(conDato).map((v) => `M${x(v).toFixed(1)} ${b + 3}V${b - 7}`).join("")}" stroke="#2c7774" stroke-width="1.2" opacity=".6"/>
      <path d="M${prom - 4} ${b + 10}L${prom} ${b + 4.5}L${prom + 4} ${b + 10}Z" fill="${GRIS}"/>${conDato(f[j]) ? `<path d="M${x(f[j])} ${b + 3}V${b - 12}" stroke="${ROJO}" stroke-width="4"/>` : ""}
      ${textoHoja(HOJA.w - HOJA.m - 104, b, conDato(f[j]) ? numero(f[j], 2) : "s. d.", 14, { peso: 600, lado: "end" })}${textoHoja(HOJA.w - HOJA.m, b, conDato(f[j]) ? `Puesto ${I.puestosDe(p, e)[j]} de ${TOTAL}` : "", 13, { color: GRIS, lado: "end" })}`;
  }).join("");
}

// Puntaje general de la región y promedio, con el dato de la primera y de la última edición
function evolucionHoja(r, y, alto) {
  const region = I.serie("GEN", "puntaje", r), promedio = seriePromedio("GEN", "puntaje"), todos = [...region, ...promedio].filter(conDato);
  const [min, max] = [Math.floor(Math.min(...todos) * 2) / 2, Math.ceil(Math.max(...todos) * 2) / 2], x0 = HOJA.m + 34, x1 = HOJA.w - HOJA.m - 118;
  const x = (i) => x0 + (i / Math.max(1, D.ediciones.length - 1)) * (x1 - x0), v2y = (v) => y + alto - ((v - min) / (max - min || 1)) * alto;
  const camino = (s) => s.map((v, i) => (conDato(v) ? `${conDato(s[i - 1]) ? "L" : "M"}${x(i).toFixed(1)} ${v2y(v).toFixed(1)}` : "")).join("");
  const fin = D.ediciones.length - 1, rotulos = repartir([{ n: regionDe(r).n, v: region[fin], color: ROJO }, { n: "Promedio", v: promedio[fin], color: GRIS }].filter((q) => conDato(q.v)).map((q) => ({ ...q, y: v2y(q.v) })), 32, y, y + alto);
  return `${D.ediciones.map((ed, i) => textoHoja(x(i), y + alto + 20, ed, 11, { color: GRIS, lado: "middle" })).join("")}${lineaHoja(y + alto + 4, x0, x1, "#c9d2d0")}
    <path d="${camino(promedio)}" fill="none" stroke="${GRIS}" stroke-width="1.5" stroke-dasharray="4 4"/><path d="${camino(region)}" fill="none" stroke="${ROJO}" stroke-width="2.5" stroke-linejoin="round"/>
    ${region.map((v, i) => (conDato(v) ? `<circle cx="${x(i)}" cy="${v2y(v)}" r="3" fill="${ROJO}" stroke="#fff"/>` : "")).join("")}
    ${conDato(region[0]) ? textoHoja(x0 - 10, v2y(region[0]) + 4, numero(region[0], 2), 12, { peso: 600, color: ROJO, lado: "end" }) : ""}
    ${rotulos.map((q) => `${textoHoja(x1 + 12, q.y - 2, esc(q.n), 12, { color: q.color })}${textoHoja(x1 + 12, q.y + 13, numero(q.v, 2), 13, { peso: 600, color: q.color })}`).join("")}`;
}

// Un indicador con su definición, su valor en la región y el del Perú
function indicadoresHoja(titulo, { lista, empate }, e, x, y, ancho) {
  let s = lineaHoja(y, x, x + ancho) + textoHoja(x, y + 24, titulo, 16, { peso: 700, ancho: 88 }) + textoHoja(x + ancho, y + 24, "Puesto", 12, { color: GRIS, lado: "end" });
  let b = y + 47;
  for (const i of lista) {
    const { valor, pais } = valorYPais(i, e);
    const nombre = enRenglones(i.n, ancho - 44, 13, 600), definicion = enRenglones(unidadCompleta(i.u), ancho - 44, 11, 400).slice(0, 3);
    s += textoHoja(x + ancho, b, i.k, 15, { peso: 700, lado: "end" });
    nombre.forEach((t) => { s += textoHoja(x, b, esc(t), 13, { peso: 600 }); b += 15; });
    definicion.forEach((t) => { s += textoHoja(x, b, esc(t), 11, { color: GRIS }); b += 13.5; });
    s += `<text x="${x}" y="${b + 1}" style="font-family:Archivo,sans-serif;font-size:12px;fill:#13201f"><tspan font-weight="600">${esc(valor)}</tspan>${pais ? `<tspan dx="10" fill="${GRIS}">Perú ${esc(pais)}</tspan>` : ""}</text>`;
    b += 23;
  }
  if (empate) { s += textoHoja(x, b - 2, empate, 11, { color: GRIS }); b += 14; }
  return { s, y: b };
}

function resumenEnUnaPagina(e, r) {
  const { m, w, h } = HOJA, j = I.region(r), f = I.fila("GEN", "puntaje", e), puesto = I.puestosDe("GEN", e)[j], nombre = regionDe(r).n;
  const mitad = (ANCHO_HOJA - 32) / 2;
  let s = textoHoja(m, 62, `Índice de Competitividad Regional del Perú. INCORE ${e}`, 13, { color: GRIS }) + textoHoja(m - 2, 122, esc(nombre), 66, { peso: 700, ancho: 70 }) + mapaHoja(r, w - m, 40, 150);
  [["Puntaje general", numero(f[j], 2), "de 10"], ["Puesto", String(puesto), `de ${TOTAL} regiones`], ["Promedio de las regiones", numero(I.promedio(f), 2), "de 10"]].forEach(([a, b, c], i) => {
    const x = m + i * 178;
    s += textoHoja(x, 152, a, 12, { color: GRIS }) + textoHoja(x, 183, b, 30, { peso: 700, ancho: 88 }) + textoHoja(x + anchoTexto(b, 30, 700) + 4, 183, c, 13, { color: GRIS });
  });
  let y = 222;
  // Letra algo menor si evita un último renglón con una sola cifra
  const resumen = resumenRegion(e, r).slice(1, -1).join(" "), [px, renglones] = [15, 14.5, 14].map((q) => [q, enRenglones(resumen, ANCHO_HOJA, q, 400)]).reduce((p, q) => (q[1].length < p[1].length ? q : p));
  renglones.forEach((t) => { s += textoHoja(m, y, esc(t), px); y += 21; });
  y += 2;
  s += lineaHoja(y) + textoHoja(m, y + 25, "Puntaje por pilar", 16, { peso: 700, ancho: 88 }) + textoHoja(w - m, y + 25, "Escala de 0 a 10. Cada trazo es una región y el triángulo es el promedio", 11, { color: GRIS, lado: "end" });
  s += pilaresHoja(e, j, y + 56); y += 56 + 29 * I.pilares.length;
  // La base trae pocos puestos que no siguen el orden de sus puntajes: la hoja lo dice en esas regiones
  const otros = D.otro_puesto.filter((x) => String(x.e) === e && x.r === r && I.pilares.includes(x.d)).map((x) => ` En ${I.nombre(x.d)}, la base del IPE indica el puesto ${x.k}. Aquí es el ${x.calculado}, según el puntaje.`);
  const notas = enRenglones(`El aporte de cada pilar al cambio y el promedio de las regiones son cálculos propios, no del IPE.${r === "LIM*" ? " Lima* reúne la provincia de Lima y el Callao." : ""}${otros.join("")} Elaborado con IncoreR Web, de Gonzalo Almendariz.`, ANCHO_HOJA, 10.5, 400);
  const pie = h - 58 - (notas.length - 1) * 13, listas = (desde) => [[false, m, "mejor"], [true, m + mitad + 32, "peor"]].map(([fin, x, cual]) => indicadoresHoja(`Indicadores con ${cual} puesto`, extremosPorPuesto(e, j, 5, fin), e, x, desde, mitad));
  // La evolución cede altura cuando las definiciones son largas
  const alto = Math.max(48, Math.min(84, pie - Math.max(...listas(y + 86).map((l) => l.y)) + 5));
  s += lineaHoja(y) + textoHoja(m, y + 25, "Puntaje general por edición", 16, { peso: 700, ancho: 88 }) + evolucionHoja(r, y + 46, alto);
  const [a, b] = listas(y + 86 + alto);
  s += a.s + b.s + lineaHoja(pie, m, w - m, "#c9d2d0") + textoHoja(m, pie + 19, esc(`${D.fuente} incoreperu.pe`), 12, { peso: 600 }) + notas.map((t, i) => textoHoja(m, pie + 35 + i * 13, esc(t), 10.5, { color: GRIS })).join("");
  return { libre: pie - Math.max(a.y, b.y) + 10, svg: `<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 ${w} ${h}" width="${w}" height="${h}" role="img" aria-label="Resumen de ${esc(nombre)}, INCORE ${e}"><rect width="${w}" height="${h}" fill="#fff"/>${s}</svg>` };
}

const textoDelResumen = (e, r) => `${resumenRegion(e, r).join(" ")}\n\n${D.fuente} El aporte de los pilares y el rango de puestos son cálculos propios.`;

// La hoja se imprime sola, en vertical y sin el resto de la página. Queda en la página hasta
// cerrar el diálogo, porque el iPhone termina de leerla después de abrir su ventana de impresión.
function imprimirHoja(dibujo) {
  retirarHoja();
  document.head.append(Object.assign(document.createElement("style"), { id: "medida-hoja", textContent: "@page { size: A4 portrait; margin: 0; }" }));
  document.body.append(Object.assign(document.createElement("div"), { id: "hoja", innerHTML: dibujo }));
  document.documentElement.classList.add("con-hoja");
  print();
}
function retirarHoja() {
  document.querySelectorAll("#hoja, #medida-hoja").forEach((n) => n.remove());
  document.documentElement.classList.remove("con-hoja");
}

function abrirResumen() {
  const { e, r } = Q, nombre = regionDe(r).n, { svg: dibujo } = resumenEnUnaPagina(e, r), archivo = `incore-${e}-${sinTildes(nombre).replace(/[^a-z0-9]+/g, "-").replace(/-$/, "")}.png`;
  const boton = (accion, icon, texto, clase = "") => `<button type="button" class="boton ${clase}" data-hoja="${accion}">${icono(icon, 18)}<span>${texto}</span></button>`;
  const comparte = TACTIL && navigator.canShare?.({ files: [new File([""], archivo, { type: "image/png" })] });
  const d = dialogo("es-resumen", `<header><h2>Resumen de ${esc(nombre)}</h2><button type="button" class="boton es-icono es-plano" data-cerrar aria-label="Cerrar">${icono("cerrar", 18)}</button></header>
    <div class="vista-hoja" tabindex="0">${dibujo}</div>
    <footer>${boton("texto", "copiar", "Copiar texto")}${boton("imagen", "descargar", "Descargar imagen")}${comparte ? boton("compartir", "salir", "Compartir", "es-principal") : boton("imprimir", "imprimir", "Imprimir o guardar PDF", "es-principal")}</footer>`, `Resumen de ${nombre} en una página`);
  const imagen = () => aImagen(dibujo.replace(/(<svg[^>]*>)/, `$1<style>${letras()}</style>`), HOJA.w, HOJA.h);
  const acciones = {
    imprimir: () => imprimirHoja(dibujo),
    async texto() { await copiar(textoDelResumen(e, r)); return "Copiado"; },
    async imagen() { descargar(await imagen(), archivo); return "Imagen descargada"; },
    async compartir() { await navigator.share({ files: [new File([await imagen()], archivo, { type: "image/png" })], title: `${nombre}, INCORE ${e}` }); },
  };
  d.addEventListener("click", async (ev) => {
    const b = ev.target.closest("[data-hoja]");
    if (!b || b.disabled) return;
    b.disabled = true;
    const rotulo = b.querySelector("span");
    try { rotulo.textContent = (await acciones[b.dataset.hoja]()) ?? rotulo.textContent; } catch (falla) { if (falla.name !== "AbortError") rotulo.textContent = "No se pudo crear en este navegador"; }
    b.disabled = false;
  });
  d.addEventListener("close", retirarHoja);
  d.querySelector(".es-principal").focus();
}
