// Estado, navegación y eventos ---------------------------------------------------------

const VISTAS = { inicio, acerca, muestra, panorama, region, comparacion, matriz, relacion, simulador, ponderacion, brechas, datos };
const app = document.getElementById("app"), globo = document.getElementById("globo"), aviso = document.getElementById("aviso");
const ATAJO = /Mac|iPhone|iPad/.test(navigator.platform) ? "⌘ K" : "Ctrl K";
// La región elegida y la de mayor puntaje entre las demás
const rsInicial = () => [Q.r, I.orden("GEN", Q.e).map((i) => D.regiones[i].c).find((c) => c !== Q.r)].join(",");
// Nombre de la región en su dirección propia: #/cusco, #/lima-provincias
const enDireccion = (texto) => sinTildes(texto).replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "");
const direccionRegion = (r) => `#/${enDireccion(regionDe(r).n)}${Q.e === INICIAL.e ? "" : `?e=${Q.e}`}`;

// La dirección guarda todo el estado. Lo que no se reconoce vuelve al valor inicial.
function leerDireccion() {
  const [ruta, consulta = ""] = location.hash.replace(/^#\/?/, "").split("?");
  const q = { ...INICIAL, ...Object.fromEntries(new URLSearchParams(consulta)) };
  const nombrada = D.regiones.find((x) => ruta && enDireccion(x.n) === enDireccion(decodeURIComponent(ruta)));
  if (nombrada) q.r = nombrada.c;
  q.p = nombrada ? "region" : VISTAS[ruta] ? ruta : "inicio";
  if (!D.ediciones.includes(Number(q.e))) q.e = INICIAL.e;
  const dato = (c, inicial) => (I.nombre(c) ? c : inicial);
  q.d = dato(q.d, "GEN");
  const indicadores = D.indicadores.map((i) => i.c);
  q.x = dato(q.x, indicadores[0]);
  q.y = dato(q.y, indicadores[1]);
  if (!["puntaje", "valor"].includes(q.m)) q.m = "puntaje";
  if (!D.grupos[q.g]) q.g = "";
  if (q.v !== "puesto") q.v = "";
  if (!["25", "50"].includes(q.k)) q.k = INICIAL.k;
  Q = q;
  if (I.region(q.r) < 0) q.r = D.regiones[I.orden("GEN", q.e)[0]].c;
  q.rs = q.rs === "-" ? "" : (q.rs ?? rsInicial()).split(",").filter((r, i, l) => I.region(r) >= 0 && l.indexOf(r) === i).slice(0, COLORES.length).join(",");
}

function ir(hash, { reemplazar = false } = {}) {
  if (hash === location.hash) return;
  if (reemplazar) { history.replaceState(history.state, "", hash); pintar(); } else location.hash = hash;
}

// Actualización ------------------------------------------------------------------------
// Conserva los elementos que ya existen, y con ellos el foco y las transiciones.

const clave = (n) => (n.nodeType === 1 ? n.getAttribute("data-k") : null);
const parecidos = (a, b) => a.nodeType === b.nodeType && a.nodeName === b.nodeName && clave(a) === clave(b);
function actualizar(viejo, nuevo) {
  if (viejo.nodeType === 3) { if (viejo.data !== nuevo.data) viejo.data = nuevo.data; return; }
  if (viejo.nodeType !== 1) return;
  for (const { name } of [...viejo.attributes]) if (!nuevo.hasAttribute(name)) viejo.removeAttribute(name);
  for (const { name, value } of [...nuevo.attributes]) if (viejo.getAttribute(name) !== value) viejo.setAttribute(name, value);
  if (viejo.dataset?.g) return; // el gráfico se dibuja aparte, con su tamaño real
  hijos(viejo, nuevo);
  if (viejo.nodeName === "INPUT" && viejo !== document.activeElement) viejo.value = nuevo.getAttribute("value");
  if (viejo.nodeName === "INPUT" && viejo.type === "range") viejo.value = nuevo.getAttribute("value");
  if (viejo.nodeName === "SELECT") viejo.value = nuevo.value;
}
function hijos(viejo, nuevo) {
  const conClave = new Map([...viejo.childNodes].filter(clave).map((n) => [clave(n), n]));
  let actual = viejo.firstChild;
  for (const n of [...nuevo.childNodes]) {
    const mismo = clave(n) ? conClave.get(clave(n)) : actual && !clave(actual) && parecidos(actual, n) ? actual : null;
    if (mismo && parecidos(mismo, n)) {
      if (mismo === actual) actual = actual.nextSibling; else viejo.insertBefore(mismo, actual);
      actualizar(mismo, n);
    } else viejo.insertBefore(n, actual);
  }
  while (actual) { const sig = actual.nextSibling; actual.remove(); actual = sig; }
}
const desdeTexto = (html) => { const t = document.createElement("template"); t.innerHTML = html; return t.content; };

function graficos() {
  for (const marco of document.querySelectorAll("[data-g]")) {
    const w = Math.floor(marco.clientWidth), h = Math.floor(marco.clientHeight);
    if (w > 0 && h > 0) hijos(marco, desdeTexto(G[marco.dataset.g]({ w, h, marco })));
  }
  if (enPelicula() && pelicula.valores) dibujarCuadro(pelicula.t); // conserva la edición que se ve
}

let pantallaPintada = null;

const GRUPOS_MENU = [["", ["inicio"]], ["Consulta", ["panorama", "region", "comparacion"]], ["Análisis", ["matriz", "relacion", "brechas", "simulador", "ponderacion"]], ["Referencia", ["datos", "acerca"]]];

// Marco común --------------------------------------------------------------------------

function marco() {
  if (Q.p === "muestra") return `<main id="contenido" class="muestra" data-k="muestra"><h1 class="oculto">IncoreR Web</h1>${muestra()}</main>`;
  const { p, e } = Q, k = I.edicion(e), pantalla = PANTALLAS.find((x) => x.id === p);
  const destino = (x, breve) => `<a data-k="${x.id}" href="${esc(direccion(x.id, { o: "" }))}"${x.id === p ? ' aria-current="page"' : ""}>${icono(x.id)}<span>${breve ?? x.breve ?? x.n}</span></a>`;
  const enlace = (x) => `<a data-k="${x.id}" href="${esc(direccion(x.id, { o: "" }))}"${x.id === p ? ' aria-current="page"' : ""}>${x.breve ?? x.n}</a>`;
  const paso = (n, nombre, i) => { const otra = D.ediciones[k + i]; return `<button type="button" class="boton es-icono es-plano" ${otra ? `data-h="${esc(aqui({ e: otra }))}" data-reemplazar aria-label="Edición ${otra}"` : `disabled aria-label="${nombre}" title="${i < 0 ? "Es la primera edición" : "Es la edición más reciente"}"`}>${icono(n, 18)}</button>`; };
  const [barraInferior, resto] = [["inicio", "panorama", "region", "simulador"], ["comparacion", "matriz", "relacion", "brechas", "ponderacion", "datos", "acerca"]];
  const vista = VISTAS[p](), presentes = (RECORRIDOS[p] ?? []).filter((x) => vista.includes(`data-ayuda="${x.en}"`)), pasos = presentes.length > 1 && presentes;
  return `<header class="cabecera"><a class="marca" href="#/inicio" aria-label="IncoreR Web, ir al inicio">${LOGO}<span>IncoreR</span></a><nav class="menu" aria-label="Pantallas">${GRUPOS_MENU.map(([nombre, ids]) => nombre === "Análisis" ? `<details class="grupo-analisis" data-k="g-${ids[0]}"><summary${ids.includes(p) ? ' class="es-actual"' : ""}>${nombre}${icono("baja", 14)}</summary><div class="lista-analisis">${ids.map((id) => PANTALLAS.find((x) => x.id === id)).map((x) => `<a data-k="${x.id}" href="${esc(direccion(x.id, { o: "" }))}"${x.id === p ? ' aria-current="page"' : ""}>${miniatura(x.id)}<b>${x.n}</b><span>${x.t}</span></a>`).join("")}</div></details>` : `<div class="grupo-menu" data-k="g-${ids[0]}"${nombre ? ` role="group" aria-label="${nombre}">` : ">"}${ids.map((id) => enlace(PANTALLAS.find((x) => x.id === id))).join("")}</div>`).join("")}</nav><a class="externo boton" href="${SITIO}" target="_blank" rel="noopener">Web del autor</a></header>
    <div class="cuerpo"><div class="encabezado"><div class="titulo-pantalla"><h1>${p === "inicio" ? `<span class="es-completa">Índice de Competitividad Regional del Perú</span><span class="es-breve">INCORE</span>` : pantalla.n}</h1><button type="button" class="fuente" data-accion="citar" title="Ver la cita de los datos"><span class="es-completa">${esc(D.fuente.replace(/\.$/, ""))}</span><span class="es-breve"><span class="es-prescindible">Fuente: </span>${esc(D.fuente.match(/INCORE \d+/)?.[0] ?? "INCORE")}, IPE</span><i>Citar</i></button></div><p class="contexto-impreso">${p === "acerca" ? "" : `${p === "panorama" ? `${esc(I.nombre(Q.d))}. ` : ""}Edición ${e}`}</p>
      <div class="herramientas"><button type="button" class="boton buscador" data-accion="buscar" aria-label="Buscar, ${ATAJO}" aria-keyshortcuts="Control+K Meta+K">${icono("buscar", 18)}<span>Buscar</span><kbd aria-hidden="true">${ATAJO}</kbd></button>
        <div class="edicion">${paso("atras", "Edición anterior", -1)}<label><span>Edición</span><select data-q="e" data-reemplazar>${opciones(D.ediciones.map((x) => [String(x), String(x)]).reverse(), e)}</select></label>${paso("adelante", "Edición siguiente", 1)}</div>
        <button type="button" class="boton es-codigo" data-accion="codigo" data-ayuda="codigo" aria-label="Código de R">${icono("codigo", 18)}<span>Código de R</span></button>
        ${pasos ? `<button type="button" class="boton es-ayuda" data-recorrido="${p}" data-pasos="${pasos.length}" aria-label="Ver cómo funciona">${icono("ayuda", 18)}<span>Ver cómo funciona</span></button>` : ""}</div></div>
      <main id="contenido" tabindex="-1" class="pantalla es-${p}" data-k="${p}">${vista}</main></div>
    <nav class="inferior" aria-label="Pantallas">${barraInferior.map((id) => destino(PANTALLAS.find((x) => x.id === id))).join("")}<button type="button" data-accion="mas"${resto.includes(p) ? ' aria-current="page"' : ""}>${icono("menu")}<span>Más</span></button></nav>`;
}

const irAlContenido = () => document.querySelector("#contenido")?.focus({ preventScroll: true });

function pintar() {
  leerDireccion();
  for (const n of Object.keys(G)) delete G[n];
  const cambia = pantallaPintada !== Q.p, filas = cambia ? new Map() : lugarDeFilas();
  if (cambia) { terminarPelicula(); pelicula.vista = false; }
  ocultarGlobo();
  hijos(app, desdeTexto(marco()));
  graficos();
  moverFilas(filas);
  if (Q.p === "muestra") mirilla.observe(app);
  if (enPelicula()) { if (Q.p === "muestra" && !pelicula.vista) dibujarCuadro(pelicula.t = I.edicion(Q.e)); else rodar(cambia ? 0 : pelicula.t, I.edicion(Q.e)); }
  if (cambia) animarEntrada();
  iniciarLamina();
  const pantalla = PANTALLAS.find((x) => x.id === Q.p)?.n ?? "";
  document.title = ["inicio", "muestra"].includes(Q.p) ? "IncoreR Web" : `${Q.p === "region" ? regionDe(Q.r).n : pantalla}, IncoreR Web`;
  // Al cambiar de pantalla, el teclado y el lector de pantalla siguen desde el contenido
  if (cambia) { scrollTo(0, history.state?.y ?? 0); if (pantallaPintada) irAlContenido(); }
  pantallaPintada = Q.p;
}
// Cada página del historial guarda su lugar: "Atrás" y recargar vuelven a él
history.scrollRestoration = "manual";
let guardarLugar;
addEventListener("scroll", () => {
  clearTimeout(guardarLugar);
  const hash = location.hash;
  guardarLugar = setTimeout(() => { if (hash === location.hash) history.replaceState({ y: Math.round(scrollY) }, ""); }, 150);
}, { passive: true });
addEventListener("hashchange", () => { document.querySelectorAll("dialog[open]").forEach((d) => d.close()); pintar(); });
new ResizeObserver(() => graficos()).observe(app);
document.fonts?.ready.then(() => graficos());

// Globo y resalte compartido entre mapa, lista y gráficos --------------------------------

let conDedo = false; // el último toque fue con el dedo
addEventListener("pointerdown", (ev) => { conDedo = ev.pointerType === "touch"; }, true);
let sobre = null, puntero = [0, 0]; // región y posición del cursor
function resaltar(r) {
  if (r === sobre) return;
  sobre = r;
  document.querySelectorAll(".es-sobre").forEach((n) => n.classList.remove("es-sobre"));
  if (r) document.querySelectorAll(`[data-r="${r}"], [data-k="${r}"].es-elegida`).forEach((n) => n.classList.add("es-sobre"));
}
function mostrarGlobo(lineas, x, y) {
  const [titulo, ...resto] = lineas.filter(Boolean);
  globo.innerHTML = `<b>${esc(titulo)}</b>${resto.map((l) => { const [a, b] = String(l).split("|"); return `<span>${esc(a)}${b ? `<strong>${esc(b)}</strong>` : ""}</span>`; }).join("")}`;
  globo.hidden = false;
  const { offsetWidth: w, offsetHeight: h } = globo;
  globo.style.left = `${Math.max(8, x + 16 + w > innerWidth - 8 ? x - 16 - w : x + 16)}px`;
  globo.style.top = `${Math.max(8, Math.min(innerHeight - h - 8, conDedo ? y - h - 20 : y + 14))}px`;
}
function ocultarGlobo() { globo.hidden = true; resaltar(null); document.querySelectorAll(".cursor, .cursor-punto").forEach((c) => c.classList.remove("es-visible")); }

function globoDeLineas(marco, ev) {
  const g = marco.geometria, caja = marco.getBoundingClientRect(), [px, py] = [ev.clientX - caja.left, ev.clientY - caja.top];
  if (px > g.tope + 8) return ocultarGlobo();
  const i = g.x.reduce((m, x, k) => (Math.abs(x - px) < Math.abs(g.x[m] - px) ? k : m), 0);
  const cerca = g.series.filter((s) => conDato(s.v[i])).map((s) => ({ s, d: Math.abs(g.y(s.v[i]) - py) })).sort((a, b) => a.d - b.d)[0];
  if (!cerca || cerca.d > 40) return ocultarGlobo();
  const { s } = cerca, cursor = marco.querySelector(".cursor"), punto = marco.querySelector(".cursor-punto");
  resaltar(s.id);
  cursor.setAttribute("x1", g.x[i]); cursor.setAttribute("x2", g.x[i]);
  punto.setAttribute("cx", g.x[i]); punto.setAttribute("cy", g.y(s.v[i]));
  cursor.classList.add("es-visible"); punto.classList.add("es-visible");
  mostrarGlobo([s.n, `Edición ${g.ediciones[i]}|${g.formato(s.v[i])}`], ev.clientX, ev.clientY);
}
document.addEventListener("pointermove", (ev) => {
  if (ev.pointerType === "touch" || ev.buttons) return;
  puntero = [ev.clientX, ev.clientY];
  const t = ev.target.closest?.("[data-tip], [data-celda], [data-orden], [data-r], .g-evolucion, .g-puestos, .g-brecha");
  if (!t) return globo.hidden && !sobre ? undefined : ocultarGlobo();
  if (t.dataset.tip) return mostrarGlobo(((x) => [x[0], `${x[1]}|${x[2]}`])(t.dataset.tip.split("|")), ev.clientX, ev.clientY);
  if (t.dataset.celda) return mostrarGlobo(globoDeCelda(t.dataset.celda), ev.clientX, ev.clientY);
  if (t.dataset.orden) return mostrarGlobo([I.nombre(t.dataset.orden)], ev.clientX, ev.clientY);
  const lineas = ev.target.closest(".g-evolucion, .g-puestos, .g-brecha");
  if (lineas) return globoDeLineas(lineas, ev);
  resaltar(t.dataset.r);
  if (t.closest("svg") && globoDeRegion) mostrarGlobo(globoDeRegion(t.dataset.r), ev.clientX, ev.clientY); else globo.hidden = true;
});
document.addEventListener("scroll", () => { if (!globo.hidden) ocultarGlobo(); }, true);

// Acciones ---------------------------------------------------------------------------------

function avisar(texto) {
  aviso.textContent = texto;
  aviso.classList.add("es-visible");
  clearTimeout(avisar.t);
  avisar.t = setTimeout(() => aviso.classList.remove("es-visible"), 2600);
}
function dialogo(clase, contenido, nombre) {
  ocultarGlobo();
  const d = document.createElement("dialog");
  d.className = `dialogo ${clase}`;
  d.setAttribute("aria-label", nombre);
  d.innerHTML = contenido;
  d.addEventListener("click", (ev) => { if (ev.target === d || ev.target.closest("[data-cerrar], a[href]")) d.close(); });
  d.addEventListener("close", () => d.remove());
  document.body.append(d);
  d.showModal();
  return d;
}
async function copiar(texto) {
  try { await navigator.clipboard.writeText(texto); } catch {
    const t = Object.assign(document.createElement("textarea"), { value: texto });
    (document.querySelector("dialog[open]") ?? document.body).append(t); t.select(); document.execCommand("copy"); t.remove();
  }
}

function descargar(archivo, nombre) {
  const a = Object.assign(document.createElement("a"), { href: URL.createObjectURL(archivo), download: nombre });
  a.click();
  setTimeout(() => URL.revokeObjectURL(a.href), 10000);
}

const ACCIONES = {
  repetir: () => mostrarPaso(0, true),
  explicacion: alternarExplicacion,
  controles() { controlesCompletos = !controlesCompletos; pintar(); },
  buscar: abrirBuscador,
  resto(boton) {
    const lista = boton.previousElementSibling, primero = lista.children[VISIBLES];
    lista.classList.add("es-abierta");
    primero?.querySelector("button").focus();
  },
  mas() {
    dialogo("es-hoja", `<header><h2>Más</h2><button type="button" class="boton es-icono es-plano" data-cerrar aria-label="Cerrar">${icono("cerrar", 18)}</button></header><div class="opciones">${["comparacion", "matriz", "relacion", "brechas", "ponderacion", "datos", "acerca"].map((id) => PANTALLAS.find((x) => x.id === id)).map((x) => `<a href="${esc(direccion(x.id))}">${x.t ? miniatura(x.id) : icono(x.id)}<span>${x.n}${x.t ? `<small>${x.t}</small>` : ""}</span></a>`).join("")}<button type="button" data-ver-codigo>${icono("codigo")}<span>Código de R</span></button></div>`, "Más")
      .querySelector("[data-ver-codigo]").addEventListener("click", (ev) => { ev.target.closest("dialog").close(); ACCIONES.codigo(); });
  },
  codigo() {
    const cita = `citar_incore(${EDICION})`, lineas = codigoR().filter((x) => x !== cita), texto = `library(incorer)\n\n${lineas.join("\n")}\n\n# Cita de los datos\n${cita}`;
    const d = dialogo("es-codigo", `<header><h2>Código de R</h2><button type="button" class="boton es-icono es-plano" data-cerrar aria-label="Cerrar">${icono("cerrar", 18)}</button></header><pre tabindex="0"><code>${esc(texto)}</code></pre><footer><button type="button" class="boton es-principal" data-copiar>${icono("copiar", 18)}<span>Copiar</span></button></footer>`, "Código de R");
    const b = d.querySelector("[data-copiar]");
    b.focus();
    b.addEventListener("click", async () => { await copiar(texto); b.querySelector("span").textContent = "Copiado"; });
  },
  csv() {
    const pilar = I.pilarDe(Q.d), nombre = `incore-${Q.e}-${pilar === "GEN" ? "pilares" : `${pilar.toLowerCase()}-${Q.m}`}.csv`;
    descargar(new Blob([csv()], { type: "text/csv" }), nombre);
    avisar(`Archivo descargado: ${nombre}`);
  },
  resumen: abrirResumen,
  // En un archivo guardado en el equipo, la dirección que sirve a otra persona es la de la web
  async enlace(boton) {
    const pagina = location.protocol === "file:" ? "https://gonzaloalmendariz.github.io/ladatafora/incorer-web.html" : location.href.split("#")[0];
    const url = pagina + direccionRegion(Q.r), rotulo = boton.querySelector("span");
    if (TACTIL && navigator.share) { try { await navigator.share({ title: `${regionDe(Q.r).n}, INCORE ${Q.e}`, url }); return; } catch (falla) { if (falla.name === "AbortError") return; } }
    await copiar(url);
    const antes = boton.dataset.rotulo ??= rotulo.textContent;
    rotulo.textContent = "Enlace copiado";
    setTimeout(() => { rotulo.textContent = antes; }, 2600);
  },
  async cita() {
    await copiar(D.cita);
    avisar("Cita copiada");
  },
  citar() {
    const d = dialogo("es-codigo es-cita", `<header><h2>Fuente de los datos</h2><button type="button" class="boton es-icono es-plano" data-cerrar aria-label="Cerrar">${icono("cerrar", 18)}</button></header>
      <p>El INCORE es elaborado por el Instituto Peruano de Economía (IPE). Sus términos prohíben el uso con fines comerciales sin autorización.</p>
      <div class="acciones">${enlaceIPE("", "Sitio del INCORE")}${enlaceIPE("terminos-y-politica-de-privacidad", "Términos del IPE")}</div>
      <h3>Cita</h3><blockquote class="cita">${esc(D.cita)}</blockquote>
      <footer><button type="button" class="boton" data-copiar="bibtex">${icono("copiar", 18)}<span>Copiar BibTeX</span></button><button type="button" class="boton es-principal" data-copiar="cita">${icono("copiar", 18)}<span>Copiar cita</span></button></footer>`, "Fuente de los datos");
    d.querySelectorAll("[data-copiar]").forEach((b) => b.addEventListener("click", async () => { await copiar(D[b.dataset.copiar]); b.querySelector("span").textContent = "Copiado"; }));
    d.querySelector("[data-copiar=cita]").focus();
  },
  async imagen(boton) {
    const { de, titulo, detalle } = boton.dataset, texto = sinTildes(titulo).replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, ""), nombre = `incore-${texto.startsWith(de) ? "" : `${de}-`}${texto}.png`;
    try { descargar(await imagenDe(document.querySelector(`[data-g="${de}"]`), titulo, detalle), nombre); avisar(`Imagen descargada: ${nombre}`); } catch { avisar("No se pudo crear la imagen. Prueba con otro navegador."); }
  },
};

function abrirBuscador() {
  if (document.querySelector("dialog[open]")) return;
  const todo = [
    ...PANTALLAS.map((x) => ({ grupo: "Pantallas", n: x.n, t: `${x.n} ${x.alias}`, i: x.id, h: direccion(x.id) })),
    ...D.regiones.map((x) => ({ grupo: "Regiones", n: x.n, t: `${x.n} ${x.c}`, i: "region", h: direccion("region", { r: x.c }) })),
    ...D.pilares.map((x) => ({ grupo: "Pilares", n: x.n, t: `${x.n} ${x.c}`, i: x.c, h: direccion("panorama", { d: x.c }) })),
    ...D.indicadores.map((x) => ({ grupo: "Indicadores", n: x.n, t: `${x.n} ${x.c} ${I.nombre(x.p)}`, i: x.p, h: direccion("panorama", { d: x.c }) })),
  ].map((x) => ({ ...x, t: sinTildes(x.t) }));
  const d = dialogo("es-buscador", `<label class="busqueda">${icono("buscar")}<input type="text" role="combobox" aria-expanded="true" aria-controls="resultados" aria-label="Buscar una región, un indicador o una pantalla" placeholder="Región, indicador o pantalla" autocomplete="off" spellcheck="false"></label><div id="resultados" role="listbox" aria-label="Resultados"></div>`, "Buscar");
  const campo = d.querySelector("input"), caja = d.querySelector("#resultados");
  let lista = [], activa = 0;
  const marcar = (n) => {
    activa = (n + lista.length) % (lista.length || 1);
    caja.querySelectorAll("a").forEach((a, i) => { a.setAttribute("aria-selected", i === activa); if (i === activa) { a.scrollIntoView({ block: "nearest" }); campo.setAttribute("aria-activedescendant", a.id); } });
  };
  const buscar = () => {
    const palabras = sinTildes(campo.value).split(/\s+/).filter(Boolean);
    lista = palabras.length ? todo.filter((x) => palabras.every((p) => x.t.includes(p))) : todo.filter((x) => x.grupo === "Pantallas" || x.grupo === "Pilares");
    const inicia = (x) => (palabras.length && x.t.startsWith(palabras[0]) ? 0 : 1);
    lista = [...new Set(lista.map((x) => x.grupo))].flatMap((g) => lista.filter((x) => x.grupo === g).sort((a, b) => inicia(a) - inicia(b)));
    caja.innerHTML = lista.length ? lista.map((x, i) => `${x.grupo !== lista[i - 1]?.grupo ? `<p class="grupo" role="presentation">${x.grupo}</p>` : ""}<a id="op${i}" role="option" tabindex="-1" href="${esc(x.h)}">${icono(x.i, 18)}<span>${esc(x.n)}</span></a>`).join("") : `<p class="sin-resultados">Ninguna región, indicador o pantalla contiene "${esc(campo.value)}".</p>`;
    marcar(0);
  };
  campo.addEventListener("input", buscar);
  campo.addEventListener("keydown", (ev) => {
    if (ev.key === "ArrowDown" || ev.key === "ArrowUp") { ev.preventDefault(); marcar(activa + (ev.key === "ArrowDown" ? 1 : -1)); }
    if (ev.key === "Enter" && lista[activa]) { d.close(); ir(lista[activa].h); }
  });
  buscar();
  campo.focus();
}

document.addEventListener("click", (ev) => {
  const t = ev.target;
  if (conDedo) {
    ocultarGlobo();
    const lineas = t.closest(".g-evolucion, .g-puestos, .g-brecha"), punto = t.closest("[data-tip]");
    if (lineas) return globoDeLineas(lineas, ev);
    if (punto) { const [a, b, c] = punto.dataset.tip.split("|"); return mostrarGlobo([a, `${b}|${c}`], ev.clientX, ev.clientY); }
  }
  if (t.closest(".salto")) { ev.preventDefault(); return irAlContenido(); } // la dirección después de # es la de la pantalla
  const destino = t.closest("[data-h]");
  if (destino && !destino.disabled) return ir(destino.dataset.h, { reemplazar: "reemplazar" in destino.dataset });
  const accion = t.closest("[data-accion]");
  const paso = t.closest("[data-paso]");
  if (paso) return mostrarPaso(Number(paso.dataset.paso));
  if (accion) return ACCIONES[accion.dataset.accion](accion);
  const recorrido = t.closest("[data-recorrido]");
  if (recorrido) return iniciarRecorrido(RECORRIDOS[recorrido.dataset.recorrido]);
  const quitar = t.closest("[data-quitar]");
  if (quitar) { const c = leerCambios(Q.s); delete c[quitar.dataset.quitar]; return ir(aqui({ s: escribirCambios(c) }), { reemplazar: true }); }
  const brecha = t.closest("[data-brecha]");
  if (brecha) return ir(aqui({ d: brecha.dataset.brecha }));
  const celda = t.closest("[data-celda]");
  if (celda) { const [cr, cd] = celda.dataset.celda.split("|"); return ir(direccion("panorama", { r: cr, d: cd, o: "" })); }
  const columna = t.closest("[data-orden]");
  if (columna) return ir(aqui({ o: columna.dataset.orden }), { reemplazar: true });
  const r = t.closest("svg [data-r]");
  if (r && !t.closest(".acceso")) {
    ir(aqui({ r: r.dataset.r }), { reemplazar: true });
    if (conDedo && globoDeRegion) { resaltar(r.dataset.r); mostrarGlobo(globoDeRegion(r.dataset.r), ev.clientX, ev.clientY); }
  }
});
document.addEventListener("change", (ev) => {
  const t = ev.target;
  if (t.dataset.q) ir(aqui({ [t.dataset.q]: t.value }), { reemplazar: "reemplazar" in t.dataset });
  if ("agregar" in t.dataset && t.value) ir(aqui({ rs: agregar(Q.rs, t.value) }), { reemplazar: true });
});
document.addEventListener("input", (ev) => {
  if ("linea" in ev.target.dataset) return ir(aqui({ e: D.ediciones[ev.target.value] }), { reemplazar: true });
  const pilar = ev.target.dataset.peso;
  if (pilar) {
    const pesos = leerPesos(Q.w);
    pesos[I.pilares.indexOf(pilar)] = ev.target.valueAsNumber;
    if (pesos.some((v) => v > 0)) return ir(aqui({ w: escribirPesos(pesos) }), { reemplazar: true });
    ev.target.value = 0.25;
    ir(aqui({ w: escribirPesos(pesos.map((v, i) => (I.pilares[i] === pilar ? 0.25 : v))) }), { reemplazar: true });
    return avisar("Al menos un pilar debe tener peso");
  }
  const c = ev.target.dataset.s;
  if (!c || ev.target.value === "" || !Number.isFinite(ev.target.valueAsNumber)) return;
  const k = control(c), v = ev.target.valueAsNumber, cambios = leerCambios(Q.s);
  // Si el control vuelve al valor publicado, se usa el dato exacto
  if (v === Number(k.actual.toFixed(k.d))) delete cambios[c]; else cambios[c] = v;
  ir(aqui({ s: escribirCambios(cambios) }), { reemplazar: true });
});
document.addEventListener("focusout", (ev) => { if (ev.target.type === "number") pintar(); });
document.addEventListener("wheel", (ev) => { if (ev.target.type === "number") ev.target.blur(); }, { passive: true });
document.addEventListener("keydown", (ev) => { if ((ev.ctrlKey || ev.metaKey) && ev.key.toLowerCase() === "k") { ev.preventDefault(); abrirBuscador(); } });
document.addEventListener("pointerover", (ev) => { // arrastrar sobre la línea de ediciones
  const b = ev.buttons & 1 && ev.target.closest?.("[data-edicion]");
  if (b) ir(b.dataset.h, { reemplazar: true });
});
// El detalle abierto se recuerda y sus gráficos se dibujan al abrirlo
document.addEventListener("toggle", (ev) => {
  const id = ev.target.dataset?.mas;
  if (!id || matchMedia("print").matches) return;
  if (ev.target.open) { abiertos.add(id); graficos(); } else abiertos.delete(id);
}, true);
// La lista de Análisis se cierra al pulsar o pasar fuera de ella, con Esc o al elegir una pantalla
const cerrarAnalisis = () => document.querySelector(".grupo-analisis[open]")?.removeAttribute("open");
document.addEventListener("click", (ev) => { if (!ev.target.closest(".grupo-analisis > summary")) cerrarAnalisis(); });
document.addEventListener("keydown", (ev) => {
  if (ev.key !== "Escape" || !document.querySelector(".grupo-analisis[open]")) return;
  cerrarAnalisis();
  document.querySelector(".grupo-analisis > summary").focus();
});
document.addEventListener("focusin", (ev) => { if (!ev.target.closest(".grupo-analisis")) cerrarAnalisis(); });
const mostrarDetalle = (todo) => document.querySelectorAll("[data-mas]").forEach((n) => { n.open = todo || abiertos.has(n.dataset.mas); });
// La hoja mide siempre lo mismo: los gráficos se redibujan con ese ancho y no con el de la ventana
addEventListener("afterprint", () => { mostrarDetalle(false); graficos(); });
matchMedia("print").addEventListener("change", (ev) => { if (ev.matches) { mostrarDetalle(true); terminarLamina(); graficos(); } });
addEventListener("beforeprint", () => { mostrarDetalle(true); entrada.disconnect(); terminarPelicula(); terminarLamina(); graficos(); document.getAnimations().forEach((a) => a.finish()); });

// Pantalla elegida con explorar_incore(). Una dirección con estado tiene prioridad.
if (!location.hash && D.inicio) history.replaceState(null, "", D.inicio);
pintar();
