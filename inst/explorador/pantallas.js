// Pantallas. Cada una devuelve su contenido y registra sus gráficos en G.

const I = crearIndice(JSON.parse(document.getElementById("datos").textContent));
const { datos: D, conDato } = I;
const TOTAL = D.regiones.length;
const EDICION = D.ediciones.at(-1);

let Q = {}; // estado de la página, tomado de la dirección
const G = {}; // funciones que dibujan los gráficos de la pantalla abierta
let globoDeRegion = null; // texto del globo para una región en la pantalla abierta

const trazos = {
  inicio: "M4 11l8-7 8 7M6 9.5V20h12V9.5M10 20v-6h4v6",
  acerca: "M12 21a9 9 0 1 0 0-18 9 9 0 0 0 0 18zM12 11v5M12 8h.01",
  salir: "M9 7h8v8M17 7 7 17",
  enlace: "M10 14a4 4 0 0 0 5.7 0l3.1-3.1a4 4 0 0 0-5.7-5.7L12 6.3M14 10a4 4 0 0 0-5.7 0l-3.1 3.1a4 4 0 0 0 5.7 5.7L12 17.7",
  panorama: "M9 4 3 6.5v13L9 17l6 3 6-2.5v-13L15 7 9 4zM9 4v13M15 7v13",
  matriz: "M4 4h16v16H4zM4 9.3h16M4 14.6h16M9.3 4v16M14.6 4v16",
  region: "M12 21s7-6.1 7-11a7 7 0 1 0-14 0c0 4.9 7 11 7 11zM12 12.5a2.5 2.5 0 1 0 0-5 2.5 2.5 0 0 0 0 5z",
  comparacion: "M5 20V11M10 20V5M14 20v-6M19 20V8",
  relacion: "M4 4v16h16M9 15.5h.01M12 11h.01M15.5 13h.01M17.5 7h.01M9 9.5h.01",
  simulador: "M4 7h9M17 7h3M4 17h3M11 17h9M15 5v4M9 15v4",
  ponderacion: "M12 4v16M8 20h8M5 7h14M5 7l-2.5 6h5zM19 7l-2.5 6h5zM2.5 13a2.5 2.5 0 0 0 5 0M16.5 13a2.5 2.5 0 0 0 5 0",
  brechas: "M3 7c5 0 7-2 18-2M3 19c5 0 9-3 18-3M12 8v7M10 10l2-2 2 2M10 13l2 2 2-2",
  datos: "M4 5h16v14H4zM4 10h16M4 14.5h16M10 5v14",
  buscar: "M11 18a7 7 0 1 0 0-14 7 7 0 0 0 0 14zM20 20l-4-4",
  codigo: "m8 7-5 5 5 5M16 7l5 5-5 5",
  ayuda: "M9.2 9a2.9 2.9 0 1 1 4.3 2.6c-1 .6-1.5 1.1-1.5 2.2M12 17.2h.01",
  atras: "m14 6-6 6 6 6", adelante: "m10 6 6 6-6 6", cerrar: "M6 6l12 12M18 6 6 18", mas: "M12 5v14M5 12h14",
  menu: "M5 12h.01M12 12h.01M19 12h.01", copiar: "M9 9h11v11H9zM5 15H4V4h11v1", descargar: "M12 4v11M7 10.5l5 5 5-5M5 20h14",
  imprimir: "M7 9V4h10v5M7 18H4v-7a2 2 0 0 1 2-2h12a2 2 0 0 1 2 2v7h-3M7 14h10v6H7z",
  cambiar: "M4 8h15l-4-4M20 16H5l4 4",
  sube: "m7 14 5-5 5 5", baja: "m7 10 5 5 5-5", listo: "m5 12.5 4.5 4.5L19 7.5", volver: "M4 9h10a5 5 0 0 1 0 10H8M8 5 4 9l4 4",
  GEN: "M12 3l7.8 4.5v9L12 21l-7.8-4.5v-9zM12 3v18M4.2 7.5l15.6 9M19.8 7.5l-15.6 9",
  ECO: "M3 20.5h18M4 15.5l5-5 3.5 3 7-7.5M14.7 5.8h5v5", LAB: "M3.5 8h17v11.5h-17zM9 8V4.5h6V8M3.5 13h17M12 11.8v2.4",
  INF: "M2 16h20M6.5 19.5v-14M17.5 19.5v-14M2 12c2.4-1.2 4-3.5 4.5-6.5 1.5 8.2 9.5 8.2 11 0 .5 3 2.1 5.3 4.5 6.5",
  SAL: "M12 20.3C7.5 17.2 3 13.6 3 9.1 3 6.3 5.1 4.2 7.7 4.2c1.8 0 3.4 1 4.3 2.6.9-1.6 2.5-2.6 4.3-2.6C18.9 4.2 21 6.3 21 9.1c0 4.5-4.5 8.1-9 11.2zM6.5 11.5h3l1.7-3 2.2 5.5 1.4-2.5h2.7",
  EDU: "M2 9.5 12 5l10 4.5L12 14zM6 11.5v4.7c3.2 2.7 8.8 2.7 12 0v-4.7M22 9.5v5.5", INS: "M3.5 9.5 12 4l8.5 5.5zM3 20.5h18M5 17.5h14M6.5 9.5v8M12 9.5v8M17.5 9.5v8",
};
// El índice y los pilares llevan además una zona de color, que los distingue de los iconos de las acciones
const zonas = {
  GEN: "M12 3l7.8 4.5L12 12zM19.8 16.5 12 21v-9zM4.2 16.5v-9L12 12z", ECO: "M4 15.5l5-5 3.5 3 7-7.5v14.5H4z", LAB: "M3.5 13h17v6.5h-17z",
  INF: "M6.5 5.5c1.5 8.2 9.5 8.2 11 0V16h-11z", SAL: "M12 20.3C7.5 17.2 3 13.6 3 9.1 3 6.3 5.1 4.2 7.7 4.2c1.8 0 3.4 1 4.3 2.6.9-1.6 2.5-2.6 4.3-2.6C18.9 4.2 21 6.3 21 9.1c0 4.5-4.5 8.1-9 11.2z", EDU: "M2 9.5 12 5l10 4.5L12 14z", INS: "M3.5 9.5 12 4l8.5 5.5z",
};
const dibujoIcono = (n) => `${zonas[n] ? `<path class="zona" d="${zonas[n]}"/>` : ""}<path d="${trazos[n]}"/>`;
const icono = (n, px = 20) => `<svg class="icono" width="${px}" height="${px}" viewBox="0 0 24 24" aria-hidden="true">${dibujoIcono(n)}</svg>`;
// El mismo icono dentro de un gráfico
const iconoEn = (n, x, y, px = 18) => (trazos[n] ? `<g class="icono" transform="translate(${x} ${y}) scale(${px / 24})">${dibujoIcono(n)}</g>` : "");

const PANTALLAS = [
  { id: "inicio", n: "Inicio", alias: "portada" },
  { id: "panorama", n: "Panorama", alias: "mapa puestos ranking inicio" },
  { id: "region", n: "Región", alias: "ficha perfil departamento" },
  { id: "comparacion", n: "Comparación", alias: "comparar regiones" },
  { id: "matriz", n: "Matriz", t: "Los puntajes de todas las regiones en una tabla de colores", alias: "mapa de calor todas las regiones indicadores heatmap" },
  { id: "relacion", n: "Relación", t: "Dos indicadores comparados, para observar si aumentan juntos", alias: "dispersión correlación" },
  { id: "brechas", n: "Brechas", t: "Distancia entre las regiones con mayor y menor puntaje, y su cambio en el tiempo", alias: "desigualdad entre regiones diferencia convergencia distancia" },
  { id: "simulador", n: "Simulador", t: "Puntaje y puesto de una región si uno de sus indicadores tuviera otro valor", alias: "escenario simular puntaje" },
  { id: "ponderacion", n: "Ponderación", t: "Puestos de las regiones si un pilar pesara más que otro", alias: "pesos de los pilares métodos de cálculo media geométrica sensibilidad robustez rango de puestos ponderar" },
  { id: "datos", n: "Datos", alias: "tabla descargar csv" },
  { id: "acerca", n: "Acerca del índice", breve: "Acerca de", alias: "metodología cálculo fuentes autor licencia citar cita condiciones usos" },
];

// Dirección: solo se escribe lo que difiere del valor inicial
const INICIAL = { e: String(EDICION), d: "GEN", m: "puntaje", g: "", x: "INF7", y: "LAB2", s: "", o: "", a: "", v: "", w: "", k: "50" };
function direccion(pantalla, cambios = {}) {
  const q = { ...Q, ...cambios };
  const partes = Object.entries(q).filter(([k, v]) => k !== "p" && v !== undefined && v !== null && String(v) !== "" && String(v) !== INICIAL[k]);
  return `#/${pantalla}${partes.length ? `?${partes.map(([k, v]) => `${k}=${encodeURIComponent(v).replace(/%2C/g, ",").replace(/%3A/g, ":")}`).join("&")}` : ""}`;
}
const aqui = (cambios) => direccion(Q.p, cambios);

const regionDe = (c) => D.regiones[I.region(c)];
const edicionPrevia = () => D.ediciones[I.edicion(Q.e) - 1];
const unidadDe = (codigo, medida) => (medida === "valor" ? unidadBreve(I.indicador(codigo).u) : "");
const formatoDe = (codigo, medida) => {
  const d = medida === "valor" ? decimales(D.valor[codigo].flat()) : 2;
  return (v) => (conDato(v) ? numero(v, d) + unidadDe(codigo, medida) : "s. d.");
};
const medidaDe = (codigo) => (I.esIndicador(codigo) ? Q.m : "puntaje");
// El tono usa el rango de todas las ediciones para que signifique lo mismo al cambiar de edición
const limitesDe = (codigo, medida) => extremos(D[medida][codigo].flat());
// Diferencia entre dos datos. Entre porcentajes se expresa en puntos porcentuales.
const diferencia = (codigo, medida, v, signo = false) => {
  const d = medida === "valor" ? decimales(D.valor[codigo].flat()) : 2, u = unidadDe(codigo, medida);
  return (signo ? conSigno(v, d) : numero(v, d)) + (u === " %" ? " pp" : u);
};
const opcionesGrupo = (g) => opciones([["", `Las ${TOTAL} regiones`], ...Object.keys(D.grupos).map((x) => [x, nombreGrupo(x)])], g);
const plural = (n, uno, varios) => `${n} ${n === 1 ? uno : varios}`;
const nombreGrupo = (g) => { const t = g.replace(/^gr_/, ""); return t[0].toUpperCase() + t.slice(1); };

// Piezas ------------------------------------------------------------------------

// Niveles del análisis, como en las familias de funciones del paquete: general_ para el índice y
// los pilares, indc_ para los indicadores. Cada nivel es el promedio del que tiene debajo.
function niveles(d, { indicadores = false, pantalla = Q.p, elegido = true } = {}) {
  const pilar = I.pilarDe(d), k = I.pilares.indexOf(pilar), ir = (c) => direccion(pantalla, { d: c, o: "" });
  const estado = (c) => (!elegido ? "" : c === d ? ' aria-current="true"' : c === "GEN" || c === pilar ? ' class="es-ruta"' : "");
  const boton = (c, contenido) => `<button type="button" data-k="${c}" data-h="${esc(ir(c))}"${estado(c)}>${contenido}</button>`;
  const cuantos = (p) => I.indicadoresDe(p).filter((i) => I.fila(i.c, "puntaje", Q.e).some(conDato)), propios = k < 0 ? [] : I.indicadoresDe(pilar);
  const rotulo = (n, nota) => `<p class="rotulo-nivel"><b>${n}</b><span>${nota}</span></p>`;
  return `<nav class="niveles${elegido ? "" : " es-portada"}" aria-label="Niveles del índice" data-ayuda="niveles"${k < 0 ? "" : ` style="--k:${k}"`}>
    <div class="nivel es-indice" data-k="n1">${rotulo("Índice", `Promedio de los ${enLetras(I.pilares.length)} pilares`)}<div class="casillas">${boton("GEN", `${icono("GEN", 22)}<span>Puntaje general</span>`)}</div></div>
    <div class="nivel es-pilares" data-k="n2">${rotulo("Pilares", "Promedio de sus indicadores")}<div class="casillas">${I.pilares.map((p) => boton(p, `${icono(p, 24)}<span>${esc(I.nombre(p))}<small>${cuantos(p).length} indicadores</small></span>`)).join("")}</div></div>
    ${!indicadores ? "" : `<div class="nivel es-indicadores${k < 0 ? " es-vacio" : ""}" data-k="n3">${rotulo("Indicadores", "Cada dato, de 0 a 10")}${k < 0 ? `<p class="nota">Al elegir un pilar aparecen aquí sus indicadores.</p>`
    : `<div class="casillas" style="--n:${propios.length}">${propios.map((i) => boton(i.c, `<span title="${esc(i.n)}">${esc(i.n.replace(/ \(.*\)$/, ""))}</span>`)).join("")}</div><label class="campo"><select data-q="d" aria-label="Indicador de ${esc(I.nombre(pilar))}"><option value="${pilar}">Elegir indicador</option>${opciones(propios.map((i) => [i.c, i.n]), d)}</select></label>`}</div>`}</nav>`;
}
const enLetras = (n) => ["cero", "uno", "dos", "tres", "cuatro", "cinco", "seis", "siete", "ocho", "nueve"][n] ?? n;

function pestanas(param, valor, { general = true, nombre = "Pilar" } = {}) {
  const lista = [...(general ? ["GEN"] : []), ...I.pilares];
  const rotulo = (c) => (c === "GEN" ? "General" : I.nombre(c));
  return `<div class="pestanas" role="group" aria-label="${nombre}">${lista.map((c) => `<button type="button" data-k="${c}" data-h="${esc(aqui({ [param]: c }))}" aria-pressed="${c === valor}">${icono(c, 18)}${rotulo(c)}</button>`).join("")}</div>
    <label class="campo pestanas-breve"><span>${nombre}</span><select data-q="${param}">${lista.map((c) => `<option value="${c}"${c === valor ? " selected" : ""}>${rotulo(c)}</option>`).join("")}</select></label>`;
}
const opciones = (lista, valor) => lista.map(([v, n]) => `<option value="${esc(v)}"${v === valor ? " selected" : ""}>${esc(n)}</option>`).join("");
const opcionesDato = (valor, { pilares = true } = {}) =>
  `${pilares ? `<option value="GEN"${valor === "GEN" ? " selected" : ""}>Puntaje general</option>` : ""}${D.pilares.map((p) => `<optgroup label="${esc(p.n)}">${pilares ? `<option value="${p.c}"${valor === p.c ? " selected" : ""}>${esc(p.n)}, puntaje del pilar</option>` : ""}${opciones(I.indicadoresDe(p.c).map((i) => [i.c, i.n]), valor)}</optgroup>`).join("")}`;
const selector = (rotulo, param, contenido, extra = "") => `<label class="campo ${extra}"><span>${rotulo}</span><select data-q="${param}">${contenido}</select></label>`;
const selectorRegion = (rotulo = "Región") => selector(rotulo, "r", opciones(D.regiones.map((r) => [r.c, r.n]), Q.r));
const segmentado = (rotulo, param, valor, lista) =>
  `<div class="segmentado" role="group" aria-label="${rotulo}">${lista.map(([v, n]) => `<button type="button" data-k="${v}" data-h="${esc(aqui({ [param]: v }))}" aria-pressed="${v === valor}">${n}</button>`).join("")}</div>`;
const cifra = (rotulo, valor, nota = "", clase = "") => `<div class="cifra-caja ${clase}"><dt>${rotulo}</dt><dd>${valor}</dd>${nota ? `<dd class="nota">${nota}</dd>` : ""}</div>`;
// En el teléfono, el resultado sigue a la vista mientras se mueven los controles. Repite
// datos de otra tarjeta, por eso no se anuncia.
const marcador = (antes, luego, puestoAntes, puestoLuego) => {
  const dato = (rotulo, a, b, resto = "") => `<span>${rotulo} ${a === b ? "" : `${a} a `}<b>${b}</b>${resto}</span>`;
  return `<p class="marcador" aria-hidden="true">${dato("Puntaje", numero(antes, 2), numero(luego, 2))}${dato("Puesto", puestoAntes, puestoLuego, ` de ${TOTAL}`)}</p>`;
};
// Botón que descarga un gráfico. El título y el subtítulo acompañan a la imagen.
const botonImagen = (de, titulo, detalle) => `<button type="button" class="boton es-icono es-plano es-imagen" data-accion="imagen" data-de="${de}" data-titulo="${esc(titulo)}" data-detalle="${esc(detalle)}" aria-label="Descargar como imagen: ${esc(titulo)}" title="Descargar como imagen">${icono("descargar", 18)}</button>`;
const figura = (nombre, dibujo, rotulo) => { G[nombre] = dibujo; return `<figure class="grafico g-${nombre}" data-g="${nombre}" role="img" aria-label="${esc(rotulo)}"></figure>`; };

function cambioPuesto(antes, ahora) {
  if (!conDato(antes) || !conDato(ahora)) return `<span class="cambio"></span>`;
  const d = antes - ahora;
  const texto = d ? `${d > 0 ? "Subió" : "Bajó"} ${plural(Math.abs(d), "puesto", "puestos")} desde ${edicionPrevia()}` : `Mismo puesto que en ${edicionPrevia()}`;
  return `<span class="cambio${d ? (d > 0 ? " es-alza" : " es-baja") : ""}" title="${texto}"><span class="oculto">${texto}</span>${d ? `<span aria-hidden="true">${icono(d > 0 ? "sube" : "baja", 14)}${Math.abs(d)}</span>` : `<span aria-hidden="true">=</span>`}</span>`;
}

const enumerar = (lista) => (lista.length < 2 ? lista.join("") : `${lista.slice(0, -1).join(", ")} ${/^"?h?[ií](?!e)/i.test(lista.at(-1)) ? "e" : "y"} ${lista.at(-1)}`);

// Un aviso por cada grupo de indicadores con otra escala en las mismas ediciones
function avisosEscala(codigos) {
  const grupos = new Map();
  codigos.forEach((c) => { const e = enumerar(I.otraEscala(c)); if (e) grupos.set(e, [...(grupos.get(e) ?? []), c]); });
  return [...grupos].map(([e, lista]) => `<p class="advertencia">${enumerar(lista.map((c) => `"${esc(I.nombre(c))}"`))} ${lista.length > 1 ? "tienen" : "tiene"} otra escala de puntaje en ${/\D/.test(e) ? "las ediciones" : "la edición"} ${e}. Sus puntajes no son comparables con los de las demás.</p>`).join("");
}

function avisoEscala(codigo) {
  if (codigo === "GEN" || medidaDe(codigo) !== "puntaje") return "";
  return avisosEscala(I.esIndicador(codigo) ? [codigo] : I.indicadoresDe(codigo).map((i) => i.c));
}
const notasEscala = (codigo) => (medidaDe(codigo) === "puntaje" ? (I.esIndicador(codigo) ? [codigo] : codigo === "GEN" ? [] : I.indicadoresDe(codigo).map((i) => i.c)).flatMap(I.otraEscala) : []);

const seriePromedio = (codigo, medida) => D[medida][codigo].map(I.promedio);
function evolucion(codigo, medida, elegidas, { fondo = true, w = 0 } = {}) {
  const formato = formatoDe(codigo, medida);
  const elegida = new Set(elegidas.map((x) => x.r));
  return {
    ediciones: D.ediciones, formato, notas: notasEscala(codigo),
    series: [
      ...(fondo ? D.regiones.filter((r) => !elegida.has(r.c)).map((r) => ({ id: r.c, n: r.n, v: I.serie(codigo, medida, r.c), tipo: "fondo" })) : []),
      { id: "prom", n: w && w < 520 ? "Promedio" : "Promedio de las regiones", v: seriePromedio(codigo, medida), tipo: "promedio" },
      ...elegidas.map((x) => ({ id: x.r, n: regionDe(x.r).n, v: I.serie(codigo, medida, x.r), tipo: "elegida", color: x.color })),
    ],
  };
}

// Puesto de cada región por edición
function evolucionPuestos(codigo, r) {
  const puestos = D.ediciones.map((ed) => I.puestosDe(codigo, ed));
  return {
    ediciones: D.ediciones, rango: [1, TOTAL], invertir: true, marcasY: [1, 5, 10, 15, 20, 25].filter((v) => v <= TOTAL), formato: (v) => numero(v, 0),
    series: D.regiones.map((x, i) => ({ id: x.c, n: x.n, v: puestos.map((f) => f[i]), tipo: x.c === r ? "elegida" : "fondo", color: x.c === r ? COLORES[0] : undefined })),
  };
}

// Indicadores con dato en la última edición. Los retirados siguen en las anteriores.
const VIGENTES = D.indicadores.filter((i) => I.fila(i.c, "puntaje", EDICION).some(conDato));
const PIE = `<p class="pie"><b>${esc(D.fuente)}</b> "Lima*" reúne la provincia de Lima y el Callao. "s. d." significa sin dato.</p>`;

// Detalle que se abre al pedirlo. Queda abierto al cambiar de región o de edición.
const abiertos = new Set();
const masDetalle = (id, contiene, contenido) => (contenido ? `<details class="mas-detalle" data-k="mas-${id}" data-mas="${id}"${abiertos.has(id) ? " open" : ""}><summary data-ayuda="mas"><b>Más detalle</b><span>${contiene}</span></summary><div class="mas-contenido">${contenido}</div></details>` : "");

// Inicio ------------------------------------------------------------------------

function inicio() {
  const { e, r } = Q, puntajes = I.fila("GEN", "puntaje", e), puestos = I.puestosDe("GEN", e), limites = limitesDe("GEN", "puntaje");
  const previa = edicionPrevia(), j = I.region(r);
  const cambios = previa ? D.regiones.map((x, i) => ({ r: x.c, n: x.n, v: puntajes[i] - I.fila("GEN", "puntaje", previa)[i] })).sort((a, b) => b.v - a.v) : [];
  globoDeRegion = globoDelCuadro;

  return `<p class="presentacion">El INCORE, elaborado por el Instituto Peruano de Economía (IPE), asigna a cada región un puntaje de 0 a 10. El puntaje general es el promedio de seis pilares, y cada pilar reúne varios indicadores.</p>
    ${niveles("GEN", { pantalla: "panorama", elegido: false })}
    <section class="lamina">
      <div class="lamina-mapa"><header><h2>Puntaje general</h2>${escalaColor(limites, (v) => numero(v, 1))}</header>
        ${figura("portada", (c) => dibujarMapa(c, { valores: puntajes, limites, elegida: r, regiones: D.regiones, mapa: D.mapa }), `Mapa del puntaje general, edición ${e}`)}<b class="anio es-grande" aria-hidden="true">${e}</b>${lineaTiempo()}</div>
      <div class="portada-carrera"><header><h2>Puestos</h2><p class="nota">Puntaje de 0 a 10. El puesto 1 es el de mayor puntaje</p></header>${carrera()}<div class="escala-regla" aria-hidden="true"><span>0</span><span>5</span><span>10</span></div><a class="boton" href="${esc(direccion("panorama"))}">Ver los ${TOTAL} puestos</a></div>
      <div class="elegida"><header><h2>${esc(D.regiones[j].n)}</h2><select class="elegir-region" data-q="r" data-reemplazar aria-label="Elegir región"><option value="${r}">Elegir región</option>${opciones(D.regiones.filter((x) => x.c !== r).map((x) => [x.c, x.n]), "")}</select></header>
          <dl class="par">${cifra("Puntaje", `<span class="vivo-puntaje">${numero(puntajes[j], 2)}</span>`, "", "es-principal")}${cifra("Puesto", `<span class="vivo-puesto">${puestos[j]}</span><small> de ${TOTAL}</small>`, "", "es-principal")}</dl>
          <div class="pilares-elegida"><div class="titulo-pilares"><h3>Puntaje por pilar</h3><p class="nota">Cada trazo es una región</p></div>${reglasDePilares(j, e)}</div>
          ${figura("trayectoria", (c) => dibujarLineas(c, { formato: (v) => numero(v, 2), ediciones: D.ediciones, series: [{ id: "prom", n: "Promedio", v: seriePromedio("GEN", "puntaje"), tipo: "promedio" }, { id: r, n: regionDe(r).c, v: I.serie("GEN", "puntaje", r), tipo: "elegida", color: COLORES[0] }] }), `Puntaje general de ${D.regiones[j].n} y promedio de regiones, de ${D.ediciones[0]} a ${EDICION}`)}
          <a class="boton es-principal" href="${esc(direccion("region"))}">Ver la región</a></div>
    </section>
    ${previa ? `<section class="tarjeta"><header><h2>Cambio del puntaje general</h2><div class="al-lado"><p class="nota">De ${previa} a ${e}, en puntos</p>${botonImagen("cambios", "Cambio del puntaje general por región", `De ${previa} a ${e}, en puntos`)}</div></header>${figura("cambios", (c) => dibujarCambios(c, { filas: cambios, elegida: r, promedio: I.promedio(cambios.map((x) => x.v)) }), `Cambio del puntaje general de cada región, de ${previa} a ${e}`)}</section>` : ""}
    <nav class="tarjeta" aria-label="Análisis"><h2>Análisis</h2><ul class="indice">${PANTALLAS.filter((x) => x.t).map((x) => `<li><a href="${esc(direccion(x.id))}">${miniatura(x.id)}<b>${x.n}</b><span>${x.t}</span></a></li>`).join("")}</ul></nav>${PIE}`;
}

const medidaRelacion = (c) => (I.esIndicador(c) ? "valor" : "puntaje");
// Los seis pilares de una región, cada uno en una regla con las demás regiones
const reglasDePilares = (j, e) => `<ul class="reglas-pilares">${I.pilares.map((p) => { const f = I.fila(p, "puntaje", e); return `<li><span class="nombre">${icono(p, 18)}${esc(I.nombre(p))}</span><b class="valor">${numero(f[j], 1)}</b>${regla10(f, f[j])}</li>`; }).join("")}</ul>`;

// Ediciones en una línea. Con el cursor se pulsa una o se arrastra sobre ellas. Con el dedo,
// toda la línea es un solo control que se desliza.
const TACTIL = matchMedia("(pointer: coarse)").matches;
function lineaTiempo() {
  const k = I.edicion(Q.e), n = D.ediciones.length, texto = (x) => `<span class="siglo">${String(x).slice(0, 2)}</span>${String(x).slice(2)}`;
  const paso = (x, i) => { const actual = i === k ? "es-actual" : ""; return TACTIL ? `<span data-edicion class="${actual}" aria-hidden="true">${texto(x)}</span>`
    : `<button type="button" data-h="${esc(aqui({ e: x }))}" data-reemplazar data-edicion class="${actual}" aria-label="Edición ${x}"${actual ? ' aria-current="true"' : ""}>${texto(x)}</button>`; };
  return `<div class="linea-tiempo" style="--avance:${k / Math.max(1, n - 1)};--n:${n}"><ol aria-label="Ediciones">${D.ediciones.map((x, i) => `<li>${paso(x, i)}</li>`).join("")}</ol><i class="cabezal"></i>${TACTIL ? `<input type="range" data-linea min="0" max="${n - 1}" step="1" value="${k}" aria-label="Edición" aria-valuetext="${Q.e}">` : ""}</div>`;
}

// La barra se desliza dentro de su canal: moverla no obliga a calcular la página otra vez
const largoDeBarra = (v) => `translateX(${((conDato(v) ? v : 0) * 10 - 100).toFixed(2)}%)`;

// Lista de regiones ordenada, con filas que cambian de lugar durante el recorrido
function carrera() {
  const { e, r } = Q, puntajes = I.fila("GEN", "puntaje", e), puestos = I.puestosDe("GEN", e);
  const lugar = []; I.orden("GEN", e).forEach((i, k) => { lugar[i] = k; });
  return `<ol class="carrera">${D.regiones.map((x, i) => `<li data-k="${x.c}" style="transform:translateY(${lugar[i] * 100}%)"><button type="button" class="fila-region" data-r="${x.c}" data-h="${esc(aqui({ r: x.c }))}" data-reemplazar aria-pressed="${x.c === r}"><span class="puesto">${puestos[i]}</span><span class="nombre">${esc(x.n)}</span><span class="barra-puesto"><i style="transform:${largoDeBarra(puntajes[i])}"></i></span><span class="valor">${numero(puntajes[i], 2)}</span></button></li>`).join("")}</ol>`;
}

// Vista breve, sin menú, para mostrarla dentro de otra página
function muestra() {
  const { e, r } = Q, puntajes = I.fila("GEN", "puntaje", e), puestos = I.puestosDe("GEN", e), limites = limitesDe("GEN", "puntaje"), j = I.region(r);
  globoDeRegion = globoDelCuadro;
  return `<div class="muestra-mapa">${figura("portada", (c) => dibujarMapa(c, { valores: puntajes, limites, elegida: r, regiones: D.regiones, mapa: D.mapa, codigos: c.w > 300 && c.h > 380 }), `Mapa del puntaje general, edición ${e}`)}<b class="anio es-grande" aria-hidden="true">${e}</b></div>
    <div class="portada-carrera">${carrera()}</div>
    <div class="muestra-datos"><p class="nota">Puntaje general, edición <span class="anio">${e}</span></p><h2>${esc(D.regiones[j].n)}</h2>
      <dl class="par">${cifra("Puntaje", `<span class="vivo-puntaje">${numero(puntajes[j], 2)}</span>`, "", "es-principal")}${cifra("Puesto", `<span class="vivo-puesto">${puestos[j]}</span><small> de ${TOTAL}</small>`, "", "es-principal")}</dl>
      ${reglasDePilares(j, e)}
      <a class="boton es-principal" target="_top" href="${esc(direccion("region"))}">Abrir en IncoreR Web</a><p class="nota">${esc(D.fuente)}</p></div>
    ${lineaTiempo()}`;
}

// Acerca del índice ----------------------------------------------------------------

// Puestos de la base que no siguen el orden de sus puntajes
function avisoPuestos() {
  if (!D.otro_puesto.length) return "";
  const casos = D.otro_puesto.map((x) => `${regionDe(x.r).n} en ${I.nombre(x.d)} (${x.k} en la base y ${x.calculado} según el puntaje)`);
  return `<p>En la edición ${[...new Set(D.otro_puesto.map((x) => x.e))].join(" y ")}, la base del IPE trae ${plural(casos.length, "puesto", "puestos")} que no ${casos.length === 1 ? "sigue" : "siguen"} el orden de los puntajes: ${esc(casos.join(", "))}. IncoreR ordena siempre por puntaje.</p>`;
}

function acerca() {
  globoDeRegion = null;
  const enBase = I.puestosDe("GEN", 2021)[I.region("PUN")]; // puesto de Puno, para comparar con el informe de ese año
  return `<div class="lectura">
    <section class="tarjeta es-franja"><div><h2>Índice de Competitividad Regional</h2>
      <p>El Instituto Peruano de Economía (IPE) elabora el INCORE cada año. Asigna un puntaje de 0 a 10 a ${TOTAL} regiones, a partir de ${VIGENTES.length} indicadores agrupados en ${D.pilares.length} pilares.</p>
      <p>Las regiones son los departamentos del Perú, con una diferencia: "Lima*" reúne la provincia de Lima y el Callao, y "Lima Provincias" es el resto del departamento de Lima. El promedio de las regiones es simple, sin ponderar por población.</p></div>
      <div><h3>Pilares</h3><ul class="lista-pilares-texto">${D.pilares.map((p) => `<li><a href="${esc(direccion("panorama", { d: p.c }))}">${icono(p.c, 22)}${esc(p.n)}<span>${VIGENTES.filter((i) => i.p === p.c).length} indicadores</span></a></li>`).join("")}</ul></div></section>
    <section class="tarjeta es-media"><h2>Fuente, cita y condiciones de uso</h2><p><b>${esc(D.fuente)}</b></p><p>Los términos del IPE admiten el uso con fines informativos y educativos. Se prohíbe reproducir, modificar o distribuir los datos con fines comerciales sin su autorización.</p>
      <blockquote class="cita">${esc(D.cita)}</blockquote>
      <div class="acciones"><button type="button" class="boton" data-accion="cita">${icono("copiar", 18)}Copiar cita</button>${enlaceIPE("", "Sitio del INCORE")}${enlaceIPE("terminos-y-politica-de-privacidad", "Términos del IPE")}</div></section>
    <section class="tarjeta es-media"><h2>Usos del índice</h2><p>El IPE presenta el puntaje como una medida para tres comparaciones:</p>
      <ul class="usos">
        <li><a href="${esc(direccion("panorama", { d: "GEN" }))}">Regiones en una misma edición<span>Mapa, puestos y diferencia entre regiones</span></a></li>
        <li><a href="${esc(direccion("region"))}">Una región en el tiempo<span>Evolución y aporte de cada pilar al cambio</span></a></li>
        <li><a href="${esc(direccion("comparacion"))}">Varias regiones en el tiempo<span>Hasta ${COLORES.length} regiones por pilar y por edición</span></a></li></ul>
      <p>Algunos indicadores repiten el dato de un año anterior o cambian de cobertura. Las notas del IPE aparecen en Panorama, al elegir un indicador.</p></section>
    <section class="tarjeta es-media"><h2>Cálculo del puntaje</h2><ol class="pasos">
      <li><b>Indicador.</b> Su valor se convierte en un puntaje de 0 a 10 con una escala lineal. Los límites de cada escala aparecen en Panorama, al elegir un indicador.</li>
      <li><b>Pilar.</b> Promedio simple de los puntajes de sus indicadores con dato.</li>
      <li><b>Puntaje general.</b> Promedio simple de los ${D.pilares.length} pilares.</li></ol>
      <p>El puesto 1 corresponde al puntaje más alto y los empates comparten puesto. El simulador aplica estas mismas reglas.</p>
      ${avisoPuestos()}${avisosEscala(D.indicadores.map((i) => i.c))}</section>
    <section class="tarjeta es-media"><h2>Ediciones anteriores</h2>
      <p>El IPE revisa la metodología del índice y actualiza con ella los resultados de las ediciones anteriores. IncoreR Web usa esa serie, tomada de la base de ${EDICION}.</p>
      <p>El informe que se publicó en cada año usó la metodología de ese momento, de modo que sus puestos pueden diferir.${enBase && enBase !== 23 ? ` Por ejemplo, Puno ocupa el puesto 23 en el informe INCORE 2021 y el ${enBase} en la base.` : ""}</p></section>
    <section class="tarjeta es-media"><h2>Paquete de R</h2><p>IncoreR Web forma parte del paquete incorer, versión ${D.version}. El botón "Código de R" de cada pantalla muestra la instrucción que produce el mismo resultado.</p>
      <pre tabindex="0"><code>remotes::install_github("GonzaloAlmendariz/incorer")
incorer::explorar_incore()</code></pre>
      <div class="acciones"><a class="boton" href="https://github.com/GonzaloAlmendariz/incorer" target="_blank" rel="noopener">Repositorio en GitHub</a><a class="boton" href="${SITIO}manual-incorer.html" target="_blank" rel="noopener">Manual del paquete</a></div></section>
    <section class="tarjeta es-media"><h2>IncoreR</h2><p>IncoreR es un paquete para usar la base del INCORE en R. IncoreR Web permite consultarla sin programar. Los desarrolló Gonzalo Almendariz, de forma independiente del IPE.</p>
      <p>Son cálculos propios, no del IPE: el aporte de los pilares e indicadores, la brecha entre regiones, el rango de puestos, los otros métodos de cálculo, la consistencia de los pilares, la simulación, la distancia entre perfiles y la correlación.</p>
      <dl class="ficha"><div class="es-ancha"><dt>Índice y datos</dt><dd>INCORE ${EDICION}, Instituto Peruano de Economía</dd></div><div class="es-ancha"><dt>Límites regionales</dt><dd>Natural Earth, de dominio público</dd></div></dl></section>
  </div>`;
}
const SITIO = "https://gonzaloalmendariz.github.io/ladatafora/";
const enlaceIPE = (ruta, texto) => `<a class="boton" href="https://incoreperu.pe/${ruta}" target="_blank" rel="noopener">${texto}</a>`;

// Panorama ----------------------------------------------------------------------

function panorama() {
  const { e, d, r, g } = Q;
  const m = medidaDe(d), pilar = I.pilarDe(d), formato = formatoDe(d, m);
  const valores = I.fila(d, m, e), puestos = I.puestosDe(d, e), previa = edicionPrevia();
  const puestosAntes = previa ? I.puestosDe(d, previa) : [];
  const limites = limitesDe(d, m);
  const grupo = g ? D.grupos[g] : null;
  const orden = I.orden(d, e).filter((i) => !grupo || grupo.includes(D.regiones[i].c));
  const conValor = orden.filter((i) => conDato(valores[i]));
  const j = I.region(r), hay = conValor.length > 0;
  const tope = Math.max(...valores.filter(conDato), 0) || 1;
  const promedioAhora = I.promedio(conValor.map((i) => valores[i]));
  const promedioAntes = previa ? I.promedio(conValor.map((i) => I.fila(d, m, previa)[i])) : null;
  const [primero, ultima] = [conValor[0], conValor.at(-1)];
  const titulo = I.nombre(d);
  const barra = (v) => (m === "puntaje" ? v * 10 : (Math.max(0, v) / tope) * 100);

  globoDeRegion = (c) => { const i = I.region(c); return [D.regiones[i].n, `${titulo}|${formato(valores[i])}`, conDato(puestos[i]) ? `Puesto|${puestos[i]} de ${TOTAL}` : ""]; };
  const ind = I.indicador(d);
  LISTAS.mapa = orden.map((i) => ({ k: conDato(valores[i]) ? puestos[i] ?? "" : "", c: D.regiones[i].c, n: D.regiones[i].n, v: formato(valores[i]), elegida: D.regiones[i].c === r }));

  return `${niveles(d, { indicadores: true })}
    ${ind ? `<div class="barra es-indicador"><p class="definicion"><b>${esc(ind.n)}</b> ${esc(unidadCompleta(ind.u))}. ${sentidoDe(d, e)}.${/logaritmos/i.test(ind.u) ? " El logaritmo reduce la diferencia de escala entre regiones: cada unidad equivale a multiplicar el PBI por diez." : ""}</p>${segmentado("Medida", "m", m, [["puntaje", "Puntaje"], ["valor", "Valor original"]])}</div>` : ""}
    ${avisoEscala(d)}
    ${hay ? `<dl class="tarjeta cifras" data-ayuda="cifras">
      ${cifra(g ? `Promedio de ${conValor.length} regiones` : `Promedio de las regiones`, formato(promedioAhora), conDato(promedioAntes) ? `${diferencia(d, m, promedioAhora - promedioAntes, true)} desde ${previa}` : "Sin edición anterior")}
      ${cifra("Puntaje más alto", esc(D.regiones[primero].n), formato(valores[primero]))}
      ${cifra("Puntaje más bajo", esc(D.regiones[ultima].n), formato(valores[ultima]))}
    </dl>
    <div class="rejilla-panorama">
      <section class="tarjeta" data-ayuda="mapa"><header><h2>Mapa</h2><div class="al-lado">${escalaColor(limites, formato)}${botonImagen("mapa", titulo, `${m === "valor" ? ind.u : "Puntaje de 0 a 10"}, edición ${e}`)}</div></header>
        ${figura("mapa", (c) => dibujarMapa(c, { valores, limites, elegida: r, regiones: D.regiones, mapa: D.mapa, apagadas: grupo ? D.regiones.map((x) => x.c).filter((x) => !grupo.includes(x)) : [] }), `Mapa de ${titulo}, edición ${e}. La lista de regiones contiene los mismos datos.`)}
        ${lineaTiempo()}
      </section>
      <section class="tarjeta" data-ayuda="lista"><header><h2>Regiones</h2><select data-q="g" aria-label="Grupo de regiones">${opcionesGrupo(g)}</select><p class="nota">${previa ? `Puesto, ${m} y cambio de puesto desde ${previa}` : `Puesto y ${m}`}</p></header>
        <ol class="lista-regiones" data-mueve>${orden.map((i) => {
          const c = D.regiones[i].c;
          return `<li data-k="${c}"><button type="button" class="fila-region" data-r="${c}" data-h="${esc(aqui({ r: c }))}" data-reemplazar aria-pressed="${c === r}">
            <span class="puesto">${puestos[i] ?? ""}</span><span class="nombre">${esc(D.regiones[i].n)}</span>
            <span class="barra-dato"><i style="width:${conDato(valores[i]) ? barra(valores[i]).toFixed(1) : 0}%"></i></span>
            <span class="valor">${formato(valores[i])}</span>${cambioPuesto(puestosAntes[i], puestos[i])}</button></li>`;
        }).join("")}</ol>
      </section>
      ${panelRegion(r, j, { d, m, formato, valores, puestos })}
    </div>` : `<section class="tarjeta">${sinDatos(d, e)}${lineaTiempo()}</section>`}
    <section class="tarjeta" data-ayuda="evolucion"><header class="es-centrado"><div><h2>Evolución</h2><p class="nota">${esc(titulo)}, ${Q.v === "puesto" ? `puesto entre las ${TOTAL} regiones` : m === "valor" ? esc(ind.u.toLowerCase()) : "puntaje de 0 a 10"}</p></div><div class="al-lado">${segmentado("Dato del gráfico", "v", Q.v, [["", m === "valor" ? "Valor" : "Puntaje"], ["puesto", "Puesto"]])}${botonImagen("evolucion", titulo, `${Q.v === "puesto" ? `Puesto entre las ${TOTAL} regiones` : m === "valor" ? ind.u : "Puntaje de 0 a 10"}, ediciones ${D.ediciones[0]} a ${EDICION}`)}</div></header>
      ${figura("evolucion", (c) => dibujarLineas(c, Q.v === "puesto" ? evolucionPuestos(d, r) : evolucion(d, m, [{ r, color: COLORES[0] }], { w: c.w })), `Evolución de ${titulo} por región, de ${D.ediciones[0]} a ${EDICION}`)}
    </section>
    ${d === "GEN" && cambioDe().length ? masDetalle("panorama", "Pilares e indicadores que cambiaron el promedio", tarjetaCambio(e, null, grupo)) : ""}${ind ? masDetalle("indicador", "Fuente, año y escala del indicador", fichaIndicador(ind)) : ""}${PIE}`;
}

const sinDatos = (d, e) => {
  const con = D.ediciones.filter((x) => I.fila(d, "puntaje", x).some(conDato));
  const cerca = [...con].sort((a, b) => Math.abs(a - e) - Math.abs(b - e))[0];
  return `<div class="vacio"><p>"${I.nombre(d)}" no tiene datos en la edición ${e}.</p>${con.length ? `<button type="button" class="boton" data-h="${esc(aqui({ e: cerca }))}">Ver la edición ${cerca}</button>` : ""}</div>`;
};
const escalaColor = (limites, formato) => `<div class="escala"><span>${formato(limites[0]).replace(/\.0+(?= |$)/, "")}</span><i style="background:linear-gradient(90deg,${TONOS.join(",")})"></i><span>${formato(limites[1]).replace(/\.0+(?= |$)/, "")}</span></div>`;

const indicadoresPorPuesto = (e, j) =>
  D.indicadores.map((i) => ({ ...i, v: I.fila(i.c, "valor", e)[j], q: I.fila(i.c, "puntaje", e)[j], k: I.puestosDe(i.c, e)[j] }))
    .filter((i) => conDato(i.q)).sort((a, b) => a.k - b.k || b.q - a.q);
// En el teléfono, una lista larga muestra los primeros y un botón para ver el resto
const VISIBLES = 5;
const unidadCompleta = (u) => u.replace(/\bPEA\b/, "población económicamente activa (PEA)");
// Nombre de un indicador, con la base de su cifra cuando la unidad no lleva símbolo
const unidadBase = { " pp": "en puntos porcentuales (pp)", " cts.": "en centavos por kWh" };
const nombreConBase = (i, v) => { const u = I.indicador(i.c).u, base = equivalente(u, v) ? `equivale a ${equivalente(u, v)}` : unidadPorHabitante(u) || unidadBase[unidadBreve(u)]; return `${esc(i.n)}${base ? ` <small class="base">${base}</small>` : ""}`; };
// Valor de un indicador en la región y en el Perú. El PBI está en logaritmos: va su
// equivalente en soles.
const enPalabras = (texto) => texto.replace(/ cts\.$/, " centavos");
const valorYPais = (i, e) => {
  const f = formatoDe(i.c, "valor"), soles = equivalente(i.u, i.v), pais = D.nacional[i.c][I.edicion(e)];
  return { valor: soles || enPalabras(f(i.v)), pais: soles || !conDato(pais) ? "" : enPalabras(f(pais)) };
};
// Los primeros o los últimos indicadores por puesto, y cuántos más empatan con el último de la lista
function extremosPorPuesto(e, j, cuantos, alFinal) {
  const todos = indicadoresPorPuesto(e, j), orden = alFinal ? todos.reverse() : todos, lista = orden.slice(0, cuantos), k = lista.at(-1)?.k;
  const otros = orden.slice(cuantos).filter((i) => i.k === k).length;
  return { lista, empate: otros ? `${otros === 1 ? "Otro indicador también ocupa" : `Otros ${otros} indicadores también ocupan`} el puesto ${k}` : "" };
}
const listaExtremos = ({ lista }, e) => `<ol class="lista-extremos">${lista.map((i) => { const { valor, pais } = valorYPais(i, e); return `<li><button type="button" data-h="${esc(direccion("panorama", { d: i.c }))}"><span class="nombre">${esc(i.n)}<small>${esc(unidadCompleta(i.u))}</small></span><span class="valor">${esc(valor)}${pais ? `<small>Perú ${esc(pais)}</small>` : ""}</span><span class="cifra-puesto"><small>Puesto</small>${i.k}</span></button></li>`; }).join("")}</ol>`;
const listaBreve = (lista, enlace, elegido = "") =>
  `<ol class="lista-breve${lista.length > VISIBLES + 3 ? " es-larga" : ""}">${lista.map((i) => `<li><button type="button" data-h="${esc(enlace({ d: i.c }))}"${elegido ? ` aria-pressed="${i.c === elegido}"` : ""}><span class="nombre">${nombreConBase(i, i.v)}</span><span class="valor">${formatoDe(i.c, "valor")(i.v)}</span><span class="cifra-puesto" title="Puesto">${i.k}</span></button></li>`).join("")}</ol>${lista.length > VISIBLES + 3 ? `<button type="button" class="boton ver-resto" data-accion="resto">Ver ${lista.length - VISIBLES} más</button>` : ""}`;
const sentidoDe = (codigo, e) => (I.sentido(codigo, e) < 0 ? "Un valor menor da más puntaje" : "Un valor mayor da más puntaje");

function panelRegion(r, j, { d, m, formato, valores, puestos }) {
  const { e } = Q, ind = I.indicador(d), pilar = I.pilarDe(d);
  // Con un indicador elegido, el panel muestra su valor y los demás indicadores del pilar
  const otra = m === "valor" ? "puntaje" : "valor", previa = edicionPrevia(), previo = previa ? I.fila(d, "valor", previa)[j] : null, valor = ind ? I.fila(d, "valor", e) : [];
  const nota = conDato(previo) && conDato(valor[j]) ? `${diferencia(d, "valor", valor[j] - previo, true)} desde ${previa}` : "";
  const lectura = ind && conDato(valor[j]) ? equivalente(ind.u, valor[j]) || unidadPorHabitante(ind.u) : "";
  const detalle = ind ? `<dl class="par">${cifra(otra === "valor" ? "Valor" : "Puntaje", formatoDe(d, otra)(I.fila(d, otra, e)[j]), otra === "valor" ? nota : "")}${cifra("Promedio", formatoDe(d, otra)(I.promedio(I.fila(d, otra, e))))}</dl>${lectura ? `<p class="nota">${numero(valor[j], decimales(D.valor[d].flat()))} ${/^por/.test(lectura) ? lectura : `equivale a ${lectura}`}</p>` : ""}` : "";
  return `<aside class="tarjeta panel-region" data-ayuda="panel"><div class="resumen"><h2>${esc(D.regiones[j].n)}</h2>
    <dl class="par">${cifra(d === "GEN" ? "Puntaje general" : m === "valor" ? "Valor" : "Puntaje", formato(valores[j]), "", "es-principal")}${cifra("Puesto", conDato(puestos[j]) ? `${puestos[j]}<small> de ${TOTAL}</small>` : "s. d.", "", "es-principal")}</dl>${detalle}</div>
    <div><h3>Puntaje por pilar</h3>
    <ul class="pilares-breves">${I.pilares.map((p) => { const v = I.fila(p, "puntaje", e)[j]; return `<li><button type="button" data-h="${esc(aqui({ d: p }))}" aria-pressed="${I.pilarDe(d) === p}"><span class="nombre">${icono(p, 18)}${I.nombre(p)}</span><span class="valor">${numero(v, 2)}</span>${regla10(I.fila(p, "puntaje", e), v)}</button></li>`; }).join("")}</ul></div>
    <div>${ind ? `<h3>Indicadores de ${I.nombre(pilar)}</h3>${listaBreve(indicadoresPorPuesto(e, j).filter((i) => i.p === pilar), aqui, d)}` : ""}</div>
    <div class="acciones"><a class="boton es-principal" href="${esc(direccion("region"))}">Ver la región</a><a class="boton" href="${esc(direccion("comparacion", { rs: parCon(r) }))}">Comparar</a></div></aside>`;
}

function fichaIndicador(ind) {
  const { e } = Q, s = I.escala(ind.c, e), f = formatoDe(ind.c, "valor"), a = I.fila(ind.c, "valor", e).some(conDato) ? ind.a[I.edicion(e)] : null, previa = edicionPrevia();
  // Todas las regiones con el mismo valor que en la edición anterior
  const repite = previa && I.repite(ind.c, previa, e);
  return `<section class="tarjeta"><header><h2>Indicador</h2><p class="nota">${ind.c}</p></header><dl class="ficha${ind.t ? " con-nota" : ""}">
    <div class="es-ancha"><dt>Unidad</dt><dd>${esc(ind.u)}</dd></div><div><dt>Fuente</dt><dd>${esc(ind.f || "s. d.")}</dd></div><div><dt>Año del dato</dt><dd>${a ?? "s. d."}${repite ? `. Todas las regiones repiten el valor de la edición ${previa}` : ""}</dd></div>
    ${s ? `<div><dt>Puntaje 0</dt><dd>${f(s.cero)} ${s.pendiente < 0 ? "o más" : "o menos"}</dd></div><div><dt>Puntaje 10</dt><dd>${f(s.diez)} ${s.pendiente < 0 ? "o menos" : "o más"}</dd></div>` : ""}
    ${ind.t ? `<div class="es-todo"><dt>Nota del IPE</dt><dd>${esc(ind.t)}.</dd></div>` : ""}</dl></section>`;
}

// Región --------------------------------------------------------------------------

function region() {
  const { e, r } = Q, j = I.region(r), previa = edicionPrevia();
  const pilar = Q.d === "GEN" ? I.pilares[0] : I.pilarDe(Q.d);
  const general = I.fila("GEN", "puntaje", e)[j], puesto = I.puestosDe("GEN", e)[j];
  const antes = previa ? I.fila("GEN", "puntaje", previa)[j] : null;
  const puestoAntes = previa ? I.puestosDe("GEN", previa)[j] : null;
  globoDeRegion = (c) => [regionDe(c).n, `Puntaje general|${numero(I.fila("GEN", "puntaje", e)[I.region(c)], 2)}`];
  const puntajes = I.fila("GEN", "puntaje", e);

  return `<div class="barra es-region">${selectorRegion()}<div class="acciones al-final"><button type="button" class="boton" data-accion="enlace">${icono("enlace", 18)}<span>${TACTIL && navigator.share ? "Compartir" : "Copiar enlace"}</span></button><a class="boton" href="${esc(direccion("comparacion", { rs: parCon(r) }))}">${icono("comparacion", 18)}Comparar</a><button type="button" class="boton es-principal" data-accion="resumen" data-ayuda="hoja">${icono("imprimir", 18)}Resumen en una página</button></div></div>
    <section class="tarjeta portada" data-ayuda="portada">
      ${figura("ubicacion", (c) => dibujarMapa(c, { valores: puntajes.map((_, i) => (i === j ? 10 : null)), limites: [0, 10], elegida: r, codigos: false, regiones: D.regiones, mapa: D.mapa }), `Ubicación de ${regionDe(r).n}`)}
      <div class="portada-nombre"><h2>${esc(regionDe(r).n)}</h2><p>INCORE ${e}</p></div>
      <div class="portada-resumen"><p>${esc(resumenRegion(e, r).slice(1, -1).join(" "))}</p></div>
      <dl class="cifras">${cifra("Puntaje general", numero(general, 2), conDato(antes) ? `${conSigno(general - antes, 2)} desde ${previa}` : "Sin edición anterior", "es-principal")}
        ${cifra("Puesto", `${puesto}<small> de ${TOTAL}</small>`, conDato(puestoAntes) ? (puestoAntes === puesto ? `Mismo puesto que en ${previa}` : `${puestoAntes} en ${previa}`) : "Sin edición anterior", "es-principal")}
        ${cifra("Promedio de las regiones", numero(I.promedio(puntajes), 2), `${esc(regionDe(r).n)} está ${numero(Math.abs(general - I.promedio(puntajes)), 2)} puntos por ${general >= I.promedio(puntajes) ? "encima" : "debajo"}`, "es-principal")}</dl>
      <div class="portada-posicion" data-ayuda="posicion">${figura("posicion", (c) => dibujarPosicion(c, { puntajes, regiones: D.regiones, elegida: r, promedio: I.promedio(puntajes) }), `Puntaje general de las ${TOTAL} regiones. ${regionDe(r).n} ocupa el puesto ${puesto}`)}</div>
    </section>
    <div class="rejilla-region" data-ayuda="pilares">
      <section class="tarjeta"><header><h2>Pilares</h2><p class="nota">Cada trazo es una región. El triángulo es el promedio</p></header>
        <ul class="lista-pilares">${I.pilares.map((p) => {
          const f = I.fila(p, "puntaje", e);
          return `<li><button type="button" data-h="${esc(aqui({ d: p }))}" data-reemplazar aria-pressed="${p === pilar}"><span class="nombre">${icono(p, 22)}${I.nombre(p)}</span>${regla10(f, f[j], { promedio: I.promedio(f) })}<span class="valor">${numero(f[j], 2)}</span><span class="detalle">Puesto ${I.puestosDe(p, e)[j]}</span></button></li>`;
        }).join("")}</ul></section>
      <section class="tarjeta"><header><h2 class="con-icono">${icono(pilar, 24)}${I.nombre(pilar)}</h2><p class="nota">Indicadores del pilar</p></header>
        <div class="tabla-marco" tabindex="0" role="region" aria-label="Indicadores de ${I.nombre(pilar)}"><table class="tabla-indicadores"><thead><tr><th scope="col">Indicador</th><th scope="col" class="num">Valor</th><th scope="col">Puntaje</th><th scope="col" class="num">Puesto</th><th scope="col" class="col-chispa">Desde ${D.ediciones[0]}</th></tr></thead><tbody>${I.indicadoresDe(pilar).map((i) => {
          const q = I.fila(i.c, "puntaje", e)[j];
          return `<tr data-k="${i.c}"><th scope="row"><a href="${esc(direccion("panorama", { d: i.c }))}"><span>${nombreConBase(i, I.fila(i.c, "valor", e)[j])}</span></a></th><td class="num">${formatoDe(i.c, "valor")(I.fila(i.c, "valor", e)[j])}</td><td><span class="puntaje">${regla10(I.fila(i.c, "puntaje", e), q)}<span class="valor">${numero(q, 1)}</span></span></td><td class="num">${I.puestosDe(i.c, e)[j] ?? "s. d."}</td><td class="col-chispa">${chispa(I.serie(i.c, "puntaje", r), { limites: [0, 10] })}</td></tr>`;
        }).join("")}</tbody></table></div>${avisoEscala(pilar)}</section>
    </div>
    <div class="rejilla-dos">
      <section class="tarjeta" data-ayuda="extremos"><header><h2>Indicadores con mejor puesto</h2></header>${listaExtremos(extremosPorPuesto(e, j, 3), e)}</section>
      <section class="tarjeta"><header><h2>Indicadores con peor puesto</h2></header>${listaExtremos(extremosPorPuesto(e, j, 3, true), e)}</section>
    </div>
    ${masDetalle("region", "Cambio desde otra edición, puesto por año y regiones similares", `${tarjetaCambio(e, r)}
    <div class="rejilla-dos es-puestos">
      <section class="tarjeta"><header><h2>Puesto en el índice general</h2>${botonImagen("puestos", `Puesto de ${regionDe(r).n} en el índice general`, `Ediciones ${D.ediciones[0]} a ${EDICION}`)}</header>${figura("puestos", (c) => dibujarLineas(c, evolucionPuestos("GEN", r)), `Puesto de ${regionDe(r).n} por edición`)}</section>
      <section class="tarjeta" data-ayuda="similares"><header><h2>Regiones con un perfil similar</h2><p class="nota">Trazos finos: los seis pilares. Trazo grueso: puntaje general</p></header><ul class="lista-similares">${[{ r, distancia: 0 }, ...I.similares(e, r)].map((x) => `<li data-k="${x.r}"><button type="button" data-h="${esc(aqui({ r: x.r }))}" aria-pressed="${x.r === r}"><span class="nombre">${esc(regionDe(x.r).n)}</span><span class="detalle">${x.r === r ? "Región elegida" : `Distancia ${numero(x.distancia, 2)}`}</span>${regla10(I.pilares.map((p) => I.fila(p, "puntaje", e)[I.region(x.r)]), puntajes[I.region(x.r)])}<span class="al-lado-dato">${numero(I.fila("GEN", "puntaje", e)[I.region(x.r)], 2)}</span></button></li>`).join("")}</ul>
        <p class="nota">Distancia: diferencia típica por pilar, en puntos. Es un cálculo propio, no del IPE.</p></section>
    </div>`)}${PIE}`;
}

// Resumen escrito de una región. La primera oración repite las cifras de la pantalla y
// solo va en el texto que se copia.
function resumenRegion(e, r) {
  const n = regionDe(r).n, j = I.region(r), f = I.fila("GEN", "puntaje", e), desde = D.ediciones[0], junta = (l) => l.map((p) => I.nombre(p)).join(" y ").replace(/ y (?=.* y )/g, ", ").replace(/ y (?=I)/, " e ");
  const pilares = I.pilares.map((p) => ({ p, k: I.puestosDe(p, e)[j] })).filter((x) => conDato(x.k)), [mejor, peor] = extremos(pilares.map((x) => x.k));
  const en = (k) => junta(pilares.filter((x) => x.k === k).map((x) => x.p));
  const texto = [`${n === "Lima*" ? "Lima (provincia y Callao)" : n} ocupa el puesto ${I.puestosDe("GEN", e)[j]} de ${TOTAL} en el Índice de Competitividad Regional ${e}, con ${numero(f[j], 2)} puntos de 10. El promedio de las regiones es ${numero(I.promedio(f), 2)}.`,
    mejor === peor ? `Ocupa el puesto ${mejor} en todos los pilares.` : `Su mejor puesto por pilar es el ${mejor}, en ${en(mejor)}, y el más bajo es el ${peor}, en ${en(peor)}.`];
  if (String(desde) !== e && conDato(I.fila("GEN", "puntaje", desde)[j])) {
    const total = f[j] - I.fila("GEN", "puntaje", desde)[j], aportes = [...I.aportes(desde, e, r)].sort((a, b) => (b.aporte - a.aporte) * (total < 0 ? -1 : 1)), mayor = aportes[0];
    texto.push(Math.abs(total) < 0.005 ? `Su puntaje general es el mismo que en ${desde}.` : `Desde ${desde}, su puntaje general ${total > 0 ? "subió" : "bajó"} ${numero(Math.abs(total), 2)} puntos, y el pilar que más ${total > 0 ? "aportó al aumento" : "influyó en la baja"} fue ${I.nombre(mayor.p)} (${conSigno(mayor.aporte, 2)}).`);
  }
  const x = rangosDe(e)[j], p = I.puestosDe("GEN", e)[j];
  texto.push(x.mejor === x.menor ? `Mantiene el puesto ${p} aunque cambie el peso de los pilares.` : `Si cambia el peso de los pilares, su puesto varía entre el ${x.mejor} y el ${x.menor}.`);
  return texto;
}

// Ediciones que se comparan en Región. El cambio va siempre de la anterior a la posterior.
function cambioDe() {
  const e = Number(Q.e), otras = D.ediciones.filter((x) => x !== e);
  if (!otras.length) return [];
  return [otras.includes(Number(Q.a)) ? Number(Q.a) : otras.find((x) => x < e) ?? otras[0], e].sort((a, b) => a - b);
}

// Aporte de los pilares y de los indicadores al cambio del puntaje general entre dos ediciones
// de una región o, si `r` es null, al del promedio de las regiones elegidas
function tarjetaCambio(e, r, grupo = null) {
  const otras = D.ediciones.filter((x) => String(x) !== e), [antes, luego] = cambioDe(), desde = antes === Number(e) ? luego : antes;
  const varias = r === null, lugares = grupo ?? D.regiones.map((q) => q.c), alguna = r ?? lugares[0];
  const x = varias ? I.cambioPromedio(antes, luego, lugares) : I.cambio(antes, luego, r);
  const [inicio, fin] = [antes, luego].map((k) => { const f = I.fila("GEN", "puntaje", k); return varias ? I.promedio(lugares.map((q) => f[I.region(q)])) : f[I.region(r)]; });
  const con = (s) => [...s].sort((p, q) => q.aporte - p.aporte).slice(0, 5), tope = (l) => Math.max(...l.map((f) => Math.abs(f.aporte)), 0.001);
  const suman = con(x.indicadores.filter((i) => i.aporte > MARGEN)), restan = con(x.indicadores.filter((i) => i.aporte < -MARGEN).map((i) => ({ ...i, aporte: -i.aporte })));
  const pilares = [...x.pilares].sort((p, q) => q.aporte - p.aporte), limite = tope(pilares), limiteInd = tope([...suman, ...restan]);
  const lista = (titulo, filas, clase, signo) => `<div><h3>${titulo}</h3>${filas.length ? `<ul class="aportes es-lista es-cambio">${filas.map((i) => `<li data-k="${i.c}"><button type="button" data-h="${esc(direccion("panorama", { d: i.c }))}"><span class="nombre">${esc(I.nombre(i.c))}${varias ? `<small>${signo > 0 ? `Mejora en ${i.suben}` : `Retroceso en ${i.bajan}`} de ${lugares.length}</small>` : ""}</span><span class="barra-dato"><i class="${clase}" style="width:${(i.aporte / limiteInd) * 100}%"></i></span><span class="valor">${conSigno(signo * i.aporte, 3)}</span></button></li>`).join("")}</ul>` : '<p class="nota">Ningún indicador.</p>'}</div>`;
  const nombres = (l) => l.map((c) => `"${esc(I.nombre(c))}"`).join(", ").replace(/, (?=[^,]*$)/, " y ");
  // El puntaje puede cambiar aunque el valor se repita, como en lectura de 2017 a 2018
  const movidos = x.indicadores.filter((i) => i.repite && (Math.abs(i.aporte) > MARGEN || i.suben || i.bajan)).map((i) => i.c);
  const repiten = x.indicadores.filter((i) => i.repite).map((i) => i.c), nuevas = x.pilares.filter((f) => f.lista !== null);
  const ajustado = [antes, luego].flatMap((k) => I.aportes(k, k, alguna).filter((f) => f.ajustado).map((f) => `En ${I.nombre(f.p)} se usa la escala del puntaje general, distinta de la publicada en ${k}.`));
  const avisos = [
    repiten.length ? `Sin medición nueva entre ${antes} y ${luego}: ${nombres(repiten)}. Las regiones repiten su valor${movidos.length ? `. El puntaje de ${nombres(movidos)} cambió entre las dos ediciones, y ese cambio está incluido en su aporte.${movidos.length < repiten.length ? ` El aporte de ${nombres(repiten.filter((c) => !movidos.includes(c)))} es cero.` : ""}` : " y el aporte es cero."}` : "",
    nuevas.length ? `La lista de indicadores con dato es distinta en las dos ediciones. Ese efecto está incluido en los pilares y no en los indicadores: ${nuevas.map((f) => `${I.nombre(f.p)} ${conSigno(f.lista, 2)}`).join(", ")}.` : "",
    ...ajustado].filter(Boolean);
  return `<section class="tarjeta" data-ayuda="cambio"><header class="es-centrado"><h2>Cambio del ${varias ? "promedio" : "puntaje general"}</h2><label class="campo"><span>${desde < Number(e) ? "Desde" : "Hasta"}</span><select data-q="a" data-reemplazar aria-label="Edición de comparación">${opciones(otras.map((k) => [String(k), String(k)]), String(desde))}</select></label></header>
    <div class="diferencia-partes"><div><p class="cambio-total"><b class="${fin - inicio >= 0 ? "es-alza" : "es-baja"}">${conSigno(fin - inicio, 2)}</b><span class="nota">de ${numero(inicio, 2)} en ${antes} a ${numero(fin, 2)} en ${luego}</span></p>
      <ul class="aportes" data-mueve>${pilares.map((f) => `<li data-k="${f.p}"><button type="button" data-h="${esc(direccion("panorama", { d: f.p }))}"><span class="nombre">${icono(f.p, 18)}${I.nombre(f.p)}</span><span class="eje-aporte"><i class="${f.aporte < 0 ? "es-negativo" : ""}" style="width:${(Math.abs(f.aporte) / limite) * 50}%"></i></span><span class="valor">${conSigno(f.aporte, 2)}</span></button></li>`).join("")}</ul></div>
      ${lista("Indicadores que más sumaron", suman, "es-alza", 1)}${lista("Indicadores que más restaron", restan, "es-baja", -1)}</div>
    ${avisos.map((t) => `<p class="nota">${t}</p>`).join("")}
    <p class="nota">Puntos del puntaje general${varias ? `, promedio simple de ${lugares.length} regiones. La mejora y el retroceso se refieren al puntaje de cada indicador` : ""}. Cada pilar aporta la sexta parte de su cambio y la reparte entre sus indicadores. Es un cálculo propio, no del IPE.</p></section>`;
}

// Matriz -----------------------------------------------------------------------------

// Lectura de la matriz: la fila de la región elegida y las columnas que más se distinguen
function lecturaDeMatriz(columnas, e, r) {
  const j = I.region(r), con = columnas.map((c) => { const f = I.fila(c, "puntaje", e), [min, max] = extremos(f); return { c, v: f[j], m: I.promedio(f), min, max, f }; }).filter((x) => conDato(x.m));
  const propias = con.filter((x) => conDato(x.v)), mayor = (l, de) => l.reduce((m, x) => (de(x) > de(m) ? x : m)), quien = (x, v) => esc(D.regiones[x.f.indexOf(v)].n);
  if (!con.length) return "";
  const [alta, baja] = propias.length ? [mayor(propias, (x) => x.v), mayor(propias, (x) => -x.v)] : [], floja = mayor(con, (x) => -x.m), amplia = mayor(con, (x) => x.max - x.min), n = (x) => esc(I.nombre(x.c));
  return `<ul class="lecturas">${propias.length > 1 ? `<li><h3>Fila de ${esc(regionDe(r).n)}</h3><p>Su puntaje más alto está en ${n(alta)} (${numero(alta.v, 1)}) y el más bajo, en ${n(baja)} (${numero(baja.v, 1)}).</p></li>` : ""}
    <li><h3>Columna con el promedio más bajo</h3><p>${n(floja)}. El promedio de las regiones es ${numero(floja.m, 1)}.</p></li>
    <li><h3>Columna con más diferencia</h3><p>${n(amplia)}. Va de ${numero(amplia.min, 1)} en ${quien(amplia, amplia.min)} a ${numero(amplia.max, 1)} en ${quien(amplia, amplia.max)}.</p></li></ul>`;
}

function matriz() {
  const { e, d, r, o } = Q, pilar = I.pilarDe(d), todos = pilar === "GEN";
  const completa = [{ c: "GEN", n: "General", columnas: ["GEN"] }, ...D.pilares.map((p) => ({ c: p.c, n: p.n, columnas: [p.c, ...I.indicadoresDe(p.c).map((i) => i.c)] }))];
  const columnas = todos ? ["GEN", ...I.pilares] : [pilar, ...I.indicadoresDe(pilar).map((i) => i.c)], posibles = todos ? completa.flatMap((g) => g.columnas) : columnas;
  const por = posibles.includes(o) ? o : columnas[0], filas = I.orden(por, e), nota = `Puntaje de 0 a 10, edición ${e}`;
  globoDeRegion = null;
  return `${explicacion()}${niveles(pilar)}<div class="barra">${selector("Orden", "o", todos ? opcionesDato(por) : `<option value="${pilar}">Puntaje del pilar</option>${opciones(I.indicadoresDe(pilar).map((i) => [i.c, i.n]), por)}`, "es-ancho al-final")}</div>
    ${avisoEscala(pilar)}
    <div class="rejilla-matriz"><section class="tarjeta" data-ayuda="matriz"><header class="es-centrado"><div><h2 class="con-icono">${todos ? "Puntaje por pilar" : icono(pilar, 24) + esc(I.nombre(pilar))}</h2><p class="nota">Al pulsar una celda se abre su mapa. Al pulsar el nombre de una columna, las regiones se ordenan por ella</p></div><div class="al-lado">${escalaColor([0, 10], (v) => numero(v, 0))}${botonImagen("matriz-pilar", todos ? "Puntaje por pilar y región" : I.nombre(pilar), nota)}</div></header>
      ${figura("matriz-pilar", (c) => dibujarMatriz(c, { grupos: [{ c: pilar, n: I.nombre(pilar), columnas }], filas, por, elegida: r }), "Matriz de puntajes por región. La pantalla Datos contiene las mismas cifras en tablas.")}</section>
      <aside class="tarjeta" data-ayuda="lectura"><header><h2>Lectura</h2></header>${selectorRegion()}${lecturaDeMatriz(columnas.slice(1), e, r)}</aside></div>
    ${todos ? masDetalle("matriz", `Matriz completa, con los ${VIGENTES_EN(e)} indicadores`, `<section class="tarjeta"><header class="es-centrado"><div><h2>Pilares e indicadores</h2><p class="nota">${nota}</p></div>${botonImagen("matriz", "Pilares e indicadores por región", nota)}</header>
      ${figura("matriz", (c) => dibujarMatriz(c, { grupos: completa, filas, por, elegida: r }), "Matriz completa de puntajes por región")}</section>`) : ""}${PIE}`;
}

function dibujarMatriz({ w, h, marco }, { grupos, filas, por, elegida }) {
  const { e } = Q, breve = w < 700 && grupos.length > 1; // en un teléfono solo caben los pilares
  const unPilar = grupos.length === 1;
  if (breve) grupos = [{ c: "GEN", n: "", columnas: ["GEN", ...I.pilares] }];
  const columnas = grupos.flatMap((g) => g.columnas), izquierda = w < 700 ? 104 : 124, aire = 8;
  const paso = (w - izquierda - aire * (grupos.length - 1)) / columnas.length;
  const nombre = (c) => (I.esIndicador(c) || (breve || grupos[0].c === "GEN" && unPilar) && c !== "GEN" ? I.nombre(c) : c === "GEN" ? "Puntaje general" : "Puntaje del pilar");
  // Los nombres van en horizontal si la palabra más larga cabe en su columna
  const renglones = unPilar && columnas.map((c) => enRenglones(nombre(c), paso - 10, 12, 600));
  const horizontal = unPilar && renglones.every((t) => t.every((l) => anchoTexto(l, 12, 600) <= paso - 10));
  // En una columna angosta, el nombre girado ocupa hasta dos renglones
  const girados = !breve && columnas.map((c) => { const n = unPilar ? nombre(c) : nombre(c).replace(/ \(.*\)$/, ""); for (let tope = 110; ; tope += 10) { const l = enRenglones(n, tope, 12, 600); if (l.length <= (unPilar ? 2 : 1)) return l; } });
  const conIconos = horizontal && grupos[0].c === "GEN" ? 26 : 0;
  const alto = horizontal ? conIconos + 14 + 15 * Math.max(...renglones.map((t) => t.length)) : breve ? 164 : Math.min(350, 34 + Math.ceil(Math.max(...girados.flat().map((l) => anchoTexto(l, 12, 600)))));
  if (unPilar && marco.style) { // el alto depende de los nombres
    h = alto + filas.length * 27;
    marco.style.height = `${h}px`;
  }
  const fila = Math.min(30, (h - alto) / filas.length);
  const x = {}; let cursor = izquierda;
  for (const g of grupos) { for (const c of g.columnas) { x[c] = cursor; cursor += paso; } cursor += aire; }
  const recortar = (t, tope) => { if (anchoTexto(t) <= tope) return t; let k = t.length; while (k > 3 && anchoTexto(`${t.slice(0, k)}…`) > tope) k -= 1; return `${t.slice(0, k).trim()}…`; };
  const titulos = breve || unPilar ? "" : grupos.map((g) => `<text class="titulo-grupo" x="${x[g.columnas[0]] + (g.c === "GEN" ? 0 : 2)}" y="12">${g.c === "GEN" ? "" : esc(recortar(g.n, paso * g.columnas.length))}</text>`).join("");
  const cabecera = columnas.map((c, k) => {
    const cx = x[c] + paso / 2 - 1, arriba = horizontal ? 0 : 18;
    const texto = horizontal
      ? (conIconos ? iconoEn(c, cx - 10, 0, 20) : "") + renglones[k].map((t, n, todos) => `<text text-anchor="middle" x="${cx}" y="${alto - 10 - (todos.length - 1 - n) * 15}">${esc(t)}</text>`).join("")
      : (breve ? [nombre(c)] : girados[k]).map((l, n, todos) => `<text transform="translate(${cx + 5 + (n - (todos.length - 1) / 2) * Math.min(14, paso / 2)} ${alto - 8}) rotate(-90)">${esc(recortar(l, alto - 32))}</text>`).join("");
    return `<g class="columna-matriz${c === por ? " es-orden" : ""}" data-orden="${c}"><rect x="${x[c]}" y="${arriba}" width="${paso}" height="${alto - arriba - 2}" fill="transparent"/>${texto}</g>`;
  }).join("");
  const cuerpo = filas.map((i, k) => {
    const reg = D.regiones[i];
    return `<g data-k="${reg.c}" class="fila-matriz${reg.c === elegida ? " es-elegida" : ""}" style="transform:translateY(${alto + k * fila}px)"><rect class="fondo-fila" x="0" y="0" width="${w}" height="${fila}" rx="3"/><text class="rotulo" x="0" y="${fila / 2 + 4}">${esc(reg.n)}</text>${columnas.map((c) => { const v = I.fila(c, "puntaje", e)[i], color = tono(v, [0, 10]); return `<g data-k="${c}" data-celda="${reg.c}|${c}"><rect x="${x[c]}" y="1" width="${Math.max(1, paso - 2)}" height="${Math.max(1, fila - 2)}" rx="3" fill="${color}"/>${paso > 21 ? `<text class="cifra-celda" x="${x[c] + paso / 2 - 1}" y="${fila / 2 + 4}" fill="${tintaSobre(color)}">${!conDato(v) ? "" : paso < 30 && v > 9.95 ? "10" : numero(v, 1)}</text>` : ""}</g>`; }).join("")}</g>`;
  }).join("");
  return svg(w, h, `${titulos}${cabecera}${cuerpo}`, "matriz");
}
const globoDeCelda = (clave) => {
  const [r, c] = clave.split("|"), i = I.region(r), v = I.fila(c, "puntaje", Q.e)[i];
  return [D.regiones[i].n, I.nombre(c), I.esIndicador(c) ? `Valor|${formatoDe(c, "valor")(I.fila(c, "valor", Q.e)[i])}` : "", `Puntaje|${numero(v, 2)}`, conDato(v) ? `Puesto|${I.puestosDe(c, Q.e)[i]} de ${TOTAL}` : ""];
};

// Comparación -----------------------------------------------------------------------

// La región indicada y otra: la que ya se comparaba o la de mayor puntaje
const parCon = (r) => [r, [...Q.rs.split(",").filter(Boolean), ...I.orden("GEN", Q.e).map((i) => D.regiones[i].c)].find((c) => c !== r)].join(",");
const agregar = (rs, r) => { const l = (rs ?? "").split(",").filter(Boolean); return (l.includes(r) ? l : [...l.slice(-(COLORES.length - 1)), r]).join(","); };

// Dos regiones: quién tiene más puntaje, en qué pilar difieren más y qué indicadores lo explican
function comparacionDeDos(elegidas) {
  const { e } = Q, [a, b] = elegidas, en = (c, x) => I.fila(c, "puntaje", e)[I.region(x.r)];
  const pilares = I.pilares.filter((p) => conDato(en(p, a)) && conDato(en(p, b))).map((p) => ({ p, dif: en(p, a) - en(p, b) })).sort((x, y) => Math.abs(y.dif) - Math.abs(x.dif));
  const indicadores = I.diferencia(e, a.r, b.r).indicadores.filter((i) => Math.abs(i.aporte) > MARGEN).sort((x, y) => Math.abs(y.aporte) - Math.abs(x.aporte)).slice(0, 6);
  const [alta, baja] = en("GEN", a) >= en("GEN", b) ? [a, b] : [b, a], signo = alta === a ? 1 : -1, contra = pilares.filter((x) => x.dif * signo < -MARGEN).map((x) => I.nombre(x.p)), mayor = pilares[0];
  const frase = `${mayor ? `La mayor diferencia está en ${I.nombre(mayor.p)}, donde ${(mayor.dif > 0 ? a : b).n} tiene ${numero(Math.max(en(mayor.p, a), en(mayor.p, b)), 2)} puntos y ${(mayor.dif > 0 ? b : a).n}, ${numero(Math.min(en(mayor.p, a), en(mayor.p, b)), 2)}. ` : ""}${contra.length ? `${baja.n} supera a ${alta.n} en ${enumerar(contra)}.` : `${alta.n} tiene más puntaje en todos los pilares.`}`;
  const lado = (x) => `<div><h2><i style="background:${x.color}"></i>${esc(x.n)}</h2><dl class="par">${cifra("Puntaje general", numero(en("GEN", x), 2), "", "es-principal")}${cifra("Puesto", `${I.puestosDe("GEN", e)[I.region(x.r)]}<small> de ${TOTAL}</small>`, "", "es-principal")}</dl></div>`;
  const celda = (i, x, otra) => { const j = I.region(x.r), v = I.fila(i.c, "valor", e)[j], ind = I.indicador(i.c); return `<td class="num${en(i.c, x) > en(i.c, otra) + MARGEN ? " es-mejor" : ""}">${esc(equivalente(ind.u, v) || formatoDe(i.c, "valor")(v))}<small>Puesto ${I.puestosDe(i.c, e)[j]}</small></td>`; };
  return `<section class="tarjeta dos-regiones" data-ayuda="diferencias">${elegidas.map(lado).join("")}<p>${esc(frase)}</p></section>
    <div class="rejilla-dos">
      <section class="tarjeta" data-ayuda="perfil"><header><div><h2>Puntaje por pilar</h2><p class="nota">De mayor a menor diferencia. Línea gris: rango de las 25 regiones. Marca vertical: promedio</p></div><div class="al-lado">${botonImagen("perfil", "Puntaje por pilar", `Edición ${e}. Línea gris: rango de las 25 regiones. Marca vertical: promedio`)}</div></header>
        ${figuraPerfil(elegidas, pilares.map((x) => x.p))}</section>
      <section class="tarjeta" data-ayuda="indicadores"><header><div><h2>Indicadores que más las diferencian</h2><p class="nota">En negrita, la región con mejor resultado</p></div></header>
        <table class="tabla-dos"><thead><tr><th scope="col">Indicador</th>${elegidas.map((x) => `<th scope="col" class="num"><span class="con-color"><i style="background:${x.color}"></i>${esc(x.n)}</span></th>`).join("")}</tr></thead><tbody>${indicadores.map((i) => `<tr data-k="${i.c}"><th scope="row">${esc(I.nombre(i.c))}<small>${esc(unidadCompleta(I.indicador(i.c).u))}</small></th>${celda(i, a, b)}${celda(i, b, a)}</tr>`).join("")}</tbody></table></section>
    </div>`;
}
const figuraPerfil = (elegidas, pilares) => figura("perfil", (c) => dibujarPerfil(c, { grupos: elegidas, filas: pilares.map((p) => { const f = I.fila(p, "puntaje", Q.e), [min, max] = extremos(f); return { id: p, n: I.nombre(p), min, max, promedio: I.promedio(f), puntos: elegidas.map((x) => f[I.region(x.r)]) }; }) }), "Puntaje por pilar de las regiones elegidas. La tabla contiene los mismos datos.");

function comparacion() {
  const { e, d } = Q, rs = Q.rs.split(",").filter(Boolean), pilar = I.pilarDe(d);
  const elegidas = rs.map((r, i) => ({ r, id: r, n: regionDe(r).n, color: COLORES[i] }));
  const filas = pilar === "GEN" ? [{ c: "GEN", n: "Puntaje general" }, ...D.pilares] : [{ c: pilar, n: "Puntaje del pilar" }, ...I.indicadoresDe(pilar)];
  const lleno = rs.length >= COLORES.length;
  globoDeRegion = (c) => [regionDe(c).n, `${I.nombre(pilar)}|${numero(I.fila(pilar, "puntaje", e)[I.region(c)], 2)}`];
  const faltan = D.regiones.filter((x) => !rs.includes(x.c));

  // Con dos regiones, cada una se cambia en su lista
  const dos = elegidas.length === 2, lista = (x, k) => `<label class="campo con-punto"><i style="background:${x.color}"></i><select data-q="rs" data-reemplazar aria-label="${k ? "Segunda región" : "Primera región"}">${D.regiones.map((y) => { const otra = rs[1 - k], par = y.c === otra ? [...rs].reverse() : k ? [otra, y.c] : [y.c, otra]; return `<option value="${esc(par.join(","))}"${y.c === x.r ? " selected" : ""}>${esc(y.n)}</option>`; }).join("")}</select></label>`;
  const evolucionElegidas = `<section class="tarjeta"><header><h2>Evolución</h2><div class="al-lado"><p class="nota">${pilar === "GEN" ? "Puntaje general" : esc(I.nombre(pilar))}</p>${botonImagen("evolucion", I.nombre(pilar), `Puntaje de 0 a 10, ediciones ${D.ediciones[0]} a ${EDICION}`)}</div></header>
        ${figura("evolucion", (c) => dibujarLineas(c, evolucion(pilar, "puntaje", elegidas, { fondo: false, w: c.w })), "Evolución del puntaje de las regiones elegidas")}</section>`;

  return `<div class="barra" data-ayuda="regiones">${dos ? `<div class="par-elegido">${elegidas.map(lista).join("<span>y</span>")}</div>` : `<ul class="fichas">${elegidas.map((x) => `<li data-k="${x.r}"><span class="ficha-region"><i style="background:${x.color}"></i>${esc(x.n)}<button type="button" data-h="${esc(aqui({ rs: rs.filter((y) => y !== x.r).join(",") || "-" }))}" data-reemplazar aria-label="Quitar ${esc(x.n)}">${icono("cerrar", 14)}</button></span></li>`).join("")}</ul>`}
      <label class="campo"><span>Agregar región</span><select data-agregar${lleno ? ` disabled title="El máximo es de ${COLORES.length} regiones"` : ""}><option value="">${lleno ? `Máximo de ${COLORES.length} regiones` : "Elegir"}</option>${opciones(faltan.map((x) => [x.c, x.n]), "")}</select></label></div>
    ${!rs.length ? `<section class="tarjeta"><div class="vacio"><p>No hay regiones elegidas.</p><button type="button" class="boton es-principal" data-h="${esc(aqui({ rs: rsInicial() }))}">Comparar dos regiones</button></div></section>` : `
    ${dos ? comparacionDeDos(elegidas) : `<div class="rejilla-dos">
      <section class="tarjeta" data-ayuda="perfil"><header><div><h2>Puntaje por pilar</h2><p class="nota">Línea gris: rango de las 25 regiones. Marca vertical: promedio</p></div><div class="al-lado">${botonImagen("perfil", "Puntaje por pilar", `Edición ${e}. Línea gris: rango de las 25 regiones. Marca vertical: promedio`)}</div></header>
        ${figuraPerfil(elegidas, I.pilares)}</section>
      ${evolucionElegidas}
    </div>`}
    ${masDetalle("comparacion", dos ? "Evolución, aporte de cada indicador a la diferencia y tabla de datos" : rs.length > 1 ? "Diferencia entre dos regiones y tabla de datos" : "Tabla de datos", `${dos ? evolucionElegidas : ""}${rs.length > 1 ? tarjetaDiferencia(elegidas) : ""}
    <section class="tarjeta" data-ayuda="detalle"><header><h2>Datos de las regiones</h2></header><div class="barra es-interna">${pestanas("d", pilar)}${pilar === "GEN" ? "" : segmentado("Medida", "m", Q.m, [["puntaje", "Puntaje"], ["valor", "Valor original"]])}</div>${avisoEscala(pilar)}
      <div class="tabla-marco" tabindex="0" role="region" aria-label="Tabla de la comparación"><table class="tabla-comparacion"><thead><tr><th scope="col">${pilar === "GEN" ? "Pilar" : "Indicador"}</th>${elegidas.map((x) => `<th scope="col" class="num"><span class="con-color"><i style="background:${x.color}"></i><span class="es-completa">${esc(x.n)}</span><abbr class="es-breve" title="${esc(x.n)}">${esc(x.r)}</abbr></span></th>`).join("")}<th scope="col" class="num">Promedio</th></tr></thead><tbody>
        ${filas.map((f, n) => { const m = medidaDe(f.c), ft = formatoDe(f.c, m), v = I.fila(f.c, m, e), q = I.fila(f.c, "puntaje", e), mejor = Math.max(...rs.map((r) => q[I.region(r)] ?? -1)); return `<tr data-k="${f.c}"${n ? "" : ' class="es-total"'}><th scope="row">${esc(f.n)}</th>${rs.map((r) => { const k = I.region(r); return `<td class="num${rs.length > 1 && conDato(q[k]) && q[k] >= mejor - MARGEN ? " es-mejor" : ""}">${ft(v[k])}<span class="detalle">${conDato(q[k]) ? `Puesto ${I.puestos(q)[k]}` : ""}</span></td>`; }).join("")}<td class="num">${ft(I.promedio(v))}</td></tr>`; }).join("")}
      </tbody></table></div><p class="nota">En negrita, el puntaje más alto de cada fila.</p></section>`)}`}${PIE}`;
}

// Aporte de los pilares y de los indicadores a la diferencia entre dos de las regiones elegidas
function tarjetaDiferencia(elegidas) {
  const { e } = Q, par = Q.o.split("-"), de = (r) => elegidas.find((x) => x.r === r);
  const [a, b] = de(par[0]) && de(par[1]) && par[0] !== par[1] ? par.map(de) : elegidas;
  const x = I.diferencia(e, a.r, b.r), con = (s, n) => [...s].sort((p, q) => q.aporte - p.aporte).slice(0, n);
  const escala = (filas) => Math.max(...filas.map((f) => Math.abs(f.aporte)), 0.01), tope = escala(x.pilares);
  const aFavor = con(x.indicadores.filter((i) => i.aporte > 0), 5), enContra = con(x.indicadores.filter((i) => i.aporte < 0).map((i) => ({ ...i, aporte: -i.aporte })), 5), topeInd = escala([...aFavor, ...enContra]);
  const pilares = con(x.pilares, 6); // primero el que más explica la diferencia
  if (x.total < 0) pilares.reverse();
  // Elegir la región del otro lado intercambia las dos
  const elegir = (lado, propia, otra) => `<label class="campo con-punto"><i style="background:${propia.color}"></i><select data-q="o" data-reemplazar aria-label="${lado}">${elegidas.map((y) => { const resto = y.r === otra.r ? propia.r : otra.r; return `<option value="${esc((lado === "Primera región" ? [y.r, resto] : [resto, y.r]).join("-"))}"${y.r === propia.r ? " selected" : ""}>${esc(y.n)}</option>`; }).join("")}</select></label>`;
  const unLado = x.pilares.every((f) => f.aporte >= 0) || x.pilares.every((f) => f.aporte <= 0); // el eje va a la izquierda
  const barra = (v, limite, color) => `<i style="width:${(Math.abs(v) / limite) * (unLado ? 100 : 50)}%;background:${color}"${v < 0 && !unLado ? ' class="es-negativo"' : ""}></i>`;
  const lista = (y, filas) => `<div><h3>A favor de ${esc(y.n)}</h3>${filas.length ? `<ul class="aportes es-lista">${filas.map((i) => `<li data-k="${i.c}"><button type="button" data-h="${esc(direccion("panorama", { d: i.c, o: "" }))}"><span class="nombre">${esc(I.nombre(i.c))}</span><span class="barra-dato"><i style="width:${(i.aporte / topeInd) * 100}%;background:${y.color}"></i></span><span class="valor">${numero(i.aporte, 2)}</span></button></li>`).join("")}</ul>` : '<p class="nota">Ningún indicador.</p>'}</div>`;
  const [mayor, menor] = x.total >= 0 ? [a, b] : [b, a], ajustado = I.aportes(e, e, a.r).filter((f) => f.ajustado).map((f) => I.nombre(f.p));
  const sentido = Math.abs(x.total) < 0.005 ? "de diferencia" : `más en ${mayor.n} que en ${menor.n}`, conNombre = (l) => l.map((f) => ({ n: I.nombre(f.p && !f.c ? f.p : f.c), v: f.aporte }));
  return `<section class="tarjeta diferencia" data-ayuda="diferencia"><header class="es-centrado"><h2>Diferencia entre dos regiones</h2><div class="al-lado"><div class="par-regiones">${elegir("Primera región", a, b)}<span>y</span>${elegir("Segunda región", b, a)}</div>${botonImagen("diferencia", `Diferencia entre ${a.n} y ${b.n}`, `${numero(Math.abs(x.total), 2)} puntos ${sentido} en el puntaje general de ${e}. Aporte de cada pilar y de los indicadores a esa diferencia. Cálculo propio, no del IPE`)}</div></header>
    <div class="diferencia-partes"><div><p class="cambio-total"><b>${numero(Math.abs(x.total), 2)}</b><span class="nota">puntos ${esc(sentido)}</span></p>
      <ul class="aportes${unLado ? " es-un-lado" : ""}">${pilares.map((f) => `<li data-k="${f.p}"><button type="button" data-h="${esc(aqui({ d: f.p }))}" data-reemplazar><span class="nombre">${icono(f.p, 18)}${I.nombre(f.p)}</span><span class="eje-aporte">${barra(f.aporte, tope, f.aporte < 0 ? b.color : a.color)}</span><span class="valor">${numero(Math.abs(f.aporte), 2)}</span></button></li>`).join("")}</ul></div>
      ${lista(a, aFavor)}${lista(b, enContra)}</div>
    <p class="nota">Puntos del puntaje general. La diferencia se calcula con todos los decimales, por lo que puede no coincidir con la resta de los puntajes redondeados. Cada pilar aporta la sexta parte de su diferencia y la reparte entre sus indicadores. Es un cálculo propio, no del IPE.${ajustado.length ? ` En ${ajustado.join(" y ")} se usa la escala del puntaje general, distinta de la publicada en ${e}.` : ""}</p>${figura("diferencia", (c) => dibujarDiferencia(c, { a, b, pilares: conNombre(pilares), aFavor: conNombre(aFavor), enContra: conNombre(enContra) }), "Diferencia entre dos regiones")}</section>`;
}

// Relación --------------------------------------------------------------------------

function relacion() {
  const { e, x, y, r, g } = Q, medida = (c) => (I.esIndicador(c) ? "valor" : "puntaje");
  const [vx, vy] = [I.fila(x, medida(x), e), I.fila(y, medida(y), e)];
  const grupo = g ? D.grupos[g] : null, usar = (v) => v.map((k, i) => (!grupo || grupo.includes(D.regiones[i].c) ? k : null));
  const cor = I.relacion(usar(vx), usar(vy)), [fx, fy] = [formatoDe(x, medida(x)), formatoDe(y, medida(y))];
  const j = I.region(r), hay = cor.n > 0, orden = cor.r === null ? null : I.spearman(usar(vx), usar(vy)), influye = masInfluyente(usar(vx), usar(vy), cor.r);
  const eje = (c) => (I.esIndicador(c) ? `${I.nombre(c)} (${I.indicador(c).u})` : `${I.nombre(c)} (puntaje de 0 a 10)`);
  globoDeRegion = (c) => { const i = I.region(c); return [D.regiones[i].n, `${I.nombre(x)}|${fx(vx[i])}`, `${I.nombre(y)}|${fy(vy[i])}`]; };
  const falta = [x, y].find((c) => !I.fila(c, medida(c), e).some(conDato));

  return `${explicacion()}<div class="barra" data-ayuda="ejes">${selector("Eje horizontal", "x", opcionesDato(x), "es-ancho")}<button type="button" class="boton es-icono" data-h="${esc(aqui({ x: y, y: x }))}" aria-label="Intercambiar los ejes" title="Intercambiar los ejes">${icono("cambiar", 18)}</button>${selector("Eje vertical", "y", opcionesDato(y), "es-ancho")}
      ${selector("Regiones", "g", opcionesGrupo(g), "al-final")}</div>
    <div class="rejilla-relacion">
      <section class="tarjeta" data-ayuda="nube"><header><div><h2>${esc(I.nombre(y))}</h2><p class="nota">${I.esIndicador(y) ? esc(unidadCompleta(I.indicador(y).u)) : "Puntaje de 0 a 10"}</p></div>${hay ? botonImagen("dispersion", `${I.nombre(y)} según ${I.nombre(x).toLowerCase()}`, `${eje(y)}, edición ${e}${cor.r === null ? "" : `. Correlación de Pearson: ${numero(cor.r, 2)}, cálculo propio`}`) : ""}</header>
        ${hay ? figura("dispersion", (c) => dibujarDispersion(c, { puntos: D.regiones.map((q, i) => ({ r: q.c, n: q.n, x: vx[i], y: vy[i] })), elegida: r, apagadas: grupo ? D.regiones.map((q) => q.c).filter((q) => !grupo.includes(q)) : [], ejeX: eje(x), recta: cor.r === null ? null : cor }), `Relación entre ${I.nombre(x)} y ${I.nombre(y)}`) : sinDatos(falta, e)}</section>
      <aside class="tarjeta" data-ayuda="lectura"><header><h2>Lectura</h2></header>
        ${cor.r === null ? "" : `<p class="lectura-principal">${lecturaDe(cor.r, I.nombre(x), I.nombre(y))}</p>`}
        <dl class="par">${cifra("Coeficiente de correlación", cor.r === null ? "s. d." : numero(cor.r, 2), "", "es-principal")}</dl>
        ${cor.r === null ? "" : `<div class="eje-correlacion" aria-hidden="true"><i style="left:${(Math.min(0, cor.r) + 1) * 50}%;width:${Math.abs(cor.r) * 50}%"></i><span>−1</span><span>0</span><span>1</span></div><div class="sentidos-correlacion"><span>Uno sube y el otro baja</span><span>Los dos suben</span></div>`}
        <p class="nota">${plural(cor.n, "región", "regiones")} con dato. La correlación no indica una causa. Es el coeficiente de Pearson, un cálculo propio, no del IPE.</p>
        ${masDetalle("relacion", "Indicadores más asociados, otras medidas y región elegida", `<h3>Indicadores más asociados con "${esc(I.nombre(y))}"</h3><ul class="lista-breve es-relacion">${asociados(y, usar, e).map((a) => `<li><button type="button" data-h="${esc(aqui({ x: a.c }))}" aria-pressed="${a.c === x}"><span class="nombre">${esc(I.nombre(a.c))}</span><span class="cifra-puesto">${numero(a.r, 2)}</span></button></li>`).join("")}</ul>
        <dl class="par">${cifra("Coeficiente de Spearman", orden === null ? "s. d." : numero(orden, 2))}</dl><p class="nota">Compara los puestos en lugar de los valores, por lo que es menos sensible a los valores extremos.</p>
        ${influye ? `<h3>Región con más influencia</h3><ul class="lista-breve es-relacion"><li><button type="button" data-h="${esc(aqui({ r: influye.c }))}" aria-pressed="${influye.c === r}"><span class="nombre">${esc(regionDe(influye.c).n)}<small>Pearson sin esta región</small></span><span class="cifra-puesto">${numero(influye.r, 2)}</span></button></li></ul>` : ""}
        <div class="region-relacion">${selectorRegion("Región elegida")}</div><dl class="lineas-dato"><div><dt>${esc(I.nombre(x))}</dt><dd>${fx(vx[j])}</dd></div><div><dt>${esc(I.nombre(y))}</dt><dd>${fy(vy[j])}</dd></div>${cor.r === null || !conDato(vx[j]) ? "" : `<div><dt>Estimación de la recta para ${esc(I.nombre(y))}</dt><dd>${fy(cor.origen + cor.pendiente * vx[j])}</dd></div>`}</dl>`)}</aside>
    </div>${PIE}`;
}

// Lectura de la correlación en palabras. Por debajo de 0.3 no se describe una dirección.
const lecturaDe = (r, x, y) => (Math.abs(r) < 0.3 ? `No se observa una asociación lineal clara entre "${esc(x)}" y "${esc(y)}".` : `Las regiones con un valor más alto en "${esc(x)}" tienden a tener un valor más ${r > 0 ? "alto" : "bajo"} en "${esc(y)}".`);

// La región que más cambia la correlación al retirarla. Con pocas regiones no se calcula.
const masInfluyente = (vx, vy, completa) => {
  if (completa === null || vx.filter((v, i) => conDato(v) && conDato(vy[i])).length < 5) return null;
  return D.regiones.map((q, i) => ({ c: q.c, r: conDato(vx[i]) && conDato(vy[i]) ? I.relacion(vx.map((v, k) => (k === i ? null : v)), vy).r : null }))
    .filter((q) => q.r !== null).sort((a, b) => Math.abs(b.r - completa) - Math.abs(a.r - completa))[0] ?? null;
};

// Los indicadores con la correlación más alta, en cualquiera de los dos sentidos
const asociados = (codigo, usar, e, n = 6) => {
  const v = usar(I.fila(codigo, I.esIndicador(codigo) ? "valor" : "puntaje", e));
  return D.indicadores.filter((i) => i.c !== codigo && i.p !== codigo)
    .map((i) => ({ c: i.c, r: I.relacion(I.fila(i.c, "valor", e), v).r }))
    .filter((a) => a.r !== null).sort((a, b) => Math.abs(b.r) - Math.abs(a.r)).slice(0, n);
};

// Simulador ---------------------------------------------------------------------------

const leerCambios = (s) => Object.fromEntries((s ?? "").split(",").filter(Boolean).map((p) => p.split(":")).filter(([c, v]) => I.esIndicador(c) && Number.isFinite(Number(v))).map(([c, v]) => [c, Number(v)]));
const escribirCambios = (c) => Object.entries(c).map(([k, v]) => `${k}:${v}`).join(",");

const BREVES = 3; // indicadores que se muestran al abrir
let controlesCompletos = false;

function control(codigo) {
  const { e, r } = Q, s = I.escala(codigo, e), actual = I.fila(codigo, "valor", e)[I.region(r)];
  if (!s || !conDato(actual)) return null;
  const d = decimales(D.valor[codigo].flat()), paso = d === 2 ? 0.01 : 0.1, f = 1 / paso;
  const [a, b] = [Math.min(s.cero, s.diez, actual), Math.max(s.cero, s.diez, actual)];
  return { min: Math.floor(a * f) / f, max: Math.ceil(b * f) / f, paso, actual, d };
}

function simulador() {
  const { e, r } = Q, j = I.region(r), pilar = Q.d === "GEN" ? I.pilares[0] : I.pilarDe(Q.d);
  const cambios = Object.fromEntries(Object.entries(leerCambios(Q.s)).filter(([c]) => control(c)));
  const filas = I.simular(e, r, cambios), general = filas.at(-1), n = Object.keys(cambios).length;
  const de = (c) => filas.find((f) => f.codigo === c);
  const puntajes = I.fila("GEN", "puntaje", e);
  globoDeRegion = (c) => [regionDe(c).n, `${c === r ? "Puntaje simulado" : "Puntaje general"}|${numero(c === r ? general.luego : puntajes[I.region(c)], 2)}`];
  const delta = general.luego - general.antes;

  const todos = I.indicadoresDe(pilar), base = (c) => I.fila(c, "puntaje", e)[j];
  const bajos = todos.filter((i) => control(i.c)).sort((a, b) => base(a.c) - base(b.c)).slice(0, BREVES).map((i) => i.c), breve = !controlesCompletos && todos.length > BREVES + 1 && bajos.length;
  const visibles = breve ? todos.filter((i) => bajos.includes(i.c) || i.c in cambios) : todos, p = de(pilar);
  return `${explicacion()}<div class="barra">${selectorRegion()}${pestanas("d", pilar, { general: false })}</div>
    <div class="rejilla-simulador">
      <section class="tarjeta" data-ayuda="controles"><header><h2 class="con-icono">${icono(pilar, 24)}${I.nombre(pilar)}</h2><p class="nota">${breve ? `Los ${BREVES} indicadores con menor puntaje en` : "Valor de cada indicador en"} ${esc(regionDe(r).n)}, edición ${e}</p></header>${avisoEscala(pilar)}${marcador(general.antes, general.luego, general.puestoAntes, general.puestoLuego)}
        <ul class="controles">${visibles.map((i) => {
          const k = control(i.c);
          if (!k) return `<li data-k="${i.c}"><span class="nombre">${esc(i.n)}</span><p class="nota">Sin dato de ${esc(regionDe(r).n)} en la edición ${e}</p></li>`;
          const v = cambios[i.c] ?? k.actual, x = de(i.c), q = x?.luego ?? I.fila(i.c, "puntaje", e)[j], pos = (k.actual - k.min) / (k.max - k.min);
          return `<li data-k="${i.c}"${x ? ' class="es-cambiado"' : ""}><label class="nombre" for="n-${i.c}">${esc(i.n)}</label>
            <div class="deslizador" style="--actual:${pos.toFixed(4)}"><input type="range" data-s="${i.c}" min="${k.min}" max="${k.max}" step="${k.paso}" value="${Number(v.toFixed(k.d))}" aria-label="${esc(i.n)}"></div>
            <span class="entrada"><input type="number" id="n-${i.c}" data-s="${i.c}" step="${k.paso}" value="${Number(v.toFixed(k.d))}"><span>${unidadBreve(i.u).trim()}</span></span>
            <span class="efecto"><span>Actual ${formatoDe(i.c, "valor")(k.actual)}${unidadPorHabitante(i.u) ? ` ${unidadPorHabitante(i.u)}` : ""}${equivalente(i.u, v) ? `${x ? `. ${numero(v, k.d)} equivale` : ", equivale"} a ${equivalente(i.u, v)}` : ""}</span><span>Puntaje ${x ? `${numero(x.antes, 1)} a <b>${numero(q, 1)}</b>` : numero(q, 1)}</span></span>
            <button type="button" class="boton es-icono es-plano" data-quitar="${i.c}" ${x ? "" : 'disabled title="El valor no ha cambiado"'} aria-label="Restablecer ${esc(i.n)}">${icono("volver", 16)}</button></li>`;
        }).join("")}</ul>${todos.length > BREVES + 1 && bajos.length ? `<button type="button" class="boton" data-accion="controles">${breve ? `Ver los ${todos.length} indicadores` : `Ver solo los ${BREVES} con menor puntaje`}</button>` : ""}</section>
      <aside class="tarjeta resultado" data-ayuda="resultado"><header><h2>Resultado</h2><button type="button" class="boton es-plano" data-h="${esc(aqui({ s: "" }))}" ${n ? "" : 'disabled title="No hay cambios"'}>Restablecer todo</button></header>
        <dl class="par">${cifra("Puntaje general", numero(general.luego, 2), n ? `${conSigno(delta, 2)} respecto de ${numero(general.antes, 2)}` : "Sin cambios", "es-principal")}${cifra("Puesto", `${general.puestoLuego}<small> de ${TOTAL}</small>`, n ? (general.puestoLuego === general.puestoAntes ? "Mismo puesto" : `Antes ${general.puestoAntes}`) : "Sin cambios", "es-principal")}</dl>
        <h3>Posición entre las regiones</h3>
        ${figura("eje", (c) => dibujarEje(c, { puntajes, j, luego: general.luego }), "Puntaje general de las 25 regiones y posición simulada")}
        <dl class="lineas-dato"><div><dt>${I.nombre(pilar)}</dt><dd>${p ? `${numero(p.antes, 2)} a <b>${numero(p.luego, 2)}</b>` : numero(base(pilar), 2)}</dd></div></dl>
        <p class="nota">Los demás indicadores y las otras regiones se mantienen con los datos publicados. No es una predicción.</p></aside>
    </div>
    ${masDetalle("simulador", "Valor necesario para el puesto siguiente y puntaje de los seis pilares", `<div class="rejilla-dos">${siguientePuesto(e, r, pilar, cambios, general)}<section class="tarjeta"><header><h2>Pilares</h2></header><ul class="pilares-breves es-estatica">${I.pilares.map((p) => { const x = de(p), v = x?.luego ?? I.fila(p, "puntaje", e)[j]; return `<li><button type="button" data-h="${esc(aqui({ d: p }))}" aria-pressed="${p === pilar}"><span class="nombre">${icono(p, 18)}${I.nombre(p)}</span><span class="valor${x ? " es-cambiado" : ""}">${x ? `${numero(x.antes, 2)} a ` : ""}${numero(v, 2)}</span>${regla10(I.fila(p, "puntaje", e), v)}</button></li>`; }).join("")}</ul></section></div>`)}${PIE}`;
}

// Valor que cada indicador del pilar necesita, por sí solo, para alcanzar el puesto siguiente
function siguientePuesto(e, r, pilar, cambios, general) {
  const j = I.region(r), puntajes = I.fila("GEN", "puntaje", e);
  const arriba = puntajes.map((v, i) => ({ i, v })).filter((x) => x.i !== j && x.v > general.luego + MARGEN).sort((a, b) => a.v - b.v)[0];
  if (!arriba) return `<section class="tarjeta siguiente" data-ayuda="siguiente"><header><h2>Puesto siguiente</h2></header><p class="nota">${esc(regionDe(r).n)} ocupa el puesto 1.</p></section>`;
  const lista = I.indicadoresDe(pilar).filter((i) => control(i.c)).map((i) => ({ ...i, v: I.valorPara(e, r, i.c, cambios, arriba.v, control(i.c)) }));
  const posibles = lista.filter((i) => i.v !== null), faltan = lista.length - posibles.length;
  return `<section class="tarjeta siguiente" data-ayuda="siguiente"><header><h2>Puesto siguiente</h2></header>
    <p><b>${esc(D.regiones[arriba.i].n)}</b> tiene ${numero(arriba.v, 2)}. ${general.luego + 0.005 > arriba.v ? "La diferencia es menor de 0.01 puntos." : `Faltan ${numero(arriba.v - general.luego, 2)} puntos.`}</p>
    ${posibles.length ? `<h3>Valor necesario, un indicador a la vez</h3><ul class="metas">${posibles.map((i) => `<li data-k="${i.c}"><button type="button" data-h="${esc(aqui({ s: escribirCambios({ ...cambios, [i.c]: i.v }) }))}" data-reemplazar title="Aplicar en el simulador"><span class="nombre">${esc(i.n)}</span><span class="valor">${formatoDe(i.c, "valor")(cambios[i.c] ?? control(i.c).actual)} a <b>${formatoDe(i.c, "valor")(i.v)}</b></span></button></li>`).join("")}</ul><p class="nota">Al pulsar un indicador, su valor pasa al simulador.</p>` : ""}
    ${faltan ? `<p class="nota">${posibles.length ? `${plural(faltan, "indicador no alcanza", "indicadores no alcanzan")} por sí solo${faltan === 1 ? "" : "s"}, ni con el puntaje máximo.` : `Ningún indicador de ${I.nombre(pilar)} alcanza por sí solo, ni con el puntaje máximo.`}</p>` : ""}</section>`;
}

function dibujarEje({ w, h }, { puntajes, j, luego }) {
  const [min, max] = extremos([...puntajes, luego]), x = (v) => 3 + ((v - min) / (max - min || 1)) * (w - 6), y = h - 20;
  const trazos = puntajes.map((v, i) => (i === j ? "" : `<path data-k="${D.regiones[i].c}" data-r="${D.regiones[i].c}" class="trazo-eje" d="M${x(v)} ${y}V${y - 14}"/>`)).join("");
  return svg(w, h, `<line class="base" x1="0" x2="${w}" y1="${y}" y2="${y}"/>${trazos}<path class="trazo-antes" d="M${x(puntajes[j])} ${y}V${y - 24}"/><rect data-k="sim" data-r="${D.regiones[j].c}" class="trazo-luego" x="${x(luego) - 2.5}" y="${y - 24}" width="5" height="24"/><text class="eje" x="0" y="${h - 4}">${numero(min, 2)}</text><text class="eje" x="${w}" y="${h - 4}" text-anchor="end">${numero(max, 2)}</text>`);
}

// Ponderación ---------------------------------------------------------------------------

const PESO_MAXIMO = 3;
// Pesos en la dirección: solo los que difieren de 1. Sin ningún peso, vuelven a ser iguales.
function leerPesos(w) {
  const p = Object.fromEntries((w ?? "").split(",").map((x) => x.split(":")).filter(([c, v]) => I.pilares.includes(c) && v !== "" && Number(v) >= 0 && Number(v) <= PESO_MAXIMO).map(([c, v]) => [c, Number(v)]));
  const pesos = I.pilares.map((c) => p[c] ?? 1);
  return pesos.some((v) => v > 0) ? pesos : I.pilares.map(() => 1);
}
const escribirPesos = (pesos) => I.pilares.map((c, i) => [c, pesos[i]]).filter(([, v]) => v !== 1).map(([c, v]) => `${c}:${v}`).join(",");
const guardados = new Map(); // son 729 combinaciones por edición: se calculan una vez
function rangosDe(e, k = "50") {
  if (!guardados.has(e + k)) guardados.set(e + k, I.rangos(e, Number(k) / 100));
  return guardados.get(e + k);
}
const textoRango = (x) => (x.mejor === x.menor ? `${x.mejor}` : `${x.mejor} a ${x.menor}`);

// Puesto de la región elegida con otras formas de calcular el índice
function tarjetaMetodos(e, r) {
  const m = I.metodosDe(e), j = I.region(r), n = regionDe(r).n, distintos = (l) => l.filter((p, i) => p !== m.publicado[i]).length;
  const fijas = m.rango.filter((x) => x.mejor === x.menor).length, amplitud = Math.max(...m.rango.map((x) => x.menor - x.mejor)), mayores = I.orden("GEN", e).filter((i) => m.rango[i].menor - m.rango[i].mejor === amplitud);
  const filas = [
    ["Publicado", "Límites fijos para cada indicador y promedio simple de los seis pilares", m.publicado[j], null],
    ["Media geométrica", "Un pilar alto compensa solo en parte a uno bajo", m.geometrica[j], distintos(m.geometrica)],
    ["Puntuación z", "Cada indicador se mide por su distancia al promedio de las regiones, en desviaciones estándar", m.z[j], distintos(m.z)],
    ["Mínimo y máximo", "En cada indicador, la región más baja recibe 0 y la más alta, 10", m.extremos[j], distintos(m.extremos)],
    ["Orden", "Cada indicador se reemplaza por el puesto que la región ocupa en él", m.orden[j], distintos(m.orden)],
    ["Sin un indicador", `Se retira un indicador y se repite el cálculo con cada uno de los ${VIGENTES_EN(e)}`, textoRango(m.sinUno[j]), m.sinUno.filter((x, i) => x.mejor !== m.publicado[i] || x.menor !== m.publicado[i]).length],
  ];
  return `<section class="tarjeta" data-ayuda="metodos"><header><h2>Puesto con otros métodos de cálculo</h2></header>
    <div class="tabla-marco" tabindex="0" role="region" aria-label="Puesto de ${esc(n)} con otros métodos"><table class="tabla-metodos"><thead><tr><th scope="col">Método</th><th scope="col" class="col-detalle">Diferencia con el INCORE</th><th scope="col" class="num">Puesto de ${esc(n)}</th><th scope="col" class="num">Regiones que cambian de puesto</th></tr></thead><tbody>
      ${filas.map(([a, b, c, d]) => `<tr${d === null ? ' class="es-total"' : ""}><th scope="row">${a}<small class="es-telefono">${b}</small></th><td class="col-detalle">${b}</td><td class="num${d !== null && String(c) !== String(m.publicado[j]) ? " es-distinto" : ""}">${c}</td><td class="num">${d === null ? "" : `${d} de ${TOTAL}`}</td></tr>`).join("")}</tbody></table></div>
    <p class="nota">${fijas ? `${plural(fijas, "región conserva", "regiones conservan")} su puesto con todos los métodos.` : "Ninguna región conserva su puesto con todos los métodos."} El mayor rango es de ${mayores.map((i) => `${esc(D.regiones[i].n)} (${textoRango(m.rango[i])})`).join(", ").replace(/, (?=[^,]*$)/, " y ")}. Es un cálculo propio, no del IPE.</p></section>`;
}
// Relación entre los indicadores de un mismo pilar. No depende de la región elegida.
function tarjetaConsistencia(e) {
  const x = I.consistenciaDe(e), nombre = (c) => esc(I.nombre(c)), contrarios = x.flatMap((g) => g.indicadores).filter((i) => i.general !== null && i.general < -0.2).sort((a, b) => a.general - b.general);
  return `<section class="tarjeta" data-ayuda="consistencia"><header><h2>Consistencia de los pilares</h2><p class="nota">Alfa de Cronbach, edición ${e}</p></header>
    <div class="rejilla-consistencia"><div><ul class="lista-consistencia">${x.map((g) => `<li data-k="${g.p}"><button type="button" data-h="${esc(direccion("matriz", { d: g.p }))}"><span class="nombre">${icono(g.p, 18)}${nombre(g.p)}</span><span class="barra-dato" aria-hidden="true"><i style="width:${Math.max(0, g.alfa ?? 0) * 100}%"></i></span><span class="cifra-puesto">${g.alfa === null ? "s. d." : numero(g.alfa, 2)}</span></button></li>`).join("")}</ul></div>
    <div><p>El alfa de Cronbach resume la correlación entre los indicadores de un pilar. Cerca de 1, el puntaje del pilar los representa bien. Cerca de 0, los indicadores miden aspectos distintos y conviene revisarlos por separado.</p>
      ${contrarios.length ? `<h3>Indicadores con correlación negativa con el puntaje general</h3><ul class="lista-breve es-relacion">${contrarios.map((i) => `<li><button type="button" data-h="${esc(direccion("relacion", { x: "GEN", y: i.c }))}"><span class="nombre">${nombre(i.c)}<small>${nombre(I.pilarDe(i.c))}</small></span><span class="cifra-puesto">${numero(i.general, 2)}</span></button></li>`).join("")}</ul>` : ""}
      <p class="nota">Correlación de Pearson entre puntajes de ${TOTAL} regiones. Es un cálculo propio, no del IPE.</p></div></div></section>`;
}
const VIGENTES_EN = (e) => D.indicadores.filter((i) => I.fila(i.c, "puntaje", e).some(conDato)).length;

function ponderacion() {
  const { e, r, k } = Q, j = I.region(r), pesos = leerPesos(Q.w), total = pesos.reduce((s, v) => s + v, 0), cambiado = pesos.some((v) => v !== pesos[0]);
  const publicado = I.fila("GEN", "puntaje", e), puestos = I.puestosDe("GEN", e), puntajes = cambiado ? I.ponderar(e, pesos) : publicado, nuevos = cambiado ? I.puestos(puntajes) : puestos;
  const rangos = rangosDe(e, k), v = Number(k) / 100, x = rangos[j], fijas = rangos.filter((q) => q.mejor === q.menor).length;
  const filas = I.orden("GEN", e).map((i) => ({ r: D.regiones[i].c, n: D.regiones[i].n, puesto: puestos[i], nuevo: nuevos[i], ...rangos[i] }));
  const detalle = `Edición ${e}. Franja: puestos que alcanza si cada pilar pesa ${1 - v}, 1 o ${1 + v}`;
  globoDeRegion = (c) => { const i = I.region(c); return [D.regiones[i].n, `Puesto publicado|${puestos[i]}`, `Rango de puestos|${textoRango(rangos[i])}`, `Conserva el puesto|${numero(rangos[i].conserva * 100, 0)} %`, cambiado ? `Puesto con los pesos elegidos|${nuevos[i]}` : ""]; };
  const cambian = filas.filter((f) => f.nuevo !== f.puesto).length;
  return `${explicacion()}<div class="barra">${selectorRegion()}</div>
    <div class="rejilla-ponderacion">
      <div class="columna">
      <section class="tarjeta" data-ayuda="pesos"><header><h2>Peso de los pilares</h2><button type="button" class="boton es-plano" data-h="${esc(aqui({ w: "" }))}" data-reemplazar ${escribirPesos(pesos) ? "" : 'disabled title="Los pesos son los publicados"'}>Restablecer</button></header>
        <p class="nota">En el INCORE los seis pilares tienen la misma ponderación.</p>${marcador(publicado[j], puntajes[j], puestos[j], nuevos[j])}
        <ul class="pesos">${I.pilares.map((p, i) => `<li data-k="${p}"${pesos[i] !== 1 ? ' class="es-cambiado"' : ""}><span class="nombre">${icono(p, 20)}${I.nombre(p)}</span><span class="valor">${numero((pesos[i] / total) * 100, 1)} %</span><div class="deslizador" style="--actual:${1 / PESO_MAXIMO}"><input type="range" data-peso="${p}" min="0" max="${PESO_MAXIMO}" step="0.25" value="${pesos[i]}" aria-label="Peso de ${I.nombre(p)}" aria-valuetext="${numero((pesos[i] / total) * 100, 1)} %"></div></li>`).join("")}</ul></section>
      <section class="tarjeta" data-ayuda="elegida"><header><h2>${esc(regionDe(r).n)}</h2></header>
        <dl class="par">${cifra(cambiado ? "Puntaje con estos pesos" : "Puntaje general", numero(puntajes[j], 2), cambiado ? `${numero(publicado[j], 2)} publicado` : "Pesos iguales", "es-principal")}${cifra(cambiado ? "Puesto con estos pesos" : "Puesto", `${nuevos[j]}<small> de ${TOTAL}</small>`, cambiado ? `${puestos[j]} publicado` : "Pesos iguales", "es-principal")}</dl></section>
      </div>
      <section class="tarjeta" data-ayuda="puestos"><header><div><h2>Puestos con los pesos elegidos</h2><p class="nota">${cambiado ? (cambian ? `${plural(cambian, "región cambia", "regiones cambian")} de puesto` : "Ninguna región cambia de puesto") : "Al mover un peso, las líneas muestran qué regiones ganan o pierden puestos"}</p></div>${botonImagen("pendiente", "Puestos publicados y puestos con otros pesos", `Edición ${e}. Pesos: ${I.pilares.map((p, i) => `${I.nombre(p)} ${numero((pesos[i] / total) * 100, 0)} %`).join(", ")}. Cálculo propio`)}</header>
        ${figura("pendiente", (c) => dibujarPendiente(c, { filas, elegida: r }), "Puesto publicado y puesto con los pesos elegidos de cada región")}
        <p class="nota">Es un cálculo propio, no del IPE.</p></section>
    </div>${masDetalle("ponderacion", "Rango de puestos de cada región, otros métodos de cálculo y consistencia de los pilares", `<section class="tarjeta" data-ayuda="rangos"><header><div><h2>Rango de puestos por región</h2><p class="nota">Punto: puesto publicado. ${detalle.replace(/^.*?\. /, "")}${cambiado ? ". Rombo: puesto con los pesos elegidos, si es distinto" : ""}</p></div><div class="al-lado"><div class="campo"><span>Variación de cada peso</span>${segmentado("Variación de cada peso", "k", k, [["25", "25 %"], ["50", "50 %"]])}</div>${botonImagen("rangos", "Rango de puestos según el peso de los pilares", `${detalle}. Punto: puesto publicado. El rango es un cálculo propio${cambiado ? `. Rombo: pesos de ${I.pilares.map((p, i) => `${I.nombre(p)} ${numero((pesos[i] / total) * 100, 0)} %`).join(", ")}` : ""}`)}</div></header>
        <dl class="lineas-dato es-rango"><div><dt>Rango de puestos</dt><dd>${textoRango(x)}</dd></div><div><dt>Combinaciones en las que conserva el puesto ${puestos[j]}</dt><dd>${numero(x.conserva * 100, 0)} %</dd></div></dl>
        ${figura("rangos", (c) => dibujarRangos(c, { filas, elegida: r, cambiado }), `Rango de puestos de cada región, edición ${e}. Al elegir una región, sus datos aparecen en texto.`)}
        <p class="nota">${fijas ? `${plural(fijas, "región conserva", "regiones conservan")} el mismo puesto` : "Ninguna región conserva el mismo puesto"} en las ${3 ** I.pilares.length} combinaciones de pesos. El rango no incluye el error de muestreo de las encuestas. Es un cálculo propio, no del IPE.</p></section>` + tarjetaMetodos(e, r) + tarjetaConsistencia(e))}${PIE}`;
}

// Brechas -------------------------------------------------------------------------------

const EXTREMO = 5; // regiones de cada grupo
const brechasHechas = new Map();
const brechasDe = (a, b) => { const k = `${a}-${b}`; if (!brechasHechas.has(k)) brechasHechas.set(k, I.brechas(a, b, EXTREMO)); return brechasHechas.get(k); };
// La edición de comparación es la primera, salvo que se elija otra
const periodoDe = () => {
  const e = Number(Q.e), otras = D.ediciones.filter((x) => x !== e), a = otras.includes(Number(Q.a)) ? Number(Q.a) : otras[0] ?? e;
  return { otras, otra: a, desde: Math.min(a, e), hasta: Math.max(a, e) };
};

function brechas() {
  const { d, r } = Q, { otras, otra, desde, hasta } = periodoDe(), pilar = I.pilarDe(d), B = brechasDe(desde, hasta), x = B.de[d];
  const barra = `${niveles(d, { indicadores: true })}<div class="barra"><label class="campo al-final"><span>${otra < Number(Q.e) ? "Desde" : "Hasta"}</span><select data-q="a" data-reemplazar aria-label="Edición de comparación">${opciones(otras.map((v) => [String(v), String(v)]), String(otra))}</select></label></div>`;
  const periodo = `ediciones ${desde} ${hasta - desde === 1 ? "y" : "a"} ${hasta}`, f = (v) => numero(v, 2);
  if (!x) {
    const primera = D.ediciones.find((v) => v > desde && v < hasta && brechasDe(v, hasta).de[d]);
    globoDeRegion = null;
    return `${barra}<section class="tarjeta"><div class="vacio"><p>"${esc(I.nombre(d))}" no tiene dato en todas las ${periodo}.</p>${primera ? `<button type="button" class="boton es-principal" data-h="${esc(aqui(otra === desde ? { a: primera } : { e: primera }))}">Ver desde ${primera}</button>` : `<button type="button" class="boton es-principal" data-h="${esc(aqui({ d: pilar }))}">Ver el pilar</button>`}</div></section>${PIE}`;
  }
  const n = B.ediciones.length - 1, delta = x.fin - x.inicio, fin = x.niveles[n], inicio = x.niveles[0], valor = (k, i) => f(x.filas[k][i]);
  const codigos = pilar === "GEN" ? ["GEN", ...I.pilares] : [pilar, ...I.indicadoresDe(pilar).map((i) => i.c)], filas = codigos.filter((c) => B.de[c]).map((c) => ({ c, n: I.esIndicador(c) ? I.nombre(c) : c === "GEN" ? "Puntaje general" : c === pilar ? "Puntaje del pilar" : I.nombre(c), inicio: B.de[c].inicio, fin: B.de[c].fin }));
  const faltan = codigos.filter((c) => !B.de[c]), j = I.region(r), nombre = I.nombre(d);
  // La región elegida se compara con el grupo opuesto si ya está entre las de mayor puntaje
  const entreAltas = fin.altas.includes(j), distancia = (k) => (!conDato(x.filas[k][j]) ? null : entreAltas ? x.filas[k][j] - x.niveles[k].bajo : x.niveles[k].alto - x.filas[k][j]), antes = distancia(0);
  const leyenda = `Distancia entre el promedio de las ${EXTREMO} regiones con mayor puntaje y el de las ${EXTREMO} con menor puntaje`;
  globoDeRegion = (c) => { const i = I.region(c); return [D.regiones[i].n, `${desde}|${valor(0, i)}`, `${hasta}|${valor(n, i)}`]; };
  const grupo = (titulo, clave, clase) => `<h3 class="${clase}">${titulo}</h3><div class="grupos-brecha">${[[desde, inicio, 0], [hasta, fin, n]].map(([ed, q, k]) => `<div><p class="nota">${ed}</p><ul>${q[clave].map((i) => `<li><button type="button" data-h="${esc(aqui({ r: D.regiones[i].c }))}" data-reemplazar data-r="${D.regiones[i].c}" aria-pressed="${D.regiones[i].c === r}"><span class="nombre">${esc(D.regiones[i].n)}</span><span class="valor">${valor(k, i)}</span></button></li>`).join("")}</ul></div>`).join("")}</div>`;
  return `${explicacion()}${barra}
    <div class="rejilla-brechas">
      <section class="tarjeta" data-ayuda="brecha"><header><div><h2>${esc(nombre)}</h2><p class="nota">${leyenda}</p></div>${botonImagen("brecha", `${nombre}, brecha entre regiones`, `Puntaje de 0 a 10, ${periodo}. ${leyenda}. Cálculo propio`)}</header>
        <dl class="cifras-brecha">${cifra(`Brecha en ${desde}`, f(x.inicio))}${cifra(`Brecha en ${hasta}`, f(x.fin))}${cifra("Cambio", conSigno(delta, 2), Math.abs(delta) < 0.005 ? "Sin cambio" : delta < 0 ? "La brecha se redujo" : "La brecha aumentó")}</dl>
        ${figura("brecha", (c) => { const corto = c.w < 620, s = (q) => x.niveles.map((v) => v[q]); return dibujarLineas(c, { formato: f, ediciones: B.ediciones, banda: [s("alto"), s("bajo")], series: [...D.regiones.map((g, i) => ({ id: g.c, n: g.n, v: x.filas.map((q) => q[i]), tipo: "fondo" })).filter((g) => g.id !== r), { id: r, n: corto ? regionDe(r).c : regionDe(r).n, v: x.filas.map((q) => q[j]), tipo: "promedio" }, { id: "alto", n: corto ? "Mayor" : `${EXTREMO} con mayor puntaje`, v: s("alto"), tipo: "elegida", color: COLOR_ALTO }, { id: "bajo", n: corto ? "Menor" : `${EXTREMO} con menor puntaje`, v: s("bajo"), tipo: "elegida", color: COLOR_BAJO }] }); }, `Puntaje promedio de las ${EXTREMO} regiones con mayor puntaje y de las ${EXTREMO} con menor puntaje, ${periodo}`)}
        <p class="nota">Línea discontinua: ${esc(regionDe(r).n)}. Líneas grises: las demás regiones. Los puntajes se calculan solo con los indicadores que tienen dato en todas las ediciones, por lo que pueden diferir de los publicados.</p></section>
    </div>
    ${masDetalle("brechas", `Regiones de cada grupo, ${esc(regionDe(r).n)} y brecha por ${pilar === "GEN" ? "pilar" : "indicador"}`, `<div class="rejilla-dos">
      <section class="tarjeta grupos-de-brecha" data-ayuda="grupos"><header><h2>Regiones de cada grupo</h2></header>${grupo("Mayor puntaje", "altas", "es-alto")}${grupo("Menor puntaje", "bajas", "es-bajo")}</section>
      <section class="tarjeta"><header><h2>Región elegida</h2></header>${selectorRegion()}<dl class="cifras-brecha">${cifra(entreAltas ? `${regionDe(r).n}, sobre las de menor puntaje` : `${regionDe(r).n}, bajo las de mayor puntaje`, f(distancia(n)), conDato(antes) && antes < 0 ? `${f(-antes)} puntos ${entreAltas ? "bajo" : "sobre"} ese promedio en ${desde}` : `${f(antes)} en ${desde}`)}</dl></section></div>
    <section class="tarjeta" data-ayuda="comparadas"><header><div><h2>${pilar === "GEN" ? "Brecha por pilar" : `Brecha por indicador de ${esc(I.nombre(pilar))}`}</h2><p class="nota">Círculo vacío: ${desde}. Círculo lleno: ${hasta}. A la derecha, el cambio</p></div>${botonImagen("brechas", pilar === "GEN" ? "Brecha por pilar" : `Brecha por indicador de ${I.nombre(pilar)}`, `Diferencia de puntaje entre las ${EXTREMO} regiones con mayor puntaje y las ${EXTREMO} con menor puntaje. Círculo vacío: ${desde}. Círculo lleno: ${hasta}. Cálculo propio`)}</header>
      ${figura("brechas", (c) => dibujarBrechas(c, { filas, elegida: d }), `Brecha de cada dato en ${desde} y en ${hasta}`).replace("<figure", `<figure style="--filas:${filas.length}"`)}
      <ul class="oculto">${filas.map((q) => `<li>${esc(q.n)}: ${f(q.inicio)} en ${desde} y ${f(q.fin)} en ${hasta}</li>`).join("")}</ul>
      <p class="nota">${faltan.length ? `No ${faltan.length === 1 ? "se incluye" : "se incluyen"} ${faltan.map((c) => `"${esc(I.nombre(c))}"`).join(", ")} por falta de dato en alguna edición. ` : ""}Los puntajes se calculan con los ${B.usados.length} indicadores que tienen dato en todas las ediciones y con una misma escala, por lo que pueden diferir de los publicados. Un puntaje no pasa de 10, y ese límite reduce la brecha cuando las regiones más altas se acercan a él. Es un cálculo propio, no del IPE.</p></section>`)}${PIE}`;
}

// Datos ---------------------------------------------------------------------------------

function columnasDatos() {
  const { e, d } = Q, pilar = I.pilarDe(d), codigos = pilar === "GEN" ? ["GEN", ...I.pilares] : [pilar, ...I.indicadoresDe(pilar).map((i) => i.c)];
  return codigos.filter((c) => pilar === "GEN" || Q.m === "puntaje" || I.esIndicador(c)).map((c) => { const m = medidaDe(c); return { c, m, n: c === pilar && c !== "GEN" ? "Puntaje del pilar" : I.nombre(c), v: I.fila(c, m, e), q: I.fila(c, "puntaje", e), f: formatoDe(c, m) }; });
}

function datos() {
  const { e, d, o, r } = Q, pilar = I.pilarDe(d), columnas = columnasDatos();
  const [porCol, sentido] = [o.replace("-", ""), o.startsWith("-") ? 1 : -1], col = columnas.find((c) => c.c === porCol);
  const filas = D.regiones.map((_, i) => i);
  if (col) filas.sort((a, b) => (conDato(col.v[b]) - conDato(col.v[a])) || (col.v[a] - col.v[b]) * sentido);
  const cab = (c, n) => { const activa = o.replace("-", "") === c; return `<th scope="col" class="num" aria-sort="${activa ? (o.startsWith("-") ? "ascending" : "descending") : "none"}"><button type="button" data-h="${esc(aqui({ o: activa && !o.startsWith("-") ? `-${c}` : c }))}" data-reemplazar>${esc(n)}<span class="orden" aria-hidden="true">${activa ? icono(o.startsWith("-") ? "sube" : "baja", 14) : ""}</span></button></th>`; };
  globoDeRegion = null;
  return `${niveles(pilar)}<div class="barra">${pilar === "GEN" ? "" : segmentado("Medida", "m", Q.m, [["puntaje", "Puntaje"], ["valor", "Valor original"]])}<button type="button" class="boton es-principal al-final" data-accion="csv">${icono("descargar", 18)}Descargar CSV</button></div>
    ${avisoEscala(pilar)}
    <section class="tarjeta es-tabla"><div class="tabla-marco" tabindex="0" role="region" aria-label="Tabla de datos"><table class="tabla-datos"><thead><tr><th scope="col" aria-sort="${o ? "none" : "ascending"}"><button type="button" data-h="${esc(aqui({ o: "" }))}" data-reemplazar>Región</button></th>${columnas.map((c) => cab(c.c, c.n)).join("")}</tr></thead>
      <tbody>${filas.map((i) => `<tr data-k="${D.regiones[i].c}"${D.regiones[i].c === r ? ' class="es-elegida"' : ""}><th scope="row"><a href="${esc(direccion("region", { r: D.regiones[i].c }))}">${esc(D.regiones[i].n)}</a></th>${columnas.map((c) => `<td class="num"><span style="--fuerza:${conDato(c.q[i]) ? (c.q[i] * 3.2).toFixed(0) : 0}%">${c.f(c.v[i])}</span></td>`).join("")}</tr>`).join("")}</tbody>
      <tfoot><tr><th scope="row">Promedio</th>${columnas.map((c) => `<td class="num"><span>${c.f(I.promedio(c.v))}</span></td>`).join("")}</tr></tfoot></table></div></section>
    <p class="nota">El fondo es más intenso cuanto mayor es el puntaje. El promedio es simple, sin ponderar por población.</p>${PIE}`;
}

function csv() {
  const columnas = columnasDatos(), campo = (t) => (/[",\n]/.test(t) ? `"${t.replace(/"/g, '""')}"` : t);
  const cab = ["edicion", "codigo_region", "region", ...columnas.map((c) => (I.esIndicador(c.c) ? `${c.c} ${c.n}` : c.n)), "fuente"];
  const filas = D.regiones.map((r, i) => [Q.e, r.c, r.n, ...columnas.map((c) => c.v[i] ?? ""), D.fuente.replace(/^Fuente: |\.$/g, "")]);
  return "\ufeff" + [cab, ...filas].map((f) => f.map((x) => campo(String(x))).join(",")).join("\r\n");
}

// Código de R que produce lo mismo con el paquete ------------------------------------------

function codigoR() {
  const periodo = `${D.ediciones[0]}:${EDICION}`;
  const { p, e, d, r, x, y } = Q, m = medidaDe(d), pilar = I.pilarDe(d), n = (c) => `"${regionDe(c).n}"`;
  const regiones = Q.g && p !== "datos" ? `, regiones = "${Q.g}"` : "";
  // Inicio muestra siempre el puntaje general de todas las regiones
  if (p === "inicio") return [`general_mapa(${e})`, `general_puestos(${periodo}, resaltar = ${n(r)})`, `ficha_region(${n(r)}, ${e})`, `informe_edicion(${e})`];
  if (p === "panorama") {
    if (d === "GEN") return [`general_mapa(${e}${regiones})`, `general_barras(${e}${regiones})`, `general_puestos(${periodo}, resaltar = ${n(r)})`, ...(cambioDe().length ? [`cambio_indicadores(${cambioDe().join(", ")}${regiones})`] : [])];
    if (!I.esIndicador(d)) return [`general_mapa(${e}, "${d}"${regiones})`, `general_barras(${e}, "${d}"${regiones})`, `general_puestos(${periodo}, pilar = "${d}", resaltar = ${n(r)})`];
    const f = m === "valor" ? "valor" : "indc";
    return [`${f}_mapa(${e}, "${d}"${regiones})`, `${f}_barras(${e}, indicador = "${d}"${regiones})`, `${f}_largo(${periodo}, pilar = "${pilar}", indicadores = "${d}", regiones = ${n(r)})`];
  }
  if (p === "matriz") return pilar === "GEN" ? [`ind_tabla(${e}, modo = "pilares")`, `general_heatmap(${e}, modo = "pilares", anotar = TRUE, resaltar = ${n(r)})`] : [`indc_heatmap(${e}, "${pilar}", anotar = TRUE, resaltar = ${n(r)})`, `indc_tabla(${e}, "${pilar}")`];
  if (p === "acerca") return ["catalogo_indicadores()", `fuentes_indicadores(ediciones = ${e})`, `escala_indicadores(${e})`, `citar_incore(${EDICION})`];
  if (p === "region") return [`ficha_region(${n(r)}, ${e})`, `informe_region(${n(r)}, ${e})`, ...(cambioDe().length ? [`cambio_region(${cambioDe().join(", ")}, ${n(r)})`, `general_aportes(${cambioDe().join(", ")}, ${n(r)})`] : []), `regiones_similares(${n(r)}, ${e})`];
  if (p === "comparacion") {
    const rs = `c(${Q.rs.split(",").filter(Boolean).map(n).join(", ")})`;
    const l = Q.rs.split(",").filter(Boolean), par = Q.o.split("-"), [a, b] = par.length === 2 && par.every((c) => l.includes(c)) && par[0] !== par[1] ? par : l;
    return Q.rs ? [...(l.length > 1 ? [`diferencia_regiones(${e}, ${n(a)}, ${n(b)})`, `general_diferencia(${e}, ${n(a)}, ${n(b)}${pilar === "GEN" ? "" : `, pilar = "${pilar}"`})`] : []), `general_radar(${e}, regiones = ${rs})`, `general_largo(${periodo}, regiones = ${rs})`, ...(pilar === "GEN" ? [] : [`${Q.m === "valor" ? "valor" : "indc"}_tabla(${e}, "${pilar}", regiones = ${rs})`])] : ["catalogo_region()"];
  }
  if (p === "relacion") return I.esIndicador(x) && I.esIndicador(y) ? [`bivalor_dispersion(${e}, "${x}", "${y}"${regiones}, mostrar_recta = TRUE)`] : [`general_tabla(${e}${regiones})`];
  if (p === "simulador") {
    const c = Object.entries(leerCambios(Q.s)).filter(([k]) => control(k));
    return c.length ? [`simular_puntaje(${e}, ${n(r)}, c(${c.map(([k, v]) => `${k} = ${v}`).join(", ")}))`] : [`escala_indicadores(${e})`];
  }
  if (p === "brechas") {
    const { desde, hasta } = periodoDe(), t = hasta - desde === 1 ? `c(${desde}, ${hasta})` : `${desde}:${hasta}`, q = pilar === "GEN" ? "" : `, pilar = "${pilar}"`;
    return [`brecha_regiones(${t}${q}, region = ${n(r)})`, `general_brechas(${t}${q}, region = ${n(r)})`];
  }
  if (p === "ponderacion") {
    const w = escribirPesos(leerPesos(Q.w)), v = Q.k === INICIAL.k ? "" : `, variacion = ${Number(Q.k) / 100}`;
    return [...(w ? [`ponderar_pilares(${e}, c(${w.replace(/:/g, " = ").replace(/,/g, ", ")}))`] : []), `rango_puestos(${e}${v})`, `general_ponderacion(${e}${v}, resaltar = ${n(r)})`, `comparar_metodos(${e})`, `consistencia_pilares(${e})`];
  }
  return [pilar === "GEN" ? `general_tabla(${e})` : `${Q.m === "valor" ? "valor" : "indc"}_tabla(${e}, "${pilar}")`];
}
