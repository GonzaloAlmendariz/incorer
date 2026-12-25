// Pantallas. Cada una devuelve su contenido y registra sus gráficos en G.

const I = crearIndice(JSON.parse(document.getElementById("datos").textContent));
const { datos: D, conDato } = I;
const TOTAL = D.regiones.length;
const EDICION = D.ediciones.at(-1);

let Q = {}; // estado de la página, tomado de la dirección
const G = {}; // funciones que dibujan los gráficos de la pantalla abierta
let globoDeRegion = null; // texto del globo para una región en la pantalla abierta

const trazos = {
  panorama: "M9 4 3 6.5v13L9 17l6 3 6-2.5v-13L15 7 9 4zM9 4v13M15 7v13",
  region: "M12 21s7-6.1 7-11a7 7 0 1 0-14 0c0 4.9 7 11 7 11zM12 12.5a2.5 2.5 0 1 0 0-5 2.5 2.5 0 0 0 0 5z",
  comparacion: "M5 20V11M10 20V5M14 20v-6M19 20V8",
  relacion: "M4 4v16h16M9 15.5h.01M12 11h.01M15.5 13h.01M17.5 7h.01M9 9.5h.01",
  simulador: "M4 7h9M17 7h3M4 17h3M11 17h9M15 5v4M9 15v4",
  datos: "M4 5h16v14H4zM4 10h16M4 14.5h16M10 5v14",
  buscar: "M11 18a7 7 0 1 0 0-14 7 7 0 0 0 0 14zM20 20l-4-4",
  codigo: "m8 7-5 5 5 5M16 7l5 5-5 5",
  ayuda: "M9.2 9a2.9 2.9 0 1 1 4.3 2.6c-1 .6-1.5 1.1-1.5 2.2M12 17.2h.01",
  atras: "m14 6-6 6 6 6", adelante: "m10 6 6 6-6 6", cerrar: "M6 6l12 12M18 6 6 18", mas: "M12 5v14M5 12h14",
  menu: "M5 12h.01M12 12h.01M19 12h.01", copiar: "M9 9h11v11H9zM5 15H4V4h11v1", descargar: "M12 4v11M7 10.5l5 5 5-5M5 20h14",
  imprimir: "M7 9V4h10v5M7 18H4v-7a2 2 0 0 1 2-2h12a2 2 0 0 1 2 2v7h-3M7 14h10v6H7z",
  cambiar: "M4 8h15l-4-4M20 16H5l4 4",
  sube: "m7 14 5-5 5 5", baja: "m7 10 5 5 5-5", listo: "m5 12.5 4.5 4.5L19 7.5", volver: "M4 9h10a5 5 0 0 1 0 10H8M8 5 4 9l4 4",
  GEN: "M12 3l7.8 4.5v9L12 21l-7.8-4.5v-9zM12 12l7.8-4.5M12 12v9M12 12 4.2 7.5",
  ECO: "M4 17l5-5 4 3 7-8M15 7h5v5", LAB: "M4 8h16v11H4zM9 8V5h6v3M4 13h16", INF: "M3 20h18M6 20V9l6-4 6 4v11M10 20v-5h4v5",
  SAL: "M3 12h4l2.5-6 4 12 2.5-6h5", EDU: "M2.5 9.5 12 5l9.5 4.5L12 14zM6.5 11.5V16c3 2.3 8 2.3 11 0v-4.5",
  INS: "M4 9l8-5 8 5zM5 20h14M7 9v8M12 9v8M17 9v8",
};
const icono = (n, px = 20) => `<svg class="icono" width="${px}" height="${px}" viewBox="0 0 24 24" aria-hidden="true"><path d="${trazos[n]}"/></svg>`;

const PANTALLAS = [
  { id: "panorama", n: "Panorama", alias: "mapa puestos ranking inicio" },
  { id: "region", n: "Región", alias: "ficha perfil departamento" },
  { id: "comparacion", n: "Comparación", alias: "comparar regiones" },
  { id: "relacion", n: "Relación", alias: "dispersión correlación" },
  { id: "simulador", n: "Simulador", alias: "escenario simular puntaje" },
  { id: "datos", n: "Datos", alias: "tabla descargar csv" },
];

// Dirección: solo se escribe lo que difiere del valor inicial
const INICIAL = { e: String(EDICION), d: "GEN", m: "puntaje", g: "", x: "INF7", y: "LAB2", s: "", o: "" };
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

function pestanas(param, valor, { general = true, nombre = "Pilar" } = {}) {
  const lista = [...(general ? ["GEN"] : []), ...I.pilares];
  const rotulo = (c) => (c === "GEN" ? "General" : I.nombre(c));
  return `<div class="pestanas" role="group" aria-label="${nombre}">${lista.map((c) => `<button type="button" data-k="${c}" data-h="${esc(aqui({ [param]: c }))}" aria-pressed="${c === valor}">${icono(c, 16)}${rotulo(c)}</button>`).join("")}</div>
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
const figura = (nombre, dibujo, rotulo) => { G[nombre] = dibujo; return `<figure class="grafico g-${nombre}" data-g="${nombre}" role="img" aria-label="${esc(rotulo)}"></figure>`; };

function cambioPuesto(antes, ahora) {
  if (!conDato(antes) || !conDato(ahora)) return `<span class="cambio"></span>`;
  const d = antes - ahora;
  const texto = d ? `${d > 0 ? "Subió" : "Bajó"} ${plural(Math.abs(d), "puesto", "puestos")} desde ${edicionPrevia()}` : `Mismo puesto que en ${edicionPrevia()}`;
  return `<span class="cambio${d ? (d > 0 ? " es-alza" : " es-baja") : ""}" title="${texto}"><span class="oculto">${texto}</span>${d ? `<span aria-hidden="true">${icono(d > 0 ? "sube" : "baja", 14)}${Math.abs(d)}</span>` : `<span aria-hidden="true">=</span>`}</span>`;
}

function avisoEscala(codigo) {
  const lectura = I.esIndicador(codigo) ? [codigo] : codigo === "GEN" ? [] : I.indicadoresDe(codigo).map((i) => i.c);
  const con = lectura.map((c) => [c, I.otraEscala(c)]).filter(([, e]) => e.length);
  if (!con.length || medidaDe(codigo) !== "puntaje") return "";
  return con.map(([c, e]) => `<p class="advertencia">"${I.nombre(c)}" tiene otra escala de puntaje en ${e.length > 1 ? "las ediciones" : "la edición"} ${e.join(" y ")}. Sus puntajes no son comparables con los de las demás.</p>`).join("");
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
      { id: "prom", n: w && w < 520 ? "Promedio" : "Promedio de regiones", v: seriePromedio(codigo, medida), tipo: "promedio" },
      ...elegidas.map((x) => ({ id: x.r, n: regionDe(x.r).n, v: I.serie(codigo, medida, x.r), tipo: "elegida", color: x.color })),
    ],
  };
}

const PIE = `<p class="pie">Fuente: Índice de Competitividad Regional (INCORE), Instituto Peruano de Economía. "Lima*" reúne la provincia de Lima y el Callao. "s. d." significa sin dato.</p>`;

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

  return `<div class="barra">
      ${pestanas("d", pilar)}
      ${pilar === "GEN" ? "" : `${selector("Indicador", "d", `<option value="${pilar}">Puntaje del pilar</option>${opciones(I.indicadoresDe(pilar).map((i) => [i.c, i.n]), d)}`, "es-ancho")}`}
      ${ind ? segmentado("Medida", "m", m, [["puntaje", "Puntaje"], ["valor", "Valor"]]) : ""}
    </div>
    ${avisoEscala(d)}
    <dl class="tarjeta cifras" data-ayuda="cifras">
      ${cifra(g ? `Promedio de ${conValor.length} regiones` : `Promedio de regiones`, formato(promedioAhora), conDato(promedioAntes) && hay ? `${diferencia(d, m, promedioAhora - promedioAntes, true)} desde ${previa}` : "Sin edición anterior")}
      ${cifra("Puntaje más alto", hay ? esc(D.regiones[primero].n) : "s. d.", hay ? formato(valores[primero]) : "")}
      ${cifra("Puntaje más bajo", hay ? esc(D.regiones[ultima].n) : "s. d.", hay ? formato(valores[ultima]) : "")}
      ${cifra("Diferencia entre ambas", hay ? diferencia(d, m, Math.abs(valores[primero] - valores[ultima])) : "s. d.", m === "puntaje" ? "Escala de 0 a 10" : I.sentido(d, e) < 0 ? "Un valor menor da más puntaje" : "Un valor mayor da más puntaje")}
    </dl>
    <div class="rejilla-panorama">
      <section class="tarjeta" data-ayuda="mapa"><header><h2>Mapa</h2>${escalaColor(limites, formato)}</header>
        ${hay ? figura("mapa", (c) => dibujarMapa(c, { valores, limites, elegida: r, regiones: D.regiones, mapa: D.mapa, apagadas: grupo ? D.regiones.map((x) => x.c).filter((x) => !grupo.includes(x)) : [] }), `Mapa de ${titulo}, edición ${e}. La lista de regiones contiene los mismos datos.`) : sinDatos(d, e)}
      </section>
      <section class="tarjeta" data-ayuda="lista"><header><h2>Regiones</h2><select data-q="g" aria-label="Grupo de regiones">${opcionesGrupo(g)}</select><p class="nota">${previa ? `Puesto, ${m} y cambio de puesto desde ${previa}` : `Puesto y ${m}`}</p></header>
        <ol class="lista-regiones">${orden.map((i) => {
          const c = D.regiones[i].c;
          return `<li data-k="${c}"><button type="button" class="fila-region" data-r="${c}" data-h="${esc(aqui({ r: c }))}" data-reemplazar aria-pressed="${c === r}">
            <span class="puesto">${puestos[i] ?? ""}</span><span class="nombre">${esc(D.regiones[i].n)}</span>
            <span class="barra-dato"><i style="width:${conDato(valores[i]) ? barra(valores[i]).toFixed(1) : 0}%;background:${tono(valores[i], limites)}"></i></span>
            <span class="valor">${formato(valores[i])}</span>${cambioPuesto(puestosAntes[i], puestos[i])}</button></li>`;
        }).join("")}</ol>
      </section>
      ${panelRegion(r, j, { d, m, formato, valores, puestos })}
    </div>
    <section class="tarjeta" data-ayuda="evolucion"><header><h2>Evolución</h2><p class="nota">${esc(titulo)}, ${m === "valor" ? esc(ind.u.toLowerCase()) : "puntaje de 0 a 10"}</p></header>
      ${figura("evolucion", (c) => dibujarLineas(c, evolucion(d, m, [{ r, color: COLORES[0] }], { w: c.w })), `Evolución de ${titulo} por región, de ${D.ediciones[0]} a ${EDICION}`)}
    </section>
    ${ind ? fichaIndicador(ind) : ""}${PIE}`;
}

const sinDatos = (d, e) => {
  const con = D.ediciones.filter((x) => I.fila(d, "puntaje", x).some(conDato));
  return `<div class="vacio"><p>"${I.nombre(d)}" no tiene datos en la edición ${e}.</p>${con.length ? `<button type="button" class="boton" data-h="${esc(aqui({ e: con[0] }))}">Ver la edición ${con[0]}</button>` : ""}</div>`;
};
const escalaColor = (limites, formato) => `<div class="escala"><span>${formato(limites[0]).replace(/\.0+(?= |$)/, "")}</span><i style="background:linear-gradient(90deg,${TONOS.join(",")})"></i><span>${formato(limites[1]).replace(/\.0+(?= |$)/, "")}</span></div>`;

const indicadoresPorPuesto = (e, j) =>
  D.indicadores.map((i) => ({ ...i, v: I.fila(i.c, "valor", e)[j], q: I.fila(i.c, "puntaje", e)[j], k: I.puestosDe(i.c, e)[j] }))
    .filter((i) => conDato(i.q)).sort((a, b) => a.k - b.k || b.q - a.q);
const listaBreve = (lista, enlace) =>
  `<ol class="lista-breve">${lista.map((i) => `<li><button type="button" data-h="${esc(enlace({ d: i.c }))}"><span class="nombre">${esc(i.n)}</span><span class="valor">${formatoDe(i.c, "valor")(i.v)}</span><span class="cifra-puesto" title="Puesto">${i.k}</span></button></li>`).join("")}</ol>`;

function panelRegion(r, j, { d, m, formato, valores, puestos }) {
  const { e } = Q;
  return `<aside class="tarjeta panel-region" data-ayuda="panel"><div class="resumen"><h2>${esc(D.regiones[j].n)}</h2>
    <dl class="par">${cifra(d === "GEN" ? "Puntaje general" : m === "valor" ? "Valor" : "Puntaje", formato(valores[j]), "", "es-principal")}${cifra("Puesto", conDato(puestos[j]) ? `${puestos[j]}<small> de ${TOTAL}</small>` : "s. d.", "", "es-principal")}</dl></div>
    <div><h3>Puntaje por pilar</h3>
    <ul class="pilares-breves">${I.pilares.map((p) => { const v = I.fila(p, "puntaje", e)[j]; return `<li><button type="button" data-h="${esc(aqui({ d: p }))}" aria-pressed="${I.pilarDe(d) === p}">${icono(p, 18)}<span class="nombre">${I.nombre(p)}</span><span class="valor">${numero(v, 2)}</span><span class="barra-dato es-fina"><i style="width:${v * 10}%"></i></span></button></li>`; }).join("")}</ul></div>
    <div>${["mejor", "peor"].map((x) => { const l = indicadoresPorPuesto(e, j); return `<h3>Indicadores con ${x} puesto</h3>${listaBreve(x === "mejor" ? l.slice(0, 3) : l.slice(-3).reverse(), aqui)}`; }).join("")}</div>
    <div class="acciones"><a class="boton es-principal" href="${esc(direccion("region"))}">Ver la región</a><a class="boton" href="${esc(direccion("comparacion", { rs: agregar(Q.rs, r) }))}">Comparar</a></div></aside>`;
}

function fichaIndicador(ind) {
  const { e } = Q, s = I.escala(ind.c, e), f = formatoDe(ind.c, "valor"), a = ind.a[I.edicion(e)];
  return `<section class="tarjeta"><header><h2>Indicador</h2><p class="nota">${ind.c}</p></header><dl class="ficha">
    <div class="es-ancha"><dt>Unidad</dt><dd>${esc(ind.u)}</dd></div><div><dt>Fuente</dt><dd>${esc(ind.f || "s. d.")}</dd></div><div><dt>Año del dato</dt><dd>${a ?? "s. d."}</dd></div>
    ${s ? `<div><dt>Puntaje 0</dt><dd>${f(s.cero)} ${s.pendiente < 0 ? "o más" : "o menos"}</dd></div><div><dt>Puntaje 10</dt><dd>${f(s.diez)} ${s.pendiente < 0 ? "o menos" : "o más"}</dd></div>` : ""}</dl></section>`;
}

// Región --------------------------------------------------------------------------

function region() {
  const { e, r } = Q, j = I.region(r), previa = edicionPrevia();
  const pilar = Q.d === "GEN" ? I.pilares[0] : I.pilarDe(Q.d);
  const general = I.fila("GEN", "puntaje", e)[j], puesto = I.puestosDe("GEN", e)[j];
  const antes = previa ? I.fila("GEN", "puntaje", previa)[j] : null;
  const puestoAntes = previa ? I.puestosDe("GEN", previa)[j] : null;
  const porPuesto = indicadoresPorPuesto(e, j);
  globoDeRegion = (c) => [regionDe(c).n, `Puntaje general|${numero(I.fila("GEN", "puntaje", e)[I.region(c)], 2)}`];
  const puntajes = I.fila("GEN", "puntaje", e);

  return `<div class="barra es-region">${selectorRegion()}<div class="acciones al-final"><a class="boton" href="${esc(direccion("simulador"))}">${icono("simulador", 18)}Simular</a><a class="boton" href="${esc(direccion("comparacion", { rs: agregar(Q.rs, r) }))}">${icono("comparacion", 18)}Comparar</a><button type="button" class="boton" data-accion="imprimir">${icono("imprimir", 18)}Imprimir</button></div></div>
    <section class="tarjeta portada" data-ayuda="portada">
      ${figura("ubicacion", (c) => dibujarMapa(c, { valores: puntajes.map((_, i) => (i === j ? 10 : null)), limites: [0, 10], elegida: r, codigos: false, regiones: D.regiones, mapa: D.mapa }), `Ubicación de ${regionDe(r).n}`)}
      <div class="portada-nombre"><h2>${esc(regionDe(r).n)}</h2><p>INCORE ${e}</p></div>
      <dl class="cifras">${cifra("Puntaje general", numero(general, 2), conDato(antes) ? `${conSigno(general - antes, 2)} desde ${previa}` : "Sin edición anterior", "es-principal")}
        ${cifra("Puesto", `${puesto}<small> de ${TOTAL}</small>`, conDato(puestoAntes) ? (puestoAntes === puesto ? `Mismo puesto que en ${previa}` : `${puestoAntes} en ${previa}`) : "Sin edición anterior", "es-principal")}
        ${cifra("Promedio de regiones", numero(I.promedio(puntajes), 2), `${numero(Math.abs(general - I.promedio(puntajes)), 2)} puntos ${general >= I.promedio(puntajes) ? "menos" : "más"} que ${esc(regionDe(r).n)}`, "es-principal")}</dl>
    </section>
    <div class="rejilla-region" data-ayuda="pilares">
      <section class="tarjeta"><header><h2>Pilares</h2><p class="nota">La marca vertical es el promedio de regiones</p></header>
        <ul class="lista-pilares">${I.pilares.map((p) => {
          const f = I.fila(p, "puntaje", e);
          return `<li><button type="button" data-h="${esc(aqui({ d: p }))}" data-reemplazar aria-pressed="${p === pilar}">${icono(p)}<span class="nombre">${I.nombre(p)}</span><span class="valor">${numero(f[j], 2)}</span><span class="barra-dato"><i style="width:${f[j] * 10}%"></i><b style="left:${I.promedio(f) * 10}%"></b></span><span class="detalle">Puesto ${I.puestosDe(p, e)[j]}</span></button></li>`;
        }).join("")}</ul></section>
      <section class="tarjeta"><header><h2>${I.nombre(pilar)}</h2><p class="nota">Indicadores del pilar</p></header>
        <div class="tabla-marco" tabindex="0" role="region" aria-label="Indicadores de ${I.nombre(pilar)}"><table class="tabla-indicadores"><thead><tr><th scope="col">Indicador</th><th scope="col" class="num">Valor</th><th scope="col">Puntaje</th><th scope="col" class="num">Puesto</th><th scope="col" class="col-chispa">Desde ${D.ediciones[0]}</th></tr></thead><tbody>${I.indicadoresDe(pilar).map((i) => {
          const q = I.fila(i.c, "puntaje", e)[j];
          return `<tr data-k="${i.c}"><th scope="row"><a href="${esc(direccion("panorama", { d: i.c }))}">${esc(i.n)}</a></th><td class="num">${formatoDe(i.c, "valor")(I.fila(i.c, "valor", e)[j])}</td><td><span class="puntaje"><span class="barra-dato"><i style="width:${(q ?? 0) * 10}%"></i></span><span class="valor">${numero(q, 1)}</span></span></td><td class="num">${I.puestosDe(i.c, e)[j] ?? "s. d."}</td><td class="col-chispa">${chispa(I.serie(i.c, "puntaje", r), { limites: [0, 10] })}</td></tr>`;
        }).join("")}</tbody></table></div>${avisoEscala(pilar)}</section>
    </div>
    <div class="rejilla-tres">
      <section class="tarjeta"><header><h2>Puesto en el índice general</h2></header>${figura("puestos", (c) => dibujarLineas(c, {
        ediciones: D.ediciones, rango: [1, TOTAL], invertir: true, marcasY: [1, 5, 10, 15, 20, 25].filter((v) => v <= TOTAL), formato: (v) => numero(v, 0),
        series: D.regiones.map((x, i) => ({ id: x.c, n: x.n, v: D.ediciones.map((ed) => I.puestosDe("GEN", ed)[i]), tipo: x.c === r ? "elegida" : "fondo", color: x.c === r ? COLORES[0] : undefined })),
      }), `Puesto de ${regionDe(r).n} por edición`)}</section>
      <section class="tarjeta" data-ayuda="extremos"><header><h2>Indicadores con mejor puesto</h2></header>${listaBreve(porPuesto.slice(0, 5), (c) => direccion("panorama", c))}<header class="es-segundo"><h2>Indicadores con peor puesto</h2></header>${listaBreve(porPuesto.slice(-5).reverse(), (c) => direccion("panorama", c))}</section>
      <section class="tarjeta" data-ayuda="similares"><header><h2>Regiones con un perfil similar</h2><p class="nota">Barras: puntaje de los seis pilares</p></header><ul class="lista-similares">${[{ r, distancia: 0 }, ...I.similares(e, r)].map((x) => `<li data-k="${x.r}"><button type="button" data-h="${esc(aqui({ r: x.r }))}" aria-pressed="${x.r === r}">${huella(I.pilares.map((p) => I.fila(p, "puntaje", e)[I.region(x.r)]), { alto: 26, barra: 5 })}<span class="nombre">${esc(regionDe(x.r).n)}</span><span class="detalle">${x.r === r ? "Región elegida" : `Distancia ${numero(x.distancia, 2)}`}</span></button></li>`).join("")}</ul>
        <p class="nota">Distancia: diferencia típica por pilar, en puntos.</p></section>
    </div>${PIE}`;
}

// Comparación -----------------------------------------------------------------------

const agregar = (rs, r) => { const l = (rs ?? "").split(",").filter(Boolean); return (l.includes(r) ? l : [...l.slice(-(COLORES.length - 1)), r]).join(","); };

function comparacion() {
  const { e, d } = Q, rs = Q.rs.split(",").filter(Boolean), pilar = I.pilarDe(d);
  const elegidas = rs.map((r, i) => ({ r, id: r, n: regionDe(r).n, color: COLORES[i] }));
  const filas = pilar === "GEN" ? [{ c: "GEN", n: "Puntaje general" }, ...D.pilares] : [{ c: pilar, n: "Puntaje del pilar" }, ...I.indicadoresDe(pilar)];
  const lleno = rs.length >= COLORES.length;
  globoDeRegion = (c) => [regionDe(c).n, `${I.nombre(pilar)}|${numero(I.fila(pilar, "puntaje", e)[I.region(c)], 2)}`];
  const faltan = D.regiones.filter((x) => !rs.includes(x.c));

  return `<div class="barra" data-ayuda="regiones"><ul class="fichas">${elegidas.map((x) => `<li data-k="${x.r}"><span class="ficha-region"><i style="background:${x.color}"></i>${esc(x.n)}<button type="button" data-h="${esc(aqui({ rs: rs.filter((y) => y !== x.r).join(",") || "-" }))}" data-reemplazar aria-label="Quitar ${esc(x.n)}">${icono("cerrar", 14)}</button></span></li>`).join("")}</ul>
      <label class="campo"><span>Agregar región</span><select data-agregar${lleno ? ` disabled title="El máximo es de ${COLORES.length} regiones"` : ""}><option value="">${lleno ? `Máximo de ${COLORES.length} regiones` : "Elegir"}</option>${opciones(faltan.map((x) => [x.c, x.n]), "")}</select></label></div>
    ${!rs.length ? `<section class="tarjeta"><div class="vacio"><p>No hay regiones elegidas.</p><button type="button" class="boton es-principal" data-h="${esc(aqui({ rs: rsInicial() }))}">Comparar los tres primeros puestos</button></div></section>` : `
    <div class="rejilla-dos">
      <section class="tarjeta" data-ayuda="perfil"><header><h2>Puntaje por pilar</h2><p class="nota">Línea gris: rango de las 25 regiones. Marca vertical: promedio</p></header>
        ${figura("perfil", (c) => dibujarPerfil(c, { grupos: elegidas, filas: D.pilares.map((p) => { const f = I.fila(p.c, "puntaje", e), [min, max] = extremos(f); return { id: p.c, n: p.n, min, max, promedio: I.promedio(f), puntos: rs.map((r) => f[I.region(r)]) }; }) }), "Puntaje por pilar de las regiones elegidas. La tabla contiene los mismos datos.")}</section>
      <section class="tarjeta"><header><h2>Evolución</h2><p class="nota">${pilar === "GEN" ? "Puntaje general" : esc(I.nombre(pilar))}</p></header>
        ${figura("evolucion", (c) => dibujarLineas(c, evolucion(pilar, "puntaje", elegidas, { fondo: false, w: c.w })), "Evolución del puntaje de las regiones elegidas")}</section>
    </div>
    <section class="tarjeta" data-ayuda="detalle"><header><h2>Detalle</h2></header><div class="barra es-interna">${pestanas("d", pilar)}${pilar === "GEN" ? "" : segmentado("Medida", "m", Q.m, [["puntaje", "Puntaje"], ["valor", "Valor"]])}</div>${avisoEscala(pilar)}
      <div class="tabla-marco" tabindex="0" role="region" aria-label="Tabla de la comparación"><table class="tabla-comparacion"><thead><tr><th scope="col">${pilar === "GEN" ? "Pilar" : "Indicador"}</th>${elegidas.map((x) => `<th scope="col" class="num"><span class="con-color"><i style="background:${x.color}"></i>${esc(x.n)}</span></th>`).join("")}<th scope="col" class="num">Promedio de regiones</th></tr></thead><tbody>
        ${filas.map((f, n) => { const m = medidaDe(f.c), ft = formatoDe(f.c, m), v = I.fila(f.c, m, e), q = I.fila(f.c, "puntaje", e), mejor = Math.max(...rs.map((r) => q[I.region(r)] ?? -1)); return `<tr data-k="${f.c}"${n ? "" : ' class="es-total"'}><th scope="row">${esc(f.n)}</th>${rs.map((r) => { const k = I.region(r); return `<td class="num${rs.length > 1 && conDato(q[k]) && q[k] >= mejor - MARGEN ? " es-mejor" : ""}">${ft(v[k])}<span class="detalle">${conDato(q[k]) ? `Puesto ${I.puestos(q)[k]}` : ""}</span></td>`; }).join("")}<td class="num">${ft(I.promedio(v))}</td></tr>`; }).join("")}
      </tbody></table></div><p class="nota">En negrita, el puntaje más alto de cada fila.</p></section>`}${PIE}`;
}

// Relación --------------------------------------------------------------------------

function relacion() {
  const { e, x, y, r, g } = Q, medida = (c) => (I.esIndicador(c) ? "valor" : "puntaje");
  const [vx, vy] = [I.fila(x, medida(x), e), I.fila(y, medida(y), e)];
  const grupo = g ? D.grupos[g] : null, usar = (v) => v.map((k, i) => (!grupo || grupo.includes(D.regiones[i].c) ? k : null));
  const cor = I.relacion(usar(vx), usar(vy)), [fx, fy] = [formatoDe(x, medida(x)), formatoDe(y, medida(y))];
  const j = I.region(r), hay = cor.n > 0;
  const eje = (c) => (I.esIndicador(c) ? `${I.nombre(c)} (${I.indicador(c).u})` : `${I.nombre(c)} (puntaje de 0 a 10)`);
  globoDeRegion = (c) => { const i = I.region(c); return [D.regiones[i].n, `${I.nombre(x)}|${fx(vx[i])}`, `${I.nombre(y)}|${fy(vy[i])}`]; };
  const falta = [x, y].find((c) => !I.fila(c, medida(c), e).some(conDato));

  return `<div class="barra" data-ayuda="ejes">${selector("Eje horizontal", "x", opcionesDato(x), "es-ancho")}<button type="button" class="boton es-icono" data-h="${esc(aqui({ x: y, y: x }))}" aria-label="Intercambiar los ejes" title="Intercambiar los ejes">${icono("cambiar", 18)}</button>${selector("Eje vertical", "y", opcionesDato(y), "es-ancho")}
      ${selector("Regiones", "g", opcionesGrupo(g), "al-final")}</div>
    <div class="rejilla-relacion">
      <section class="tarjeta"><header class="es-ejes"><h2>${esc(I.nombre(y))}</h2><p class="nota">${I.esIndicador(y) ? esc(I.indicador(y).u) : "Puntaje de 0 a 10"}</p></header>
        ${hay ? figura("dispersion", (c) => dibujarDispersion(c, { puntos: D.regiones.map((q, i) => ({ r: q.c, n: q.n, x: vx[i], y: vy[i] })), elegida: r, apagadas: grupo ? D.regiones.map((q) => q.c).filter((q) => !grupo.includes(q)) : [], ejeX: eje(x), recta: cor.r === null ? null : cor }), `Relación entre ${I.nombre(x)} y ${I.nombre(y)}`) : sinDatos(falta, e)}</section>
      <aside class="tarjeta"><header><h2>Correlación</h2></header>
        <dl class="par">${cifra("Pearson", cor.r === null ? "s. d." : numero(cor.r, 2), "", "es-principal")}${cifra("Regiones con dato", cor.n, "", "es-principal")}</dl>
        ${cor.r === null ? "" : `<div class="eje-correlacion" aria-hidden="true"><i style="left:${(Math.min(0, cor.r) + 1) * 50}%;width:${Math.abs(cor.r) * 50}%"></i><span>-1</span><span>0</span><span>1</span></div>`}
        <p class="nota">Va de -1 a 1. Describe la asociación entre regiones y no indica una causa.</p>
        <h3>${esc(D.regiones[j].n)}</h3><dl class="lineas-dato"><div><dt>${esc(I.nombre(x))}</dt><dd>${fx(vx[j])}</dd></div><div><dt>${esc(I.nombre(y))}</dt><dd>${fy(vy[j])}</dd></div></dl>
        <h3>Indicadores más asociados con "${esc(I.nombre(y))}"</h3><ul class="lista-breve es-relacion">${asociados(y, usar, e).map((a) => `<li><button type="button" data-h="${esc(aqui({ x: a.c }))}" aria-pressed="${a.c === x}"><span class="nombre">${esc(I.nombre(a.c))}</span><span class="cifra-puesto">${numero(a.r, 2)}</span></button></li>`).join("")}</ul></aside>
    </div>${PIE}`;
}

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

  return `<div class="barra">${selectorRegion()}${pestanas("d", pilar, { general: false })}</div>
    <div class="rejilla-simulador">
      <section class="tarjeta" data-ayuda="controles"><header><h2>${I.nombre(pilar)}</h2><p class="nota">Valor de cada indicador en ${esc(regionDe(r).n)}, edición ${e}</p></header>${avisoEscala(pilar)}
        <ul class="controles">${I.indicadoresDe(pilar).map((i) => {
          const k = control(i.c);
          if (!k) return `<li data-k="${i.c}"><span class="nombre">${esc(i.n)}</span><p class="nota">Sin dato de ${esc(regionDe(r).n)} en la edición ${e}</p></li>`;
          const v = cambios[i.c] ?? k.actual, x = de(i.c), q = x?.luego ?? I.fila(i.c, "puntaje", e)[j], pos = (k.actual - k.min) / (k.max - k.min);
          return `<li data-k="${i.c}"${x ? ' class="es-cambiado"' : ""}><label class="nombre" for="n-${i.c}">${esc(i.n)}</label>
            <div class="deslizador" style="--actual:${pos.toFixed(4)}"><input type="range" data-s="${i.c}" min="${k.min}" max="${k.max}" step="${k.paso}" value="${Number(v.toFixed(k.d))}" aria-label="${esc(i.n)}"></div>
            <span class="entrada"><input type="number" id="n-${i.c}" data-s="${i.c}" step="${k.paso}" value="${Number(v.toFixed(k.d))}"><span>${unidadBreve(i.u).trim()}</span></span>
            <span class="efecto"><span>Actual ${formatoDe(i.c, "valor")(k.actual)}</span><span>Puntaje ${x ? `${numero(x.antes, 1)} a <b>${numero(q, 1)}</b>` : numero(q, 1)}</span></span>
            <button type="button" class="boton es-icono es-plano" data-quitar="${i.c}" ${x ? "" : 'disabled title="El valor no ha cambiado"'} aria-label="Restablecer ${esc(i.n)}">${icono("volver", 16)}</button></li>`;
        }).join("")}</ul></section>
      <aside class="tarjeta resultado" data-ayuda="resultado"><header><h2>Resultado</h2><button type="button" class="boton es-plano" data-h="${esc(aqui({ s: "" }))}" ${n ? "" : 'disabled title="No hay cambios"'}>Restablecer todo</button></header>
        <dl class="par">${cifra("Puntaje general", numero(general.luego, 2), n ? `${conSigno(delta, 2)} respecto de ${numero(general.antes, 2)}` : "Sin cambios", "es-principal")}${cifra("Puesto", `${general.puestoLuego}<small> de ${TOTAL}</small>`, n ? (general.puestoLuego === general.puestoAntes ? "Mismo puesto" : `Antes ${general.puestoAntes}`) : "Sin cambios", "es-principal")}</dl>
        <h3>Posición entre las regiones</h3>
        ${figura("eje", (c) => dibujarEje(c, { puntajes, j, luego: general.luego }), "Puntaje general de las 25 regiones y posición simulada")}
        <h3>Pilares</h3><ul class="pilares-breves es-estatica">${I.pilares.map((p) => { const x = de(p), v = x?.luego ?? I.fila(p, "puntaje", e)[j]; return `<li><button type="button" data-h="${esc(aqui({ d: p }))}" aria-pressed="${p === pilar}">${icono(p, 18)}<span class="nombre">${I.nombre(p)}</span><span class="valor${x ? " es-cambiado" : ""}">${x ? `${numero(x.antes, 2)} a ` : ""}${numero(v, 2)}</span><span class="barra-dato es-fina"><i style="width:${v * 10}%"></i>${x ? `<b style="left:${x.antes * 10}%"></b>` : ""}</span></button></li>`; }).join("")}</ul>
        <p class="nota">Los demás indicadores y las otras regiones se mantienen con los datos publicados. No es una predicción.</p></aside>
    </div>${PIE}`;
}

function dibujarEje({ w, h }, { puntajes, j, luego }) {
  const [min, max] = extremos([...puntajes, luego]), x = (v) => 10 + ((v - min) / (max - min || 1)) * (w - 20), y = h / 2 - 6;
  const puntos = puntajes.map((v, i) => (i === j ? "" : `<circle data-k="${D.regiones[i].c}" data-r="${D.regiones[i].c}" class="punto-eje" cx="${x(v)}" cy="${y}" r="5"/>`)).join("");
  return svg(w, h, `<line class="cuadricula" x1="10" x2="${w - 10}" y1="${y}" y2="${y}"/>${puntos}<circle class="punto-antes" cx="${x(puntajes[j])}" cy="${y}" r="6"/><circle data-k="sim" data-r="${D.regiones[j].c}" class="punto-luego" cx="${x(luego)}" cy="${y}" r="7"/><text class="eje" x="10" y="${h - 2}">${numero(min, 2)}</text><text class="eje" x="${w - 10}" y="${h - 2}" text-anchor="end">${numero(max, 2)}</text>`);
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
  return `<div class="barra">${pestanas("d", pilar)}${pilar === "GEN" ? "" : segmentado("Medida", "m", Q.m, [["puntaje", "Puntaje"], ["valor", "Valor"]])}<button type="button" class="boton es-principal al-final" data-accion="csv">${icono("descargar", 18)}Descargar CSV</button></div>
    ${avisoEscala(pilar)}
    <section class="tarjeta es-tabla"><div class="tabla-marco" tabindex="0" role="region" aria-label="Tabla de datos"><table class="tabla-datos"><thead><tr><th scope="col" aria-sort="${o ? "none" : "ascending"}"><button type="button" data-h="${esc(aqui({ o: "" }))}" data-reemplazar>Región</button></th>${columnas.map((c) => cab(c.c, c.n)).join("")}</tr></thead>
      <tbody>${filas.map((i) => `<tr data-k="${D.regiones[i].c}"${D.regiones[i].c === r ? ' class="es-elegida"' : ""}><th scope="row"><a href="${esc(direccion("region", { r: D.regiones[i].c }))}">${esc(D.regiones[i].n)}</a></th>${columnas.map((c) => `<td class="num"><span style="--fuerza:${conDato(c.q[i]) ? (c.q[i] * 3.2).toFixed(0) : 0}%">${c.f(c.v[i])}</span></td>`).join("")}</tr>`).join("")}</tbody>
      <tfoot><tr><th scope="row">Promedio</th>${columnas.map((c) => `<td class="num"><span>${c.f(I.promedio(c.v))}</span></td>`).join("")}</tr></tfoot></table></div></section>
    <p class="nota">El fondo es más intenso cuanto mayor es el puntaje. El promedio es simple, sin ponderar por población.</p>${PIE}`;
}

function csv() {
  const columnas = columnasDatos(), campo = (t) => (/[",\n]/.test(t) ? `"${t.replace(/"/g, '""')}"` : t);
  const cab = ["edicion", "codigo_region", "region", ...columnas.map((c) => (I.esIndicador(c.c) ? `${c.c} ${c.n}` : c.n))];
  const filas = D.regiones.map((r, i) => [Q.e, r.c, r.n, ...columnas.map((c) => c.v[i] ?? "")]);
  return "\ufeff" + [cab, ...filas].map((f) => f.map((x) => campo(String(x))).join(",")).join("\r\n");
}

// Código de R que produce lo mismo con el paquete ------------------------------------------

function codigoR() {
  const periodo = `${D.ediciones[0]}:${EDICION}`;
  const { p, e, d, r, x, y } = Q, m = medidaDe(d), pilar = I.pilarDe(d), n = (c) => `"${regionDe(c).n}"`;
  const regiones = Q.g && p !== "datos" ? `, regiones = "${Q.g}"` : "";
  if (p === "panorama") {
    if (d === "GEN") return [`general_mapa(${e}${regiones})`, `general_barras(${e}${regiones})`, `general_puestos(${periodo}, resaltar = ${n(r)})`];
    if (!I.esIndicador(d)) return [`general_barras(${e}, pilar = "${d}"${regiones})`, `general_puestos(${periodo}, pilar = "${d}", resaltar = ${n(r)})`];
    const f = m === "valor" ? "valor" : "indc";
    return [`${f}_mapa(${e}, "${d}"${regiones})`, `${f}_barras(${e}, indicador = "${d}"${regiones})`, `${f}_largo(${periodo}, pilar = "${pilar}", indicadores = "${d}", regiones = ${n(r)})`];
  }
  if (p === "region") return [`ficha_region(${n(r)}, ${e})`, `informe_region(${n(r)}, ${e})`, `regiones_similares(${n(r)}, ${e})`];
  if (p === "comparacion") {
    const rs = `c(${Q.rs.split(",").filter(Boolean).map(n).join(", ")})`;
    return Q.rs ? [`general_radar(${e}, regiones = ${rs})`, `general_largo(${periodo}, regiones = ${rs})`, ...(pilar === "GEN" ? [] : [`${Q.m === "valor" ? "valor" : "indc"}_tabla(${e}, "${pilar}", regiones = ${rs})`])] : ["catalogo_region()"];
  }
  if (p === "relacion") return I.esIndicador(x) && I.esIndicador(y) ? [`bivalor_dispersion(${e}, "${x}", "${y}"${regiones})`] : [`general_tabla(${e}${regiones})`];
  if (p === "simulador") {
    const c = Object.entries(leerCambios(Q.s)).filter(([k]) => control(k));
    return c.length ? [`simular_puntaje(${e}, ${n(r)}, c(${c.map(([k, v]) => `${k} = ${v}`).join(", ")}))`] : [`escala_indicadores(${e})`];
  }
  return [pilar === "GEN" ? `general_tabla(${e})` : `${Q.m === "valor" ? "valor" : "indc"}_tabla(${e}, "${pilar}")`];
}
