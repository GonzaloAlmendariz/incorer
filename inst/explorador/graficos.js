// Gráficos en SVG. Cada función devuelve el dibujo para el ancho y el alto reales
// de su marco, de modo que la letra mantiene su tamaño.

const TONOS = ["#cfe0dc", "#9fc4bf", "#5d9c97", "#3e807d", "#1f6564"]; // de menor a mayor
const SIN_DATO = "#eceeed";
const COLORES = ["#c22f12", "#2f8a86", "#d39a12", "#3c4390", "#6d2147"]; // regiones comparadas
const COLOR_BAJO = "#a86400"; // regiones con menor puntaje, en las brechas
const COLOR_ALTO = "#10474a"; // regiones con mayor puntaje, en las brechas

const rgb = (hex) => [1, 3, 5].map((i) => parseInt(hex.slice(i, i + 2), 16));
function tono(valor, [min, max]) {
  if (valor === null) return SIN_DATO;
  const t = max > min ? Math.max(0, Math.min(1, (valor - min) / (max - min))) : 0.5;
  const i = Math.min(TONOS.length - 2, Math.floor(t * (TONOS.length - 1)));
  const f = t * (TONOS.length - 1) - i;
  const [a, b] = [rgb(TONOS[i]), rgb(TONOS[i + 1])];
  return `rgb(${a.map((x, k) => Math.round(x + (b[k] - x) * f)).join(",")})`;
}
function tintaSobre(color) {
  const c = color.startsWith("#") ? rgb(color) : color.match(/\d+/g).map(Number);
  const luz = c.map((x) => ((x /= 255) <= 0.03928 ? x / 12.92 : ((x + 0.055) / 1.055) ** 2.4));
  return 0.2126 * luz[0] + 0.7152 * luz[1] + 0.0722 * luz[2] > 0.2 ? "#13201f" : "#ffffff";
}

const esc = (t) => String(t).replace(/[&<>"]/g, (c) => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);
const extremos = (valores) => {
  const v = valores.filter((x) => x !== null && x !== undefined);
  return v.length ? [Math.min(...v), Math.max(...v)] : [0, 1];
};

const regla = document.createElement("canvas").getContext("2d");
function anchoTexto(texto, px = 12, peso = 500) {
  regla.font = `${peso} ${px}px Archivo, system-ui, sans-serif`;
  return regla.measureText(texto).width;
}

// Marcas redondas para un eje
function marcas([min, max], n) {
  const paso0 = (max - min) / n || 1;
  const base = 10 ** Math.floor(Math.log10(paso0));
  const paso = [1, 2, 2.5, 5, 10].map((k) => k * base).find((k) => k >= paso0 * 0.85);
  const salida = [];
  for (let v = Math.ceil(min / paso - 1e-9) * paso; v <= max + paso * 1e-9; v += paso) salida.push(Number(v.toFixed(10)));
  return { paso, valores: salida, d: Math.max(0, -Math.floor(Math.log10(paso) + 1e-9) + (/25/.test(String(paso)) && paso < 10 ? 1 : 0)) };
}

// Separa rótulos que se pisan, sin sacarlos del marco
function repartir(rotulos, alto, min, max) {
  const r = [...rotulos].sort((a, b) => a.y - b.y);
  r.forEach((x, i) => { x.y = Math.max(x.y, i ? r[i - 1].y + alto : min); });
  for (let i = r.length - 1; i >= 0; i--) r[i].y = Math.min(r[i].y, i === r.length - 1 ? max : r[i + 1].y - alto);
  return r;
}

// Igual que repartir(), pero cada grupo de rótulos queda centrado sobre sus datos
function centrar(xs, paso, min, max) {
  const grupos = [];
  xs.map((x, i) => ({ x, i })).sort((a, b) => a.x - b.x).forEach(({ x, i }) => {
    let g = { is: [i], centro: x };
    while (grupos.length) {
      const q = grupos.at(-1), n = q.is.length, m = g.is.length;
      if (g.centro - q.centro >= (paso * (n + m)) / 2) break;
      grupos.pop();
      g = { is: [...q.is, ...g.is], centro: (q.centro * n + g.centro * m) / (n + m) };
    }
    const medio = (paso * (g.is.length - 1)) / 2;
    g.centro = Math.max(min + medio, Math.min(max - medio, g.centro));
    grupos.push(g);
  });
  const salida = [];
  grupos.forEach((g) => g.is.forEach((i, k) => { salida[i] = g.centro + (k - (g.is.length - 1) / 2) * paso; }));
  return salida;
}

const svg = (w, h, contenido, clase = "") =>
  `<svg class="${clase}" width="${w}" height="${h}" viewBox="0 0 ${w} ${h}" aria-hidden="true">${contenido}</svg>`;

// Regla de 0 a 10: un trazo fino por cada puntaje, la marca del promedio y, encima, el trazo
// de la región elegida. Muestra a la vez el puntaje y su posición respecto de los demás.
const trazosDe = (valores) => valores.filter((v) => v !== null && v !== undefined).map((v) => `M${(v * 10).toFixed(1)} 0V10`).join("");
const regla10 = (valores, elegido, { promedio = null, clase = "" } = {}) =>
  `<span class="regla ${clase}"><svg viewBox="0 0 100 10" preserveAspectRatio="none" aria-hidden="true"><path d="${trazosDe(valores)}"/></svg>${promedio === null ? "" : `<b style="left:${promedio * 10}%"></b>`}${elegido === null || elegido === undefined ? "" : `<i style="left:${elegido * 10}%"></i>`}</span>`;

// Puesto de una región entre las demás: la misma regla, ampliada al tramo que ocupan y con sus nombres
function dibujarPosicion({ w, h }, { puntajes, regiones, elegida, promedio }) {
  const [a, b] = extremos(puntajes), [min, max] = [Math.floor(a), Math.ceil(b)], x = (v) => 1 + ((v - min) / (max - min || 1)) * (w - 2);
  const y1 = h - 24, y0 = 46, todas = w > 900;
  const filas = puntajes.map((v, i) => ({ r: regiones[i], v, cx: x(v) })).filter((f) => f.v !== null);
  const extremas = filas.filter((f) => f.v === a || f.v === b).map((f) => f.r.c);
  const conNombre = filas.filter((f) => todas || f.r.c === elegida || extremas.includes(f.r.c));
  const lugares = centrar(conNombre.map((f) => f.cx), todas ? 34 : 76, todas ? 16 : 30, w - (todas ? 16 : 30)), rotulos = conNombre.map((f, i) => ({ f, y: lugares[i] }));
  let s = `<line class="base" x1="0" x2="${w}" y1="${y1}" y2="${y1}"/>`;
  for (let v = min; v <= max; v++) s += `<line class="base" x1="${x(v)}" x2="${x(v)}" y1="${y1}" y2="${y1 + 5}"/>${Math.abs(x(v) - x(promedio)) < 56 ? "" : `<text class="eje" x="${x(v)}" y="${h - 4}" text-anchor="${v === min ? "start" : v === max ? "end" : "middle"}">${v}</text>`}`;
  s += `<path class="promedio-regla" d="M${x(promedio)} ${y1}V${y1 + 9}"/><text class="eje" x="${x(promedio)}" y="${h - 4}" text-anchor="middle">Promedio ${numero(promedio, 2)}</text>`;
  s += filas.map((f) => {
    const t = rotulos.find((q) => q.f === f), es = f.r.c === elegida;
    return `<g data-k="${f.r.c}" data-r="${f.r.c}" class="trazo-region${es ? " es-elegida" : ""}"><rect x="${f.cx - 5}" y="${y0 - 6}" width="10" height="${y1 - y0 + 6}" fill="transparent"/><path d="M${f.cx} ${y1}V${es ? y0 - 6 : y0 + 14}"/>${t ? `<path class="guia" d="M${f.cx} ${es ? y0 - 6 : y0 + 14}V${y0 - 8}L${t.y} ${y0 - 22}"/><text x="${t.y}" y="${y0 - 27}" text-anchor="middle">${todas ? f.r.c : esc(f.r.n)}</text>` : ""}</g>`;
  }).join("");
  return svg(w, h, s, "posicion");
}

// Marca de IncoreR: el mapa del Perú con un cuadro del mismo tamaño por región.
const LOGO = `<svg class="cuadros" width="32" height="32" viewBox="0 0 64 64" aria-hidden="true"><path fill="#13201f" d="M6.65 2.35h7.7v7.7h-7.7zM23.85 2.35h7.7v7.7h-7.7zM32.45 2.35h7.7v7.7h-7.7zM6.65 10.95h7.7v7.7h-7.7zM15.25 10.95h7.7v7.7h-7.7zM23.85 10.95h7.7v7.7h-7.7zM32.45 10.95h7.7v7.7h-7.7zM6.65 19.55h7.7v7.7h-7.7zM15.25 19.55h7.7v7.7h-7.7zM23.85 19.55h7.7v7.7h-7.7zM15.25 28.15h7.7v7.7h-7.7zM23.85 28.15h7.7v7.7h-7.7zM32.45 28.15h7.7v7.7h-7.7zM15.25 36.75h7.7v7.7h-7.7zM23.85 36.75h7.7v7.7h-7.7zM32.45 36.75h7.7v7.7h-7.7zM49.65 36.75h7.7v7.7h-7.7zM23.85 45.35h7.7v7.7h-7.7zM32.45 45.35h7.7v7.7h-7.7zM41.05 45.35h7.7v7.7h-7.7zM49.65 45.35h7.7v7.7h-7.7zM32.45 53.95h7.7v7.7h-7.7zM41.05 53.95h7.7v7.7h-7.7zM49.65 53.95h7.7v7.7h-7.7z"/><path fill="#c22f12" d="M41.05 36.75h7.7v7.7h-7.7z"/></svg>`;

function chispa(valores, { w = 84, h = 24, limites } = {}) {
  const [min, max] = limites ?? extremos(valores);
  const x = (i) => 3 + (i / Math.max(1, valores.length - 1)) * (w - 6);
  const y = (v) => h - 4 - ((v - min) / (max - min || 1)) * (h - 8);
  const puntos = valores.map((v, i) => (v === null ? null : [x(i), y(v)]));
  const fin = puntos.at(-1);
  return svg(w, h, `<path class="chispa" d="${trazo(puntos)}"/>${fin ? `<circle class="chispa-fin" cx="${fin[0]}" cy="${fin[1]}" r="2.5"/>` : ""}`);
}

function trazo(puntos) {
  let d = "", abierto = false;
  for (const p of puntos) {
    if (!p) { abierto = false; continue; }
    d += `${abierto ? "L" : "M"}${p[0].toFixed(1)} ${p[1].toFixed(1)}`;
    abierto = true;
  }
  return d;
}

// Regiones costeras o angostas: el código va en el mar, unido con una línea
const EN_EL_MAR = { TUM: [-44, -14], LAM: [-54, 16], LAL: [-50, 12], LIMPR: [-70, 16], "LIM*": [-50, -8], MOQ: [-64, 26], TAC: [-36, 40] };
const EN_EL_MAR_CHICO = { ICA: [-38, 8], ANC: [-40, 6] }; // no caben en un mapa pequeño

function dibujarMapa({ w, h }, { valores, limites, elegida, apagadas = [], codigos = true, regiones, mapa }) {
  const margen = codigos ? 14 : 2;
  const k = Math.min((w - margen * 2) / mapa.ancho, (h - margen * 2) / mapa.alto);
  const dx = (w - mapa.ancho * k) / 2, dy = (h - mapa.alto * k) / 2;
  const atenuada = (r) => apagadas.includes(r);
  const lista = regiones.map((r, i) => i).sort((a, b) => (regiones[a].c === elegida) - (regiones[b].c === elegida));
  const areas = lista.map((i) => {
    const r = regiones[i].c;
    return `<path data-k="${r}" data-r="${r}" class="area${r === elegida ? " es-elegida" : ""}${atenuada(r) ? " es-atenuada" : ""}" fill="${tono(valores[i], limites)}" d="${mapa.trazos[i]}"/>`;
  }).join("");
  const textos = !codigos ? "" : regiones.map((r, i) => {
    const x = mapa.x[i] * k + dx, y = mapa.y[i] * k + dy, mar = EN_EL_MAR[r.c] ?? (mapa.alto * k < 440 ? EN_EL_MAR_CHICO[r.c] : null);
    const clase = `codigo${atenuada(r.c) ? " es-atenuada" : ""}`;
    if (!mar) return `<text data-k="t${r.c}" class="${clase}" x="${x}" y="${y + 4}" fill="${atenuada(r.c) ? "#41514f" : tintaSobre(tono(valores[i], limites))}">${r.c}</text>`;
    const [mx, my] = [Math.max(16, x + mar[0]), Math.min(h - 6, Math.max(12, y + mar[1]))];
    return `<g data-k="t${r.c}" class="${clase}"><path class="guia" d="M${x} ${y}L${mx + anchoTexto(r.c) / 2 + 3} ${my}"/><text x="${mx}" y="${my + 4}" fill="#13201f">${r.c}</text></g>`;
  }).join("");
  return svg(w, h, `<g transform="translate(${dx} ${dy}) scale(${k})">${areas}</g><g class="codigos">${textos}</g>`, "mapa");
}

// Series por edición. `series`: [{ id, n, v, tipo: "fondo" | "elegida" | "promedio", color }]
function dibujarLineas({ w, h, marco }, { series, ediciones, rango, formato, invertir = false, marcasY, notas = [], banda }) {
  const visibles = series.filter((s) => s.tipo !== "fondo");
  const rotulo = (s) => `${s.n} ${formato(ultimo(s.v))}`;
  const derecha = Math.min(w * 0.42, Math.max(...visibles.map((s) => anchoTexto(rotulo(s)) + 22), 20));
  const [x0, x1, y0, y1] = [34, w - derecha, 12, h - 26];
  let [min, max] = rango ?? extremos(series.flatMap((s) => s.v));
  if (!rango) { const aire = (max - min || 1) * 0.06; min -= aire; max += aire; }
  const x = (i) => (ediciones.length > 1 ? x0 + 8 + (i / (ediciones.length - 1)) * (x1 - x0 - 16) : (x0 + x1) / 2);
  const y = (v) => { const t = (v - min) / (max - min || 1); return invertir ? y0 + t * (y1 - y0) : y1 - t * (y1 - y0); };
  const eje = marcasY ? { valores: marcasY, d: 0 } : marcas([min, max], h > 260 ? 5 : 3);
  // Años rotulados: un intervalo exacto, para que figuren la primera y la última edición
  const minima = Math.ceil(ediciones.length / Math.max(2, Math.floor((x1 - x0) / 44)));
  const cadencia = Array.from({ length: ediciones.length }, (_, i) => i + 1).find((c) => c >= minima && (ediciones.length - 1) % c === 0) ?? minima;
  let s = eje.valores.map((v) => `<line class="cuadricula" x1="${x0}" x2="${x1}" y1="${y(v)}" y2="${y(v)}"/><text class="eje" x="${x0 - 6}" y="${y(v) + 4}" text-anchor="end">${numero(v, eje.d)}</text>`).join("");
  s += ediciones.map((e, i) => ((ediciones.length - 1 - i) % cadencia ? "" : `<text class="eje" x="${x(i)}" y="${h - 6}" text-anchor="middle">${e}</text>`)).join("");
  const puntosDe = (v) => v.map((q, i) => (q === null ? null : [x(i), y(q)]));
  if (banda) s += `<path class="banda" d="${trazo(puntosDe(banda[0]))}${trazo(puntosDe(banda[1]).reverse()).replace("M", "L")}Z"/>`;
  for (const t of ["fondo", "promedio", "elegida"]) {
    s += series.filter((q) => q.tipo === t).map((q) => {
      const p = puntosDe(q.v);
      const puntos = t === "elegida" ? p.filter(Boolean).map((c) => `<circle cx="${c[0]}" cy="${c[1]}" r="3.5" fill="${q.color}" class="punto-linea"/>`).join("") : "";
      return `<g data-k="${q.id}" class="linea es-${t}"${t === "fondo" ? ` data-r="${q.id}"` : ""}><path d="${trazo(p)}"${q.color ? ` stroke="${q.color}"` : ""}/>${puntos}</g>`;
    }).join("");
  }
  const fin = (q) => q.v.findLastIndex((v) => v !== null);
  const rotulos = repartir(visibles.filter((q) => fin(q) >= 0).map((q) => ({ q, y: y(q.v[fin(q)]) })), 16, y0, y1);
  s += rotulos.map(({ q, y: ry }) => `<g data-k="r${q.id}"><circle cx="${x1 + 6}" cy="${ry}" r="3.5" fill="${q.color ?? "#41514f"}"/><text class="rotulo" x="${x1 + 14}" y="${ry + 4}">${esc(q.n)} <tspan class="cifra">${formato(q.v[fin(q)])}</tspan></text></g>`).join("");
  s += notas.map((n) => { const i = ediciones.indexOf(n); return i < 0 ? "" : `<text class="eje es-nota" x="${x(i)}" y="${y0}" text-anchor="middle">*</text>`; }).join("");
  s += `<line class="cursor" x1="-9" x2="-9" y1="${y0}" y2="${y1}"/><circle class="cursor-punto" cx="-9" cy="-9" r="5"/>`;
  marco.geometria = { x: ediciones.map((_, i) => x(i)), y, series, ediciones, formato, tope: x1, rotulos, y0, y1 };
  return svg(w, h, s, "lineas");
}
const ultimo = (v) => v.findLast((q) => q !== null) ?? null;

// Desplazamiento vertical de los puntos de una fila, para que los que tienen casi el mismo dato
// no se tapen. Cada grupo de puntos queda centrado en la fila.
function apilar(xs, separacion, limite) {
  const orden = xs.map((_, k) => k).filter((k) => xs[k] !== null).sort((a, b) => xs[a] - xs[b]), salida = xs.map(() => 0);
  let grupo = [];
  const cerrar = () => { const paso = Math.min(separacion, (2 * limite) / Math.max(1, grupo.length - 1)); grupo.forEach((k, i) => { salida[k] = (i - (grupo.length - 1) / 2) * paso; }); grupo = []; };
  for (const k of orden) { if (grupo.length && xs[k] - xs[grupo.at(-1)] >= separacion) cerrar(); grupo.push(k); }
  cerrar();
  return salida;
}

// Una fila por pilar: rango de las regiones, promedio y puntos de las comparadas
function dibujarPerfil({ w, h }, { filas, grupos }) {
  const izquierda = Math.min(176, w * 0.42), [x0, x1] = [izquierda, w - 14];
  const x = (v) => x0 + (v / 10) * (x1 - x0);
  const paso = (h - 28) / filas.length;
  let s = [0, 2, 4, 6, 8, 10].map((v) => `<line class="cuadricula" x1="${x(v)}" x2="${x(v)}" y1="0" y2="${h - 24}"/><text class="eje" x="${x(v)}" y="${h - 6}" text-anchor="middle">${v}</text>`).join("");
  s += filas.map((f, i) => {
    const y = paso * (i + 0.5);
    const altura = apilar(f.puntos.map((v) => (v === null ? null : x(v))), 13, paso / 2 - 7);
    const puntos = f.puntos.map((v, k) => (v === null ? "" : `<circle data-k="${grupos[k].id}" data-tip="${esc(`${grupos[k].n}|${f.n}|${numero(v, 2)}`)}" cx="${x(v)}" cy="${y + altura[k]}" r="6" fill="${grupos[k].color}" class="punto-perfil"/>`)).join("");
    return `<g data-k="${f.id}">${iconoEn(f.id, 0, y - 9)}<text class="rotulo" x="25" y="${y + 4}">${esc(f.n)}</text><line class="rango" x1="${x(f.min)}" x2="${x(f.max)}" y1="${y}" y2="${y}"/><line class="promedio" x1="${x(f.promedio)}" x2="${x(f.promedio)}" y1="${y - 13}" y2="${y + 13}"/>${puntos}</g>`;
  }).join("");
  return svg(w, h, s, "perfil");
}

function dibujarDispersion({ w, h }, { puntos, elegida, apagadas, ejeX, ejeY, recta }) {
  const aire = ([a, b]) => { const d = (b - a || 1) * 0.07; return [a - d, b + d]; };
  const [ex, ey] = [aire(extremos(puntos.map((p) => p.x))), aire(extremos(puntos.map((p) => p.y)))];
  const [x0, x1, y0, y1] = [48, w - 14, 12, h - 48];
  const x = (v) => x0 + ((v - ex[0]) / (ex[1] - ex[0])) * (x1 - x0);
  const y = (v) => y1 - ((v - ey[0]) / (ey[1] - ey[0])) * (y1 - y0);
  const [mx, my] = [marcas(ex, w > 600 ? 7 : 4), marcas(ey, 6)];
  let s = mx.valores.map((v) => `<line class="cuadricula" x1="${x(v)}" x2="${x(v)}" y1="${y0}" y2="${y1}"/><text class="eje" x="${x(v)}" y="${y1 + 17}" text-anchor="middle">${numero(v, mx.d)}</text>`).join("");
  s += my.valores.map((v) => `<line class="cuadricula" x1="${x0}" x2="${x1}" y1="${y(v)}" y2="${y(v)}"/><text class="eje" x="${x0 - 8}" y="${y(v) + 4}" text-anchor="end">${numero(v, my.d)}</text>`).join("");
  s += `<text class="eje es-titulo" x="${x1}" y="${h - 6}" text-anchor="end">${esc(recortar(ejeX, x1 - x0))}</text>`;
  if (recta) {
    const f = (v) => recta.origen + recta.pendiente * v;
    s += `<clipPath id="zona"><rect x="${x0}" y="${y0}" width="${x1 - x0}" height="${y1 - y0}"/></clipPath><line class="recta" clip-path="url(#zona)" x1="${x(ex[0])}" y1="${y(f(ex[0]))}" x2="${x(ex[1])}" y2="${y(f(ex[1]))}"/>`;
  }
  const validos = puntos.filter((p) => p.x !== null && p.y !== null).map((p) => ({ ...p, cx: x(p.x), cy: y(p.y) }));
  // Rótulos: primera posición libre alrededor del punto
  const ocupado = validos.map((p) => [p.cx - 6, p.cy - 6, p.cx + 6, p.cy + 6]);
  const choca = (c) => c[0] < x0 || c[2] > x1 || c[1] < y0 || c[3] > y1 || ocupado.some((o) => c[0] < o[2] && c[2] > o[0] && c[1] < o[3] && c[3] > o[1]);
  const orden = [...validos].sort((a, b) => (b.r === elegida) - (a.r === elegida));
  const textos = new Map();
  for (const p of orden) {
    const t = p.r === elegida || w > 640 ? p.n : p.r, tw = anchoTexto(t, 12, p.r === elegida ? 600 : 500);
    const lugares = [[9, -7], [-9 - tw, -7], [-tw / 2, -23], [-tw / 2, 9], [8, -20], [8, 5], [-8 - tw, -20], [-8 - tw, 5]].map(([dx, dy]) => [p.cx + dx, p.cy + dy, p.cx + dx + tw, p.cy + dy + 14]);
    // Sin lugar junto al punto, el rótulo se aleja y una línea los une
    const lejos = [30, 44, 60].flatMap((d) => [[-tw / 2, d], [-tw / 2, -d - 14], [-d - tw, -7], [d, -7], [-d - tw, d * 0.6], [d, d * 0.6]]).map(([dx, dy]) => [p.cx + dx, p.cy + dy, p.cx + dx + tw, p.cy + dy + 14]);
    const cerca = lugares.find((c) => !choca(c)), libre = cerca ?? lejos.find((c) => !choca(c)) ?? (p.r === elegida ? lugares[0] : null);
    if (libre && !cerca) s += `<line class="guia" x1="${p.cx}" y1="${p.cy}" x2="${Math.max(libre[0], Math.min(libre[2], p.cx))}" y2="${Math.max(libre[1], Math.min(libre[3], p.cy))}"/>`;
    if (libre) { ocupado.push(libre); textos.set(p.r, [libre[0], libre[1] + 11, t]); }
  }
  s += validos.sort((a, b) => (a.r === elegida) - (b.r === elegida)).map((p) => {
    const t = textos.get(p.r), clase = `${p.r === elegida ? " es-elegida" : ""}${apagadas.includes(p.r) ? " es-atenuada" : ""}`;
    return `<g data-k="${p.r}" data-r="${p.r}" class="punto${clase}"><circle class="zona" cx="${p.cx}" cy="${p.cy}" r="14"/><circle class="marca-punto" cx="${p.cx}" cy="${p.cy}" r="6"/>${t ? `<text x="${t[0]}" y="${t[1]}">${esc(t[2])}</text>` : ""}</g>`;
  }).join("");
  return svg(w, h, s, "dispersion");
}
function recortar(texto, ancho, px = 12) {
  if (anchoTexto(texto, px) <= ancho) return texto;
  while (texto.length > 4 && anchoTexto(`${texto}…`, px) > ancho) texto = texto.slice(0, -1);
  return `${texto.trimEnd()}…`;
}

// Cambio de cada región entre dos ediciones, de mayor a menor. En un marco angosto van
// los cinco primeros y los cinco últimos, en horizontal y con su nombre.
function dibujarCambios({ w, h }, { filas, elegida, promedio }) {
  const formato = (v) => conSigno(v, 2), clase = (f) => `cambio-region${f.v < 0 ? " es-baja" : ""}${f.r === elegida ? " es-elegida" : ""}`;
  const [min, max] = extremos([0, promedio, ...filas.map((f) => f.v)]);
  if (w < 700) {
    const lista = [...filas.slice(0, 5), null, ...filas.slice(-5)], paso = h / lista.length, x0 = 104, x1 = w - 48;
    const x = (v) => x0 + ((v - min) / (max - min || 1)) * (x1 - x0);
    return svg(w, h, lista.map((f, i) => {
      const y = paso * (i + 0.5);
      if (!f) return `<line class="cuadricula" x1="0" x2="${w}" y1="${y}" y2="${y}"/>`;
      return `<g data-k="${f.r}" data-r="${f.r}" class="${clase(f)}"><rect x="0" y="${y - paso / 2}" width="${w}" height="${paso}" fill="transparent"/><text class="rotulo" x="0" y="${y + 4}">${esc(f.n)}</text><rect class="barra-cambio" x="${Math.min(x(0), x(f.v))}" y="${y - 6}" width="${Math.max(1, Math.abs(x(f.v) - x(0)))}" height="12"/><text class="cifra-cambio" x="${w}" y="${y + 4}" text-anchor="end">${formato(f.v)}</text></g>`;
    }).join(""));
  }
  const lado = Math.ceil(anchoTexto(`Promedio ${formato(promedio)}`)) + 12, paso = (w - lado) / filas.length, conNombre = paso > 54, pie = conNombre ? 38 : 22;
  const [y0, y1] = [18, h - pie - (min < 0 ? 16 : 0)], y = (v) => y1 - ((v - min) / (max - min || 1)) * (y1 - y0), ancho = Math.min(18, paso * 0.5);
  const barras = filas.map((f, i) => {
    const cx = paso * (i + 0.5), alto = Math.max(1, Math.abs(y(f.v) - y(0)));
    const partes = !conNombre ? [f.r] : f.n.length > 11 && f.n.includes(" ") ? [f.n.slice(0, f.n.lastIndexOf(" ")), f.n.slice(f.n.lastIndexOf(" ") + 1)] : [f.n];
    const nombre = partes.map((t, k) => `<text class="codigo-cambio" x="${cx}" y="${h - pie + 17 + k * 14}" text-anchor="middle">${esc(t)}</text>`).join("");
    return `<g data-k="${f.r}" data-r="${f.r}" class="${clase(f)}"><rect x="${cx - paso / 2}" y="0" width="${paso}" height="${h}" fill="transparent"/><rect class="barra-cambio" x="${cx - ancho / 2}" y="${Math.min(y(0), y(f.v))}" width="${ancho}" height="${alto}"/>${paso > 34 ? `<text class="cifra-cambio" x="${cx}" y="${f.v < 0 ? y(f.v) + 15 : y(f.v) - 6}" text-anchor="middle">${formato(f.v)}</text>` : ""}${nombre}</g>`;
  }).join("");
  return svg(w, h, `<line class="cuadricula" x1="0" x2="${w - lado}" y1="${y(0)}" y2="${y(0)}"/><line class="recta" x1="0" x2="${w - lado + 4}" y1="${y(promedio)}" y2="${y(promedio)}"/>${barras}<text class="rotulo" x="${w}" y="${y(promedio) + 4}" text-anchor="end">Promedio <tspan class="cifra">${formato(promedio)}</tspan></text>`);
}

// Una fila por región: la franja va del mejor puesto al más bajo y el punto es el publicado
function dibujarRangos({ w, h }, { filas, elegida, cambiado }) {
  const izquierda = Math.min(130, w * 0.32), derecha = 58, pie = 26, n = filas.length, paso = (h - pie) / n, grosor = Math.min(12, paso * 0.5);
  const x = (v) => izquierda + 10 + ((v - 1) / Math.max(1, n - 1)) * (w - izquierda - derecha - 20);
  const eje = [1, 5, 10, 15, 20, 25].filter((v) => v <= n).map((v) => `<line class="cuadricula" x1="${x(v)}" x2="${x(v)}" y1="0" y2="${h - pie}"/><text class="eje" x="${x(v)}" y="${h - 6}" text-anchor="middle">${v}</text>`).join("");
  return svg(w, h, eje + filas.map((f, i) => {
    const y = paso * (i + 0.5), cx = x(f.nuevo), d = 6;
    return `<g data-k="${f.r}" data-r="${f.r}" class="fila-rango${f.r === elegida ? " es-elegida" : ""}"><rect class="fondo-fila" x="0" y="${y - paso / 2}" width="${w}" height="${paso}"/><text class="rotulo" x="6" y="${y + 4}">${esc(f.n)}</text><rect class="franja" x="${x(f.mejor) - 5}" y="${y - grosor / 2}" width="${x(f.menor) - x(f.mejor) + 10}" height="${grosor}"/><circle class="publicado" cx="${x(f.puesto)}" cy="${y}" r="5"/>${cambiado && f.nuevo !== f.puesto ? `<path class="nuevo" d="M${cx} ${y - d}L${cx + d} ${y}L${cx} ${y + d}L${cx - d} ${y}Z"/>` : ""}<text class="cifra-rango" x="${w - 6}" y="${y + 4}" text-anchor="end">${textoRango(f)}</text></g>`;
  }).join(""), "rangos");
}

// Puesto publicado a la izquierda y puesto con otros pesos a la derecha
function dibujarPendiente({ w, h }, { filas, elegida }) {
  const n = filas.length, arriba = 26, paso = (h - arriba) / n, y = (p) => arriba + paso * (p - 0.5), lado = Math.min(170, w * 0.34), [xa, xb] = [lado, w - lado];
  // Dos regiones empatadas comparten puesto, pero cada una ocupa su propio renglón
  const renglon = (clave) => new Map([...filas].sort((a, b) => a[clave] - b[clave]).map((f, i) => [f.r, y(i + 1)])), [antes, luego] = [renglon("puesto"), renglon("nuevo")];
  const lineas = [...filas].sort((a, b) => (a.r === elegida) - (b.r === elegida) || Math.abs(a.puesto - a.nuevo) - Math.abs(b.puesto - b.nuevo)).map((f) => {
    const d = f.puesto - f.nuevo, clase = `${d > 0 ? " es-alza" : d < 0 ? " es-baja" : ""}${f.r === elegida ? " es-elegida" : ""}`;
    return `<g data-k="${f.r}" data-r="${f.r}" class="pendiente${clase}"><path class="zona" d="M0 ${antes.get(f.r)}H${xa}L${xb} ${luego.get(f.r)}H${w}" stroke-width="${paso}"/><path class="trazo" d="M${xa} ${antes.get(f.r)}L${xb} ${luego.get(f.r)}"/><circle cx="${xa}" cy="${antes.get(f.r)}" r="3.5"/><circle cx="${xb}" cy="${luego.get(f.r)}" r="3.5"/><text class="rotulo" x="${xa - 12}" y="${antes.get(f.r) + 4}" text-anchor="end">${esc(f.n)}<tspan class="cifra" dx="8">${f.puesto}</tspan></text><text class="rotulo" x="${xb + 12}" y="${luego.get(f.r) + 4}"><tspan class="cifra">${f.nuevo}</tspan><tspan dx="8">${esc(f.n)}</tspan></text></g>`;
  }).join("");
  return svg(w, h, `<text class="eje" x="${xa - 12}" y="12" text-anchor="end">Puesto publicado</text><text class="eje" x="${xb + 12}" y="12">${w < 520 ? "Puesto nuevo" : "Con los pesos elegidos"}</text>${lineas}`, "pendiente");
}

// Brecha inicial y final de cada dato, desde cero
function dibujarBrechas({ w, h }, { filas, elegida }) {
  const breve = w < 560, izquierda = breve ? 0 : Math.min(300, w * 0.36), derecha = 58, pie = 26, paso = (h - pie) / filas.length;
  const tope = Math.max(...filas.flatMap((f) => [f.inicio, f.fin]), 1) * 1.04, x = (v) => izquierda + 12 + (v / tope) * (w - izquierda - derecha - 24), m = marcas([0, tope], breve ? 4 : 6);
  const eje = m.valores.map((v) => `<line class="cuadricula" x1="${x(v)}" x2="${x(v)}" y1="0" y2="${h - pie}"/><text class="eje" x="${x(v)}" y="${h - 6}" text-anchor="middle">${numero(v, m.d)}</text>`).join("");
  return svg(w, h, eje + filas.map((f, i) => {
    const y0 = paso * i, y = y0 + paso * (breve ? 0.7 : 0.5), delta = f.fin - f.inicio;
    const nombre = breve ? [f.n] : enRenglones(f.n, izquierda - 16, 12, 500);
    return `<g data-k="${f.c}" data-brecha="${f.c}" class="fila-brecha${f.c === elegida ? " es-elegida" : ""}${delta > 0 ? " es-aumento" : ""}"><rect class="fondo-fila" x="0" y="${y0}" width="${w}" height="${paso}"/>${nombre.map((t, k) => `<text class="rotulo" x="6" y="${breve ? y0 + paso * 0.36 : y + 4 + (k - (nombre.length - 1) / 2) * 14}">${esc(t)}</text>`).join("")}<line class="tramo" x1="${x(f.inicio)}" x2="${x(f.fin)}" y1="${y}" y2="${y}"/><circle class="inicio" cx="${x(f.inicio)}" cy="${y}" r="4.5"/><circle class="fin" cx="${x(f.fin)}" cy="${y}" r="5.5"/><text class="cifra-rango" x="${w - 6}" y="${y + 4}" text-anchor="end">${conSigno(delta, 2)}</text></g>`;
  }).join(""), "brechas");
}

// Aporte de pilares e indicadores a la diferencia entre dos regiones. Solo para la imagen:
// en la pantalla, la tarjeta lleva los mismos datos con enlaces.
function dibujarDiferencia({ w, h }, { a, b, pilares, aFavor, enContra }) {
  const separa = 36, ancho = (w - separa * 2) / 3, alto = 42, inicio = 40, valor = 46;
  const columna = (i, titulo, filas, { rotulo, color, limite, dosLados = false }) => {
    const x0 = i * (ancho + separa), x1 = x0 + rotulo + 12, largo = ancho - rotulo - 12 - valor, eje = dosLados ? x1 + largo / 2 : x1, util = dosLados ? largo / 2 : largo;
    return `<text class="rotulo es-fuerte" x="${x0}" y="16">${esc(titulo)}</text>${filas.length ? "" : `<text class="eje" x="${x0}" y="${inicio + 24}">Ningún indicador</text>`}${filas.map((f, k) => {
      const y = inicio + alto * (k + 0.5), t = (Math.abs(f.v) / limite) * util, nombre = enRenglones(f.n, rotulo, 12, 500);
      return `${nombre.map((q, j) => `<text class="rotulo" x="${x0}" y="${y + 4 + (j - (nombre.length - 1) / 2) * 14}">${esc(q)}</text>`).join("")}<rect x="${f.v < 0 && dosLados ? eje - t : eje}" y="${y - 7}" width="${Math.max(t, 1)}" height="14" rx="2" style="fill:${color(f)}"/><text class="rotulo es-fuerte" x="${x0 + ancho}" y="${y + 4}" text-anchor="end">${numero(Math.abs(f.v), 2)}</text>`;
    }).join("")}${filas.length ? `<line class="cuadricula" x1="${eje}" x2="${eje}" y1="${inicio}" y2="${inicio + alto * filas.length}"/>` : ""}`;
  };
  const maximo = (l) => Math.max(...l.map((f) => Math.abs(f.v)), 0.01), limite = maximo([...aFavor, ...enContra]), signos = new Set(pilares.map((f) => f.v < 0));
  return svg(w, h, columna(0, "Pilares", pilares, { rotulo: 130, limite: maximo(pilares), color: (f) => (f.v < 0 ? b.color : a.color), dosLados: signos.size > 1 })
    + columna(1, `Indicadores a favor de ${a.n}`, aFavor, { rotulo: 216, limite, color: () => a.color }) + columna(2, `Indicadores a favor de ${b.n}`, enContra, { rotulo: 216, limite, color: () => b.color }), "diferencia");
}

