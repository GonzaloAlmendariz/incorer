// Explicación animada de cada pantalla de Análisis, con los datos de la región elegida.
// Cada función devuelve la definición, los pasos y dibujar(c, t), que produce siempre la
// misma imagen para el mismo t: 0 es el inicio y t = 2 es el final del segundo paso.

const MOVIMIENTO = 1100, PAUSA = 1500; // milisegundos de cada paso
const lamina = { p: null, t: 0, hasta: 0, paso: 0, cuadro: 0, espera: 0, vista: false };
const explicadas = new Set(); // al volver a una pantalla, la figura ya está completa
let oculta = false; // se recuerda en el navegador, si lo permite
try { oculta = localStorage.getItem("incorer-explicacion") === "oculta"; } catch {}

const entre = (t, a, b) => { const f = Math.max(0, Math.min(1, (t - a) / (b - a))); return f * f * (3 - 2 * f); };
const turno = (t, desde, i, n) => entre(t, desde + (i / n) * 0.6, desde + (i / n) * 0.6 + 0.4); // uno después de otro
const letra = (x, y, texto, { clase = "", ancla = "start", o = 1 } = {}) => `<text class="${clase}" x="${x.toFixed(1)}" y="${y.toFixed(1)}" text-anchor="${ancla}" opacity="${o.toFixed(2)}">${esc(texto)}</text>`;

const EXPLICACIONES = {
  matriz() {
    const { e, r } = Q, j = I.region(r), orden = I.orden("GEN", e), k = orden.indexOf(j);
    // Cinco regiones repartidas en la lista. La elegida ocupa el lugar de la más cercana.
    const lugares = [0, 0.25, 0.5, 0.75, 1].map((f) => Math.round(f * (TOTAL - 1)));
    lugares[lugares.reduce((m, l, i) => (Math.abs(l - k) < Math.abs(lugares[m] - k) ? i : m), 0)] = k;
    const filas = lugares.map((l) => orden[l]), v = (p, i) => I.fila(p, "puntaje", e)[i], propio = I.pilares.map((p) => v(p, j));
    const [alto, bajo] = [Math.max, Math.min].map((f) => I.pilares[propio.indexOf(f(...propio))]);
    return {
      titulo: "Matriz de puntajes",
      definicion: `Una matriz es una tabla en la que cada cruce de una fila y una columna contiene un dato. Esta reúne los puntajes de las ${TOTAL} regiones.`,
      pasos: ["Cada fila es una región.", "Cada columna es un pilar del índice.", "En el cruce está el puntaje de esa región en ese pilar. A mayor puntaje, color más oscuro.",
        `En la fila de ${regionDe(r).n}, el puntaje más alto está en ${I.nombre(alto)} y el más bajo, en ${I.nombre(bajo)}.`],
      dibujar({ w, h }, t) {
        const breve = w < 520, columnas = breve ? I.pilares.filter((p) => p === alto || p === bajo).concat(I.pilares.filter((p) => p !== alto && p !== bajo)).slice(0, 3).sort((a, b) => I.pilares.indexOf(a) - I.pilares.indexOf(b)) : I.pilares;
        const x0 = breve ? 96 : 124, y0 = 42, paso = (w - x0) / columnas.length, fila = (h - y0) / filas.length;
        const cabeza = columnas.map((p, i) => { const l = enRenglones(I.nombre(p), paso - 6, 13, 500); return l.map((s, m) => letra(x0 + paso * (i + 0.5), y0 - 10 - (l.length - 1 - m) * 15, s, { clase: "rotulo", ancla: "middle", o: 0.35 + 0.65 * turno(t, 1, i, columnas.length) })).join(""); }).join("");
        return cabeza + filas.map((i, n) => {
          const y = y0 + fila * n, propia = i === j, a = turno(t, 0, n, filas.length), fondo = propia ? 1 : 1 - 0.68 * entre(t, 3, 3.5);
          return `<g opacity="${fondo.toFixed(2)}">${letra(0, y + fila / 2 + 4, D.regiones[i].n, { clase: propia ? "ex-elegida" : "rotulo", o: 0.35 + 0.65 * a })}${t < 2 ? `<rect class="ex-banda" x="${x0 + 2}" y="${y + 2}" width="${w - x0 - 4}" height="${fila - 4}" rx="3" opacity="${((0.3 + 0.7 * a) * (1 - entre(t, 1.2, 1.9))).toFixed(2)}"/>` : ""}${columnas.map((p, m) => {
            const color = tono(v(p, i), [0, 10]), c = turno(t, 2, n + m, filas.length + columnas.length), x = x0 + paso * m, extremo = propia && (p === alto || p === bajo);
            return `<rect class="ex-vacia" x="${x + 2}" y="${y + 2}" width="${paso - 4}" height="${fila - 4}" rx="3" opacity="${turno(t, 1, m, columnas.length).toFixed(2)}"/><g opacity="${c.toFixed(2)}"><rect x="${x + 2}" y="${y + 2}" width="${paso - 4}" height="${fila - 4}" rx="3" fill="${color}"/><text class="ex-cifra" x="${x + paso / 2}" y="${y + fila / 2 + 5}" text-anchor="middle" fill="${tintaSobre(color)}">${numero(v(p, i), 1)}</text></g>${extremo ? `<rect class="ex-marco" x="${x + 2}" y="${y + 2}" width="${paso - 4}" height="${fila - 4}" rx="3" opacity="${entre(t, 3.3, 3.8).toFixed(2)}"/>` : ""}`;
          }).join("")}</g>`;
        }).join("");
      },
    };
  },

  relacion() {
    const { e, x, y, r, g } = Q, medida = (c) => (I.esIndicador(c) ? "valor" : "puntaje"), usar = (v) => v.map((k, i) => (!g || D.grupos[g].includes(D.regiones[i].c) ? k : null)), [vx, vy] = [x, y].map((c) => usar(I.fila(c, medida(c), e)));
    const cor = I.relacion(vx, vy), puntos = D.regiones.map((q, i) => ({ i, a: vx[i], b: vy[i] })).filter((q) => conDato(q.a) && conDato(q.b));
    const j = puntos.find((q) => q.i === I.region(r)) ? I.region(r) : puntos[0]?.i;
    if (cor.r === null || j === undefined) return null;
    const [nx, ny] = [I.nombre(x), I.nombre(y)], clara = Math.abs(cor.r) >= 0.3;
    puntos.sort((a, b) => (a.i === j ? -1 : b.i === j ? 1 : a.a - b.a));
    return {
      titulo: "Relación entre dos datos",
      definicion: `Dos datos están relacionados cuando varían juntos: las regiones que tienen más de uno suelen tener también más, o menos, del otro.`,
      pasos: [`Cada punto es una región. ${D.regiones[j].n} tiene ${formatoDe(x, medida(x))(vx[j])} en "${nx}" y ${formatoDe(y, medida(y))(vy[j])} en "${ny}".`,
        "Con todas las regiones se puede observar si los puntos siguen una dirección.",
        clara ? `La línea resume esa dirección: ${cor.r > 0 ? "sube, por lo que los dos datos aumentan juntos" : "baja, por lo que uno disminuye cuando el otro aumenta"}.` : "La línea resume esa dirección. Aquí los puntos están dispersos y no siguen una dirección clara.",
        `El coeficiente mide de −1 a 1 qué tan cerca de una línea están los puntos. En este caso es ${numero(cor.r, 2)}.`],
      dibujar({ w, h }, t) {
        const breve = w < 520, ancho = breve ? w : w * 0.6, alto = breve ? h - 148 : h, [x0, x1, y0, y1] = [6, ancho - 8, 26, alto - 26];
        const [ex, ey] = [extremos(vx), extremos(vy)], X = (v) => x0 + 14 + ((v - ex[0]) / (ex[1] - ex[0] || 1)) * (x1 - x0 - 28), Y = (v) => y1 - 12 - ((v - ey[0]) / (ey[1] - ey[0] || 1)) * (y1 - y0 - 24);
        const [cx, cy] = [X(vx[j]), Y(vy[j])], guia = entre(t, 0.1, 0.8), f = (v) => Y(cor.origen + cor.pendiente * v), l = entre(t, 2, 2.9), xl = ex[0] + (ex[1] - ex[0]) * l;
        let s = `<path class="ex-eje" d="M${x0} ${y0}V${y1}H${x1}"/>${letra(x0, 14, `${recortar(ny, ancho - 24, 13)} ↑`, { clase: "eje" })}${letra(x1, alto - 6, `${recortar(nx, ancho - 24, 13)} →`, { clase: "eje", ancla: "end" })}
          <clipPath id="ex-zona"><rect x="${x0}" y="${y0}" width="${x1 - x0}" height="${y1 - y0}"/></clipPath>`;
        s += `<path class="ex-guia" opacity="${(1 - 0.75 * entre(t, 1, 1.4)).toFixed(2)}" d="M${cx} ${y1}V${(y1 + (cy - y1) * guia).toFixed(1)}M${x0} ${cy}H${(x0 + (cx - x0) * guia).toFixed(1)}"/>`;
        s += puntos.slice(1).map((q, n) => `<circle class="ex-punto" cx="${X(q.a).toFixed(1)}" cy="${Y(q.b).toFixed(1)}" r="5" opacity="${(0.12 + 0.88 * turno(t, 1, n, puntos.length)).toFixed(2)}"/>`).join("");
        if (l > 0) s += `<line class="ex-recta" clip-path="url(#ex-zona)" x1="${X(ex[0])}" y1="${f(ex[0])}" x2="${X(xl)}" y2="${f(xl)}"/>`;
        const derecha = cx > ancho * 0.7;
        s += `<circle class="ex-punto-elegida" cx="${cx}" cy="${cy}" r="7"/>${letra(cx + (derecha ? -12 : 12), cy - 9, D.regiones[j].n, { clase: "ex-elegida es-calada", ancla: derecha ? "end" : "start" })}`;
        // Tres nubes de referencia y el lugar del coeficiente entre ellas
        const a = entre(t, 3, 3.4), bx = breve ? 0 : ancho + 28, bw = w - bx, lado = Math.min(74, bw / 3 - 12), by = breve ? alto + 14 : Math.max(34, h / 2 - 84), eje = by + lado + 24, m = 10;
        const E = (v) => bx + m + ((v + 1) / 2) * (bw - 2 * m), nube = [[-1, "Uno sube y el otro baja"], [0, "Sin dirección"], [1, "Los dos suben"]].map(([v], n) => {
          const xn = [bx, bx + (bw - lado) / 2, bx + bw - lado][n];
          return `<rect class="ex-caja" x="${xn}" y="${by}" width="${lado}" height="${lado}" rx="4"/>${[0.1, 0.25, 0.38, 0.5, 0.63, 0.76, 0.9].map((q, i) => { const yq = v === 0 ? [0.35, 0.8, 0.2, 0.62, 0.86, 0.28, 0.55][i] : v > 0 ? 1 - q : q; return `<circle class="ex-punto" cx="${xn + 6 + q * (lado - 12)}" cy="${by + 6 + yq * (lado - 12)}" r="3"/>`; }).join("")}${letra(xn + (n / 2) * lado, eje + 24, ["−1", "0", "1"][n], { clase: "rotulo", ancla: ["start", "middle", "end"][n] })}`;
        }).join("");
        const lugar = E(cor.r * entre(t, 3.3, 3.95)), limpio = Math.max(bx + 30, Math.min(bx + bw - 30, lugar));
        return `${s}<g opacity="${(0.22 + 0.78 * a).toFixed(2)}">${breve ? "" : letra(bx, by - 14, "Coeficiente de correlación", { clase: "eje" })}${nube}<line class="ex-eje" x1="${E(-1)}" x2="${E(1)}" y1="${eje}" y2="${eje}"/></g><g opacity="${a.toFixed(2)}"><circle class="ex-punto-fuerte" cx="${lugar.toFixed(1)}" cy="${eje}" r="8"/>${breve ? "" : letra(limpio, eje + 50, numero(cor.r, 2), { clase: "ex-numero", ancla: "middle" })}</g>`;
      },
    };
  },

  brechas() {
    const { desde, hasta } = periodoDe(), x = brechasDe(desde, hasta).de[Q.d], n = x && x.filas.length - 1;
    if (!x) return null;
    const v = x.filas[n], N = x.niveles[n], A = x.niveles[0], delta = x.fin - x.inicio, j = I.region(Q.r), f = (q) => numero(q, 2);
    const cambio = Math.abs(delta) < 0.005 ? "no cambió" : delta < 0 ? "se redujo" : "aumentó";
    return {
      titulo: "Brecha entre regiones",
      definicion: `Una brecha es la distancia entre quienes tienen más y quienes tienen menos. Aquí se mide entre las ${EXTREMO} regiones con mayor puntaje y las ${EXTREMO} con menor puntaje.`,
      pasos: [`Cada círculo es una región, ubicada según su puntaje en ${hasta}.`, `Se separan las ${EXTREMO} con menor puntaje y las ${EXTREMO} con mayor puntaje.`,
        `Se promedia cada grupo: ${f(N.bajo)} y ${f(N.alto)}.`, `La distancia entre los dos promedios es la brecha: ${f(x.fin)} puntos.`,
        ...(n ? [`En ${desde} era de ${f(x.inicio)} puntos: la brecha ${cambio}.`] : [])],
      dibujar({ w, h }, t) {
        const todos = [...v, A.bajo, A.alto].filter(conDato), min = Math.floor(Math.min(...todos)), max = Math.ceil(Math.max(...todos)), x0 = 14, x1 = w - 14, X = (q) => x0 + ((q - min) / (max - min || 1)) * (x1 - x0);
        const R = w < 520 ? 6 : 8, base = h - 24, y2 = base - 34, y1 = y2 - 92, puestos = [];
        // Los círculos que se tocan se apilan hacia arriba
        const lista = v.map((q, i) => ({ i, q })).filter((q) => conDato(q.q)).sort((a, b) => a.q - b.q).map((q) => { const cx = X(q.q); let k = 0; while (puestos.some((o) => o.k === k && Math.abs(o.cx - cx) < 2 * R + 1)) k += 1; puestos.push({ cx, k }); return { ...q, cx, cy: y1 - R - 6 - k * (2 * R + 1) }; });
        const grupo = entre(t, 1, 1.6), media = entre(t, 2, 2.8), tramo = entre(t, 3, 3.8), antes = entre(t, 4, 4.8);
        const m = marcas([min, max], w < 520 ? 5 : 8), eje = m.valores.map((q) => `<line class="cuadricula" x1="${X(q)}" x2="${X(q)}" y1="6" y2="${base}"/>${letra(X(q), h - 6, numero(q, m.d), { clase: "eje", ancla: "middle" })}`).join("");
        const circulos = lista.map((q, o) => {
          const alta = N.altas.includes(q.i), baja = N.bajas.includes(q.i), centro = alta ? N.alto : N.bajo, de = turno(t, 0, o, lista.length), junto = (alta || baja) ? media * 0.55 : 0;
          return `<circle class="${alta ? "ex-alta" : baja ? "ex-baja" : "ex-media"}${q.i === j ? " es-propia" : ""}" cx="${(q.cx + (X(centro) - q.cx) * junto).toFixed(1)}" cy="${q.cy.toFixed(1)}" r="${R}" style="--g:${grupo.toFixed(2)}" opacity="${((0.2 + 0.8 * de) * (alta || baja ? 1 : 1 - 0.7 * grupo)).toFixed(2)}"/>`;
        }).join("");
        const nivel = (y, bajo, alto, o, anio, valor, largo) => `<g opacity="${o.toFixed(2)}"><path class="ex-tramo" d="M${X(bajo)} ${y}H${(X(bajo) + (X(alto) - X(bajo)) * largo).toFixed(1)}"/><circle class="ex-baja es-llena" cx="${X(bajo)}" cy="${y}" r="7"/><circle class="ex-alta es-llena" cx="${X(alto)}" cy="${y}" r="7"/>${largo > 0 ? letra((X(bajo) + X(alto)) / 2, y - 9, `${valor} en ${anio}`, { clase: "ex-numero es-calada", ancla: "middle", o: largo }) : ""}</g>`;
        return eje + circulos + nivel(y1 + 34, N.bajo, N.alto, media, hasta, f(x.fin), tramo) + (n ? nivel(y2 + 12, A.bajo, A.alto, antes * 0.6, desde, f(x.inicio), antes) : "");
      },
    };
  },

  simulador() {
    const { e, r } = Q, j = I.region(r), pilar = Q.d === "GEN" ? I.pilares[0] : I.pilarDe(Q.d), n = regionDe(r).n;
    // El ejemplo sube tres puntos el indicador con menor puntaje del pilar
    const lista = I.indicadoresDe(pilar).filter((i) => conDato(I.fila(i.c, "puntaje", e)[j])), con = lista.filter((i) => control(i.c) && !equivalente(i.u, 1));
    if (!con.length) return null;
    const de = (c) => I.fila(c, "puntaje", e)[j], caso = con.reduce((m, i) => (de(i.c) < de(m.c) ? i : m)), s = I.escala(caso.c, e), meta = Math.min(10, de(caso.c) + 3), k = control(caso.c);
    const valor = Number((s.cero + ((s.diez - s.cero) * meta) / 10).toFixed(k.d)), S = I.simular(e, r, { [caso.c]: valor }), [ind, pil, gen] = [S[0], S.find((q) => q.nivel === "pilar"), S.at(-1)], f = formatoDe(caso.c, "valor"), nc = caso.n.replace(/ \(.*\)$/, "");
    return {
      titulo: "Simulación de un cambio",
      definicion: "El simulador calcula cómo cambiarían el puntaje y el puesto de una región si uno de sus indicadores tuviera otro valor.",
      pasos: [`${I.nombre(pilar)} reúne ${lista.length} indicadores. Uno de ellos es "${nc}", en el que ${n} obtiene ${numero(ind.antes, 1)}.`, `Si su valor pasara de ${f(k.actual)} a ${f(valor)}, su puntaje subiría de ${numero(ind.antes, 1)} a ${numero(ind.luego, 1)}.`,
        `El puntaje del pilar es el promedio de sus indicadores: pasaría de ${numero(pil.antes, 2)} a ${numero(pil.luego, 2)}.`,
        `El puntaje general es el promedio de los seis pilares: pasaría de ${numero(gen.antes, 2)} a ${numero(gen.luego, 2)}, y ${n} ${gen.puestoLuego === gen.puestoAntes ? `seguiría en el puesto ${gen.puestoAntes}` : `subiría del puesto ${gen.puestoAntes} al ${gen.puestoLuego}`}.`],
      dibujar({ w, h }, t) {
        const breve = w < 520, hueco = breve ? 22 : 56, resto = breve ? 0 : 96, ancho = (w - hueco * (breve ? 1 : 2) - resto) / 2, y0 = breve ? 44 : 40, y1 = h - (breve ? 58 : 26), Y = (v) => y1 - (v / 10) * (y1 - y0);
        const sube = entre(t, 1, 1.8), p = entre(t, 2, 2.8), g = entre(t, 3, 3.8), va = (a, b, q) => a + (b - a) * q;
        const panel = (x0, titulo, barras, media, o) => {
          const paso = ancho / barras.length, bw = Math.min(34, paso * 0.66);
          return `<g opacity="${o.toFixed(2)}">${letra(x0, 15, recortar(titulo, ancho, 13), { clase: "rotulo es-fuerte" })}<line class="ex-eje" x1="${x0}" x2="${x0 + ancho}" y1="${y1}" y2="${y1}"/>${barras.map((b, i) => {
            const x = x0 + paso * (i + 0.5) - bw / 2, alza = Y(b.v) - Y(b.nuevo);
            return `<rect class="${b.activa ? "ex-barra es-activa" : "ex-barra"}" x="${x.toFixed(1)}" y="${Y(b.v).toFixed(1)}" width="${bw.toFixed(1)}" height="${Math.max(1, y1 - Y(b.v)).toFixed(1)}"/>${alza > 0.2 ? `<rect class="ex-alza" x="${x.toFixed(1)}" y="${Y(b.nuevo).toFixed(1)}" width="${bw.toFixed(1)}" height="${alza.toFixed(1)}"/>` : ""}${b.activa ? letra(x + bw / 2, Y(b.nuevo) - 7, numero(b.nuevo, b.d), { clase: "ex-elegida es-calada", ancla: "middle" }) : ""}`;
          }).join("")}${media.o > 0 ? `<g opacity="${media.o.toFixed(2)}"><line class="ex-media-antes" x1="${x0}" x2="${x0 + ancho}" y1="${Y(media.a)}" y2="${Y(media.a)}"/><line class="ex-media-linea" x1="${x0}" x2="${x0 + ancho}" y1="${Y(media.v).toFixed(1)}" y2="${Y(media.v).toFixed(1)}"/></g>` : ""}</g>`;
        };
        const activo = va(ind.antes, ind.luego, sube), elPilar = va(pil.antes, pil.luego, p), elGeneral = va(gen.antes, gen.luego, g), x2 = ancho + hueco, x3 = x2 + ancho + hueco * 0.55, pie = (x, texto, cifra, o, an) => (breve ? `${letra(x, h - 32, texto, { clase: "eje", o })}${letra(x, h - 10, cifra, { clase: "ex-numero", o })}` : letra(x, h - 6, `${texto} ${cifra}`, { clase: "rotulo", o }));
        return panel(0, breve ? "Indicadores" : `Indicadores de ${I.nombre(pilar)}`, lista.map((i) => ({ v: de(i.c), nuevo: i === caso ? activo : de(i.c), activa: i === caso, d: 1 })), { a: pil.antes, v: elPilar, o: entre(t, 1.9, 2.2) }, 1) + pie(0, "Promedio:", numero(elPilar, 2), 0.3 + 0.7 * entre(t, 1.9, 2.2))
          + panel(x2, breve ? "Pilares" : `Pilares de ${n}`, I.pilares.map((q) => ({ v: de(q), nuevo: q === pilar ? elPilar : de(q), activa: q === pilar, d: 2 })), { a: gen.antes, v: elGeneral, o: entre(t, 2.9, 3.2) }, 0.3 + 0.7 * entre(t, 2, 2.5)) + pie(x2, "Promedio:", numero(elGeneral, 2), 0.3 + 0.7 * entre(t, 2.9, 3.2))
          + (breve ? "" : `<g opacity="${(0.3 + 0.7 * g).toFixed(2)}">${letra(x3, 15, "Puesto", { clase: "rotulo es-fuerte" })}${letra(x3, y0 + 62, g > 0.6 ? gen.puestoLuego : gen.puestoAntes, { clase: "ex-gigante" })}${letra(x3, y0 + 84, `de ${TOTAL}`, { clase: "eje" })}${letra(x3, y0 + 104, gen.puestoLuego === gen.puestoAntes ? "Sin cambio" : `Antes, ${gen.puestoAntes}`, { clase: "eje", o: g })}</g>`);
      },
    };
  },

  ponderacion() {
    const { e, r } = Q, j = I.region(r), antes = I.puestosDe("GEN", e), con = (k) => I.puestos(I.ponderar(e, I.pilares.map((_, i) => (i === k ? 2 : 1))));
    // El ejemplo duplica el pilar que más mueve a la región elegida
    const casos = I.pilares.map((p, k) => ({ p, k, luego: con(k) })), mueve = (c) => Math.abs(c.luego[j] - antes[j]) * 100 + c.luego.filter((v, i) => v !== antes[i]).length, caso = casos.reduce((m, c) => (mueve(c) > mueve(m) ? c : m)), { p, k, luego } = caso, n = regionDe(r).n;
    const cerca = I.orden("GEN", e), lugar = cerca.indexOf(j), inicio = Math.max(0, Math.min(TOTAL - 7, lugar - 3)), vecinas = cerca.slice(inicio, inicio + 7);
    return {
      titulo: "Ponderación de los pilares",
      definicion: "Ponderar es dar más peso a unas partes que a otras al calcular un promedio. En el INCORE, los seis pilares pesan lo mismo.",
      pasos: ["Con pesos iguales, cada pilar es la sexta parte del puntaje general.", `Si ${I.nombre(p)} pesara el doble, los demás ocuparían una parte menor.`,
        `Las regiones con mejor puntaje en ${I.nombre(p)} tenderían a ganar puestos, y las demás, a perderlos. ${n} ${luego[j] === antes[j] ? `seguiría en el puesto ${antes[j]}` : `pasaría del puesto ${antes[j]} al ${luego[j]}`}.`],
      dibujar({ w, h }, t) {
        const breve = w < 520, f = entre(t, 1, 1.8), g = entre(t, 2, 2.9), pesos = I.pilares.map((_, i) => (i === k ? 1 + f : 1)), total = pesos.reduce((s, v) => s + v, 0), alto = breve ? 34 : 50;
        let x = 0;
        const franja = I.pilares.map((q, i) => {
          const a = (w * pesos[i]) / total, propio = i === k, medio = x + a / 2, pct = `${numero((pesos[i] / total) * 100, breve ? 0 : 1)} %`, l = enRenglones(I.nombre(q), a - 8, 13, 500), s = `<rect class="ex-peso" x="${(x + 1).toFixed(1)}" y="0" width="${(a - 2).toFixed(1)}" height="${alto}" rx="3" style="--g:${propio ? f.toFixed(2) : 0}"/>${letra(medio, alto / 2 + 5, pct, { clase: propio && f > 0.5 ? "ex-cifra es-clara" : "ex-cifra", ancla: "middle" })}${breve ? "" : l.map((u, m) => letra(medio, alto + 18 + m * 15, u, { clase: propio && f > 0.5 ? "rotulo es-fuerte" : "eje", ancla: "middle" })).join("")}`;
          x += a;
          return s;
        }).join("");
        const y0 = breve ? alto + 50 : alto + 70, puestos = vecinas.flatMap((i) => [antes[i], luego[i]]), [min, max] = extremos(puestos), Y = (v) => y0 + ((v - min) / (max - min || 1)) * (h - y0 - 8), xa = breve ? 118 : w * 0.34, xb = breve ? w - 34 : w * 0.66, o = 0.4 + 0.6 * g;
        const lineas = [...vecinas].sort((a, b) => (a === j) - (b === j)).map((i) => {
          const d = antes[i] - luego[i], clase = i === j ? "es-propia" : d > 0 ? "es-alza" : d < 0 ? "es-baja" : "", yf = Y(antes[i] + (luego[i] - antes[i]) * g), nombre = i === j ? "ex-elegida" : "rotulo";
          return `<path class="ex-linea ${clase}" d="M${xa} ${Y(antes[i])}L${(xa + (xb - xa) * Math.max(g, 0.02)).toFixed(1)} ${yf.toFixed(1)}"/><circle class="ex-nudo ${clase}" cx="${xa}" cy="${Y(antes[i])}" r="4"/>${letra(xa - 12, Y(antes[i]) + 4, `${D.regiones[i].n}  ${antes[i]}`, { clase: nombre, ancla: "end" })}${g > 0 ? `<circle class="ex-nudo ${clase}" cx="${xb}" cy="${yf.toFixed(1)}" r="4" opacity="${g.toFixed(2)}"/>${letra(xb + 12, yf + 4, breve ? `${luego[i]}` : `${luego[i]}  ${D.regiones[i].n}`, { clase: nombre, o: entre(g, 0.7, 1) })}` : ""}`;
        }).join("");
        return `${franja}${breve ? letra(0, alto + 18, `Peso de ${I.nombre(p)}`, { clase: "rotulo es-fuerte", o: 0.3 + 0.7 * f }) : ""}<g opacity="${(0.45 + 0.55 * entre(t, 1.9, 2.1)).toFixed(2)}">${letra(xa - 12, y0 - 16, "Puesto publicado", { clase: "eje", ancla: "end" })}${letra(breve ? w : xb + 12, y0 - 16, "Puesto nuevo", { clase: "eje", ancla: breve ? "end" : "start", o })}${lineas}</g>`;
      },
    };
  },
};

function explicacion() {
  const x = EXPLICACIONES[Q.p]();
  if (!x) return "";
  if (oculta) return `<div class="explicacion-cerrada" data-k="explicacion"><button type="button" class="boton" data-accion="explicacion">${icono("ayuda", 18)}Mostrar la explicación</button></div>`;
  lamina.n = x.pasos.length;
  if (lamina.p !== Q.p) { const ya = explicadas.has(Q.p); detenerLamina(); Object.assign(lamina, { p: Q.p, t: ya ? lamina.n : 0, paso: ya ? lamina.n - 1 : 0, vista: ya }); }
  lamina.t = Math.min(lamina.t, lamina.n);
  lamina.paso = Math.min(lamina.paso, lamina.n - 1);
  G.explicacion = (c) => svg(c.w, c.h, x.dibujar(c, lamina.t), "lamina-explicada");
  return `<section class="explicacion" data-k="explicacion" data-ayuda="explicacion"><div class="explicacion-texto"><h2>${x.titulo}</h2><p class="concepto">${esc(x.definicion)}</p>
      <ol class="pasos-lamina">${x.pasos.map((p, i) => `<li data-k="p${i}"><button type="button" data-paso="${i}" aria-current="${i === lamina.paso ? "step" : "false"}" aria-label="Paso ${i + 1}: ${esc(p)}"><b>${i + 1}</b><span>${esc(p)}</span></button></li>`).join("")}</ol><p class="paso-actual" aria-hidden="true">${esc(x.pasos[lamina.paso])}</p></div>
    <div class="explicacion-figura"><figure class="grafico g-explicacion" data-g="explicacion" role="img" aria-label="${esc(`${x.titulo}. ${x.pasos.join(" ")}`)}"></figure>
      <div class="acciones"><button type="button" class="boton" data-accion="repetir">${icono("volver", 16)}Repetir</button><button type="button" class="boton" data-accion="explicacion">Ocultar la explicación</button></div></div></section>`;
}

const cuadroDeLamina = () => {
  const m = document.querySelector('[data-g="explicacion"]');
  if (m && G.explicacion && m.clientWidth) hijos(m, desdeTexto(G.explicacion({ w: m.clientWidth, h: m.clientHeight, marco: m })));
};
function marcarPaso(i) {
  lamina.paso = i;
  const botones = [...document.querySelectorAll("[data-paso]")];
  botones.forEach((b, k) => b.setAttribute("aria-current", k === i ? "step" : "false"));
  const texto = document.querySelector(".paso-actual");
  if (texto) poner(texto, botones[i].querySelector("span").textContent);
}
function detenerLamina() { cancelAnimationFrame(lamina.cuadro); clearTimeout(lamina.espera); }
// Muestra un paso y, si `sigue`, continúa con los demás
function mostrarPaso(i, sigue = false) {
  detenerLamina();
  marcarPaso(i);
  if (matchMedia("(prefers-reduced-motion: reduce)").matches) { lamina.t = i + 1; return cuadroDeLamina(); }
  let inicio = null;
  const mover = (ahora) => {
    inicio ??= ahora;
    const f = Math.min(1, (ahora - inicio) / MOVIMIENTO);
    lamina.t = i + f;
    cuadroDeLamina();
    if (f < 1) lamina.cuadro = requestAnimationFrame(mover);
    else if (sigue && i + 1 < lamina.n) lamina.espera = setTimeout(() => mostrarPaso(i + 1, true), PAUSA);
  };
  lamina.cuadro = requestAnimationFrame(mover);
}
function terminarLamina() { detenerLamina(); if (document.querySelector("[data-paso]")) { lamina.t = lamina.n; marcarPaso(lamina.n - 1); cuadroDeLamina(); } }
// Empieza sola cuando la figura queda a la vista
const mirillaDeLamina = new IntersectionObserver(([x]) => {
  if (!x.isIntersecting || lamina.vista) return;
  lamina.vista = true;
  explicadas.add(lamina.p);
  if (matchMedia("(prefers-reduced-motion: reduce)").matches) terminarLamina(); else mostrarPaso(0, true);
}, { threshold: 0.35 });
function iniciarLamina() {
  mirillaDeLamina.disconnect();
  const m = document.querySelector('[data-g="explicacion"]');
  if (m) { if (!lamina.vista) mirillaDeLamina.observe(m); } else { detenerLamina(); lamina.p = null; }
}
function alternarExplicacion() {
  oculta = !oculta;
  try { localStorage.setItem("incorer-explicacion", oculta ? "oculta" : "visible"); } catch {}
  lamina.p = null;
  explicadas.clear();
  pintar();
  document.querySelector('[data-accion="explicacion"]')?.focus({ preventScroll: true });
}

// Figura pequeña de cada pantalla de Análisis, para el menú y para Inicio
const MINIATURAS = {
  matriz: () => [[4, 2, 3, 1], [3, 3, 1, 2], [1, 2, 0, 1]].flatMap((f, y) => f.map((v, x) => `<rect x="${3 + x * 14.8}" y="${4 + y * 12.4}" width="13" height="10.6" rx="1.5" style="fill:${TONOS[v]}"/>`)).join(""),
  relacion: () => `<path class="mini-eje" d="M6 3v36h54"/><path class="mini-linea" d="M10 35 57 9"/>${[[13, 31], [21, 32], [26, 23], [34, 25], [40, 15], [48, 18], [54, 8]].map(([x, y]) => `<circle class="mini-punto" cx="${x}" cy="${y}" r="2.8"/>`).join("")}`,
  brechas: () => `<path class="mini-tramo" d="M12 30h40"/><path class="mini-eje" d="M12 24v12M52 24v12"/>${[[8, 0], [16, 0], [12, 1]].map(([x, k]) => `<circle class="mini-baja" cx="${x}" cy="${17 - k * 7.4}" r="3.6"/>`).join("")}${[[48, 0], [56, 0], [52, 1]].map(([x, k]) => `<circle class="mini-alta" cx="${x}" cy="${17 - k * 7.4}" r="3.6"/>`).join("")}`,
  simulador: () => `<path class="mini-eje" d="M4 39h56"/>${[[7, 18], [35, 14], [49, 22]].map(([x, a]) => `<rect class="mini-barra" x="${x}" y="${39 - a}" width="9" height="${a}"/>`).join("")}<rect class="mini-barra" x="21" y="27" width="9" height="12"/><rect class="mini-alza" x="21" y="10" width="9" height="16"/>`,
  ponderacion: () => `${[0, 1, 2, 3].map((i) => `<rect class="mini-barra" x="${3 + i * 14.8}" y="4" width="13" height="12" rx="1.5"/>`).join("")}<rect class="mini-alta" x="3" y="26" width="27.8" height="12" rx="1.5"/>${[0, 1, 2].map((i) => `<rect class="mini-barra" x="${32.6 + i * 9.9}" y="26" width="8.1" height="12" rx="1.5"/>`).join("")}`,
};
const miniatura = (id) => `<svg class="miniatura" width="64" height="42" viewBox="0 0 64 42" aria-hidden="true">${MINIATURAS[id]()}</svg>`;
