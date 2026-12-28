// Cálculos sobre los datos del índice. No dependen de la página.

const MARGEN = 1e-9; // diferencia mínima para que dos puntajes ocupen puestos distintos

function crearIndice(datos) {
  const pilares = datos.pilares.map((p) => p.c);
  const porCodigo = new Map(datos.indicadores.map((i) => [i.c, i]));
  const edicion = (e) => datos.ediciones.indexOf(Number(e));
  const region = (r) => datos.regiones.findIndex((x) => x.c === r);
  const conDato = (v) => v !== null && v !== undefined;

  const esIndicador = (codigo) => porCodigo.has(codigo);
  const nombre = (codigo) =>
    codigo === "GEN" ? "Puntaje general"
      : porCodigo.get(codigo)?.n ?? datos.pilares.find((p) => p.c === codigo)?.n;
  const pilarDe = (codigo) => (esIndicador(codigo) ? porCodigo.get(codigo).p : codigo);
  const indicadoresDe = (pilar) => datos.indicadores.filter((i) => i.p === pilar);

  // Una fila por región, en el orden del catálogo
  const fila = (codigo, medida, e) => datos[medida][codigo]?.[edicion(e)] ?? datos.regiones.map(() => null);
  // Un valor por edición para una región
  const serie = (codigo, medida, r) => datos[medida][codigo].map((f) => f[region(r)]);

  // Puesto 1 para el puntaje más alto. Los empates comparten puesto.
  const puestos = (puntajes) =>
    puntajes.map((v) => (conDato(v) ? 1 + puntajes.filter((o) => conDato(o) && o > v + MARGEN).length : null));
  const puestosDe = (codigo, e) => puestos(fila(codigo, "puntaje", e));

  const promedio = (valores) => {
    const validos = valores.filter(conDato);
    return validos.length ? validos.reduce((s, v) => s + v, 0) / validos.length : null;
  };

  // Regiones de mayor a menor puntaje. Con el mismo puntaje decide el valor.
  const orden = (codigo, e) => {
    const p = fila(codigo, "puntaje", e);
    const v = esIndicador(codigo) ? fila(codigo, "valor", e) : p;
    const s = sentido(codigo, e);
    return datos.regiones.map((_, i) => i).sort((a, b) => {
      if (!conDato(p[a]) || !conDato(p[b])) return conDato(p[b]) - conDato(p[a]);
      return p[b] - p[a] || (v[b] - v[a]) * s || a - b;
    });
  };

  // Escala lineal de cada indicador: puntaje = origen + pendiente * valor, entre 0 y 10
  const escala = (codigo, e) => {
    const [origen, pendiente] = datos.escala[codigo]?.[edicion(e)] ?? [];
    return conDato(pendiente) ? { origen, pendiente, cero: -origen / pendiente, diez: (10 - origen) / pendiente } : null;
  };
  const sentido = (codigo, e) => {
    if (!esIndicador(codigo)) return 1;
    const conEscala = escala(codigo, e) ?? datos.ediciones.map((x) => escala(codigo, x)).find(Boolean);
    return conEscala && conEscala.pendiente < 0 ? -1 : 1;
  };
  const aPuntaje = (codigo, e, valor) => {
    const s = escala(codigo, e);
    return Math.min(10, Math.max(0, s.origen + s.pendiente * valor));
  };

  // Puntaje de una región si cambian algunos valores y todo lo demás se mantiene
  const simular = (e, r, cambios) => {
    const j = region(r);
    const filas = [];
    const aporte = Object.fromEntries(pilares.map((p) => [p, 0]));
    const agregar = (nivel, codigo, luego) => {
      const puntajes = fila(codigo, "puntaje", e);
      const simulados = puntajes.map((v, i) => (i === j ? luego : v));
      filas.push({ nivel, codigo, antes: puntajes[j], luego, puestoAntes: puestos(puntajes)[j], puestoLuego: puestos(simulados)[j] });
    };
    for (const [codigo, valor] of Object.entries(cambios)) {
      const pilar = pilarDe(codigo);
      const antes = fila(codigo, "puntaje", e)[j];
      const luego = aPuntaje(codigo, e, valor);
      const base = indicadoresDe(pilar).filter((i) => conDato(fila(i.c, "puntaje", e)[j])).length;
      aporte[pilar] += (luego - antes) / base;
      agregar("indicador", codigo, luego);
    }
    const afectados = pilares.filter((p) => Object.keys(cambios).some((c) => pilarDe(c) === p));
    for (const p of afectados) agregar("pilar", p, fila(p, "puntaje", e)[j] + aporte[p]);
    const total = pilares.reduce((s, p) => s + aporte[p], 0) / pilares.length;
    agregar("general", "GEN", fila("GEN", "puntaje", e)[j] + total);
    return filas;
  };

  // Distancia: raíz del promedio de las diferencias al cuadrado en los pilares
  const similares = (e, r, n = 5) => {
    const perfil = (i) => pilares.map((p) => fila(p, "puntaje", e)[i]);
    const propio = perfil(region(r));
    return datos.regiones
      .map((x, i) => ({ r: x.c, distancia: Math.sqrt(promedio(perfil(i).map((v, k) => (v - propio[k]) ** 2))) }))
      .filter((x) => x.r !== r)
      .sort((a, b) => a.distancia - b.distancia)
      .slice(0, n);
  };

  // Aporte de cada pilar al cambio del puntaje general entre dos ediciones. El general es el
  // promedio de los pilares. Si el pilar publicado no cuadra con él, por usar otra escala, su
  // puntaje se obtiene del general y de los demás pilares.
  const pilaresCoherentes = (e, r) => {
    const j = region(r), v = pilares.map((p) => fila(p, "puntaje", e)[j]), sobra = fila("GEN", "puntaje", e)[j] * pilares.length - v.reduce((s, x) => s + x, 0);
    const k = Math.abs(sobra) < 1e-4 ? -1 : pilares.findIndex((p) => indicadoresDe(p).some((i) => otraEscala(i.c).includes(Number(e))));
    return v.map((x, i) => ({ v: i === k ? x + sobra : x, ajustado: i === k }));
  };
  const aportes = (desde, hasta, r) => {
    const [a, b] = [pilaresCoherentes(desde, r), pilaresCoherentes(hasta, r)];
    return pilares.map((p, i) => ({ p, aporte: (b[i].v - a[i].v) / pilares.length, ajustado: a[i].ajustado || b[i].ajustado }));
  };

  // Puntaje general y puesto de cada región con otros pesos para los pilares, como en ponderar_pilares()
  const perfiles = new Map();
  const perfilesDe = (e) => {
    if (!perfiles.has(e)) perfiles.set(e, datos.regiones.map((x) => pilaresCoherentes(e, x.c).map((p) => p.v)));
    return perfiles.get(e);
  };
  const ponderar = (e, pesos) => {
    const total = pesos.reduce((s, w) => s + w, 0);
    return perfilesDe(e).map((v) => v.reduce((s, x, k) => s + x * pesos[k], 0) / total);
  };
  // Mejor puesto, puesto más bajo y proporción de veces que conserva el publicado, con todas las
  // combinaciones en las que cada pilar pesa menos, igual o más, como en rango_puestos()
  const rangos = (e, variacion) => {
    const niveles = [1 - variacion, 1, 1 + variacion], publicado = puestosDe("GEN", e), n = niveles.length ** pilares.length;
    const salida = publicado.map((p) => ({ mejor: p, menor: p, conserva: 0 }));
    for (let c = 0; c < n; c++) {
      const puestosCaso = puestos(ponderar(e, pilares.map((_, k) => niveles[Math.floor(c / niveles.length ** k) % niveles.length])));
      salida.forEach((s, i) => { const p = puestosCaso[i]; s.mejor = Math.min(s.mejor, p); s.menor = Math.max(s.menor, p); s.conserva += (p === publicado[i]) / n; });
    }
    return salida;
  };

  // Valor de un indicador con el que la región supera una meta de puntaje general, o null si no la alcanza
  const valorPara = (e, r, codigo, cambios, meta, { min, max, paso }) => {
    const s = escala(codigo, e), general = (v) => simular(e, r, { ...cambios, [codigo]: v }).at(-1).luego;
    const mejor = s.pendiente > 0 ? max : min, f = Math.round(1 / paso), redondo = (n) => Math.round(n) / f;
    if (general(mejor) <= meta + MARGEN) return null;
    let [a, b] = [Math.round((s.pendiente > 0 ? min : max) * f), Math.round(mejor * f)];
    if (general(redondo(a)) > meta + MARGEN) return redondo(a);
    while (Math.abs(b - a) > 1) { const m = Math.trunc((a + b) / 2); if (general(redondo(m)) > meta + MARGEN) b = m; else a = m; }
    return redondo(b);
  };

  const relacion = (x, y) => {
    const pares = x.map((v, i) => [v, y[i]]).filter(([a, b]) => conDato(a) && conDato(b));
    const [mx, my] = [promedio(pares.map((p) => p[0])), promedio(pares.map((p) => p[1]))];
    const suma = (f) => pares.reduce((s, p) => s + f(p), 0);
    const sxy = suma(([a, b]) => (a - mx) * (b - my));
    const [sxx, syy] = [suma(([a]) => (a - mx) ** 2), suma(([, b]) => (b - my) ** 2)];
    if (pares.length < 3 || !sxx || !syy) return { n: pares.length, r: null };
    return { n: pares.length, r: sxy / Math.sqrt(sxx * syy), pendiente: sxy / sxx, origen: my - (sxy / sxx) * mx };
  };

  // Correlación de los puestos. Los empates reciben el puesto promedio, como en cor() de R.
  const spearman = (x, y) => {
    const ambos = x.map((v, i) => conDato(v) && conDato(y[i]));
    const enOrden = (v) => { const u = v.filter((_, i) => ambos[i]); return v.map((a, i) => (ambos[i] ? u.filter((b) => b < a).length + (u.filter((b) => b === a).length + 1) / 2 : null)); };
    return relacion(enOrden(x), enOrden(y)).r;
  };

  const otraEscala = (codigo) =>
    datos.otra_escala.filter((x) => x.startsWith(`${codigo} `)).map((x) => Number(x.split(" ")[1]));

  // Puntaje con la escala habitual del indicador, la de la edición más reciente que la usa
  const conEscalaHabitual = (codigo, e) => {
    const p = fila(codigo, "puntaje", e), otras = otraEscala(codigo);
    if (!otras.includes(Number(e))) return p;
    const s = [...datos.ediciones].reverse().filter((x) => !otras.includes(x)).map((x) => escala(codigo, x)).find(Boolean);
    return fila(codigo, "valor", e).map((v, i) => (conDato(v) && conDato(p[i]) ? Math.min(10, Math.max(0, s.origen + s.pendiente * v)) : null));
  };
  // Aporte de cada pilar e indicador a la diferencia entre dos regiones, como en diferencia_regiones()
  const diferencia = (e, a, b) => {
    const [i, j] = [region(a), region(b)];
    // Si los pilares publicados no cuadran con el general, algún indicador se publicó con otra escala
    const puntajes = pilaresCoherentes(e, a).some((x) => x.ajustado) ? conEscalaHabitual : (c) => fila(c, "puntaje", e);
    const partes = pilares.map((p) => {
      const propios = indicadoresDe(p).map((x) => ({ c: x.c, f: puntajes(x.c, e) })).filter((x) => conDato(x.f[i]) && conDato(x.f[j]));
      const indicadores = propios.map((x) => ({ c: x.c, a: x.f[i], b: x.f[j], aporte: (x.f[i] - x.f[j]) / propios.length / pilares.length }));
      return { p, indicadores, aporte: indicadores.reduce((s, x) => s + x.aporte, 0) };
    });
    return { pilares: partes, indicadores: partes.flatMap((x) => x.indicadores), total: partes.reduce((s, x) => s + x.aporte, 0) };
  };
  // Aporte de cada pilar e indicador al cambio de una región entre dos ediciones, como en
  // cambio_region(). Si la lista de indicadores con dato es distinta, su efecto va aparte.
  const cambio = (desde, hasta, r) => {
    const j = region(r), ediciones = [desde, hasta];
    const de = ediciones.map((e) => {
      const usa = pilaresCoherentes(e, r).some((x) => x.ajustado) ? conEscalaHabitual : (c) => fila(c, "puntaje", e);
      return (c) => usa(c, e)[j];
    });
    const partes = pilares.map((p) => {
      const todos = indicadoresDe(p).map((i) => ({ c: i.c, a: de[0](i.c), b: de[1](i.c) })), propios = todos.filter((x) => conDato(x.a) && conDato(x.b));
      const aporte = (promedio(todos.map((x) => x.b)) - promedio(todos.map((x) => x.a))) / pilares.length;
      const indicadores = propios.map((x) => ({ c: x.c, aporte: (x.b - x.a) / propios.length / pilares.length, repite: repite(x.c, desde, hasta) }));
      const cambiaLista = todos.some((x) => conDato(x.a) !== conDato(x.b));
      return { p, aporte, indicadores, lista: cambiaLista ? aporte - indicadores.reduce((s, x) => s + x.aporte, 0) : null };
    });
    return { pilares: partes, indicadores: partes.flatMap((x) => x.indicadores), total: partes.reduce((s, x) => s + x.aporte, 0) };
  };
  // El mismo reparto para el promedio de varias regiones, como cambio_indicadores() de R
  const cambioPromedio = (desde, hasta, lista = datos.regiones.map((r) => r.c)) => {
    const todas = lista.map((r) => cambio(desde, hasta, r)), n = todas.length, media = (v) => v.reduce((s, x) => s + x, 0) / n;
    const partes = pilares.map((p, k) => ({
      p, aporte: media(todas.map((x) => x.pilares[k].aporte)),
      lista: todas.some((x) => x.pilares[k].lista !== null) ? media(todas.map((x) => x.pilares[k].lista ?? 0)) : null,
    }));
    const porCodigo = new Map();
    for (const i of todas.flatMap((x) => x.indicadores)) {
      const x = porCodigo.get(i.c) ?? { c: i.c, aporte: 0, repite: i.repite, suben: 0, bajan: 0 };
      x.aporte += i.aporte / n; x.suben += i.aporte > MARGEN; x.bajan += i.aporte < -MARGEN;
      porCodigo.set(i.c, x);
    }
    return { pilares: partes, indicadores: [...porCodigo.values()], total: media(todas.map((x) => x.total)) };
  };
  // Todas las regiones tienen el mismo valor en las dos ediciones: no hubo una medición nueva
  const repite = (codigo, antes, luego) => {
    const previos = fila(codigo, "valor", antes), pares = fila(codigo, "valor", luego).map((v, i) => [v, previos[i]]).filter(([v, w]) => conDato(v) && conDato(w));
    return pares.length > 0 && pares.every(([v, w]) => Math.abs(v - w) < 1e-6);
  };
  // Puesto de cada región con otras formas de calcular el índice, como en comparar_metodos()
  const metodos = new Map();
  const metodosDe = (e) => {
    if (metodos.has(e)) return metodos.get(e);
    const usa = pilaresCoherentes(e, datos.regiones[0].c).some((x) => x.ajustado) ? conEscalaHabitual : (c) => fila(c, "puntaje", e);
    const grupos = pilares.map((p) => indicadoresDe(p).map((i) => usa(i.c, e)).filter((f) => f.some(conDato))).filter((g) => g.length);
    const porPilar = (gs) => gs.map((g) => datos.regiones.map((_, i) => promedio(g.map((f) => f[i]))));
    const junta = (gs, resumen = promedio) => { const p = porPilar(gs); return puestos(datos.regiones.map((_, i) => resumen(p.map((f) => f[i])))); };
    const cada = (f) => grupos.map((g) => g.map(f));
    const z = (f) => { const v = f.filter(conDato), m = promedio(v), s = Math.sqrt(v.reduce((t, x) => t + (x - m) ** 2, 0) / (v.length - 1)); return f.map((x) => (conDato(x) ? (s < MARGEN ? 0 : (x - m) / s) : null)); };
    const extremos = (f) => { const v = f.filter(conDato), a = Math.min(...v), b = Math.max(...v); return f.map((x) => (conDato(x) ? (b - a < MARGEN ? 0 : (x - a) / (b - a)) : null)); };
    // Posición de menor a mayor puntaje. Los empates reciben la posición promedio.
    const orden = (f) => f.map((x) => (conDato(x) ? f.filter((o) => conDato(o) && o < x).length + (f.filter((o) => o === x).length + 1) / 2 : null));
    const sinUno = grupos.flatMap((g, k) => g.map((_, n) => junta(grupos.map((h, l) => (l === k ? h.filter((_, m) => m !== n) : h)).filter((h) => h.length))));
    const salida = {
      publicado: junta(grupos), geometrica: junta(grupos, (v) => Math.exp(promedio(v.map((x) => Math.log(Math.max(x, 1e-6)))))),
      z: junta(cada(z)), extremos: junta(cada(extremos)), orden: junta(cada(orden)),
      sinUno: datos.regiones.map((_, i) => ({ mejor: Math.min(...sinUno.map((p) => p[i])), menor: Math.max(...sinUno.map((p) => p[i])) })),
    };
    salida.rango = datos.regiones.map((_, i) => { const v = [salida.publicado[i], salida.geometrica[i], salida.z[i], salida.extremos[i], salida.orden[i], salida.sinUno[i].mejor, salida.sinUno[i].menor]; return { mejor: Math.min(...v), menor: Math.max(...v) }; });
    metodos.set(e, salida);
    return salida;
  };
  // Alfa de Cronbach de cada pilar y correlación de cada indicador con el promedio de los
  // demás de su pilar y con el puntaje general, como consistencia_pilares() de R.
  const consistenciaDe = (e) => {
    const usa = pilaresCoherentes(e, datos.regiones[0].c).some((x) => x.ajustado) ? conEscalaHabitual : (c) => fila(c, "puntaje", e);
    const junta = (filas) => datos.regiones.map((_, i) => promedio(filas.map((f) => f[i])));
    const varianza = (v) => { const m = promedio(v); return v.reduce((s, x) => s + (x - m) ** 2, 0) / (v.length - 1); };
    const grupos = pilares.map((p) => ({ p, ind: indicadoresDe(p).map((i) => ({ c: i.c, f: usa(i.c, e) })).filter((i) => i.f.some(conDato)) })).filter((g) => g.ind.length);
    const general = junta(grupos.map((g) => junta(g.ind.map((i) => i.f))));
    const alfa = (filas) => {
      const k = filas.length, completas = datos.regiones.map((_, i) => i).filter((i) => filas.every((f) => conDato(f[i])));
      if (k < 2 || completas.length < 3) return null;
      const total = varianza(completas.map((i) => filas.reduce((s, f) => s + f[i], 0)));
      return total < 1e-12 ? null : (k / (k - 1)) * (1 - filas.reduce((s, f) => s + varianza(completas.map((i) => f[i])), 0) / total);
    };
    return grupos.map((g) => ({
      p: g.p, alfa: alfa(g.ind.map((i) => i.f)),
      indicadores: g.ind.map((i) => ({ c: i.c, pilar: g.ind.length > 1 ? relacion(i.f, junta(g.ind.filter((o) => o !== i).map((o) => o.f))).r : null, general: relacion(i.f, general).r })),
    })).sort((a, b) => (b.alfa ?? -Infinity) - (a.alfa ?? -Infinity));
  };
  // Promedio de las n regiones con mayor y con menor puntaje en cada edición, como en brecha_regiones().
  // Usa los indicadores con dato en todas las ediciones y una misma escala.
  const brechas = (desde, hasta, n = 5) => {
    const ediciones = datos.ediciones.filter((x) => x >= desde && x <= hasta);
    const usados = datos.indicadores.filter((i) => ediciones.every((x) => fila(i.c, "puntaje", x).some(conDato)));
    const propios = Object.fromEntries(usados.map((i) => [i.c, ediciones.map((x) => conEscalaHabitual(i.c, x))]));
    const junta = (partes) => ediciones.map((_, k) => datos.regiones.map((_, i) => promedio(partes.map((p) => p[k][i]))));
    const conIndicadores = pilares.filter((p) => usados.some((i) => i.p === p));
    const porPilar = Object.fromEntries(conIndicadores.map((p) => [p, junta(usados.filter((i) => i.p === p).map((i) => propios[i.c]))]));
    const resumen = (filas) => {
      const niveles = filas.map((f) => {
        const orden = f.map((v, i) => i).filter((i) => conDato(f[i])).sort((a, b) => f[b] - f[a] || a - b);
        if (orden.length < 2 * n) return { alto: null, bajo: null, brecha: null, altas: [], bajas: [] };
        const [altas, bajas] = [orden.slice(0, n), orden.slice(-n)], [alto, bajo] = [altas, bajas].map((g) => promedio(g.map((i) => f[i])));
        return { alto, bajo, brecha: alto - bajo, altas, bajas };
      });
      return { filas, niveles, inicio: niveles[0].brecha, fin: niveles.at(-1).brecha };
    };
    const salida = { GEN: resumen(junta(Object.values(porPilar))) };
    for (const [c, f] of [...Object.entries(porPilar), ...Object.entries(propios)]) salida[c] = resumen(f);
    return { ediciones, usados: usados.map((i) => i.c), de: salida };
  };

  return {
    datos, pilares, edicion, region, conDato, esIndicador, nombre, pilarDe, indicadoresDe, fila, serie, puestos,
    puestosDe, promedio, orden, escala, sentido, simular, similares, relacion, otraEscala, aportes, valorPara, ponderar, rangos, brechas, diferencia, cambio, cambioPromedio, repite, metodosDe, consistenciaDe, spearman,
    indicador: (c) => porCodigo.get(c),
  };
}

// Formatos: decimales con punto, como en los gráficos del paquete
const FORMATOS = []; // uno por cantidad de decimales: crearlo en cada cifra es lento
const conDecimales = (d) => (FORMATOS[d] ??= new Intl.NumberFormat("en-US", { minimumFractionDigits: d, maximumFractionDigits: d }));
const numero = (v, d = 1) =>
  v === null || v === undefined ? "s. d."
    : conDecimales(d).format(v).replace(/^-(?=[0.]+$)/, "").replace("-", "−");
const conSigno = (v, d = 1) => (Number(v.toFixed(d)) > 0 ? "+" : "") + numero(v, d);

// Unidad breve para acompañar una cifra
function unidadBreve(unidad) {
  if (/puntos porcentuales/i.test(unidad)) return " pp";
  if (/^centavos/i.test(unidad)) return " cts.";
  if (/^horas/i.test(unidad)) return " h";
  if (/^soles/i.test(unidad)) return " soles";
  if (/^porcentaje|como porcentaje|resueltos del total/i.test(unidad)) return " %";
  return "";
}
// Unidad de las cifras que no llevan símbolo, como "por 1,000 habitantes"
function unidadPorHabitante(unidad) {
  const [, base] = /por (?:cada )?([\d,]* ?(?:habitante adulto|habitantes|personas))/i.exec(unidad) ?? [];
  return base && !unidadBreve(unidad) ? `por ${base.trim()}` : "";
}
// El PBI está en logaritmos de base 10. Su equivalente en millones de soles se lee mejor.
const equivalente = (unidad, v) => (/logaritmos/i.test(unidad) && v !== null && v !== undefined ? `${numero(10 ** v, 0)} millones de soles de 2007` : "");
const decimales = (valores) => {
  const tope = Math.max(...valores.filter((v) => v !== null).map(Math.abs), 0);
  return tope >= 1000 ? 0 : tope >= 10 ? 1 : 2;
};
const sinTildes = (t) => t.normalize("NFD").replace(/[\u0300-\u036f]/g, "").toLowerCase().trim();

if (typeof module !== "undefined") module.exports = { crearIndice, numero, conSigno, unidadBreve, unidadPorHabitante, equivalente, decimales };
