// Recorrido animado de las ediciones en Inicio y en la vista breve. Empieza solo al abrir
// la pantalla. dibujarCuadro(t) produce siempre la misma imagen para el mismo t, donde t es
// la posición entre ediciones: 0 es la primera y 1.5 está a medio camino entre la segunda y la tercera.

const POR_EDICION = 480; // milisegundos
const pelicula = { t: 0, hasta: null, cuadro: 0, valores: null };
const enPelicula = () => ["inicio", "muestra"].includes(Q.p);
const mezcla = (a, b, f) => (conDato(a) && conDato(b) ? a + (b - a) * f : b ?? a);

// Lugar de cada región en la lista, por edición. No se repite aunque haya empates.
const lugares = D.ediciones.map((e) => { const l = []; I.orden("GEN", e).forEach((i, k) => { l[i] = k; }); return l; });

function valoresEn(codigo, t) {
  const k = Math.min(D.ediciones.length - 1, Math.floor(t)), f = t - k, [a, b] = [D.puntaje[codigo][k], D.puntaje[codigo][k + 1] ?? D.puntaje[codigo][k]];
  return a.map((v, i) => mezcla(v, b[i], f));
}

// Un texto igual no se vuelve a escribir: en un teléfono modesto, cada escritura cuesta un cálculo de la página
const poner = (n, texto) => { if (n.textContent !== String(texto)) n.textContent = texto; };

function dibujarCuadro(t) {
  const puntajes = valoresEn("GEN", t), limites = limitesDe("GEN", "puntaje"), j = I.region(Q.r);
  const k = Math.floor(t), f = t - k, g = Math.max(0, Math.min(1, (f - 0.25) / 0.5)), suave = g * g * (3 - 2 * g), ultima = D.ediciones.length - 1;
  const lugar = lugares[k].map((a, i) => mezcla(a, lugares[Math.min(ultima, k + 1)][i], suave));
  const puestos = f ? lugar.map((l) => Math.round(l) + 1) : I.puestos(puntajes); // entre dos ediciones, el lugar que ocupa la fila
  const porPilar = I.pilares.map((p) => valoresEn(p, t));
  pelicula.valores = { puntajes, puestos, anio: D.ediciones[Math.round(t)] };
  const uno = (s, usar) => { const n = app.querySelector(s); if (n) usar(n); };
  D.regiones.forEach((x, i) => {
    const color = tono(puntajes[i], limites);
    uno(`.g-portada path[data-r="${x.c}"]`, (n) => n.setAttribute("fill", color));
    uno(`.g-portada text[data-k="t${x.c}"]`, (n) => n.setAttribute("fill", tintaSobre(color)));
    uno(`.carrera li[data-k="${x.c}"]`, (n) => {
      n.style.transform = `translateY(${(lugar[i] * 100).toFixed(1)}%)`;
      n.querySelector(".barra-puesto i").style.transform = largoDeBarra(puntajes[i]);
      poner(n.querySelector(".puesto"), puestos[i]);
      poner(n.querySelector(".valor"), numero(puntajes[i], 2));
    });
  });
  app.querySelectorAll(".anio").forEach((n) => poner(n, D.ediciones[Math.round(t)]));
  uno(".linea-tiempo", (n) => n.style.setProperty("--avance", (t / ultima).toFixed(4)));
  uno("[data-linea]", (n) => { if (n !== document.activeElement) n.value = Math.round(t); });
  app.querySelectorAll("[data-edicion]").forEach((n, i) => n.classList.toggle("es-actual", i === Math.round(t)));
  uno(".vivo-puntaje", (n) => poner(n, numero(puntajes[j], 2)));
  uno(".vivo-puesto", (n) => poner(n, puestos[j]));
  app.querySelectorAll(".reglas-pilares li").forEach((n, i) => {
    n.querySelector(".regla i").style.left = `${porPilar[i][j] * 10}%`;
    n.querySelector(".regla path").setAttribute("d", trazosDe(porPilar[i]));
    poner(n.querySelector(".valor"), numero(porPilar[i][j], 1));
  });
  const corte = t >= ultima ? "" : `inset(-12px calc(${((1 - t / ultima) * 100).toFixed(2)}% - 5px) -12px -12px)`;
  app.querySelectorAll(".g-trayectoria .linea").forEach((n) => { n.style.clipPath = corte; });
  rotulosDelCuadro(t, t >= ultima);
  if (!globo.hidden && sobre) mostrarGlobo(globoDelCuadro(sobre), ...puntero);
}

// Los rótulos acompañan la punta de cada línea, con el valor de la edición que se ve
function rotulosDelCuadro(t, final) {
  const marco = app.querySelector(".g-trayectoria"), g = marco?.geometria;
  if (!g) return;
  const k = Math.floor(t), en = (v) => mezcla(v[k], v[k + 1] ?? v[k], t - k);
  const filas = repartir(g.rotulos.map(({ q, y }) => ({ q, fijo: y, y: final ? y : g.y(en(q.v)) })), 16, g.y0, g.y1);
  for (const { q, y, fijo } of filas) {
    const n = marco.querySelector(`[data-k="r${q.id}"]`);
    if (!n) continue;
    n.setAttribute("transform", final ? "" : `translate(${(en(g.x) - g.x.at(-1)).toFixed(1)} ${(y - fijo).toFixed(1)})`);
    poner(n.querySelector(".cifra"), g.formato(en(q.v)));
  }
}

// El globo de una región usa los valores del cuadro que se está viendo
const globoDelCuadro = (c) => {
  const i = I.region(c), { puntajes, puestos, anio } = pelicula.valores;
  return [D.regiones[i].n, `Edición|${anio}`, `Puntaje general|${numero(puntajes[i], 2)}`, `Puesto|${puestos[i]} de ${TOTAL}`];
};

function rodar(desde, hasta) {
  if (hasta === pelicula.hasta) return dibujarCuadro(pelicula.t); // la pantalla cambió, pero el destino es el mismo
  cancelAnimationFrame(pelicula.cuadro);
  Object.assign(pelicula, { t: desde, hasta });
  dibujarCuadro(desde);
  const pasos = Math.abs(hasta - desde), apertura = desde === 0 && pasos > 3;
  const duracion = apertura ? pasos * POR_EDICION : Math.min(900, pasos * POR_EDICION);
  let inicio = null;
  const mover = (ahora) => {
    inicio ??= ahora + (apertura ? 350 : 0);
    const f = duracion ? Math.max(0, Math.min(1, (ahora - inicio) / duracion)) : 1;
    pelicula.t = f === 1 ? hasta : desde + (hasta - desde) * (apertura ? f : 1 - (1 - f) ** 3);
    dibujarCuadro(pelicula.t);
    if (f < 1) pelicula.cuadro = requestAnimationFrame(mover); else pelicula.hasta = null;
  };
  pelicula.cuadro = requestAnimationFrame(mover);
}
function terminarPelicula() {
  cancelAnimationFrame(pelicula.cuadro);
  if (pelicula.hasta !== null && enPelicula()) dibujarCuadro(pelicula.hasta);
  if (pelicula.hasta !== null) pelicula.t = pelicula.hasta;
  pelicula.hasta = null;
}

// La vista breve puede estar más abajo en la página que la contiene: empieza cuando se ve
const mirilla = new IntersectionObserver(([x]) => {
  if (Q.p !== "muestra" || !x.isIntersecting || pelicula.vista) return;
  pelicula.vista = true;
  rodar(0, I.edicion(Q.e));
}, { threshold: 0.4 });

// Entrada de los gráficos y las barras al abrir una pantalla, cuando cada uno queda a la vista
const curva = "cubic-bezier(.23, 1, .32, 1)";
const entrada = new IntersectionObserver((lista) => {
  for (const { target: n, isIntersecting } of lista) {
    if (!isIntersecting) continue;
    entrada.unobserve(n);
    n.querySelectorAll(".linea").forEach((g) => g.animate([{ clipPath: "inset(-12px 100% -12px -12px)" }, { clipPath: "inset(-12px -12px -12px -12px)" }], { duration: 1100, easing: "cubic-bezier(.45, 0, .2, 1)" }));
    n.querySelectorAll(".punto, .punto-perfil, .fila-matriz, .cambio-region").forEach((g, i) => g.animate([{ opacity: 0 }, { opacity: getComputedStyle(g).opacity }], { duration: 300, delay: Math.min(i * 22, 700), fill: "backwards" }));
    if (n.matches(".barra-dato")) n.querySelector("i").animate([{ transform: "scaleX(0)" }, { transform: "none" }], { duration: 700, easing: curva });
  }
}, { threshold: 0.15 });
function animarEntrada() {
  entrada.disconnect();
  if (Q.p !== "muestra" && !matchMedia("(prefers-reduced-motion: reduce)").matches) app.querySelectorAll("main .grafico:not(.g-portada, .g-trayectoria), main .barra-dato:not(.carrera *)").forEach((n) => entrada.observe(n));
}

// Las filas que cambian de puesto se desplazan a su lugar nuevo
const lugarDeFilas = () => new Map([...app.querySelectorAll("[data-mueve] > [data-k]")].map((n) => [n, n.offsetTop]));
function moverFilas(antes) {
  for (const [n, y] of antes) {
    const d = n.isConnected ? y - n.offsetTop : 0;
    if (d) n.animate([{ transform: `translateY(${d}px)` }, { transform: "none" }], { duration: 600, easing: curva });
  }
}
