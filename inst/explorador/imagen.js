// Un gráfico de la pantalla como imagen PNG, con título, leyenda y fuente. Copia los estilos
// calculados de cada elemento, porque fuera de la página la hoja de estilos no se aplica.

const PROPIEDADES = ["fill", "stroke", "stroke-width", "stroke-dasharray", "stroke-linejoin", "stroke-linecap", "opacity", "font-family", "font-size", "font-weight", "font-stretch", "text-anchor", "paint-order", "vector-effect"];

function copiaConEstilos(original) {
  const copia = original.cloneNode(true), [a, b] = [original, copia].map((n) => [...n.querySelectorAll("*")]);
  a.forEach((n, i) => {
    const s = getComputedStyle(n);
    b[i].setAttribute("style", `${PROPIEDADES.map((p) => `${p}:${s.getPropertyValue(p)}`).join(";")}${n.style.transform ? `;transform:${n.style.transform}` : ""}`);
  });
  copia.querySelectorAll(".cursor, .cursor-punto").forEach((n) => n.remove());
  return copia;
}
const letras = () => [...document.styleSheets].flatMap((h) => [...h.cssRules]).filter((r) => r instanceof CSSFontFaceRule).map((r) => r.cssText).join("");

function enRenglones(texto, ancho, px, peso) {
  const salida = [""];
  for (const p of texto.split(" ")) {
    const junto = `${salida.at(-1)} ${p}`.trim();
    if (salida.at(-1) && anchoTexto(junto, px, peso) > ancho) salida.push(p); else salida[salida.length - 1] = junto;
  }
  return salida;
}

// Tamaño de cada imagen. No depende de la ventana, así que un teléfono descarga la misma.
const MEDIDAS = { mapa: [640, 760], evolucion: [980, 500], puestos: [980, 520], cambios: [1220, 420], perfil: [900, 420], rangos: [980, 760], brecha: [980, 480], brechas: [980, 420], diferencia: [1220, 300], dispersion: [980, 620], matriz: [1480, 1000], "matriz-pilar": [1180, 820] };

// Datos que acompañan a un dibujo que solo lleva códigos, como el mapa. Cada pantalla deja los suyos.
const LISTAS = {};
const RENGLON = 27, ANCHO_LISTA = 330;
function listaDeImagen(filas, x, y, estilo) {
  return filas.map((f, i) => {
    const b = y + i * RENGLON + 18, color = f.elegida ? "#c22f12" : "#13201f", peso = f.elegida ? 600 : 400;
    return `${f.elegida ? `<rect x="${x - 8}" y="${b - 18}" width="${ANCHO_LISTA + 16}" height="${RENGLON}" fill="#edf1f0"/>` : ""}<text x="${x + 20}" y="${b}" text-anchor="end" ${estilo(13, 400, "#41514f")}>${f.k}</text><text x="${x + 34}" y="${b}" ${estilo(13, 400, "#41514f")}>${f.c}</text><text x="${x + 90}" y="${b}" ${estilo(14, peso, color)}>${esc(f.n)}</text><text x="${x + ANCHO_LISTA}" y="${b}" text-anchor="end" ${estilo(14, 600, color)}>${esc(f.v)}</text>`;
  }).join("");
}

// Dibuja el gráfico con esa medida fuera de la vista, donde sí se le aplican los estilos
function dibujoSuelto(marco, w, h) {
  const nombre = marco.dataset.g, sonda = marco.cloneNode(false);
  sonda.removeAttribute("data-g");
  sonda.style.cssText = `display:block;position:absolute;left:-9999px;width:${w}px;max-width:none;height:${h}px`;
  sonda.append(desdeTexto(G[nombre]({ w, h, marco: {} })));
  marco.after(sonda);
  const copia = copiaConEstilos(sonda.querySelector("svg"));
  sonda.remove();
  return copia;
}

async function imagenDe(marco, titulo, detalle) {
  const [ancho, h] = MEDIDAS[marco.dataset.g], m = 28, lista = LISTAS[marco.dataset.g];
  const w = ancho + (lista ? ANCHO_LISTA + m : 0), W = w + m * 2;
  const estilo = (px, peso, color, familia = "Archivo") => `font-family="${familia}" font-size="${px}" font-weight="${peso}" fill="${color}"`;
  const leyenda = ["perfil", "diferencia"].includes(marco.dataset.g) ? Q.rs.split(",").map((r, i) => ({ n: regionDe(r).n, color: COLORES[i] })).filter((g) => marco.dataset.g === "perfil" || titulo.includes(g.n)) : [];
  const escala = marco.closest(".tarjeta").querySelector(".escala");
  let y = m, cabeza = "";
  for (const t of enRenglones(titulo, w * 0.92, 24, 600)) { y += 24; cabeza += `<text x="${m}" y="${y}" ${estilo(24, 600, "#13201f", "Archivo")}>${esc(t)}</text>`; y += 6; }
  for (const t of enRenglones(detalle, w, 14, 400)) { y += 18; cabeza += `<text x="${m}" y="${y}" ${estilo(14, 400, "#41514f")}>${esc(t)}</text>`; }
  if (leyenda.length) {
    let x = m; y += 26;
    for (const g of leyenda) {
      const largo = anchoTexto(g.n, 14, 600) + 34;
      if (x > m && x + largo > W - m) { x = m; y += 22; }
      cabeza += `<circle cx="${x + 5}" cy="${y - 5}" r="5" fill="${g.color}"/><text x="${x + 16}" y="${y}" ${estilo(14, 600, "#13201f")}>${esc(g.n)}</text>`;
      x += largo;
    }
  }
  if (escala) {
    const [a, b] = [...escala.querySelectorAll("span")].map((n) => n.textContent), x = m + anchoTexto(a, 13, 400) + 8;
    y += 26;
    cabeza += `<defs><linearGradient id="tonos">${TONOS.map((c, i) => `<stop offset="${i / (TONOS.length - 1)}" stop-color="${c}"/>`).join("")}</linearGradient></defs><text x="${m}" y="${y}" ${estilo(13, 400, "#41514f")}>${esc(a)}</text><rect x="${x}" y="${y - 9}" width="120" height="9" fill="url(#tonos)"/><text x="${x + 128}" y="${y}" ${estilo(13, 400, "#41514f")}>${esc(b)}</text>`;
  }
  y += 18;
  const dibujo = dibujoSuelto(marco, ancho, h), conLima = /LIM\*|Lima\*/.test(dibujo.textContent);
  const fuente = enRenglones(`${D.fuente} Elaborado con IncoreR Web.${conLima ? " Lima* reúne la provincia de Lima y el Callao." : ""}`, w, 12, 400), H = y + h + 14 + fuente.length * 16 + m;
  dibujo.setAttribute("x", m); dibujo.setAttribute("y", y);
  const filas = lista ? listaDeImagen(lista, m + ancho + m, y + Math.max(0, (h - lista.length * RENGLON) / 2), estilo) : "";
  const pie = fuente.map((t, i) => `<text x="${m}" y="${y + h + 26 + i * 16}" ${estilo(12, 400, "#586866")}>${esc(t)}</text>`).join("");
  const texto = `<svg xmlns="http://www.w3.org/2000/svg" width="${W}" height="${H}" viewBox="0 0 ${W} ${H}"><style>${letras()}</style><rect width="${W}" height="${H}" fill="#fff"/>${cabeza}${new XMLSerializer().serializeToString(dibujo)}${filas}${pie}</svg>`;
  return aImagen(texto, W, H);
}

// Un SVG completo como PNG, al doble de su tamaño
async function aImagen(texto, W, H) {
  const imagen = new Image();
  imagen.src = `data:image/svg+xml;charset=utf-8,${encodeURIComponent(texto)}`;
  await imagen.decode();
  await new Promise((listo) => setTimeout(listo, 120)); // Safari carga las letras después de la imagen
  const lienzo = Object.assign(document.createElement("canvas"), { width: W * 2, height: H * 2 });
  lienzo.getContext("2d").drawImage(imagen, 0, 0, W * 2, H * 2);
  return new Promise((listo, falla) => lienzo.toBlob((b) => (b ? listo(b) : falla(new Error("sin imagen"))), "image/png"));
}
