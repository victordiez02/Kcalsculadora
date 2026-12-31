import { jsPDF } from "jspdf";

import { entero } from "@/lib/formato";
import { cantidad, DIAS, listaCompra, menuDe, type Dia } from "@/lib/menu";
import type { ComidaMenu, Macros, SemanaMenu } from "@/types";

const FUENTES = [
  { archivo: "fraunces-600", nombre: "display" },
  { archivo: "inter-400", nombre: "body" },
  { archivo: "jetbrains-mono-500", nombre: "mono" },
] as const;
type Fuente = (typeof FUENTES)[number]["nombre"];

const TINTA = "#3a3128";
const BRASA = "#b84d25";
const TENUE = "#7a6d5f";
const COLOR_MACRO = { proteinas: "#B05542", grasas: "#D4A852", carbohidratos: "#4C8059" };

// A4 apaisado, en milímetros.
const ANCHO = 297;
const ALTO = 210;
const MARGEN = 12;
const UTIL = ANCHO - 2 * MARGEN;
/** Milímetros que ocupa un punto tipográfico. */
const PT = 25.4 / 72;

export type CargarFuente = (archivo: string) => Promise<ArrayBuffer>;

const desdeLaWeb: CargarFuente = async (archivo) => {
  const res = await fetch(`/fonts/${archivo}.ttf`);
  if (!res.ok) throw new Error(`No se ha podido cargar la fuente ${archivo}`);
  return res.arrayBuffer();
};

/** Portada con la semana, los días con sus gramos y la lista de la compra. */
export async function crearPdf(semana: SemanaMenu, cargar = desdeLaWeb): Promise<jsPDF> {
  const doc = new jsPDF({ orientation: "landscape", format: "a4", compress: true });
  await Promise.all(
    FUENTES.map(async ({ archivo, nombre }) => {
      const bytes = new Uint8Array(await cargar(archivo));
      let binario = "";
      for (const b of bytes) binario += String.fromCharCode(b);
      doc.addFileToVFS(`${archivo}.ttf`, btoa(binario));
      doc.addFont(`${archivo}.ttf`, nombre, "normal");
    }),
  );
  doc.setProperties({ title: "Menú semanal", creator: "Kcalsculadora" });

  /** Escribe y devuelve la altura a la que sigue el texto. */
  function texto(
    contenido: string,
    x: number,
    y: number,
    o: { fuente?: Fuente; pt?: number; color?: string; ancho?: number; derecha?: boolean } = {},
  ): number {
    const { fuente = "body", pt = 9, color = TINTA, ancho, derecha } = o;
    doc.setFont(fuente, "normal").setFontSize(pt).setTextColor(color);
    const lineas: string[] = ancho ? doc.splitTextToSize(contenido, ancho) : [contenido];
    const salto = pt * PT * 1.22;
    lineas.forEach((l, i) => doc.text(l, x, y + i * salto, { align: derecha ? "right" : "left" }));
    return y + lineas.length * salto;
  }

  function cabecera(titulo: string, detalle: string) {
    texto(titulo, MARGEN, MARGEN + 8, { fuente: "display", pt: 24 });
    texto(detalle, ANCHO - MARGEN, MARGEN + 8, { pt: 9, color: TENUE, derecha: true });
    doc.setFillColor(TINTA).rect(MARGEN, MARGEN + 13, UTIL, 1.6, "F");
  }

  function barra(m: Macros, x: number, y: number, ancho: number) {
    const partes = [
      [COLOR_MACRO.proteinas, m.proteinas * 4],
      [COLOR_MACRO.grasas, m.grasas * 9],
      [COLOR_MACRO.carbohidratos, m.carbohidratos * 4],
    ] as const;
    const total = Math.max(
      partes.reduce((t, [, k]) => t + k, 0),
      1,
    );
    let desde = x;
    for (const [color, kcal] of partes) {
      const largo = (kcal / total) * ancho;
      doc.setFillColor(color).rect(desde, y, largo, 1.8, "F");
      desde += largo;
    }
  }

  /** Ficha colgada de la línea superior, como una comanda. */
  function ficha(x: number, y: number, ancho: number, alto: number) {
    doc.setDrawColor(TINTA).setLineWidth(0.35).setLineDashPattern([], 0);
    doc.rect(x, y, ancho, alto, "S");
  }

  function total(kcal: number, macros: Macros, x: number, y: number, ancho: number) {
    texto(`${entero(kcal)} kcal`, x, y, { fuente: "display", pt: 12 });
    barra(macros, x, y + 2.2, ancho);
    texto(
      `P ${entero(macros.proteinas)}  G ${entero(macros.grasas)}  C ${entero(macros.carbohidratos)} g`,
      x,
      y + 8,
      { fuente: "mono", pt: 7, color: TENUE },
    );
  }

  // 1. La semana de un vistazo
  cabecera("Tu semana", "Kcalsculadora");
  const hueco = 2.5;
  const columna = (UTIL - hueco * 6) / 7;
  const arriba = MARGEN + 14.6;
  const alto = ALTO - arriba - MARGEN - 8;
  DIAS.forEach((dia, i) => {
    const menu = menuDe(semana, dia);
    const x = MARGEN + i * (columna + hueco);
    const dentro = x + 3;
    ficha(x, arriba, columna, alto);
    texto(dia, dentro, arriba + 9, { fuente: "display", pt: 15 });
    // Mismo alto para cada comida: así se leen también en horizontal, de un día a otro.
    const paso = (alto - 32) / menu.comidas.length;
    menu.comidas.forEach((c, k) => {
      const y = texto(c.nombre, dentro, arriba + 19 + k * paso, {
        fuente: "mono",
        pt: 7.5,
        color: BRASA,
      });
      texto(c.plato, dentro, y + 1.2, { pt: 10, ancho: columna - 5 });
    });
    total(menu.kcal, menu.macros, dentro, arriba + alto - 11, columna - 6);
  });
  texto(
    "Menú de ejemplo, no calculado para ti: no tiene en cuenta tus calorías ni tus alergias.",
    MARGEN,
    ALTO - MARGEN,
    { pt: 8, color: TENUE },
  );

  // 2. Dos días por página, con los gramos
  function filaDia(dia: Dia, y0: number, altoFila: number) {
    const menu = menuDe(semana, dia);
    texto(dia, MARGEN, y0 + 7, { fuente: "display", pt: 18 });
    texto(`${entero(menu.kcal)} kcal`, ANCHO - MARGEN, y0 + 7, {
      fuente: "mono",
      pt: 10,
      derecha: true,
    });
    doc.setFillColor(TINTA).rect(MARGEN, y0 + 10, UTIL, 1.6, "F");
    const n = menu.comidas.length;
    const ancho = (UTIL - 4 * (n - 1)) / n;
    menu.comidas.forEach((c, i) =>
      fichaComida(c, MARGEN + i * (ancho + 4), y0 + 11.6, ancho, altoFila - 14),
    );
  }

  function fichaComida(c: ComidaMenu, x: number, y0: number, ancho: number, altoFicha: number) {
    const dentro = x + 4;
    const util = ancho - 8;
    ficha(x, y0, ancho, altoFicha);
    let y = texto(c.nombre, dentro, y0 + 7, { fuente: "mono", pt: 8, color: BRASA }) + 1;
    y = texto(c.plato, dentro, y, { fuente: "display", pt: 12, ancho: util }) + 2;
    for (const p of c.productos) {
      const peso = cantidad(p);
      texto(peso, x + ancho - 4, y, { fuente: "mono", pt: 8.5, derecha: true });
      const finPeso = doc.getTextWidth(peso);
      texto(p.ingrediente, dentro, y, { pt: 9 });
      const inicio = dentro + doc.getTextWidth(p.ingrediente) + 1.5;
      doc.setDrawColor(TENUE).setLineWidth(0.2).setLineDashPattern([0.3, 1.1], 0);
      doc.line(inicio, y, x + ancho - 5.5 - finPeso, y);
      y += 5;
    }
    total(c.kcal, c.macros, dentro, y0 + altoFicha - 11, util);
  }

  const altoFila = (ALTO - 2 * MARGEN - 6) / 2;
  DIAS.forEach((dia, i) => {
    if (i % 2 === 0) doc.addPage();
    filaDia(dia, MARGEN + (i % 2) * (altoFila + 6), altoFila);
  });

  // 3. La compra
  doc.addPage();
  cabecera("Lista de la compra", "Para siete días y una persona. Pesos en crudo.");
  const secciones = listaCompra(semana);
  const anchoSeccion = (UTIL - 8 * (secciones.length - 1)) / secciones.length;
  secciones.forEach(({ seccion, productos }, i) => {
    const x = MARGEN + i * (anchoSeccion + 8);
    let y = texto(seccion, x, MARGEN + 24, { fuente: "display", pt: 13 }) + 3;
    for (const p of productos) {
      doc.setDrawColor(TINTA).setLineWidth(0.35).setLineDashPattern([], 0);
      doc.rect(x, y - 3, 3.4, 3.4, "S");
      texto(p.ingrediente, x + 6, y, { pt: 9.5 });
      texto(cantidad(p), x + anchoSeccion, y, { fuente: "mono", pt: 9, derecha: true });
      y += 8;
    }
  });

  return doc;
}

export async function descargarPdf(semana: SemanaMenu) {
  (await crearPdf(semana)).save("menu-semanal.pdf");
}
