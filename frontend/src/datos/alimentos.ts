import type { Macros } from "@/types";

export type Alergeno =
  | "gluten"
  | "lactosa"
  | "frutos_secos"
  | "huevo"
  | "pescado"
  | "marisco"
  | "soja"
  | "sesamo";

export type Seccion = "Fruta y verdura" | "Carne y pescado" | "Huevos y lácteos" | "Despensa";

export interface Alimento {
  nombre: string;
  seccion: Seccion;
  /** Gramos por cada 100 g, en crudo salvo que el nombre diga otra cosa. */
  macros: Macros;
  alergenos?: Alergeno[];
  /** Palabras por las que también se reconoce en «no me gusta» y «me encanta». */
  alias?: string;
  /** Tope razonable en una sola comida. */
  max?: number;
  /** Peso de una pieza, si se compra y se cuenta por unidades. */
  pieza?: { gramos: number };
}

const m = (proteinas: number, grasas: number, carbohidratos: number): Macros => ({
  proteinas,
  grasas,
  carbohidratos,
});

const huerta = "Fruta y verdura";
const carne = "Carne y pescado";
const nevera = "Huevos y lácteos";
const despensa = "Despensa";

/** Alimentos de ejemplo del mock. La API usará los productos reales de cada súper. */
export const ALIMENTOS = {
  pollo: { nombre: "Pechuga de pollo", seccion: carne, macros: m(23, 2, 0), max: 300 },
  pavo: { nombre: "Pechuga de pavo", seccion: carne, macros: m(24, 1.5, 0), max: 300 },
  ternera: { nombre: "Ternera magra", seccion: carne, macros: m(21, 5, 0), max: 280 },
  salmon: {
    nombre: "Salmón",
    seccion: carne,
    macros: m(20, 13, 0),
    alergenos: ["pescado"],
    alias: "pescado",
    max: 250,
  },
  merluza: {
    nombre: "Merluza",
    seccion: carne,
    macros: m(17, 1.5, 0),
    alergenos: ["pescado"],
    alias: "pescado",
    max: 350,
  },
  atun: {
    nombre: "Atún al natural",
    seccion: despensa,
    macros: m(24, 1, 0),
    alergenos: ["pescado"],
    alias: "pescado",
    max: 200,
  },
  gambas: {
    nombre: "Gambas peladas",
    seccion: carne,
    macros: m(20, 1, 0),
    alergenos: ["marisco"],
    alias: "marisco",
    max: 300,
  },
  huevo: {
    nombre: "Huevo",
    seccion: nevera,
    macros: m(12.5, 10, 0.7),
    alergenos: ["huevo"],
    max: 220,
    pieza: { gramos: 55 },
  },
  claras: {
    nombre: "Claras de huevo",
    seccion: nevera,
    macros: m(11, 0.2, 0.7),
    alergenos: ["huevo"],
    max: 250,
  },
  tofu: {
    nombre: "Tofu firme",
    seccion: despensa,
    macros: m(14, 8, 2),
    alergenos: ["soja"],
    max: 300,
  },
  skyr: {
    nombre: "Skyr natural",
    seccion: nevera,
    macros: m(11, 0.2, 4),
    alergenos: ["lactosa"],
    alias: "yogur lácteos",
    max: 400,
  },
  yogur: {
    nombre: "Yogur griego",
    seccion: nevera,
    macros: m(6, 5, 4),
    alergenos: ["lactosa"],
    alias: "lácteos",
    max: 300,
  },
  quesoFresco: {
    nombre: "Queso fresco batido",
    seccion: nevera,
    macros: m(8, 0.2, 3.5),
    alergenos: ["lactosa"],
    alias: "lácteos",
    max: 400,
  },
  feta: {
    nombre: "Queso feta",
    seccion: nevera,
    macros: m(15, 21, 1),
    alergenos: ["lactosa"],
    alias: "lácteos",
    max: 60,
  },
  arroz: { nombre: "Arroz", seccion: despensa, macros: m(7, 0.7, 78), max: 160 },
  quinoa: { nombre: "Quinoa", seccion: despensa, macros: m(14, 6, 62), max: 150 },
  pasta: {
    nombre: "Macarrones integrales",
    seccion: despensa,
    macros: m(13, 2.5, 66),
    alergenos: ["gluten"],
    alias: "pasta",
    max: 170,
  },
  cuscus: {
    nombre: "Cuscús",
    seccion: despensa,
    macros: m(12.5, 1.5, 72),
    alergenos: ["gluten"],
    max: 150,
  },
  avena: {
    nombre: "Copos de avena",
    seccion: despensa,
    macros: m(13, 7, 60),
    alergenos: ["gluten"],
    max: 140,
  },
  pan: {
    nombre: "Pan integral",
    seccion: despensa,
    macros: m(10, 3, 43),
    alergenos: ["gluten"],
    max: 200,
  },
  tortitas: {
    nombre: "Tortitas de maíz",
    seccion: despensa,
    macros: m(8, 2.5, 80),
    max: 90,
  },
  lentejas: {
    nombre: "Lentejas",
    seccion: despensa,
    macros: m(24, 1.5, 52),
    alias: "legumbres",
    max: 150,
  },
  garbanzos: {
    nombre: "Garbanzos cocidos",
    seccion: despensa,
    macros: m(8, 2.5, 20),
    alias: "legumbres",
    max: 350,
  },
  hummus: {
    nombre: "Hummus",
    seccion: despensa,
    macros: m(7, 16, 12),
    alergenos: ["sesamo"],
    alias: "legumbres garbanzos",
    max: 80,
  },
  patata: { nombre: "Patata", seccion: huerta, macros: m(2, 0.1, 17), max: 500 },
  boniato: { nombre: "Boniato", seccion: huerta, macros: m(1.6, 0.1, 20), max: 450 },
  brocoli: { nombre: "Brócoli", seccion: huerta, macros: m(2.8, 0.4, 4), max: 250 },
  espinacas: { nombre: "Espinacas", seccion: huerta, macros: m(2.9, 0.4, 1.4), max: 200 },
  judias: { nombre: "Judías verdes", seccion: huerta, macros: m(1.8, 0.2, 4.5), max: 250 },
  calabacin: { nombre: "Calabacín", seccion: huerta, macros: m(1.2, 0.3, 2.5), max: 250 },
  zanahoria: { nombre: "Zanahoria", seccion: huerta, macros: m(0.9, 0.2, 7), max: 200 },
  pimiento: { nombre: "Pimiento rojo", seccion: huerta, macros: m(1, 0.3, 5), max: 200 },
  tomate: { nombre: "Tomate cherry", seccion: huerta, macros: m(0.9, 0.2, 3), max: 250 },
  aguacate: { nombre: "Aguacate", seccion: huerta, macros: m(2, 15, 2), max: 120 },
  platano: {
    nombre: "Plátano",
    seccion: huerta,
    macros: m(1.1, 0.3, 21),
    alias: "fruta",
    max: 250,
  },
  manzana: {
    nombre: "Manzana",
    seccion: huerta,
    macros: m(0.3, 0.2, 12),
    alias: "fruta",
    max: 300,
  },
  naranja: { nombre: "Naranja", seccion: huerta, macros: m(0.9, 0.1, 9), alias: "fruta", max: 350 },
  frutosRojos: {
    nombre: "Frutos rojos",
    seccion: huerta,
    macros: m(0.8, 0.4, 8),
    alias: "fruta fresas arándanos",
    max: 200,
  },
  nueces: {
    nombre: "Nueces",
    seccion: despensa,
    macros: m(15, 65, 7),
    alergenos: ["frutos_secos"],
    alias: "frutos secos",
    max: 35,
  },
  almendras: {
    nombre: "Almendras",
    seccion: despensa,
    macros: m(21, 50, 9),
    alergenos: ["frutos_secos"],
    alias: "frutos secos",
    max: 40,
  },
  aceite: { nombre: "Aceite de oliva", seccion: despensa, macros: m(0, 100, 0), max: 20 },
} satisfies Record<string, Alimento>;

export type AlimentoId = keyof typeof ALIMENTOS;

export const alimento = (id: AlimentoId): Alimento => ALIMENTOS[id];
