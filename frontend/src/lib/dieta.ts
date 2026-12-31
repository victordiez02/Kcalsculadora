import {
  ALIMENTOS,
  alimento,
  type Alergeno,
  type AlimentoId,
  type Seccion,
} from "@/datos/alimentos";
import { PLATOS, plato, type Momento, type Plato } from "@/datos/platos";
import type { Macros } from "@/types";

export type Supermercado = "mercadona" | "carrefour" | "lidl" | "dia";
export type Variedad = "baja" | "media" | "alta";
export type NumComidas = "3" | "4" | "5";

export interface Preferencias {
  supermercado: Supermercado;
  numComidas: NumComidas;
  variedad: Variedad;
  intolerancias: Alergeno[];
  evitar: string[];
  favoritos: string[];
}

export interface Objetivos {
  kcal: number;
  macros: Macros;
}

export interface Racion {
  id: AlimentoId;
  gramos: number;
}

export interface Comida {
  momento: Momento;
  platoId: string;
  raciones: Racion[];
}

/** Un menú diario. El día `d` de la semana usa el menú `d % menus.length`. */
export type Menu = Comida[];

export interface Semana {
  menus: Menu[];
  objetivos: Objetivos;
  preferencias: Preferencias;
}

export const DIAS = [
  "Lunes",
  "Martes",
  "Miércoles",
  "Jueves",
  "Viernes",
  "Sábado",
  "Domingo",
] as const;

export const MENUS_POR_VARIEDAD: Record<Variedad, number> = { baja: 2, media: 4, alta: 7 };

/** Momentos del día y parte de las calorías que lleva cada uno. */
const REPARTO: Record<NumComidas, [Momento, number][]> = {
  "3": [
    ["Desayuno", 0.26],
    ["Comida", 0.41],
    ["Cena", 0.33],
  ],
  "4": [
    ["Desayuno", 0.22],
    ["Comida", 0.36],
    ["Merienda", 0.13],
    ["Cena", 0.29],
  ],
  "5": [
    ["Desayuno", 0.2],
    ["Media mañana", 0.1],
    ["Comida", 0.33],
    ["Merienda", 0.11],
    ["Cena", 0.26],
  ],
};

const MACROS = ["proteinas", "grasas", "carbohidratos"] as const;

const normalizar = (s: string) =>
  s
    .normalize("NFD")
    .replace(/\p{Diacritic}/gu, "")
    .toLowerCase()
    .trim();

/** «lentejas» y «lenteja» deben reconocerse como el mismo alimento. */
const raiz = (s: string) => normalizar(s).replace(/(es|s)$/, "");

function coincide(id: AlimentoId, termino: string): boolean {
  const { nombre, alias = "" } = alimento(id);
  const buscado = raiz(termino);
  return buscado !== "" && normalizar(`${nombre} ${alias}`).includes(buscado);
}

export function totales(raciones: Racion[]): Objetivos {
  const macros: Macros = { proteinas: 0, grasas: 0, carbohidratos: 0 };
  for (const { id, gramos } of raciones) {
    for (const k of MACROS) macros[k] += (alimento(id).macros[k] * gramos) / 100;
  }
  return { kcal: macros.proteinas * 4 + macros.grasas * 9 + macros.carbohidratos * 4, macros };
}

export const totalesMenu = (menu: Menu) => totales(menu.flatMap((c) => c.raciones));

/** Un día cuadra si las calorías se desvían menos de un 5 % y cada macro, menos de un 10 %. */
export function cuadra(menu: Menu, objetivos: Objetivos): boolean {
  const { kcal, macros } = totalesMenu(menu);
  const cerca = (real: number, meta: number, margen: number) =>
    Math.abs(real - meta) <= Math.max(meta, 1) * margen;
  return (
    cerca(kcal, objetivos.kcal, 0.05) &&
    MACROS.every((k) => cerca(macros[k], objetivos.macros[k], 0.1))
  );
}

export function permitido(p: Plato, prefs: Preferencias): boolean {
  return p.ingredientes.every(
    ([id]) =>
      !alimento(id).alergenos?.some((a) => prefs.intolerancias.includes(a)) &&
      !prefs.evitar.some((t) => coincide(id, t)),
  );
}

const favoritosEn = (p: Plato, prefs: Preferencias) =>
  prefs.favoritos.filter((t) => p.ingredientes.some(([id]) => coincide(id, t))).length;

/** Platos posibles para un momento, primero los que llevan alimentos favoritos. */
export function candidatos(momento: Momento, prefs: Preferencias): Plato[] {
  return PLATOS.filter((p) => p.momentos.includes(momento) && permitido(p, prefs)).sort(
    (a, b) => favoritosEn(b, prefs) - favoritosEn(a, prefs),
  );
}

/**
 * Ajusta los gramos de un día para cuadrar sus macros: mínimos cuadrados con
 * límites por ingrediente, para no deformar los platos.
 */
export function ajustarDia(
  elegidos: { momento: Momento; platoId: string }[],
  objetivos: Objetivos,
  numComidas: NumComidas,
): Menu {
  const reparto = new Map(REPARTO[numComidas]);
  // Los topes están pensados para unas 2000 kcal: quien necesita más, come raciones mayores.
  const holgura = Math.max(1, objetivos.kcal / 2000);
  const variables = elegidos.flatMap(({ momento, platoId }, comida) => {
    const base = plato(platoId).ingredientes;
    const kcalBase = totales(base.map(([id, gramos]) => ({ id, gramos }))).kcal;
    const escala = ((reparto.get(momento) ?? 0) * objetivos.kcal) / kcalBase;
    return base.map(([id, gramos]) => {
      const { macros, max: tope = Infinity } = alimento(id);
      const max = tope * holgura;
      const kcal100 = macros.proteinas * 4 + macros.grasas * 9 + macros.carbohidratos * 4;
      // La verdura apenas aporta calorías: se mantiene cerca de una ración normal.
      const esVerdura = kcal100 < 50;
      const inicial = Math.min(gramos * (esVerdura ? Math.sqrt(escala) : escala), max);
      return {
        comida,
        id,
        inicial,
        min: inicial * (esVerdura ? 0.7 : 0.35),
        max: Math.min(inicial * (esVerdura ? 1.4 : 2.2), max),
        aporte: MACROS.map((k) => macros[k] / 100 / Math.max(objetivos.macros[k], 1)),
        gramos: inicial,
      };
    });
  });

  const suma = MACROS.map((_, k) => variables.reduce((s, v) => s + v.aporte[k] * v.gramos, 0));
  const apego = 0.002;
  for (let vuelta = 0; vuelta < 400; vuelta++) {
    for (const v of variables) {
      let gradiente = (apego * (v.gramos - v.inicial)) / v.inicial ** 2;
      let curvatura = apego / v.inicial ** 2;
      v.aporte.forEach((a, k) => {
        gradiente += a * (suma[k] - 1);
        curvatura += a * a;
      });
      const nuevo = Math.min(Math.max(v.gramos - gradiente / curvatura, v.min), v.max);
      v.aporte.forEach((a, k) => (suma[k] += a * (nuevo - v.gramos)));
      v.gramos = nuevo;
    }
  }

  return elegidos.map(({ momento, platoId }, i) => ({
    momento,
    platoId,
    raciones: variables
      .filter((v) => v.comida === i)
      .map(({ id, gramos }) => ({ id, gramos: redondear(id, gramos) })),
  }));
}

function redondear(id: AlimentoId, gramos: number): number {
  const paso = alimento(id).pieza?.gramos ?? (gramos < 20 ? 1 : 5);
  return Math.max(paso, Math.round(gramos / paso) * paso);
}

/** Crea la semana. `vuelta` cambia los platos elegidos sin tocar las preferencias. */
export function crearSemana(objetivos: Objetivos, prefs: Preferencias, vuelta = 0): Semana {
  const momentos = REPARTO[prefs.numComidas].map(([momento]) => momento);
  const nMenus = MENUS_POR_VARIEDAD[prefs.variedad];
  const opciones = momentos.map((momento) => {
    const lista = candidatos(momento, prefs);
    if (lista.length === 0) {
      throw new Error(
        `No quedan platos para ${momento.toLowerCase()} con esas alergias y alimentos descartados. Quita alguno para continuar.`,
      );
    }
    return lista;
  });

  const usos = new Map<string, number>();
  const menus: Menu[] = [];
  for (let i = 0; i < nMenus; i++) {
    const hoy: string[] = [];
    const elegidos = momentos.map((momento, k) => {
      // El menos repetido en la semana y que no esté ya en el mismo día.
      const lista = opciones[k];
      const giro = (vuelta * nMenus) % lista.length;
      const orden = [...lista.slice(giro), ...lista.slice(0, giro)];
      const coste = (p: Plato) => (usos.get(p.id) ?? 0) + (hoy.includes(p.id) ? 100 : 0);
      const elegido = orden.reduce((mejor, p) => (coste(p) < coste(mejor) ? p : mejor));
      hoy.push(elegido.id);
      usos.set(elegido.id, (usos.get(elegido.id) ?? 0) + 1);
      return { momento, platoId: elegido.id };
    });
    menus.push(ajustarDia(elegidos, objetivos, prefs.numComidas));
  }
  return { menus, objetivos, preferencias: prefs };
}

export const indiceMenu = (semana: Semana, dia: number) => dia % semana.menus.length;

/** Días que comparten menú con `dia`, sin incluirlo. */
export function diasIguales(semana: Semana, dia: number): string[] {
  return DIAS.filter((_, d) => d !== dia && indiceMenu(semana, d) === indiceMenu(semana, dia));
}

/** Hasta tres platos por los que cambiar una comida. */
export function alternativas(semana: Semana, menu: number, comida: number): Plato[] {
  const enElDia = semana.menus[menu].map((c) => c.platoId);
  const usados = new Set(semana.menus.flat().map((c) => c.platoId));
  return candidatos(semana.menus[menu][comida].momento, semana.preferencias)
    .filter((p) => !enElDia.includes(p.id))
    .sort((a, b) => Number(usados.has(a.id)) - Number(usados.has(b.id)))
    .slice(0, 3);
}

/** Cambia un plato y reajusta los gramos del resto del día. */
export function cambiarPlato(semana: Semana, menu: number, comida: number, id: string): Semana {
  const elegidos = semana.menus[menu].map(({ momento, platoId }, i) => ({
    momento,
    platoId: i === comida ? id : platoId,
  }));
  const nuevo = ajustarDia(elegidos, semana.objetivos, semana.preferencias.numComidas);
  return { ...semana, menus: semana.menus.map((m, i) => (i === menu ? nuevo : m)) };
}

/** Todo lo que hace falta para los siete días, agrupado por sección del súper. */
export function listaCompra(semana: Semana): { seccion: Seccion; productos: Racion[] }[] {
  const total = new Map<AlimentoId, number>();
  DIAS.forEach((_, d) => {
    for (const { id, gramos } of semana.menus[indiceMenu(semana, d)].flatMap((c) => c.raciones)) {
      total.set(id, (total.get(id) ?? 0) + gramos);
    }
  });
  const secciones: Seccion[] = [
    "Fruta y verdura",
    "Carne y pescado",
    "Huevos y lácteos",
    "Despensa",
  ];
  return secciones
    .map((seccion) => ({
      seccion,
      productos: [...total]
        .filter(([id]) => ALIMENTOS[id].seccion === seccion)
        .map(([id, gramos]) => ({ id, gramos }))
        .sort((a, b) => b.gramos - a.gramos),
    }))
    .filter((s) => s.productos.length > 0);
}

export function cantidad({ id, gramos }: Racion): string {
  const { pieza } = alimento(id);
  if (pieza) {
    const n = Math.round(gramos / pieza.gramos);
    return `${n} ${n === 1 ? "ud." : "uds."}`;
  }
  if (gramos >= 1000) {
    return `${(gramos / 1000).toLocaleString("es-ES", { maximumFractionDigits: 2 })} kg`;
  }
  return `${gramos} g`;
}

/** Conserva los platos y recalcula los gramos para otros objetivos. */
export function reajustarSemana(semana: Semana, objetivos: Objetivos): Semana {
  return {
    ...semana,
    objetivos,
    menus: semana.menus.map((m) => ajustarDia(m, objetivos, semana.preferencias.numComidas)),
  };
}
