import { describe, expect, it } from "vitest";

import { ALIMENTOS, alimento, type Alergeno } from "@/datos/alimentos";
import { plato } from "@/datos/platos";
import {
  alternativas,
  cambiarPlato,
  cantidad,
  candidatos,
  crearSemana,
  cuadra,
  DIAS,
  diasIguales,
  indiceMenu,
  listaCompra,
  reajustarSemana,
  totalesMenu,
  type Objetivos,
  type Preferencias,
} from "@/lib/dieta";

const prefs: Preferencias = {
  supermercado: "mercadona",
  numComidas: "4",
  variedad: "alta",
  intolerancias: [],
  evitar: [],
  favoritos: [],
};

const objetivos = (proteinas: number, grasas: number, carbohidratos: number): Objetivos => ({
  kcal: proteinas * 4 + grasas * 9 + carbohidratos * 4,
  macros: { proteinas, grasas, carbohidratos },
});

const definicion = objetivos(140, 56, 259);

const TODAS: Alergeno[] = [
  "gluten",
  "lactosa",
  "frutos_secos",
  "huevo",
  "pescado",
  "marisco",
  "soja",
  "sesamo",
];

describe("crearSemana", () => {
  it.each([
    ["una mujer en déficit", objetivos(110, 50, 125)],
    ["un hombre en déficit", definicion],
    ["un volumen", objetivos(144, 80, 440)],
  ])("cuadra las calorías para %s", (_, meta) => {
    for (const numComidas of ["3", "4", "5"] as const) {
      for (const menu of crearSemana(meta, { ...prefs, numComidas }).menus) {
        expect(Math.abs(totalesMenu(menu).kcal / meta.kcal - 1)).toBeLessThan(0.05);
      }
    }
  });

  it("reconoce cuándo un día no cuadra con el objetivo", () => {
    const [menu] = crearSemana(definicion, prefs).menus;

    expect(cuadra(menu, definicion)).toBe(true);
    expect(cuadra(menu, objetivos(170, 56, 229))).toBe(false);
  });

  it.each([
    ["baja", 2],
    ["media", 4],
    ["alta", 7],
  ] as const)("con variedad %s crea %i menús", (variedad, n) => {
    const semana = crearSemana(definicion, { ...prefs, variedad });

    expect(semana.menus).toHaveLength(n);
    expect(new Set(semana.menus.map((m) => m.map((c) => c.platoId).join())).size).toBe(n);
  });

  it("no repite plato en el mismo día", () => {
    for (const menu of crearSemana(definicion, { ...prefs, numComidas: "5" }).menus) {
      expect(new Set(menu.map((c) => c.platoId)).size).toBe(menu.length);
    }
  });

  it.each([...TODAS.map((a) => [a]), TODAS])("respeta las alergias: %s", (...intolerancias) => {
    const semana = crearSemana(definicion, {
      ...prefs,
      numComidas: "5",
      intolerancias: intolerancias as Alergeno[],
    });

    const usados = semana.menus.flat().flatMap((c) => c.raciones.map((r) => alimento(r.id)));
    for (const { alergenos = [] } of usados) {
      expect(alergenos.some((a) => (intolerancias as Alergeno[]).includes(a))).toBe(false);
    }
  });

  it("descarta alimentos sin mirar tildes, plurales ni mayúsculas", () => {
    const ids = candidatos("Comida", { ...prefs, evitar: ["Brocoli", "legumbres"] }).flatMap((p) =>
      p.ingredientes.map(([id]) => id),
    );

    expect(ids).not.toContain("brocoli");
    expect(ids).not.toContain("lentejas");
    expect(ids).not.toContain("garbanzos");
  });

  it("empieza por los platos con alimentos favoritos", () => {
    const [primero] = candidatos("Cena", { ...prefs, favoritos: ["merluza"] });

    expect(primero.id).toBe("merluza-patata");
  });

  it("explica por qué no puede crear el menú", () => {
    const evitar = Object.values(ALIMENTOS).map((a) => a.nombre);

    expect(() => crearSemana(definicion, { ...prefs, evitar })).toThrow(
      "No quedan platos para desayuno",
    );
  });

  it("propone otros platos al pedir otra semana", () => {
    const media = { ...prefs, variedad: "media" } as const;

    expect(crearSemana(definicion, media, 1).menus).not.toEqual(
      crearSemana(definicion, media).menus,
    );
  });
});

describe("cambios en la semana", () => {
  const semana = crearSemana(definicion, { ...prefs, variedad: "media" });

  it("cambia un solo plato y vuelve a cuadrar el día", () => {
    const [opcion] = alternativas(semana, 0, 1);

    const nueva = cambiarPlato(semana, 0, 1, opcion.id);

    expect(nueva.menus[0].map((c) => c.platoId)).toEqual(
      semana.menus[0].map((c, i) => (i === 1 ? opcion.id : c.platoId)),
    );
    expect(nueva.menus.slice(1)).toEqual(semana.menus.slice(1));
    expect(Math.abs(totalesMenu(nueva.menus[0]).kcal / definicion.kcal - 1)).toBeLessThan(0.05);
  });

  it("solo ofrece platos del mismo momento que no estén ya en el día", () => {
    const opciones = alternativas(semana, 0, 1);

    expect(opciones).toHaveLength(3);
    for (const { id } of opciones) {
      expect(plato(id).momentos).toContain("Comida");
      expect(semana.menus[0].map((c) => c.platoId)).not.toContain(id);
    }
  });

  it("indica qué días comparten menú", () => {
    expect(diasIguales(semana, 0)).toEqual(["Viernes"]);
    expect(diasIguales(semana, 3)).toEqual([]);
  });

  it("mantiene los platos al cambiar de objetivo", () => {
    const meta = objetivos(144, 80, 380);

    const nueva = reajustarSemana(semana, meta);

    expect(nueva.menus.flat().map((c) => c.platoId)).toEqual(
      semana.menus.flat().map((c) => c.platoId),
    );
    expect(Math.abs(totalesMenu(nueva.menus[0]).kcal / meta.kcal - 1)).toBeLessThan(0.05);
  });
});

describe("listaCompra", () => {
  it("suma lo que se come en los siete días", () => {
    const semana = crearSemana(definicion, { ...prefs, variedad: "baja" });
    const comido = DIAS.reduce(
      (s, _, d) =>
        s +
        semana.menus[indiceMenu(semana, d)]
          .flatMap((c) => c.raciones)
          .reduce((t, r) => t + r.gramos, 0),
      0,
    );

    const comprado = listaCompra(semana)
      .flatMap((s) => s.productos)
      .reduce((t, p) => t + p.gramos, 0);

    expect(comprado).toBe(comido);
  });

  it("escribe las cantidades como se compran", () => {
    expect(cantidad({ id: "huevo", gramos: 55 })).toBe("1 ud.");
    expect(cantidad({ id: "huevo", gramos: 110 })).toBe("2 uds.");
    expect(cantidad({ id: "patata", gramos: 1250 })).toBe("1,25 kg");
    expect(cantidad({ id: "arroz", gramos: 70 })).toBe("70 g");
  });
});
