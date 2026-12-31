import { describe, expect, it } from "vitest";

import ejemplo from "@/datos/semana-ejemplo.json";
import { cantidad, compraComoTexto, DIAS, listaCompra, menuDe } from "@/lib/menu";
import type { SemanaMenu } from "@/types";

const semana = ejemplo as SemanaMenu;

describe("semana de ejemplo", () => {
  it("tiene un menú para cada día y sus totales cuadran", () => {
    expect(semana.menus.flatMap((m) => m.dias)).toEqual([...DIAS]);
    for (const menu of semana.menus) {
      const productos = menu.comidas.flatMap((c) => c.productos);
      expect(productos.reduce((t, p) => t + p.kcal, 0)).toBeCloseTo(menu.kcal, 0);
      expect(productos.reduce((t, p) => t + p.proteinas, 0)).toBeCloseTo(menu.macros.proteinas, 0);
    }
  });
});

describe("menuDe", () => {
  it("encuentra el menú de los días que lo comparten", () => {
    const [a, b] = semana.menus;
    const repetida = {
      menus: [
        { ...a, dias: ["Lunes", "Miércoles", "Viernes", "Domingo"] },
        { ...b, dias: ["Martes", "Jueves", "Sábado"] },
      ],
    };

    expect(menuDe(repetida, "Viernes").kcal).toBe(a.kcal);
    expect(menuDe(repetida, "Sábado").kcal).toBe(b.kcal);
  });
});

describe("listaCompra", () => {
  it("suma lo que se come en los siete días sin repetir productos", () => {
    const comido = semana.menus
      .flatMap((m) => m.comidas.flatMap((c) => c.productos))
      .reduce((t, p) => t + p.cantidad_g, 0);

    const productos = listaCompra(semana).flatMap((s) => s.productos);

    expect(productos.reduce((t, p) => t + p.cantidad_g, 0)).toBe(comido);
    expect(new Set(productos.map((p) => p.ingrediente)).size).toBe(productos.length);
    // Tres el lunes, dos el martes y cuatro el sábado, entre desayuno y cena.
    expect(productos.find((p) => p.ingrediente === "Huevo")?.unidades).toBe(9);
  });

  it("se puede copiar como texto", () => {
    expect(compraComoTexto(semana)).toContain("Huevos y lácteos\n");
    expect(compraComoTexto(semana)).toContain("- Huevo: 9 uds.");
  });
});

describe("cantidad", () => {
  it.each([
    [{ cantidad_g: 55, unidades: 1 }, "1 ud."],
    [{ cantidad_g: 1250 }, "1,25 kg"],
    [{ cantidad_g: 70 }, "70 g"],
  ])("escribe %o como %s", (producto, texto) => {
    expect(cantidad(producto)).toBe(texto);
  });
});
