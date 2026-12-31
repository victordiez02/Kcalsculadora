import { readFile } from "node:fs/promises";

import { describe, expect, it } from "vitest";

import ejemplo from "@/datos/semana-ejemplo.json";
import { crearPdf } from "@/lib/pdf";
import type { SemanaMenu } from "@/types";

const desdeDisco = async (archivo: string) =>
  new Uint8Array(await readFile(`public/fonts/${archivo}.ttf`)).buffer;

describe("crearPdf", () => {
  it("lleva la semana, los siete días y la lista de la compra", async () => {
    const doc = await crearPdf(ejemplo as SemanaMenu, desdeDisco);

    // Portada, cuatro páginas con dos días cada una y la compra.
    expect(doc.getNumberOfPages()).toBe(6);
    expect(doc.output().startsWith("%PDF-")).toBe(true);
  });

  it("falla si no se puede cargar una fuente", async () => {
    const sinRed = () => Promise.reject(new Error("sin red"));

    await expect(crearPdf(ejemplo as SemanaMenu, sinRed)).rejects.toThrow("sin red");
  });
});
