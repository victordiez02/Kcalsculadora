import { screen } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import { Explicacion } from "@/components/Explicacion";
import { crearResultado } from "@/test/fixtures";
import { renderUi } from "@/test/render";
import type { CalculoOutput, Objetivo } from "@/types";

function renderExplicacion(data: CalculoOutput, objetivo: Objetivo) {
  return renderUi(
    <Explicacion
      data={data}
      peso={70}
      altura={170}
      edad={25}
      sexo="M"
      actividad={1.55}
      objetivo={objetivo}
    />,
  );
}

const base = crearResultado();

describe("Explicacion", () => {
  it("explica el déficit en definición", () => {
    const { container } = renderExplicacion(base, "def");

    expect(container).toHaveTextContent("Calorías = GET − déficit");
    expect(container).not.toHaveTextContent("Calorías = GET + superávit");
  });

  it("explica el superávit en volumen", () => {
    const data = crearResultado({
      tipo_ajuste: "aumentar",
      detalle: {
        ...base.detalle,
        ajuste_rango: [0.1, 0.2],
      },
    });

    const { container } = renderExplicacion(data, "vol");

    expect(container).toHaveTextContent("Calorías = GET + superávit");
    expect(container).not.toHaveTextContent("Calorías = GET − déficit");
  });

  it("explica el balance en recomposición", () => {
    const data = crearResultado({
      tipo_ajuste: "mantener",
      detalle: { ...base.detalle, ajuste_rango: null, recomp_pct_get: 0 },
    });

    const { container } = renderExplicacion(data, "mant");

    expect(container).toHaveTextContent("Calorías = GET =");
    expect(container).toHaveTextContent("Duración recomendada para tu objetivo");
  });

  it("muestra el déficit de una recomposición enfocada a grasa", () => {
    const data = crearResultado({
      calorias_recomendadas: 2296,
      ajuste_calorico: 250,
      detalle: {
        ...base.detalle,
        ajuste_rango: null,
        recomp_pct_get: -0.1,
        recomp_ajuste_max: 250,
      },
    });

    const { container } = renderExplicacion(data, "mant");

    expect(container).toHaveTextContent("250 kcal/día (tope)");
    expect(container).toHaveTextContent("2545,9 − 250 = 2296 kcal/día");
  });

  it("explica el mínimo de calorías cuando recorta el déficit", () => {
    const data = crearResultado({
      calorias_recomendadas: 2200,
      detalle: { ...base.detalle, kcal_minimas: 2200, deficit_limitado: true },
    });

    const { container } = renderExplicacion(data, "def");

    expect(container).toHaveTextContent("No se baja del mínimo seguro");
    expect(container).toHaveTextContent("2200 kcal/día");
  });

  it("no explica un déficit que no se aplica", () => {
    const data = crearResultado({ detalle: { ...base.detalle, en_mantenimiento: true } });

    const { container } = renderExplicacion(data, "def");

    expect(container).toHaveTextContent("Este objetivo no es recomendable en tu caso");
    expect(container).not.toHaveTextContent("GET − déficit");
  });

  it("explica la duración y el peso final a partir del déficit", () => {
    const { container } = renderExplicacion(base, "def");

    expect(container).toHaveTextContent("= 70 − 52,5 / 0,88 = 10,34 kg");
    expect(container).toHaveTextContent("= 70 − 446 × 7 × 16 / 7700 = 63,52 kg");
    expect(container).toHaveTextContent("Grasa = cambio de peso − músculo = −7,51 kg");
  });

  it("no muestra una proyección si no hay etapa que planificar", () => {
    const data = crearResultado({ peso_objetivo: 70, semanas_necesarias: null });

    const { container } = renderExplicacion(data, "def");

    expect(container).toHaveTextContent(
      "No hay cambio de peso que planificar: mantienes tus 70 kg",
    );
    expect(container).not.toHaveTextContent("Peso al terminar");
  });

  it("no muestra la fórmula de grasa si la ha introducido el usuario", () => {
    const { container } = renderExplicacion(base, "def");

    expect(
      screen.getByRole("heading", { name: "2. % de grasa corporal", hidden: true }),
    ).toBeInTheDocument();
    expect(container).toHaveTextContent("Se usa directamente");
    expect(container).not.toHaveTextContent("Deurenberg");
  });
});
