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
        deficit_rango: null,
        superavit_rango: [250, 500],
        superavit_factor: 0.5,
      },
    });

    const { container } = renderExplicacion(data, "vol");

    expect(container).toHaveTextContent("Calorías = GET + superávit");
    expect(container).not.toHaveTextContent("Calorías = GET − déficit");
  });

  it("explica el balance en recomposición", () => {
    const data = crearResultado({
      tipo_ajuste: "mantener",
      detalle: { ...base.detalle, deficit_rango: null, recomp_pct_get: 0 },
    });

    const { container } = renderExplicacion(data, "mant");

    expect(container).toHaveTextContent("Calorías = GET =");
    expect(container).toHaveTextContent("se fija la duración mínima");
  });

  it("muestra el déficit de una recomposición enfocada a grasa", () => {
    const data = crearResultado({
      calorias_recomendadas: 2296,
      ajuste_calorico: 250,
      detalle: {
        ...base.detalle,
        deficit_rango: null,
        recomp_pct_get: -0.1,
        recomp_ajuste_max: 250,
      },
    });

    const { container } = renderExplicacion(data, "mant");

    expect(container).toHaveTextContent("250 kcal/día (tope)");
    expect(container).toHaveTextContent("2545.9 − 250 = 2296 kcal/día");
  });

  it("los números del peso objetivo cuadran con el resultado", () => {
    const { container } = renderExplicacion(base, "def");

    // 53.2 / 0.9 = 59.11
    expect(container).toHaveTextContent("= 53.20 / 0.900 = 59.11 kg");
  });

  it("no muestra una fórmula que no se ha aplicado si el peso no cambia", () => {
    const data = crearResultado({
      peso_objetivo: 70,
      semanas_necesarias: 0,
      detalle: { ...base.detalle, peso_objetivo_sin_cambio: true },
    });

    const { container } = renderExplicacion(data, "def");

    expect(container).toHaveTextContent("se mantiene tu peso actual, 70 kg");
    expect(container).not.toHaveTextContent("Duración estimada");
  });

  it("no muestra la fórmula de grasa si la ha introducido el usuario", () => {
    const { container } = renderExplicacion(base, "def");

    expect(screen.getByText("% de grasa corporal")).toBeInTheDocument();
    expect(container).toHaveTextContent("Se usa directamente");
    expect(container).not.toHaveTextContent("Deurenberg");
  });
});
