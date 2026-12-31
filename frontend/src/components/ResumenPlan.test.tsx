import { screen } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import { ResumenPlan } from "@/components/ResumenPlan";
import { crearResultado } from "@/test/fixtures";
import { renderUi } from "@/test/render";

describe("ResumenPlan", () => {
  it("resume el plan y el ritmo semanal", () => {
    const { container } = renderUi(<ResumenPlan data={crearResultado()} pesoActual={70} />);

    expect(screen.getByText("70 kg")).toBeInTheDocument();
    expect(screen.getByText("63,5 kg")).toBeInTheDocument();
    expect(screen.getByText("−446 kcal")).toBeInTheDocument();
    expect(screen.getByText("Grasa perdida")).toBeInTheDocument();
    expect(container).toHaveTextContent("6,5 kg en 16 semanas, a unos 405 g por semana");
    expect(screen.queryByText("Una versión más suave")).not.toBeInTheDocument();
  });

  it.each([
    ["aumentar", "+375 kcal"],
    ["mantener", "±375 kcal"],
  ] as const)("usa el signo correcto al %s", (tipo_ajuste, texto) => {
    const data = crearResultado({ tipo_ajuste, ajuste_calorico: 375 });

    renderUi(<ResumenPlan data={data} pesoActual={70} />);

    expect(screen.getByText(texto)).toBeInTheDocument();
  });

  it("indica que no hay duración cuando no se puede calcular", () => {
    const data = crearResultado({
      semanas_necesarias: null,
      perdida_grasa_kg: 0,
      peso_objetivo: 70,
    });

    const { container } = renderUi(<ResumenPlan data={data} pesoActual={70} />);

    expect(container).toHaveTextContent("Sin cambio de peso previsto: te mantienes en 70 kg");
    expect(screen.queryByText("Grasa perdida")).not.toBeInTheDocument();
    expect(container).not.toHaveTextContent("por semana");
  });

  it("muestra la grasa ganada en volumen", () => {
    const data = crearResultado({ perdida_grasa_kg: 0, ganancia_grasa_kg: 1.9 });

    renderUi(<ResumenPlan data={data} pesoActual={70} />);

    expect(screen.getByText("Grasa ganada")).toBeInTheDocument();
    expect(screen.getByText("1,9 kg")).toBeInTheDocument();
  });

  it("muestra el ajuste recomendado", () => {
    const data = crearResultado({
      ajuste_recomendado: {
        calorias: 2216,
        macros: { proteinas: 112, grasas: 56, carbohidratos: 316 },
        semanas_minimas: 10,
        delta_kcal_dia: 330,
        gramos_por_semana: 117,
        motivo: "Se suaviza el déficit.",
      },
    });

    renderUi(<ResumenPlan data={data} pesoActual={70} />);

    expect(screen.getByText("Una versión más suave")).toBeInTheDocument();
    expect(screen.getByText("Se suaviza el déficit.")).toBeInTheDocument();
    expect(screen.getByText("2216 kcal al día")).toBeInTheDocument();
  });
});
