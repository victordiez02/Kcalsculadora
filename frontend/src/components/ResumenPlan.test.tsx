import { screen } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import { ResumenPlan } from "@/components/ResumenPlan";
import { crearResultado } from "@/test/fixtures";
import { renderUi } from "@/test/render";

describe("ResumenPlan", () => {
  it("resume el plan y el ritmo semanal", () => {
    renderUi(<ResumenPlan data={crearResultado()} pesoActual={70} />);

    expect(screen.getByText("63.52 kg")).toBeInTheDocument();
    expect(screen.getByText("16 sem")).toBeInTheDocument();
    expect(screen.getByText("−446 kcal")).toBeInTheDocument();
    expect(screen.getByText("Pérdida de grasa")).toBeInTheDocument();
    expect(screen.getByText(/g\/semana/)).toHaveTextContent("405 g/semana");
    expect(screen.queryByText("Ajuste recomendado")).not.toBeInTheDocument();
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
    const data = crearResultado({ semanas_necesarias: null, perdida_grasa_kg: 0 });

    renderUi(<ResumenPlan data={data} pesoActual={70} />);

    expect(screen.getByText("—")).toBeInTheDocument();
    expect(screen.getByText("sin cambio de peso previsto")).toBeInTheDocument();
    expect(screen.queryByText("Pérdida de grasa")).not.toBeInTheDocument();
    expect(screen.queryByText(/g\/semana/)).not.toBeInTheDocument();
  });

  it("muestra la grasa ganada en volumen", () => {
    const data = crearResultado({ perdida_grasa_kg: 0, ganancia_grasa_kg: 1.9 });

    renderUi(<ResumenPlan data={data} pesoActual={70} />);

    expect(screen.getByText("Grasa ganada")).toBeInTheDocument();
    expect(screen.getByText("1.9 kg")).toBeInTheDocument();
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

    expect(screen.getByText("Ajuste recomendado")).toBeInTheDocument();
    expect(screen.getByText("Se suaviza el déficit.")).toBeInTheDocument();
    expect(screen.getByText("2216 kcal/día")).toBeInTheDocument();
  });
});
