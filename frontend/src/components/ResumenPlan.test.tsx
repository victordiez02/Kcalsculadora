import { screen } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import { AvisoPrincipal, Consejos } from "@/components/Avisos";
import { ResumenPlan } from "@/components/ResumenPlan";
import { crearResultado } from "@/test/fixtures";
import { renderUi } from "@/test/render";
import userEvent from "@testing-library/user-event";

describe("ResumenPlan", () => {
  it("resume el camino y el ritmo semanal", () => {
    const { container } = renderUi(<ResumenPlan data={crearResultado()} pesoActual={70} />);

    expect(container).toHaveTextContent("Hoy70kg");
    expect(container).toHaveTextContent("En 16 semanas63,5kg");
    expect(container).toHaveTextContent("Grasa−7,5 kg");
    expect(container).toHaveTextContent("Músculo+1 kg");
    expect(container).toHaveTextContent("405 g/semanaMínimo 10 semanas");
    expect(container).toHaveTextContent("Del 25 al 15,7 %");
  });

  it("muestra la grasa ganada en volumen", () => {
    const data = crearResultado({ perdida_grasa_kg: 0, ganancia_grasa_kg: 1.9 });

    const { container } = renderUi(<ResumenPlan data={data} pesoActual={70} />);

    expect(container).toHaveTextContent("Grasa+1,9 kg");
  });

  it("indica que el peso no cambia si no hay etapa que planificar", () => {
    const data = crearResultado({
      peso_objetivo: 70,
      semanas_necesarias: null,
      perdida_grasa_kg: 0,
      detalle: { ...crearResultado().detalle, cambio_semanal_kg: 0 },
    });

    const { container } = renderUi(<ResumenPlan data={data} pesoActual={70} />);

    expect(container).toHaveTextContent("Peso estable");
    expect(container).toHaveTextContent("GrasaSin cambios");
    expect(screen.queryByText(/g\/semana/)).not.toBeInTheDocument();
  });
});

describe("avisos del plan", () => {
  it("deja a la vista solo el más grave y guarda todos en los consejos", async () => {
    const data = crearResultado({
      avisos: [
        { nivel: "info", mensaje: "Un consejo" },
        { nivel: "danger", mensaje: "Un peligro" },
      ],
    });
    renderUi(
      <>
        <AvisoPrincipal data={data} />
        <Consejos data={data} />
      </>,
    );
    expect(screen.getByRole("alert")).toHaveTextContent("Un peligro");
    expect(screen.queryByText("Un consejo")).not.toBeInTheDocument();

    await userEvent.click(screen.getByRole("button", { name: "Consejos" }));

    expect(screen.getByRole("dialog")).toHaveTextContent("Un consejo");
    expect(screen.getByRole("dialog")).toHaveTextContent("Un peligro");
  });

  it("muestra el ajuste recomendado", async () => {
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
    renderUi(<Consejos data={data} />);

    await userEvent.click(screen.getByRole("button", { name: "Ajuste recomendado" }));

    expect(screen.getByText("Se suaviza el déficit.")).toBeInTheDocument();
    expect(screen.getByText("2.216 kcal")).toBeInTheDocument();
  });

  it("no ofrece consejos si no hay ninguno", () => {
    renderUi(<Consejos data={crearResultado()} />);

    expect(screen.queryByRole("button")).not.toBeInTheDocument();
  });
});
