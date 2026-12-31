import { screen } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import { ImcBar } from "@/components/ImcBar";
import { renderUi } from "@/test/render";

describe("ImcBar", () => {
  it("marca el IMC actual y el objetivo", () => {
    renderUi(<ImcBar imc={24.22} imcObjetivo={20.45} />);

    expect(screen.getByRole("heading")).toHaveTextContent("IMC de 24,2: normal");
    expect(screen.getByLabelText("IMC actual 24,2")).toBeInTheDocument();
    expect(screen.getByLabelText("IMC objetivo 20,5")).toBeInTheDocument();
  });

  it.each([null, 24.25])("oculta el objetivo si es %s", (imcObjetivo) => {
    renderUi(<ImcBar imc={24.22} imcObjetivo={imcObjetivo} />);

    expect(screen.queryByLabelText(/IMC objetivo/)).not.toBeInTheDocument();
  });

  it("alinea los números de la escala con las bandas", () => {
    const { container } = renderUi(<ImcBar imc={24.22} />);
    const ancho = (banda: string) =>
      parseFloat(container.querySelector<HTMLElement>(`[title="${banda}"]`)!.style.width);

    expect(parseFloat(screen.getByText("18,5").style.left)).toBeCloseTo(ancho("Bajo peso"));
    expect(parseFloat(screen.getByText("25").style.left)).toBeCloseTo(
      ancho("Bajo peso") + ancho("Normal"),
    );
  });

  it.each([
    [60, "100%"],
    [10, "0%"],
  ])("no saca de la barra un IMC de %s", (imc, posicion) => {
    renderUi(<ImcBar imc={imc} />);

    expect(screen.getByLabelText(`IMC actual ${imc}`).style.left).toBe(posicion);
  });
});
