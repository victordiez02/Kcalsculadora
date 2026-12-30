import { screen } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import { ImcBar } from "@/components/ImcBar";
import { renderUi } from "@/test/render";

describe("ImcBar", () => {
  it("marca el IMC actual y el objetivo", () => {
    renderUi(<ImcBar imc={24.22} imcObjetivo={20.45} />);

    expect(screen.getByLabelText("IMC actual 24.22")).toBeInTheDocument();
    expect(screen.getByLabelText("IMC objetivo 20.45")).toBeInTheDocument();
  });

  it.each([null, 24.25])("oculta el objetivo si es %s", (imcObjetivo) => {
    renderUi(<ImcBar imc={24.22} imcObjetivo={imcObjetivo} />);

    expect(screen.queryByLabelText(/IMC objetivo/)).not.toBeInTheDocument();
  });

  it("no saca el marcador de la barra con IMC extremos", () => {
    renderUi(<ImcBar imc={60} />);

    expect(screen.getByLabelText("IMC actual 60.00").style.left).toBe("calc(100% - 1.5px)");
  });
});
