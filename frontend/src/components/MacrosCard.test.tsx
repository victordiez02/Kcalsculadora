import { screen, within } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import { MacrosCard } from "@/components/MacrosCard";
import { renderUi } from "@/test/render";

describe("MacrosCard", () => {
  it("muestra gramos, kcal y porcentaje de cada macro", () => {
    renderUi(<MacrosCard macros={{ proteinas: 100, grasas: 400 / 9, carbohidratos: 50 }} />);

    const [proteinas, grasas, carbohidratos] = screen.getAllByRole("listitem");
    expect(within(proteinas).getByText("100 g")).toBeInTheDocument();
    expect(proteinas).toHaveTextContent("400 kcal");
    expect(proteinas).toHaveTextContent("40 %");
    expect(grasas).toHaveTextContent("40 %");
    expect(carbohidratos).toHaveTextContent("20 %");
  });

  it("no divide por cero cuando no hay macros", () => {
    renderUi(<MacrosCard macros={{ proteinas: 0, grasas: 0, carbohidratos: 0 }} />);

    expect(screen.getAllByText(/ 0 %/)).toHaveLength(3);
  });

  it("compara con el objetivo si se indica", () => {
    renderUi(
      <MacrosCard
        macros={{ proteinas: 70, grasas: 50, carbohidratos: 200 }}
        objetivo={{ proteinas: 140, grasas: 56, carbohidratos: 259.1 }}
      />,
    );

    expect(screen.getAllByRole("listitem")[0]).toHaveTextContent("70 de 140 g");
  });
});
