import { screen } from "@testing-library/react";
import { describe, expect, it } from "vitest";

import { AvisoBanner } from "@/components/AvisoBanner";
import { renderUi } from "@/test/render";

describe("AvisoBanner", () => {
  it.each(["info", "warning", "danger"] as const)("muestra un aviso de nivel %s", (nivel) => {
    renderUi(<AvisoBanner aviso={{ nivel, mensaje: "Cuidado con esto" }} />);

    expect(screen.getByRole("alert")).toHaveTextContent("Cuidado con esto");
  });
});
