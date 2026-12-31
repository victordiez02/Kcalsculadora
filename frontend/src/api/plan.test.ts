import { beforeEach, describe, expect, it, vi } from "vitest";

import { calcular } from "@/api/plan";
import { crearResultado, entrada, respuestaJson } from "@/test/fixtures";

const fetchMock = vi.fn<typeof fetch>();

beforeEach(() => {
  fetchMock.mockReset();
  vi.stubGlobal("fetch", fetchMock);
});

describe("calcular", () => {
  it("envía los datos a /plan y devuelve el resultado", async () => {
    fetchMock.mockResolvedValue(respuestaJson(crearResultado()));

    await expect(calcular(entrada)).resolves.toEqual(crearResultado());
    expect(fetchMock).toHaveBeenCalledExactlyOnceWith("/api/plan", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify(entrada),
    });
  });

  it("muestra los errores de validación campo a campo", async () => {
    const detalle = [
      { campo: "peso", error: "demasiado bajo" },
      { campo: "edad", error: "demasiado alta" },
    ];
    fetchMock.mockResolvedValue(respuestaJson({ detalle }, 422));

    await expect(calcular(entrada)).rejects.toThrow("peso: demasiado bajo · edad: demasiado alta");
    expect(fetchMock).toHaveBeenCalledTimes(1);
  });

  it("usa el campo detail de FastAPI", async () => {
    fetchMock.mockResolvedValue(respuestaJson({ detail: "Not Found" }, 404));

    await expect(calcular(entrada)).rejects.toThrow("Not Found");
  });

  it("informa del estado cuando el error no es JSON", async () => {
    fetchMock.mockResolvedValue(new Response("Prohibido", { status: 403 }));

    await expect(calcular(entrada)).rejects.toThrow("Error 403: Prohibido");
  });

  it("propaga los fallos de red", async () => {
    fetchMock.mockRejectedValue(new TypeError("Failed to fetch"));

    await expect(calcular(entrada)).rejects.toThrow("Failed to fetch");
    expect(fetchMock).toHaveBeenCalledTimes(1);
  });
});
