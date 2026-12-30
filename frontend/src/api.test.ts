import { beforeEach, describe, expect, it, vi } from "vitest";

import { calcular } from "@/api";
import { crearResultado, entrada, respuestaJson } from "@/test/fixtures";

const fetchMock = vi.fn<typeof fetch>();

beforeEach(() => {
  fetchMock.mockReset();
  vi.stubGlobal("fetch", fetchMock);
  vi.useFakeTimers();
});

/** Lanza la llamada y adelanta todas las esperas de los reintentos. */
async function ejecutar() {
  const resultado = calcular(entrada).then(
    (valor) => ({ valor, error: undefined }),
    (error: Error) => ({ valor: undefined, error }),
  );
  await vi.runAllTimersAsync();
  return resultado;
}

describe("calcular", () => {
  it("envía los datos a /plan y devuelve el resultado", async () => {
    fetchMock.mockResolvedValue(respuestaJson(crearResultado()));

    const { valor } = await ejecutar();

    expect(valor).toEqual(crearResultado());
    expect(fetchMock).toHaveBeenCalledExactlyOnceWith("/api/plan", {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body: JSON.stringify(entrada),
    });
  });

  it("reintenta si el servidor responde 503 mientras arranca", async () => {
    fetchMock
      .mockResolvedValueOnce(respuestaJson({}, 503))
      .mockResolvedValueOnce(respuestaJson(crearResultado()));

    const { valor } = await ejecutar();

    expect(valor).toEqual(crearResultado());
    expect(fetchMock).toHaveBeenCalledTimes(2);
  });

  it("reintenta si falla la red", async () => {
    fetchMock
      .mockRejectedValueOnce(new TypeError("Failed to fetch"))
      .mockResolvedValueOnce(respuestaJson(crearResultado()));

    const { valor } = await ejecutar();

    expect(valor).toEqual(crearResultado());
    expect(fetchMock).toHaveBeenCalledTimes(2);
  });

  it("se rinde tras tres reintentos", async () => {
    fetchMock.mockRejectedValue(new TypeError("Failed to fetch"));

    const { error } = await ejecutar();

    expect(error?.message).toBe("Failed to fetch");
    expect(fetchMock).toHaveBeenCalledTimes(4);
  });

  it("muestra los errores de validación campo a campo", async () => {
    const detalle = [
      { campo: "peso", error: "demasiado bajo" },
      { campo: "edad", error: "demasiado alta" },
    ];
    fetchMock.mockImplementation(async () => respuestaJson({ detalle }, 422));

    const { error } = await ejecutar();

    expect(error?.message).toBe("peso: demasiado bajo · edad: demasiado alta");
  });

  it("usa el campo detail de FastAPI", async () => {
    fetchMock.mockImplementation(async () => respuestaJson({ detail: "Not Found" }, 404));

    const { error } = await ejecutar();

    expect(error?.message).toBe("Not Found");
  });

  // Fallos conocidos de api.ts. `it.fails` pasa mientras el fallo exista:
  // al corregirlo, cambia `it.fails` por `it`.
  it.fails("no reintenta ante un error 4xx", async () => {
    fetchMock.mockImplementation(async () => respuestaJson({ detail: "Not Found" }, 404));

    await ejecutar();

    expect(fetchMock).toHaveBeenCalledTimes(1);
  });

  it.fails("informa del estado cuando el error no es JSON", async () => {
    fetchMock.mockImplementation(async () => new Response("Prohibido", { status: 403 }));

    const { error } = await ejecutar();

    expect(error?.message).toBe("Error 403: Prohibido");
  });
});
