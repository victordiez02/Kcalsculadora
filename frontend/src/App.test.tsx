import { screen, waitFor, within } from "@testing-library/react";
import userEvent from "@testing-library/user-event";
import { beforeEach, describe, expect, it, vi } from "vitest";

import * as api from "@/api";
import App from "@/App";
import { crearResultado } from "@/test/fixtures";
import { renderUi } from "@/test/render";
import type { CalculoInput } from "@/types";

const calcular = vi.fn<(input: CalculoInput) => ReturnType<typeof api.calcular>>();

beforeEach(() => {
  calcular.mockReset().mockResolvedValue(crearResultado());
  vi.spyOn(api, "calcular").mockImplementation(calcular);
});

function montar() {
  const usuario = userEvent.setup();
  const vista = renderUi(<App />);
  const pulsarCalcular = () => usuario.click(screen.getByRole("button", { name: "Calcular" }));
  const datosEnviados = () => calcular.mock.lastCall?.[0];
  return { ...vista, usuario, pulsarCalcular, datosEnviados };
}

describe("App", () => {
  it("empieza sin resultados", () => {
    montar();

    expect(screen.getByText("Listos para calcular")).toBeInTheDocument();
    expect(calcular).not.toHaveBeenCalled();
  });

  it("calcula con los valores por defecto y muestra el plan", async () => {
    const { pulsarCalcular, datosEnviados } = montar();

    await pulsarCalcular();

    expect(datosEnviados()).toEqual({
      peso: 70,
      altura: 170,
      edad: 25,
      sexo: "M",
      grasa: null,
      nivel: "principiante",
      actividad: 1.55,
      objetivo: "mant",
      agresividad: "moderada",
      enfoque_recomp: "equilibrio",
    });
    expect(await screen.findByText("calorías recomendadas")).toBeInTheDocument();
    expect(screen.getByText("2100")).toBeInTheDocument();
    expect(screen.queryByText("Listos para calcular")).not.toBeInTheDocument();
  });

  it("envía los datos que introduce el usuario", async () => {
    const { usuario, pulsarCalcular, datosEnviados } = montar();

    const peso = screen.getByRole("spinbutton", { name: "Peso" });
    await usuario.clear(peso);
    await usuario.type(peso, "82.5");
    const [sexo] = screen.getAllByRole("radiogroup");
    await usuario.click(within(sexo).getAllByRole("radio")[1]);
    await usuario.click(screen.getByRole("checkbox"));
    const grasa = await screen.findByRole("spinbutton", { name: "Grasa corporal" });
    await usuario.clear(grasa);
    await usuario.type(grasa, "22");
    await usuario.click(screen.getByRole("radio", { name: "Definición" }));
    await pulsarCalcular();

    expect(datosEnviados()).toMatchObject({ peso: 82.5, sexo: "F", grasa: 22, objetivo: "def" });
  });

  it("usa la tabla de actividad de Helms para avanzados", async () => {
    // 1.9 (muy alta, Mifflin) no existe en Helms: debe pasar a su primer valor.
    window.localStorage.setItem("kcals:form:v2", JSON.stringify({ actividad: 1.9 }));
    const { usuario, pulsarCalcular, datosEnviados, container } = montar();

    await usuario.click(screen.getByRole("radio", { name: /avanzado/i }));
    await pulsarCalcular();

    expect(container).toHaveTextContent("Eric Helms");
    expect(datosEnviados()).toMatchObject({ nivel: "avanzado", actividad: 1.35 });
  });

  it("solo deja elegir el ritmo en definición y volumen", async () => {
    const { usuario } = montar();
    expect(screen.queryByRole("slider")).not.toBeInTheDocument();

    await usuario.click(screen.getByRole("radio", { name: "Volumen" }));

    expect(await screen.findByRole("slider", { name: "Ritmo del cambio" })).toBeInTheDocument();
  });

  it("el ritmo indica el % del GET que se aplica", async () => {
    const { usuario } = montar();

    await usuario.click(screen.getByRole("radio", { name: "Definición" }));
    expect(await screen.findByText("−17.5% de tu gasto")).toBeInTheDocument();

    await usuario.click(screen.getByRole("radio", { name: "Volumen" }));
    expect(await screen.findByText("+15% de tu gasto")).toBeInTheDocument();
  });

  it.each([
    ["Peso", "", "El peso debe estar entre 30 y 200 kg."],
    ["Altura", "1.75", "La altura debe estar entre 100 y 250 cm."],
    ["Edad", "25.5", "La edad debe ser un número entero."],
  ])("no envía el formulario si %s vale «%s»", async (campo, valor, mensaje) => {
    const { usuario, pulsarCalcular } = montar();
    const entrada = screen.getByRole("spinbutton", { name: campo });

    await usuario.clear(entrada);
    if (valor) await usuario.type(entrada, valor);
    await pulsarCalcular();

    expect(await screen.findByRole("alert")).toHaveTextContent(mensaje);
    expect(calcular).not.toHaveBeenCalled();
  });

  it("no estima la grasa a escondidas si se deja vacía", async () => {
    window.localStorage.setItem(
      "kcals:form:v2",
      JSON.stringify({ conoceGrasa: true, grasa: null }),
    );
    const { pulsarCalcular } = montar();

    await pulsarCalcular();

    expect(await screen.findByRole("alert")).toHaveTextContent("La grasa corporal debe estar");
    expect(calcular).not.toHaveBeenCalled();
  });

  it("muestra el error si el cálculo falla", async () => {
    calcular.mockRejectedValue(new Error("peso: fuera de rango"));
    const { pulsarCalcular } = montar();

    await pulsarCalcular();

    expect(await screen.findByRole("alert")).toHaveTextContent("peso: fuera de rango");
    expect(screen.getByText("Listos para calcular")).toBeInTheDocument();
  });

  it("recuerda el formulario entre visitas y permite reiniciarlo", async () => {
    const primera = montar();
    await primera.usuario.click(screen.getByRole("radio", { name: "Definición" }));
    primera.unmount();

    const { usuario } = montar();
    const definicion = screen.getByRole("radio", { name: "Definición" });
    expect(definicion).toBeChecked();

    await usuario.click(screen.getByRole("button", { name: "Reiniciar" }));

    await waitFor(() => expect(definicion).not.toBeChecked());
    expect(screen.getByRole("radio", { name: "Recomposición" })).toBeChecked();
  });
});
