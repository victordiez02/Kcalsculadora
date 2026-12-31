import { screen } from "@testing-library/react";
import userEvent from "@testing-library/user-event";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import * as dieta from "@/api/dieta";
import * as api from "@/api/plan";
import App from "@/App";
import { crearResultado } from "@/test/fixtures";
import { renderUi } from "@/test/render";
import type { CalculoInput } from "@/types";

const calcular = vi.fn<(input: CalculoInput) => ReturnType<typeof api.calcular>>();

beforeEach(() => {
  calcular.mockReset().mockResolvedValue(crearResultado());
  vi.spyOn(api, "calcular").mockImplementation(calcular);
});

async function montar(ruta = "#/datos") {
  window.location.hash = ruta;
  const usuario = userEvent.setup();
  const vista = renderUi(<App />);
  const pulsar = async (name: string | RegExp) =>
    usuario.click(await screen.findByRole("button", { name }));
  const datosEnviados = () => calcular.mock.lastCall?.[0];
  return { ...vista, usuario, pulsar, datosEnviados };
}

describe("datos y plan", () => {
  it("empieza en la portada y lleva a los datos", async () => {
    const { pulsar } = await montar("");

    await pulsar("Empezar con mis datos");

    expect(screen.getByRole("heading", { name: "Tus datos" })).toBeInTheDocument();
    expect(calcular).not.toHaveBeenCalled();
  });

  it("lleva a los datos si se abre un paso que aún no existe", async () => {
    await montar("#/menu");

    expect(screen.getByRole("heading", { name: "Tus datos" })).toBeInTheDocument();
    expect(screen.getByRole("button", { name: "Menú" })).toBeDisabled();
  });

  it("calcula con los valores por defecto y muestra el plan", async () => {
    const { pulsar, datosEnviados } = await montar();

    await pulsar("Calcular");

    expect(await screen.findByRole("heading", { name: /Tu plan de/ })).toBeInTheDocument();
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
    expect(await screen.findByRole("heading", { name: "Calorías al día" })).toBeInTheDocument();
    expect(screen.getByText("2.100")).toBeInTheDocument();
    expect(screen.getByRole("button", { name: /TMB/ })).toBeInTheDocument();
    expect(screen.getByRole("button", { name: /GET/ })).toBeInTheDocument();
  });

  it("envía los datos que introduce el usuario", async () => {
    const { usuario, pulsar, datosEnviados } = await montar();

    const peso = screen.getByRole("spinbutton", { name: "Peso" });
    await usuario.clear(peso);
    await usuario.type(peso, "82.5");
    await usuario.click(screen.getByRole("radio", { name: "Femenino" }));
    await usuario.click(screen.getByRole("checkbox"));
    const grasa = await screen.findByRole("spinbutton", { name: "Grasa corporal" });
    await usuario.clear(grasa);
    await usuario.type(grasa, "22");
    await usuario.click(screen.getByRole("radio", { name: /Definición/ }));
    await pulsar("Calcular");

    expect(datosEnviados()).toMatchObject({ peso: 82.5, sexo: "F", grasa: 22, objetivo: "def" });
  });

  it.each([
    ["Peso", "", "El peso debe estar entre 30 y 200 kg."],
    ["Altura", "1.75", "La altura debe estar entre 100 y 250 cm."],
    ["Edad", "25.5", "La edad debe ser un número entero."],
  ])("no envía la ficha si %s vale «%s»", async (campo, valor, mensaje) => {
    const { usuario, pulsar } = await montar();
    const entrada = screen.getByRole("spinbutton", { name: campo });

    await usuario.clear(entrada);
    if (valor) await usuario.type(entrada, valor);
    await pulsar("Calcular");

    expect(await screen.findByRole("alert")).toHaveTextContent(mensaje);
    expect(calcular).not.toHaveBeenCalled();
  });

  it("no estima la grasa a escondidas si se deja vacía", async () => {
    window.localStorage.setItem(
      "kcals:form:v2",
      JSON.stringify({ conoceGrasa: true, grasa: null }),
    );
    const { pulsar } = await montar();

    await pulsar("Calcular");

    expect(await screen.findByRole("alert")).toHaveTextContent("La grasa corporal debe estar");
    expect(calcular).not.toHaveBeenCalled();
  });

  it("usa la tabla de actividad de Helms para avanzados", async () => {
    // 1.9 (muy alta, Mifflin) no existe en Helms: debe pasar a su primer valor.
    window.localStorage.setItem("kcals:form:v2", JSON.stringify({ actividad: 1.9 }));
    const { usuario, pulsar, datosEnviados } = await montar();

    await usuario.click(screen.getByRole("radio", { name: /avanzado/i }));
    await pulsar("Calcular");

    expect(datosEnviados()).toMatchObject({ nivel: "avanzado", actividad: 1.35 });
  });

  it("solo deja elegir el ritmo en definición y volumen", async () => {
    const { usuario } = await montar();
    expect(screen.queryByRole("slider")).not.toBeInTheDocument();

    await usuario.click(screen.getByRole("radio", { name: /Volumen/ }));

    expect(await screen.findByRole("slider", { name: "Ritmo del cambio" })).toBeInTheDocument();
  });

  it("el ritmo indica el % del GET que se aplica", async () => {
    const { usuario } = await montar();

    await usuario.click(screen.getByRole("radio", { name: /Definición/ }));
    expect(await screen.findByText("−17,5 % de tu gasto")).toBeInTheDocument();

    await usuario.click(screen.getByRole("radio", { name: /Volumen/ }));
    expect(await screen.findByText("+15 % de tu gasto")).toBeInTheDocument();
  });

  it("muestra el error si el cálculo falla", async () => {
    calcular.mockRejectedValue(new Error("peso: fuera de rango"));
    const { pulsar } = await montar();

    await pulsar("Calcular");

    expect(await screen.findByRole("alert")).toHaveTextContent("peso: fuera de rango");
    expect(screen.getByRole("heading", { name: "Tus datos" })).toBeInTheDocument();
  });

  it("recuerda la ficha entre visitas y permite reiniciarla", async () => {
    const primera = await montar();
    await primera.usuario.click(screen.getByRole("radio", { name: /Definición/ }));
    primera.unmount();

    const { pulsar } = await montar();
    expect(screen.getByRole("radio", { name: /Definición/ })).toBeChecked();
    await pulsar("Reiniciar");

    expect(screen.getByRole("radio", { name: /Recomposición/ })).toBeChecked();
  });
});

describe("cocina y menú", () => {
  async function hastaElMenu() {
    const app = await montar();
    await app.pulsar("Calcular");
    await app.pulsar("Que la IA prepare tu menú");
    for (let i = 0; i < 4; i++) await app.pulsar("Siguiente");
    await app.pulsar(/Crear mi menú/);
    await screen.findByRole("heading", { name: "Tu semana" });
    return app;
  }

  it("recorre las preguntas y las apunta en el pedido", async () => {
    const { usuario, pulsar } = await montar();
    await pulsar("Calcular");
    await pulsar("Que la IA prepare tu menú");
    const pedido = screen.getByRole("complementary", { name: "Tu pedido" });

    await usuario.click(screen.getByRole("radio", { name: "Lidl" }));
    await pulsar("Siguiente");
    await usuario.click(screen.getByRole("radio", { name: /^5/ }));
    await pulsar("Siguiente");
    await usuario.click(await screen.findByRole("radio", { name: /Poco/ }));
    await pulsar("Siguiente");
    await pulsar("Gluten");
    await pulsar("Siguiente");
    await usuario.type(screen.getByRole("textbox", { name: "No me pongas" }), "atún{Enter}");

    expect(pedido).toHaveTextContent("Lidl");
    expect(pedido).toHaveTextContent("5 al día");
    expect(pedido).toHaveTextContent("2 distintos");
    expect(pedido).toHaveTextContent("Sin gluten y atún");

    await pulsar("Atrás");
    expect(screen.getByRole("button", { name: "Gluten" })).toHaveAttribute("aria-pressed", "true");
  });

  it("al cancelar vuelve a la misma pregunta y deja reintentarlo", async () => {
    const generar = vi
      .spyOn(dieta, "generarSemana")
      .mockImplementationOnce((_entrada, alAvanzar, senal) => {
        alAvanzar(0);
        return new Promise((_, falla) =>
          senal.addEventListener("abort", () => falla(senal.reason as Error)),
        );
      });
    const { pulsar } = await montar();
    await pulsar("Calcular");
    await pulsar("Que la IA prepare tu menú");
    for (let i = 0; i < 4; i++) await pulsar("Siguiente");
    await pulsar(/Crear mi menú/);

    await pulsar("Cancelar");

    expect(
      await screen.findByRole("heading", { name: "¿Qué te gusta y qué no?" }),
    ).toBeInTheDocument();
    expect(screen.queryByRole("alert")).not.toBeInTheDocument();
    await pulsar(/Crear mi menú/);
    expect(await screen.findByRole("heading", { name: "Tu semana" })).toBeInTheDocument();
    expect(generar).toHaveBeenCalledTimes(2);
  });

  it("muestra la semana de ejemplo avisando de que no es personal", async () => {
    await hastaElMenu();

    expect(screen.getAllByRole("button", { name: /^Ver el/ })).toHaveLength(7);
    expect(screen.getByRole("note")).toHaveTextContent("Menú de ejemplo");
  });

  it("abre un día con el peso de cada ingrediente", async () => {
    const { pulsar } = await hastaElMenu();

    await pulsar("Ver el miércoles");

    expect(screen.getByRole("tab", { name: "Miércoles" })).toHaveAttribute("aria-selected", "true");
    expect(screen.getByRole("heading", { name: /Lentejas estofadas/ })).toBeInTheDocument();
    expect(screen.getByText("140 g")).toBeInTheDocument();
  });

  it("recuerda lo comprado entre visitas", async () => {
    const { usuario, unmount } = await hastaElMenu();
    await usuario.click(screen.getByRole("tab", { name: "Compra" }));
    await usuario.click(screen.getByRole("checkbox", { name: /Salmón/ }));
    expect(screen.getByText(/^1 de/)).toBeInTheDocument();
    unmount();

    const otra = await montar("#/menu");
    await otra.usuario.click(screen.getByRole("tab", { name: "Compra" }));

    expect(screen.getByRole("checkbox", { name: /Salmón/ })).toBeChecked();
  });
});

describe("con la IA en «Próximamente»", () => {
  beforeEach(() => vi.stubEnv("VITE_IA_ACTIVA", ""));
  afterEach(() => vi.unstubAllEnvs());

  it("enseña la tarjeta desactivada y cierra la cocina y el menú", async () => {
    const { pulsar } = await montar();
    await pulsar("Calcular");

    expect(
      await screen.findByRole("button", { name: "Que la IA prepare tu menú. Próximamente" }),
    ).toBeDisabled();
    expect(screen.getByRole("button", { name: "Cocina" })).toBeDisabled();
    expect(screen.getByRole("button", { name: "Menú" })).toBeDisabled();
  });

  it("un enlace directo a la cocina lleva al plan", async () => {
    const primera = await montar();
    await primera.pulsar("Calcular");
    primera.unmount();

    await montar("#/cocina");

    expect(await screen.findByRole("heading", { name: /Tu plan de/ })).toBeInTheDocument();
  });
});
