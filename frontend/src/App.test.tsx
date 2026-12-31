import { screen, waitFor, within } from "@testing-library/react";
import userEvent from "@testing-library/user-event";
import { beforeEach, describe, expect, it, vi } from "vitest";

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

function montar(ruta = "datos") {
  window.history.replaceState(null, "", `/#/${ruta}`);
  const usuario = userEvent.setup();
  const vista = renderUi(<App />);
  const pulsar = (name: string | RegExp) => usuario.click(screen.getByRole("button", { name }));
  const pulsarCalcular = () => pulsar("Ver mis números");
  const datosEnviados = () => calcular.mock.lastCall?.[0];
  return { ...vista, usuario, pulsar, pulsarCalcular, datosEnviados };
}

async function montarSemana() {
  const app = montar();
  await app.pulsarCalcular();
  await app.usuario.click(await screen.findByRole("button", { name: "Convertirlo en un menú" }));
  await app.pulsar("Preparar mi semana");
  await screen.findByRole("heading", { name: "Tu semana" });
  return app;
}

describe("Portada", () => {
  it("lleva al formulario", async () => {
    const { pulsar } = montar("");
    expect(screen.getByRole("heading", { level: 1 })).toHaveTextContent("Hoy toca");

    await pulsar("Calcular mis calorías");

    expect(screen.getByRole("heading", { name: "Cuéntanos de ti" })).toHaveFocus();
    expect(calcular).not.toHaveBeenCalled();
  });

  it("no deja entrar en etapas sin datos", () => {
    montar("semana");

    expect(screen.getByRole("heading", { name: "Cuéntanos de ti" })).toBeInTheDocument();
    for (const etapa of screen.getAllByRole("button", { name: "Semana" })) {
      expect(etapa).toBeDisabled();
    }
  });
});

describe("Datos", () => {
  it("calcula con los valores por defecto y muestra el resultado", async () => {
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
    expect(
      await screen.findByRole("heading", { name: "Te tocan 2100 kcal al día" }),
    ).toBeInTheDocument();
    expect(screen.getByText(/Son 446 kcal menos de las que gastas/)).toBeInTheDocument();
  });

  it("envía los datos que introduce el usuario", async () => {
    const { usuario, pulsarCalcular, datosEnviados } = montar();

    const peso = screen.getByRole("spinbutton", { name: "Peso" });
    await usuario.clear(peso);
    await usuario.type(peso, "82.5");
    await usuario.click(screen.getByRole("radio", { name: "Mujer" }));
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
    const { usuario, pulsarCalcular, datosEnviados } = montar();

    await usuario.click(screen.getByRole("radio", { name: "Avanzado" }));
    await pulsarCalcular();

    expect(datosEnviados()).toMatchObject({ nivel: "avanzado", actividad: 1.35 });
  });

  it("solo deja elegir el ritmo en definición y volumen, con su % del gasto", async () => {
    const { usuario } = montar();
    expect(screen.queryByRole("slider", { name: "Ritmo del cambio" })).not.toBeInTheDocument();

    await usuario.click(screen.getByRole("radio", { name: "Definición" }));
    expect(screen.getByRole("slider", { name: "Ritmo del cambio" })).toBeInTheDocument();
    expect(screen.getByText(/17,5 % menos de lo que gastas/)).toBeInTheDocument();

    await usuario.click(screen.getByRole("radio", { name: "Volumen" }));
    expect(screen.getByText(/15 % más de lo que gastas/)).toBeInTheDocument();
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
    expect(screen.getByRole("heading", { name: "Cuéntanos de ti" })).toBeInTheDocument();
  });

  it("recuerda el formulario entre visitas y permite reiniciarlo", async () => {
    const primera = montar();
    await primera.usuario.click(screen.getByRole("radio", { name: "Definición" }));
    primera.unmount();

    const { pulsar } = montar();
    expect(screen.getByRole("radio", { name: "Definición" })).toBeChecked();

    await pulsar("Empezar de cero");

    await waitFor(() => expect(screen.getByRole("radio", { name: "Recomposición" })).toBeChecked());
  });
});

describe("Menú", () => {
  it("crea la semana y la conserva al volver", async () => {
    const primera = await montarSemana();
    expect(screen.getAllByRole("article").length).toBeGreaterThanOrEqual(4);
    expect(screen.getByRole("note")).toHaveTextContent("la IA todavía no está conectada");
    primera.unmount();

    montar("semana");

    expect(screen.getByRole("heading", { name: "Tu semana" })).toBeInTheDocument();
  });

  it("vuelve a las preferencias si no hay platos posibles", async () => {
    const { usuario, pulsarCalcular, pulsar } = montar();
    await pulsarCalcular();
    await usuario.click(await screen.findByRole("button", { name: "Convertirlo en un menú" }));

    const evitar = screen.getByRole("textbox", { name: "No quiero ver" });
    for (const alimento of ["avena", "pan", "quinoa", "tortitas"]) {
      await usuario.type(evitar, `${alimento}{Enter}`);
    }
    await pulsar("Preparar mi semana");

    expect(await screen.findByRole("alert")).toHaveTextContent("No quedan platos para desayuno");
    await pulsar("Quitar avena");
    await pulsar("Preparar mi semana");
    expect(await screen.findByRole("heading", { name: "Tu semana" })).toBeInTheDocument();
  });

  it("un alimento no puede gustar y no gustar a la vez", async () => {
    const { usuario, pulsarCalcular } = montar();
    await pulsarCalcular();
    await usuario.click(await screen.findByRole("button", { name: "Convertirlo en un menú" }));

    await usuario.type(screen.getByRole("textbox", { name: "No quiero ver" }), "pollo{Enter}");
    await usuario.type(screen.getByRole("textbox", { name: "Me encanta" }), "pollo{Enter}");

    expect(screen.getAllByRole("button", { name: "Quitar pollo" })).toHaveLength(1);
  });

  it("cambia un plato por otro", async () => {
    const { usuario, pulsar } = await montarSemana();

    await pulsar(/^Cambiar cena/);
    const dialogo = await screen.findByRole("dialog");
    const [opcion] = within(dialogo).getAllByRole("listitem");
    const nombre = within(opcion).getByRole("button").querySelector("span span")!.textContent;
    await usuario.click(within(opcion).getByRole("button"));

    expect(await screen.findByRole("status")).toHaveTextContent(`Cambiado por ${nombre}`);
    expect(screen.getByRole("button", { name: `Cambiar cena: ${nombre}` })).toBeInTheDocument();
  });

  it("permite tachar la lista de la compra", async () => {
    const { usuario } = await montarSemana();

    await usuario.click(screen.getByRole("tab", { name: "Lista de la compra" }));
    await usuario.click(screen.getAllByRole("checkbox")[0]);

    expect(screen.getByText(/Llevas 1 de \d+ productos/)).toBeInTheDocument();
  });

  it("imprime todos los menús y la compra", async () => {
    const imprimir = vi.fn();
    vi.stubGlobal("print", imprimir);
    const { pulsar } = await montarSemana();

    await pulsar("Guardar en PDF");

    expect(imprimir).toHaveBeenCalledOnce();
    const pdf = within(screen.getByTestId("imprimible"));
    expect(pdf.getByText("Lunes y Viernes")).toBeInTheDocument();
    expect(pdf.getByText("Lista de la compra")).toBeInTheDocument();
  });

  it("reajusta la semana si cambian los datos", async () => {
    const { usuario, pulsarCalcular } = await montarSemana();
    calcular.mockResolvedValue(
      crearResultado({
        calorias_recomendadas: 2800,
        macros: { proteinas: 140, grasas: 78, carbohidratos: 384.5 },
      }),
    );

    await usuario.click(screen.getAllByRole("button", { name: "Datos" })[0]);
    await pulsarCalcular();
    await usuario.click(await screen.findByRole("button", { name: "Ver mi semana" }));

    expect(screen.getByText("de 2800 kcal")).toBeInTheDocument();
  });
});
