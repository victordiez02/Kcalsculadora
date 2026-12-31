import type { MenuDia, ProductoMenu, Seccion, SemanaMenu } from "@/types";

export const DIAS = [
  "Lunes",
  "Martes",
  "Miércoles",
  "Jueves",
  "Viernes",
  "Sábado",
  "Domingo",
] as const;
export type Dia = (typeof DIAS)[number];

/** Un mismo menú puede servir para varios días. */
export const menuDe = (semana: SemanaMenu, dia: Dia): MenuDia =>
  semana.menus.find((m) => m.dias.includes(dia)) ?? semana.menus[0];

const SECCIONES: Seccion[] = ["Fruta y verdura", "Carne y pescado", "Huevos y lácteos", "Despensa"];

export type Compra = Pick<ProductoMenu, "ingrediente" | "seccion" | "cantidad_g" | "unidades">;

/** Lo que hace falta para los siete días, por sección del súper. */
export function listaCompra(semana: SemanaMenu): { seccion: Seccion; productos: Compra[] }[] {
  const total = new Map<string, Compra>();
  for (const p of DIAS.flatMap((d) => menuDe(semana, d).comidas.flatMap((c) => c.productos))) {
    const previo = total.get(p.ingrediente);
    total.set(p.ingrediente, {
      ingrediente: p.ingrediente,
      seccion: p.seccion,
      cantidad_g: (previo?.cantidad_g ?? 0) + p.cantidad_g,
      unidades: p.unidades && (previo?.unidades ?? 0) + p.unidades,
    });
  }
  return SECCIONES.map((seccion) => ({
    seccion,
    productos: [...total.values()]
      .filter((p) => p.seccion === seccion)
      .sort((a, b) => b.cantidad_g - a.cantidad_g),
  })).filter((s) => s.productos.length > 0);
}

export function cantidad({ cantidad_g, unidades }: Pick<Compra, "cantidad_g" | "unidades">) {
  if (unidades) return `${unidades} ${unidades === 1 ? "ud." : "uds."}`;
  if (cantidad_g >= 1000) {
    return `${(cantidad_g / 1000).toLocaleString("es-ES", { maximumFractionDigits: 2 })} kg`;
  }
  return `${cantidad_g} g`;
}

export const compraComoTexto = (semana: SemanaMenu) =>
  listaCompra(semana)
    .map(
      ({ seccion, productos }) =>
        `${seccion}\n${productos.map((p) => `- ${p.ingrediente}: ${cantidad(p)}`).join("\n")}`,
    )
    .join("\n\n");
