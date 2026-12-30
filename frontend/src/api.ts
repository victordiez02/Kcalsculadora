import type { CalculoInput, CalculoOutput } from "./types";

// En Vercel apunta a la API; en local se usa el proxy de Vite.
const BASE_URL = import.meta.env.VITE_API_URL || "/api";

export async function calcular(input: CalculoInput): Promise<CalculoOutput> {
  const res = await fetch(`${BASE_URL}/plan`, {
    method: "POST",
    headers: { "Content-Type": "application/json" },
    body: JSON.stringify(input),
  });

  if (!res.ok) {
    throw new Error(await mensajeDeError(res));
  }

  return (await res.json()) as CalculoOutput;
}

async function mensajeDeError(res: Response): Promise<string> {
  // El cuerpo solo se puede leer una vez: se lee como texto y luego se interpreta.
  const texto = await res.text();
  try {
    const data = JSON.parse(texto);
    if (Array.isArray(data?.detalle)) {
      return data.detalle
        .map((d: { campo: string; error: string }) => `${d.campo}: ${d.error}`)
        .join(" · ");
    }
    if (data?.detail) {
      return typeof data.detail === "string" ? data.detail : JSON.stringify(data.detail);
    }
    return `Error ${res.status}`;
  } catch {
    return `Error ${res.status}: ${texto}`;
  }
}
