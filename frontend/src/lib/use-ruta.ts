import { useCallback, useEffect, useState } from "react";

export const RUTAS = ["inicio", "datos", "numeros", "cocina", "semana"] as const;
export type Ruta = (typeof RUTAS)[number];

function leerRuta(): Ruta {
  const actual = window.location.hash.replace(/^#\/?/, "");
  return RUTAS.find((r) => r === actual) ?? "inicio";
}

/** Pantalla actual en la URL (`#/datos`), para que funcione el botón de volver. */
export function useRuta() {
  const [ruta, setRuta] = useState(leerRuta);

  useEffect(() => {
    const alCambiar = () => setRuta(leerRuta());
    window.addEventListener("hashchange", alCambiar);
    return () => window.removeEventListener("hashchange", alCambiar);
  }, []);

  const ir = useCallback((destino: Ruta) => {
    window.location.hash = `/${destino}`;
    setRuta(destino);
  }, []);

  return { ruta, ir };
}
