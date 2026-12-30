import { act, renderHook } from "@testing-library/react";
import { describe, expect, it, vi } from "vitest";

import { useTheme } from "@/lib/use-theme";

const CLAVE = "kcals:theme:v1";

function preferenciaDelSistema(oscuro: boolean) {
  vi.stubGlobal("matchMedia", () => ({ matches: oscuro }));
}

describe("useTheme", () => {
  it("sigue la preferencia del sistema si no hay nada guardado", () => {
    preferenciaDelSistema(true);

    const { result } = renderHook(() => useTheme());

    expect(result.current.theme).toBe("dark");
    expect(document.documentElement).toHaveClass("dark");
  });

  it("da prioridad al tema guardado", () => {
    preferenciaDelSistema(true);
    window.localStorage.setItem(CLAVE, "light");

    const { result } = renderHook(() => useTheme());

    expect(result.current.theme).toBe("light");
  });

  it("alterna el tema y lo recuerda", () => {
    preferenciaDelSistema(false);
    const { result } = renderHook(() => useTheme());

    act(() => result.current.toggle());

    expect(result.current.theme).toBe("dark");
    expect(document.documentElement).toHaveClass("dark");
    expect(window.localStorage.getItem(CLAVE)).toBe("dark");
  });
});
