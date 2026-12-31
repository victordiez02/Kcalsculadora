const NUMERO = new Intl.NumberFormat("es-ES", { maximumFractionDigits: 1, useGrouping: true });

/** 2179.4 → «2.179». */
export const entero = (n: number) => NUMERO.format(Math.round(n));

/** 59.11 → «59,1». */
export const decimal = (n: number) => NUMERO.format(n);

export const minuscula = (s: string) => s.charAt(0).toLowerCase() + s.slice(1);

export const enumerar = (partes: string[]) => new Intl.ListFormat("es").format(partes);

export const sinMovimiento = () =>
  window.matchMedia?.("(prefers-reduced-motion: reduce)").matches ?? false;
