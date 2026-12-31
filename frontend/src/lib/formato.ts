/** Número con coma decimal y sin ceros sobrantes. */
export const num = (n: number, decimales = 1) =>
  n.toLocaleString("es-ES", { maximumFractionDigits: decimales });

export const entero = (n: number) => num(n, 0);
