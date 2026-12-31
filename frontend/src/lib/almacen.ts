export function leer<T>(clave: string, porDefecto: T): T {
  try {
    const guardado = window.localStorage.getItem(clave);
    return guardado ? (JSON.parse(guardado) as T) : porDefecto;
  } catch {
    return porDefecto;
  }
}

export function guardar(clave: string, valor: unknown) {
  try {
    window.localStorage.setItem(clave, JSON.stringify(valor));
  } catch {
    // storage no disponible (modo privado)
  }
}

export function borrar(clave: string) {
  try {
    window.localStorage.removeItem(clave);
  } catch {
    // storage no disponible (modo privado)
  }
}
