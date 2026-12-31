import { useEffect, useRef } from "react";
import { animate } from "motion/react";

import { entero, sinMovimiento } from "@/lib/formato";

/** Número que corre hasta su valor, como el visor de una báscula. */
export function Contador({ valor, desde = 0 }: { valor: number; desde?: number }) {
  const ref = useRef<HTMLSpanElement>(null);

  useEffect(() => {
    const nodo = ref.current;
    if (!nodo || sinMovimiento()) return;
    const control = animate(desde, valor, {
      duration: 1.1,
      ease: [0.16, 1, 0.3, 1],
      onUpdate: (n) => (nodo.textContent = entero(n)),
    });
    return () => {
      control.stop();
      nodo.textContent = entero(valor);
    };
  }, [valor, desde]);

  return <span ref={ref}>{entero(valor)}</span>;
}
