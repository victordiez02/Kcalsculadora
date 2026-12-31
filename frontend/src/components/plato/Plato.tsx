import { motion } from "motion/react";

import { DibujoAlimento } from "@/components/plato/Dibujos";
import type { AlimentoId } from "@/datos/alimentos";
import { plato } from "@/datos/platos";
import { cn } from "@/lib/utils";
import type { Macros } from "@/types";

type Hueco = [x: number, y: number, radio: number];

/** Sitio de cada ingrediente según cuántos haya en el plato. */
const HUECOS: Record<number, Hueco[]> = {
  1: [[0, 0, 50]],
  2: [
    [-28, -10, 37],
    [30, 14, 34],
  ],
  3: [
    [-25, -24, 36],
    [31, -12, 34],
    [-8, 34, 33],
  ],
  4: [
    [-27, -26, 33],
    [28, -27, 31],
    [27, 28, 31],
    [-27, 28, 31],
  ],
};

/** En un cuenco, lo que va encima del fondo es más pequeño. */
const ENCIMA: Record<number, Hueco[]> = {
  1: [[0, 0, 32]],
  2: [
    [-22, -14, 28],
    [24, 18, 24],
  ],
  3: [
    [-26, -16, 25],
    [25, -20, 23],
    [4, 28, 24],
  ],
};

const RADIO_ANILLO = 88;

/** Borde del plato, repartido según las calorías de cada macro. */
export function AnilloMacros({ macros, grosor = 9 }: { macros: Macros; grosor?: number }) {
  const partes = [
    { color: "var(--proteinas)", kcal: macros.proteinas * 4 },
    { color: "var(--grasas)", kcal: macros.grasas * 9 },
    { color: "var(--carbohidratos)", kcal: macros.carbohidratos * 4 },
  ];
  const total = Math.max(
    partes.reduce((s, p) => s + p.kcal, 0),
    1,
  );
  let inicio = 0;
  return (
    <g fill="none" strokeWidth={grosor} transform="rotate(-90)">
      {partes.map(({ color, kcal }) => {
        const largo = (kcal / total) * 100;
        const desde = inicio;
        inicio += largo;
        return (
          <circle
            key={color}
            r={RADIO_ANILLO}
            pathLength={100}
            stroke={color}
            strokeDasharray={`${Math.max(largo - 1, 0)} 100`}
            strokeDashoffset={-desde - 0.5}
          />
        );
      })}
    </g>
  );
}

export function PlatoVacio({ children }: { children?: React.ReactNode }) {
  return (
    <>
      <circle r="98" fill="#fff" stroke="#d9cddd" strokeWidth="1.5" />
      <circle r="76" fill="#f7f2f8" stroke="#e8deeb" strokeWidth="1.5" />
      {children}
    </>
  );
}

interface Props {
  id: string;
  /** Si se indica, el borde del plato muestra su reparto. */
  macros?: Macros;
  /** Los ingredientes caen en el plato uno a uno. */
  animado?: boolean;
  /** Cuántos ingredientes se ven; por defecto, todos. */
  visibles?: number;
  className?: string;
}

/** Ilustración decorativa: el nombre del plato siempre va escrito al lado. */
export function PlatoIlustrado({ id, macros, animado, visibles = Infinity, className }: Props) {
  const { ingredientes, cuenco } = plato(id);
  const solidos = ingredientes
    .map(([ingrediente]) => ingrediente)
    .filter((i): i is Exclude<AlimentoId, "aceite"> => i !== "aceite");

  const encima = cuenco ? solidos.length - 1 : 0;
  // Con cinco ingredientes, el último va en el centro.
  const huecos: Hueco[] = cuenco
    ? [[0, 0, 72], ...(ENCIMA[Math.min(encima, 3)] ?? []), [0, 0, 20]]
    : [...HUECOS[Math.min(solidos.length, 4)], [0, 0, 22]];

  return (
    <svg viewBox="-100 -100 200 200" className={cn("block", className)} aria-hidden="true">
      <PlatoVacio />
      {macros && <AnilloMacros macros={macros} />}
      {solidos.slice(0, visibles).map((ingrediente, i) => {
        const [x, y, radio] = huecos[i];
        return (
          <g
            key={`${id}-${ingrediente}`}
            transform={`translate(${x} ${y}) scale(${(radio / 50) * (cuenco && i === 0 ? 1 : 1.12)})`}
          >
            <motion.g
              initial={animado ? { scale: 0, rotate: -50 } : false}
              animate={{ scale: 1, rotate: 0 }}
              transition={{ type: "spring", stiffness: 260, damping: 17, delay: i * 0.09 }}
            >
              <DibujoAlimento id={ingrediente} />
            </motion.g>
          </g>
        );
      })}
    </svg>
  );
}
