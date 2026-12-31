import { useState } from "react";
import { ArrowRight, CalendarDays, Shuffle } from "lucide-react";
import { motion } from "motion/react";

import { AnilloMacros, PlatoIlustrado, PlatoVacio } from "@/components/plato/Plato";
import { Button } from "@/components/ui/button";
import { alimento } from "@/datos/alimentos";
import { plato } from "@/datos/platos";
import { cantidad, totales } from "@/lib/dieta";

const PORTADA = [
  { id: "salmon-arroz-brocoli", titular: "salmón con arroz" },
  { id: "tostadas-aguacate-huevo", titular: "tostadas con huevo" },
  { id: "quinoa-gambas", titular: "quinoa con gambas" },
  { id: "ternera-patata", titular: "ternera con patata" },
  { id: "skyr-avena", titular: "skyr con avena" },
];

/** Dónde se pegan las etiquetas de peso, alrededor del plato. */
const ETIQUETAS = [
  "top-[3%] left-[2%] -rotate-6",
  "top-[12%] right-0 rotate-6",
  "bottom-[4%] left-[24%] -rotate-3",
];

interface Props {
  tieneSemana: boolean;
  onEmpezar: () => void;
  onVerSemana: () => void;
}

export function Inicio({ tieneSemana, onEmpezar, onVerSemana }: Props) {
  const [indice, setIndice] = useState(0);
  const { id, titular } = PORTADA[indice];
  const raciones = plato(id).ingredientes.map(([a, gramos]) => ({ id: a, gramos }));

  return (
    <>
      <section className="overflow-hidden bg-portada text-portada-tinta">
        <div className="mx-auto grid max-w-6xl items-center gap-10 px-4 pt-8 pb-14 sm:px-6 lg:grid-cols-[1.05fr_1fr] lg:gap-6 lg:pt-10 lg:pb-20">
          <div>
            <h1
              tabIndex={-1}
              className="font-display text-[clamp(3.1rem,8.2vw,6.2rem)] leading-[0.94] tracking-[-0.015em]"
            >
              Hoy toca {titular}
            </h1>
            <p className="mt-7 max-w-[46ch] text-lg leading-relaxed sm:text-xl">
              Calculamos lo que necesitas comer y lo convertimos en una semana de platos, con los
              gramos exactos y la lista de la compra de tu súper.
            </p>
            <div className="mt-9 flex flex-wrap gap-3">
              <Button size="lg" onClick={onEmpezar}>
                Calcular mis calorías <ArrowRight aria-hidden />
              </Button>
              {tieneSemana && (
                <Button
                  size="lg"
                  variant="outline"
                  className="border-current hover:bg-current/10"
                  onClick={onVerSemana}
                >
                  <CalendarDays aria-hidden /> Volver a mi semana
                </Button>
              )}
            </div>
          </div>

          <div className="relative mx-auto w-full max-w-[34rem] lg:-mr-10">
            <motion.div
              key={id}
              initial={{ rotate: -40, scale: 0.9 }}
              animate={{ rotate: 0, scale: 1 }}
              transition={{ type: "spring", stiffness: 90, damping: 15 }}
            >
              <PlatoIlustrado id={id} macros={totales(raciones).macros} animado />
            </motion.div>
            <ul>
              {raciones.slice(0, 3).map((r, i) => (
                <motion.li
                  key={r.id}
                  initial={{ opacity: 0, scale: 0.6 }}
                  animate={{ opacity: 1, scale: 1 }}
                  transition={{
                    delay: 0.45 + i * 0.1,
                    type: "spring",
                    stiffness: 300,
                    damping: 18,
                  }}
                  className={`absolute rounded-[50%] bg-[#3d1747] px-6 py-3 text-center leading-tight text-white ring-2 ring-white ${ETIQUETAS[i]}`}
                >
                  <span className="block font-display text-xl sm:text-2xl">{cantidad(r)}</span>
                  <span className="block text-sm font-semibold">{alimento(r.id).nombre}</span>
                </motion.li>
              ))}
            </ul>
            <Button
              variant="yema"
              className="absolute right-0 bottom-0 bg-white hover:bg-white/85"
              onClick={() => setIndice((i) => (i + 1) % PORTADA.length)}
            >
              <Shuffle aria-hidden /> Otro plato
            </Button>
          </div>
        </div>
      </section>

      <section className="mx-auto max-w-6xl px-4 py-16 sm:px-6 sm:py-24">
        <h2 className="max-w-[18ch] font-display text-4xl leading-tight sm:text-5xl">
          Primero las cuentas, luego la cocina
        </h2>
        <ol className="mt-12 grid gap-12 md:grid-cols-3 md:gap-10">
          <Paso
            titulo="Tus números"
            texto="Peso, altura, edad, entrenamiento y objetivo. Salen tus calorías y macros, con cada fórmula a la vista."
          >
            <svg viewBox="-100 -100 200 200" className="size-36" aria-hidden="true">
              <PlatoVacio />
              <AnilloMacros
                macros={{ proteinas: 140, grasas: 56, carbohidratos: 259 }}
                grosor={14}
              />
            </svg>
          </Paso>
          <Paso
            titulo="Tu cocina"
            texto="Eliges súper, número de comidas, alergias y lo que no soportas. La IA propone los platos y un cálculo ajusta los gramos."
          >
            <PlatoIlustrado
              id="ensalada-feta"
              macros={{ proteinas: 45, grasas: 12, carbohidratos: 40 }}
              className="size-36"
            />
          </Paso>
          <Paso
            titulo="Tu semana"
            texto="Siete días de menú para cambiar a tu gusto, la compra ordenada por secciones y todo en un PDF."
          >
            <div className="flex">
              {["skyr-avena", "pasta-atun", "tortilla-ensalada"].map((p) => (
                <PlatoIlustrado key={p} id={p} className="-mr-14 size-36 last:mr-0" />
              ))}
            </div>
          </Paso>
        </ol>
      </section>
    </>
  );
}

function Paso({
  titulo,
  texto,
  children,
}: {
  titulo: string;
  texto: string;
  children: React.ReactNode;
}) {
  return (
    <li>
      {children}
      <h3 className="mt-5 font-display text-2xl">{titulo}</h3>
      <p className="mt-2 max-w-[42ch] leading-relaxed text-muted-foreground">{texto}</p>
    </li>
  );
}
