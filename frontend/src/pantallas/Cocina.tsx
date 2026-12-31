import { useRef, useState } from "react";
import { ArrowLeft, ArrowRight, ChefHat } from "lucide-react";
import { AnimatePresence, motion } from "motion/react";

import { Corte, Linea, Papel, Riel } from "@/components/Comanda";
import { Eleccion } from "@/components/Eleccion";
import { ListaAlimentos } from "@/components/ListaAlimentos";
import { Pantalla, Titulo } from "@/components/Pantalla";
import { Alert, AlertDescription } from "@/components/ui/alert";
import { Button } from "@/components/ui/button";
import { Card } from "@/components/ui/card";
import {
  INTOLERANCIAS,
  NUM_COMIDAS,
  SUGERENCIAS_EVITAR,
  SUGERENCIAS_FAVORITOS,
  SUPERMERCADOS,
  VARIEDADES,
} from "@/constants";
import { entero, enumerar, minuscula } from "@/lib/formato";
import { cn } from "@/lib/utils";
import type { Macros, PreferenciasDieta } from "@/types";

interface Props {
  kcal: number;
  macros: Macros;
  prefs: PreferenciasDieta;
  onCambiar: (cambios: Partial<PreferenciasDieta>) => void;
  onGenerar: () => void;
  error: string | null;
  /** Vive fuera para volver a la misma pregunta si se cancela. */
  paso: number;
  onPaso: (paso: number) => void;
}

interface Pregunta {
  titulo: string;
  ayuda: string;
  contenido: React.ReactNode;
}

export function Cocina({ kcal, macros, prefs, onCambiar, onGenerar, error, paso, onPaso }: Props) {
  const [sentido, setSentido] = useState(1);
  const titulo = useRef<HTMLDivElement>(null);

  const preguntas: Pregunta[] = [
    {
      titulo: "¿Dónde haces la compra?",
      ayuda: "Buscaremos los productos de ese súper.",
      contenido: (
        <Eleccion
          etiqueta="Supermercado"
          valor={prefs.supermercado}
          opciones={SUPERMERCADOS}
          onCambiar={(supermercado) => onCambiar({ supermercado })}
        />
      ),
    },
    {
      titulo: "¿Cuántas veces comes al día?",
      ayuda: "Repartimos tus calorías entre todas.",
      contenido: (
        <Eleccion
          grande
          etiqueta="Comidas al día"
          valor={`${prefs.num_comidas}` as const}
          opciones={NUM_COMIDAS}
          onCambiar={(n) => onCambiar({ num_comidas: Number(n) as 3 | 4 | 5 })}
        />
      ),
    },
    {
      titulo: "¿Cuánto quieres cocinar?",
      ayuda: "Con menos menús puedes preparar varios días de una vez.",
      contenido: (
        <Eleccion
          etiqueta="Variedad"
          valor={prefs.variedad}
          opciones={VARIEDADES}
          onCambiar={(variedad) => onCambiar({ variedad })}
        />
      ),
    },
    {
      titulo: "¿Hay algo que no puedas comer?",
      ayuda: "Marca tus alergias e intolerancias. Si no tienes, sigue adelante.",
      contenido: (
        <div role="group" aria-label="Alergias" className="grid grid-cols-2 gap-3 sm:grid-cols-4">
          {INTOLERANCIAS.map(({ id, label }) => {
            const activa = prefs.intolerancias.includes(id);
            return (
              <button
                key={id}
                type="button"
                aria-pressed={activa}
                onClick={() =>
                  onCambiar({
                    intolerancias: activa
                      ? prefs.intolerancias.filter((x) => x !== id)
                      : [...prefs.intolerancias, id],
                  })
                }
                className={cn(
                  "flex min-h-[60px] items-end border-2 border-ink p-3 text-left font-display text-lg font-semibold leading-tight transition-colors sm:min-h-[96px]",
                  "focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember focus-visible:ring-offset-2 focus-visible:ring-offset-surface",
                  activa
                    ? "bg-ink text-sand line-through decoration-ember decoration-[3px]"
                    : "hover:bg-sand",
                )}
              >
                {label}
              </button>
            );
          })}
        </div>
      ),
    },
    {
      titulo: "¿Qué te gusta y qué no?",
      ayuda: "Opcional. Escribe un alimento y pulsa Intro.",
      contenido: (
        <div className="grid gap-6">
          <ListaAlimentos
            etiqueta="Que no falte"
            ejemplo="Por ejemplo, pollo"
            valores={prefs.favoritos}
            sugerencias={SUGERENCIAS_FAVORITOS}
            onCambiar={(favoritos) => onCambiar({ favoritos })}
          />
          <ListaAlimentos
            etiqueta="No me pongas"
            ejemplo="Por ejemplo, atún"
            valores={prefs.evitar}
            sugerencias={SUGERENCIAS_EVITAR}
            onCambiar={(evitar) => onCambiar({ evitar })}
          />
        </div>
      ),
    },
  ];
  const actual = preguntas[paso];
  const ultima = paso === preguntas.length - 1;

  function irA(destino: number) {
    setSentido(destino > paso ? 1 : -1);
    onPaso(destino);
    titulo.current?.querySelector("h1")?.focus({ preventScroll: true });
  }

  return (
    <Pantalla className="lg:justify-center">
      <div className="grid gap-6 lg:grid-cols-[minmax(0,1fr)_300px] lg:gap-10">
        <Card className="flex flex-col lg:min-h-[520px]">
          <div
            role="progressbar"
            aria-label="Pregunta"
            aria-valuemin={1}
            aria-valuemax={preguntas.length}
            aria-valuenow={paso + 1}
            className="h-2.5 border-b-2 border-ink bg-ink/10"
          >
            <motion.div
              className="h-full bg-ember"
              initial={false}
              animate={{ width: `${((paso + 1) / preguntas.length) * 100}%` }}
              transition={{ duration: 0.35 }}
            />
          </div>

          <div className="flex flex-1 flex-col overflow-hidden p-5 sm:p-8">
            <p className="font-mono text-sm text-ink/75">
              {paso + 1} de {preguntas.length}
            </p>
            <div ref={titulo} className="mt-1">
              <Titulo>{actual.titulo}</Titulo>
              <p className="mt-2 text-ink/75">{actual.ayuda}</p>
            </div>
            <AnimatePresence mode="popLayout" initial={false} custom={sentido}>
              <motion.div
                key={paso}
                custom={sentido}
                variants={{
                  entra: (s: number) => ({ x: 60 * s, opacity: 0 }),
                  sale: (s: number) => ({ x: -60 * s, opacity: 0 }),
                }}
                initial="entra"
                animate={{ x: 0, opacity: 1 }}
                exit="sale"
                transition={{ duration: 0.25, ease: [0.2, 0.7, 0.3, 1] }}
                className="my-auto py-6"
              >
                {actual.contenido}
              </motion.div>
            </AnimatePresence>

            {error && (
              <Alert variant="danger" className="mb-4">
                <AlertDescription>{error}</AlertDescription>
              </Alert>
            )}
            <div className="flex items-center justify-between gap-3">
              <Button
                variant="ghost"
                className="text-sm"
                disabled={paso === 0}
                onClick={() => irA(paso - 1)}
              >
                <ArrowLeft size={18} /> Atrás
              </Button>
              {ultima ? (
                <Button key="crear" onClick={onGenerar}>
                  <ChefHat size={22} /> Crear mi menú
                </Button>
              ) : (
                <Button key="siguiente" onClick={() => irA(paso + 1)}>
                  Siguiente <ArrowRight size={20} />
                </Button>
              )}
            </div>
          </div>
        </Card>

        <ComandaCocina kcal={kcal} macros={macros} prefs={prefs} />
      </div>
    </Pantalla>
  );
}

/** Lo que recibirá la IA, siempre a la vista. */
function ComandaCocina({ kcal, macros, prefs }: Pick<Props, "kcal" | "macros" | "prefs">) {
  const sin = [
    ...INTOLERANCIAS.filter((i) => prefs.intolerancias.includes(i.id)).map((i) =>
      minuscula(i.label),
    ),
    ...prefs.evitar,
  ];
  return (
    <aside aria-label="Tu pedido" className="flex flex-col">
      <Riel />
      <div className="-mt-2 flex-1 px-3">
        <Papel className="flex flex-col pt-8 font-mono text-[13px]">
          <p className="text-center font-display text-2xl font-semibold">Tu pedido</p>
          <Corte />
          <p className="text-center font-display text-5xl font-semibold leading-none tabular-nums">
            {entero(kcal)}
          </p>
          <p className="mt-1 text-center text-xs">kcal al día</p>
          <dl className="mt-3 space-y-1.5">
            <Linea concepto="Proteínas">{entero(macros.proteinas)} g</Linea>
            <Linea concepto="Grasas">{entero(macros.grasas)} g</Linea>
            <Linea concepto="Carbohidratos">{entero(macros.carbohidratos)} g</Linea>
          </dl>
          <Corte />
          <dl className="space-y-1.5">
            <Linea concepto="Súper">
              {SUPERMERCADOS.find((s) => s.id === prefs.supermercado)?.label}
            </Linea>
            <Linea concepto="Comidas">{prefs.num_comidas} al día</Linea>
            <Linea concepto="Menús">
              {{ baja: 2, media: 4, alta: 7 }[prefs.variedad]} distintos
            </Linea>
          </dl>
          {sin.length > 0 && (
            <p className="mt-3 break-words leading-snug">
              <strong className="text-[#a8431f]">Sin</strong> {enumerar(sin)}
            </p>
          )}
          {prefs.favoritos.length > 0 && (
            <p className="mt-2 break-words leading-snug">
              <strong>Con</strong> {enumerar(prefs.favoritos)}
            </p>
          )}
        </Papel>
      </div>
    </aside>
  );
}
