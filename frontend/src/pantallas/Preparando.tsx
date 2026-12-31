import { Check } from "lucide-react";
import { motion } from "motion/react";

import { PASOS } from "@/api/dieta";
import { Corte, Riel } from "@/components/Comanda";
import { Pantalla, Titulo } from "@/components/Pantalla";
import { Button } from "@/components/ui/button";
import { entero } from "@/lib/formato";

interface Props {
  paso: number;
  kcal: number;
  onCancelar: () => void;
}

/** La comanda sale de la impresora según avanza el generador. */
export function Preparando({ paso, kcal, onCancelar }: Props) {
  return (
    <Pantalla className="items-center justify-center gap-0">
      <Titulo className="mb-8 text-center">Preparando tu menú</Titulo>
      <Riel className="w-full max-w-md" />
      {/* Alto fijo para que el papel crezca sin mover el resto. */}
      <div className="-mt-2 h-[290px] w-full max-w-sm px-2">
        <motion.div initial={{ y: -30, opacity: 0 }} animate={{ y: 0, opacity: 1 }}>
          <div className="papel">
            <div className="px-7 pb-7 pt-8">
              <p className="flex items-baseline justify-between font-mono text-sm">
                Objetivo
                <span>
                  <strong className="font-display text-3xl font-semibold">{entero(kcal)}</strong>{" "}
                  kcal
                </span>
              </p>
              <Corte />
              <ol className="font-mono text-sm" role="status">
                {PASOS.slice(0, paso + 1).map((texto, i) => (
                  <motion.li
                    key={texto}
                    className="overflow-hidden"
                    initial={{ height: 0 }}
                    animate={{ height: "auto" }}
                    transition={{ duration: 0.45, ease: "easeOut" }}
                  >
                    <span className="flex items-center gap-3 py-2">
                      <span className="flex h-6 w-6 shrink-0 items-center justify-center border-2 border-current">
                        {i < paso ? (
                          <Check size={16} strokeWidth={3} />
                        ) : (
                          <span className="h-2.5 w-2.5 animate-pulse bg-ember" />
                        )}
                      </span>
                      {texto}
                    </span>
                  </motion.li>
                ))}
              </ol>
            </div>
          </div>
        </motion.div>
      </div>
      <Button variant="link" size="sm" className="mt-6" onClick={onCancelar}>
        Cancelar
      </Button>
    </Pantalla>
  );
}
