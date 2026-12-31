import { ArrowRight, Mail } from "lucide-react";
import { motion } from "motion/react";

import { Riel } from "@/components/Comanda";
import { Colgada, ComandaComida } from "@/components/ComandaMenu";
import { Marca } from "@/components/Marca";
import { Pantalla } from "@/components/Pantalla";
import { Button } from "@/components/ui/button";
import ejemplo from "@/datos/semana-ejemplo.json";
import { entero } from "@/lib/formato";
import { iaActiva } from "@/lib/ia";
import type { SemanaMenu } from "@/types";

const MUESTRA = (ejemplo as SemanaMenu).menus[1];

interface Props {
  tieneMenu: boolean;
  onEmpezar: () => void;
  onVerMenu: () => void;
}

export function Portada({ tieneMenu, onEmpezar, onVerMenu }: Props) {
  return (
    <Pantalla className="gap-8 lg:py-6">
      <div className="grid flex-1 items-center gap-10 lg:grid-cols-[minmax(0,1fr)_minmax(0,1.1fr)] lg:gap-14">
        <motion.div initial={{ opacity: 0, y: 16 }} animate={{ opacity: 1, y: 0 }}>
          <h1 tabIndex={-1} className="focus:outline-none">
            <Marca className="text-[clamp(46px,13.5vw,96px)] lg:text-[clamp(64px,6.6vw,96px)]" />
          </h1>
          <p className="mt-8 font-display text-2xl font-semibold leading-snug sm:text-3xl">
            De tus calorías a la mesa.
          </p>
          <p className="mt-3 max-w-[46ch] leading-relaxed text-ink/80">
            {iaActiva()
              ? "Calculamos cuánto necesitas comer y la IA lo convierte en una semana de platos: con los gramos de cada ingrediente, la lista de la compra y un PDF para la nevera."
              : "Calculamos cuánto necesitas comer, con tus calorías y macros. Próximamente, la IA lo convertirá en una semana de platos con la lista de la compra y un PDF para la nevera."}
          </p>
          <div className="mt-8 flex flex-wrap items-center gap-4">
            <Button onClick={tieneMenu ? onVerMenu : onEmpezar}>
              {tieneMenu ? "Ver mi menú" : "Empezar con mis datos"} <ArrowRight size={20} />
            </Button>
            {tieneMenu && (
              <Button variant="ghost" onClick={onEmpezar}>
                Cambiar mis datos
              </Button>
            )}
          </div>
        </motion.div>

        <section aria-label="Ejemplo de menú">
          <Riel />
          <div className="grid gap-5 px-3 sm:grid-cols-3 sm:gap-4">
            {[0, 1, 3].map((n, i) => (
              <Colgada key={n} orden={i} className={i ? "hidden sm:block" : ""}>
                <ComandaComida compacta comida={MUESTRA.comidas[n]} />
              </Colgada>
            ))}
          </div>
          <p className="mt-6 text-center text-sm text-ink/75">
            De un día de ejemplo de {entero(MUESTRA.kcal)} kcal.
          </p>
        </section>
      </div>

      <footer className="flex flex-wrap items-center justify-between gap-x-6 gap-y-2 border-t-2 border-ink/15 pt-4 text-sm text-ink/75">
        <p>
          Hecho por <strong className="text-ink">Víctor Díez</strong>. Fórmulas de Mifflin-St Jeor,
          Deurenberg y Eric Helms.
        </p>
        <a
          href="mailto:victordiezrecio@gmail.com"
          className="flex items-center gap-1.5 underline decoration-dotted underline-offset-4 hover:text-ember"
        >
          <Mail size={14} /> Contacto
        </a>
      </footer>
    </Pantalla>
  );
}
