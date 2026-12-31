import { useEffect } from "react";
import {
  ArrowRight,
  Dumbbell,
  Flame,
  LoaderCircle,
  Mars,
  RotateCcw,
  Scale,
  Venus,
} from "lucide-react";
import { AnimatePresence, motion } from "motion/react";

import { Ayuda } from "@/components/Ayuda";
import { Bloque, Campo, Pantalla, Titulo } from "@/components/Pantalla";
import { Alert, AlertDescription } from "@/components/ui/alert";
import { Button } from "@/components/ui/button";
import { Checkbox } from "@/components/ui/checkbox";
import { Opciones } from "@/components/ui/opciones";
import { Slider } from "@/components/ui/slider";
import {
  ACTIVIDADES_HELMS,
  ACTIVIDADES_MIFFLIN,
  AGRESIVIDADES,
  DEFICIT_PCT,
  ENFOQUES_RECOMP,
  LIMITES,
  NIVELES,
  OBJETIVOS,
  SEXOS,
  SUPERAVIT_PCT,
} from "@/constants";
import { num } from "@/lib/formato";
import type { Perfil } from "@/lib/perfil";
import type { Agresividad, EnfoqueRecomp, Nivel, Objetivo, Sexo } from "@/types";

const ICONO_SEXO = { M: Mars, F: Venus } satisfies Record<Sexo, unknown>;
const ICONO_OBJETIVO = { def: Flame, mant: Scale, vol: Dumbbell } satisfies Record<
  Objetivo,
  unknown
>;

interface Props {
  perfil: Perfil;
  onCambiar: (cambios: Partial<Perfil>) => void;
  onCalcular: () => void;
  onReiniciar: () => void;
  cargando: boolean;
  error: string | null;
}

export function Datos({ perfil, onCambiar, onCalcular, onReiniciar, cargando, error }: Props) {
  const avanzado = perfil.nivel === "avanzado";
  const actividades = avanzado ? ACTIVIDADES_HELMS : ACTIVIDADES_MIFFLIN;

  // Cada tabla tiene sus factores: si el elegido no está, se usa el primero.
  useEffect(() => {
    if (!actividades.some((a) => a.value === perfil.actividad)) {
      onCambiar({ actividad: actividades[0].value });
    }
  }, [actividades, perfil.actividad, onCambiar]);

  return (
    <Pantalla>
      <Titulo>Cuéntanos de ti</Titulo>
      <p className="mt-4 mb-10 max-w-[60ch] text-lg text-muted-foreground">
        Con esto calculamos cuánto gastas y cuánto te conviene comer. Tus datos se guardan en este
        navegador para la próxima vez.
      </p>

      <form
        noValidate
        onSubmit={(e) => {
          e.preventDefault();
          onCalcular();
        }}
      >
        <Bloque titulo="Tu cuerpo" texto="Escribe el número o mueve el control.">
          <div className="grid gap-x-8 gap-y-7 sm:grid-cols-3">
            <Medida
              id="peso"
              label="Peso"
              unidad="kg"
              valor={perfil.peso}
              limites={LIMITES.peso}
              onChange={(peso) => onCambiar({ peso })}
            />
            <Medida
              id="altura"
              label="Altura"
              unidad="cm"
              valor={perfil.altura}
              limites={LIMITES.altura}
              onChange={(altura) => onCambiar({ altura })}
            />
            <Medida
              id="edad"
              label="Edad"
              unidad="años"
              valor={perfil.edad}
              limites={LIMITES.edad}
              onChange={(edad) => onCambiar({ edad })}
            />
          </div>

          <Campo
            titulo="Sexo"
            ayuda={
              <Ayuda sobre="el sexo">
                Las fórmulas de gasto y de grasa corporal usan valores distintos para hombres y
                mujeres.
              </Ayuda>
            }
          >
            <Opciones
              aria-label="Sexo"
              className="grid-cols-2 sm:max-w-sm"
              value={perfil.sexo}
              onChange={(sexo) => onCambiar({ sexo })}
              items={SEXOS.map((s) => ({ ...s, icono: ICONO_SEXO[s.id] }))}
            />
          </Campo>

          <div>
            <div className="flex items-center gap-3">
              <Checkbox
                id="conoce-grasa"
                checked={perfil.conoceGrasa}
                onCheckedChange={(v) => onCambiar({ conoceGrasa: v === true })}
              />
              <label htmlFor="conoce-grasa" className="cursor-pointer font-semibold">
                Conozco mi % de grasa corporal
              </label>
              <Ayuda sobre="la grasa corporal">
                Si no lo indicas, se estima con tu IMC, edad y sexo. Una medición real (DEXA,
                pliegues o una buena báscula) mejora el resultado.
              </Ayuda>
            </div>
            <Desplegable visible={perfil.conoceGrasa}>
              <div className="pt-5 sm:max-w-xs">
                <Medida
                  id="grasa"
                  label="Grasa corporal"
                  unidad="%"
                  valor={perfil.grasa}
                  limites={LIMITES.grasa}
                  onChange={(grasa) => onCambiar({ grasa })}
                />
              </div>
            </Desplegable>
          </div>
        </Bloque>

        <Bloque titulo="Tu actividad" texto="Es lo que más cambia tu gasto diario.">
          <Campo titulo="Tiempo entrenando fuerza">
            <Opciones
              aria-label="Tiempo entrenando fuerza"
              className="sm:grid-cols-3"
              value={perfil.nivel}
              onChange={(nivel: Nivel) => onCambiar({ nivel })}
              items={NIVELES}
            />
          </Campo>
          <Campo
            titulo="Actividad en una semana normal"
            ayuda={
              <Ayuda sobre="la actividad">
                {avanzado
                  ? "Tabla de Eric Helms, pensada para quien ya entrena fuerza de forma estructurada."
                  : "Tabla clásica de Mifflin-St Jeor: multiplica lo que gastas en reposo."}
              </Ayuda>
            }
          >
            <Opciones
              aria-label="Actividad en una semana normal"
              className="sm:grid-cols-2"
              value={String(perfil.actividad)}
              onChange={(v) => onCambiar({ actividad: parseFloat(v) })}
              items={actividades.map((a) => ({
                id: String(a.value),
                label: a.label,
                hint: a.hint,
              }))}
            />
          </Campo>
        </Bloque>

        <Bloque titulo="Tu objetivo" texto="Puedes volver y cambiarlo cuando quieras.">
          <Opciones
            aria-label="Objetivo"
            className="sm:grid-cols-3"
            value={perfil.objetivo}
            onChange={(objetivo: Objetivo) => onCambiar({ objetivo })}
            items={OBJETIVOS.map((o) => ({ ...o, icono: ICONO_OBJETIVO[o.id] }))}
          />
          {perfil.objetivo === "mant" ? (
            <Campo titulo="Hacia dónde inclinas la balanza">
              <Opciones
                aria-label="Enfoque de la recomposición"
                className="sm:grid-cols-3"
                value={perfil.enfoqueRecomp}
                onChange={(enfoqueRecomp: EnfoqueRecomp) => onCambiar({ enfoqueRecomp })}
                items={ENFOQUES_RECOMP}
              />
            </Campo>
          ) : (
            <Ritmo
              valor={perfil.agresividad}
              objetivo={perfil.objetivo}
              nivel={perfil.nivel}
              onChange={(agresividad) => onCambiar({ agresividad })}
            />
          )}
        </Bloque>

        <div className="border-t pt-8 md:pl-[18rem]">
          {error && (
            <Alert variant="danger" className="mb-5">
              <AlertDescription>{error}</AlertDescription>
            </Alert>
          )}
          <div className="flex flex-wrap gap-3">
            <Button type="submit" size="lg" disabled={cargando}>
              {cargando ? (
                <>
                  <LoaderCircle className="animate-spin" aria-hidden /> Calculando
                </>
              ) : (
                <>
                  Ver mis números <ArrowRight aria-hidden />
                </>
              )}
            </Button>
            <Button variant="ghost" size="lg" onClick={onReiniciar} disabled={cargando}>
              <RotateCcw aria-hidden /> Empezar de cero
            </Button>
          </div>
        </div>
      </form>
    </Pantalla>
  );
}

function Desplegable({ visible, children }: { visible: boolean; children: React.ReactNode }) {
  return (
    <AnimatePresence initial={false}>
      {visible && (
        <motion.div
          initial={{ opacity: 0, height: 0 }}
          animate={{ opacity: 1, height: "auto" }}
          exit={{ opacity: 0, height: 0 }}
          // El margen negativo deja sitio al contorno del foco.
          className="-mx-2 overflow-hidden px-2"
        >
          {children}
        </motion.div>
      )}
    </AnimatePresence>
  );
}

function Medida({
  id,
  label,
  unidad,
  valor,
  limites,
  onChange,
}: {
  id: string;
  label: string;
  unidad: string;
  valor: number;
  limites: { min: number; max: number; step: number };
  onChange: (v: number) => void;
}) {
  const { min, max, step } = limites;
  const enRango = Number.isFinite(valor) ? Math.min(Math.max(valor, min), max) : min;
  return (
    <div>
      <label htmlFor={id} className="font-bold">
        {label}
      </label>
      <div className="mt-1 flex items-baseline gap-2 border-b-2 border-control focus-within:border-foreground">
        <input
          id={id}
          type="number"
          inputMode="decimal"
          min={min}
          max={max}
          step={step}
          value={Number.isFinite(valor) ? valor : ""}
          onChange={(e) => onChange(parseFloat(e.target.value))}
          className="w-full min-w-0 bg-transparent py-1 font-display text-5xl focus-visible:outline-none"
        />
        <span className="text-lg text-muted-foreground">{unidad}</span>
      </div>
      <Slider
        aria-label={`Ajustar ${label.toLowerCase()}`}
        className="mt-3"
        min={min}
        max={max}
        step={id === "peso" || id === "grasa" ? 0.5 : 1}
        value={[enRango]}
        onValueChange={([v]) => onChange(v)}
      />
    </div>
  );
}

function Ritmo({
  valor,
  objetivo,
  nivel,
  onChange,
}: {
  valor: Agresividad;
  objetivo: Objetivo;
  nivel: Nivel;
  onChange: (v: Agresividad) => void;
}) {
  const indice = Math.max(
    0,
    AGRESIVIDADES.findIndex((a) => a.id === valor),
  );
  const ultimo = AGRESIVIDADES.length - 1;
  const [min, max] = objetivo === "vol" ? SUPERAVIT_PCT[nivel] : DEFICIT_PCT;
  const pct = min + ((max - min) * indice) / ultimo;
  const { label } = AGRESIVIDADES[indice];
  return (
    <Campo
      titulo="Ritmo del cambio"
      ayuda={
        <Ayuda sobre="el ritmo">
          Más rápido significa más déficit o superávit, y también más riesgo de perder músculo o de
          ganar grasa.
        </Ayuda>
      }
    >
      <p className="mb-2">
        Intensidad {label}: comerás un {num(pct)} % {objetivo === "vol" ? "más" : "menos"} de lo que
        gastas.
      </p>
      <Slider
        aria-label="Ritmo del cambio"
        aria-valuetext={label}
        className="max-w-lg"
        min={0}
        max={ultimo}
        step={1}
        value={[indice]}
        onValueChange={([i]) => onChange(AGRESIVIDADES[i].id)}
      />
    </Campo>
  );
}
