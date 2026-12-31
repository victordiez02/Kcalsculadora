import { Calculator, Dumbbell, Flame, Mars, RotateCcw, Scale, Venus } from "lucide-react";
import { AnimatePresence, motion } from "motion/react";

import { Ayuda } from "@/components/Ayuda";
import { Campo, CampoNumero } from "@/components/Campo";
import { Corte, Linea, Papel, Riel } from "@/components/Comanda";
import { Pantalla, Titulo } from "@/components/Pantalla";
import { Alert, AlertDescription } from "@/components/ui/alert";
import { Button } from "@/components/ui/button";
import { Card } from "@/components/ui/card";
import { Checkbox } from "@/components/ui/checkbox";
import { Segmented } from "@/components/ui/segmented";
import {
  Select,
  SelectContent,
  SelectItem,
  SelectTrigger,
  SelectValue,
} from "@/components/ui/select";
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
import { decimal, minuscula } from "@/lib/formato";
import type { Perfil } from "@/lib/perfil";

interface Props {
  perfil: Perfil;
  onCambiar: (cambios: Partial<Perfil>) => void;
  onCalcular: () => void;
  onReiniciar: () => void;
  cargando: boolean;
  error: string | null;
}

const ICONO_SEXO = { M: <Mars size={16} aria-hidden />, F: <Venus size={16} aria-hidden /> };
const ICONO_ENFOQUE = {
  musculo: <Dumbbell size={18} aria-hidden />,
  equilibrio: <Scale size={18} aria-hidden />,
  grasa: <Flame size={18} aria-hidden />,
};

export function Datos({ perfil: p, onCambiar, onCalcular, onReiniciar, cargando, error }: Props) {
  const avanzado = p.nivel === "avanzado";
  const actividades = avanzado ? ACTIVIDADES_HELMS : ACTIVIDADES_MIFFLIN;
  const ritmo = Math.max(
    AGRESIVIDADES.findIndex((a) => a.id === p.agresividad),
    0,
  );

  const [min, max] = p.objetivo === "vol" ? SUPERAVIT_PCT[p.nivel] : DEFICIT_PCT;
  const pct = min + ((max - min) * ritmo) / (AGRESIVIDADES.length - 1);
  const porcentaje = `${p.objetivo === "vol" ? "+" : "−"}${decimal(pct)} %`;

  return (
    <Pantalla className="lg:justify-center">
      <form
        noValidate
        onSubmit={(e) => {
          e.preventDefault();
          onCalcular();
        }}
        className="grid gap-6 lg:grid-cols-[minmax(0,1fr)_300px] lg:gap-10"
      >
        <div className="flex flex-col gap-4">
          <div className="flex items-end justify-between gap-4">
            <Titulo>Tus datos</Titulo>
            <Button
              type="button"
              variant="link"
              size="sm"
              className="px-0"
              onClick={onReiniciar}
              disabled={cargando}
            >
              <RotateCcw size={14} /> Reiniciar
            </Button>
          </div>

          <Card className="grid flex-1 lg:grid-cols-[1fr_1.25fr]">
            <fieldset className="min-w-0 space-y-5 p-5 lg:p-6">
              <legend className="float-left mb-5 w-full font-display text-xl font-semibold">
                Tu cuerpo
              </legend>
              <Campo etiqueta="Sexo" className="clear-both">
                <Segmented
                  label="Sexo"
                  value={p.sexo}
                  onChange={(sexo) => onCambiar({ sexo })}
                  items={SEXOS.map((s) => ({ ...s, icon: ICONO_SEXO[s.id] }))}
                />
              </Campo>
              <div className="grid grid-cols-2 gap-4">
                <CampoNumero
                  etiqueta="Peso"
                  valor={p.peso}
                  onCambiar={(peso) => onCambiar({ peso })}
                  limites={LIMITES.peso}
                  unidad="kg"
                />
                <CampoNumero
                  etiqueta="Altura"
                  valor={p.altura}
                  onCambiar={(altura) => onCambiar({ altura })}
                  limites={LIMITES.altura}
                  unidad="cm"
                />
                <CampoNumero
                  etiqueta="Edad"
                  valor={p.edad}
                  onCambiar={(edad) => onCambiar({ edad })}
                  limites={LIMITES.edad}
                  unidad="años"
                />
                <AnimatePresence initial={false}>
                  {p.conoceGrasa && (
                    <motion.div
                      initial={{ opacity: 0, x: -12 }}
                      animate={{ opacity: 1, x: 0 }}
                      exit={{ opacity: 0 }}
                    >
                      <CampoNumero
                        etiqueta="Grasa corporal"
                        valor={p.grasa}
                        onCambiar={(grasa) => onCambiar({ grasa })}
                        limites={LIMITES.grasa}
                        unidad="%"
                      />
                    </motion.div>
                  )}
                </AnimatePresence>
              </div>
              <div className="flex items-center gap-2">
                <label className="flex min-h-[44px] cursor-pointer select-none items-center gap-3 text-sm">
                  <Checkbox
                    checked={p.conoceGrasa}
                    onCheckedChange={(v) => onCambiar({ conoceGrasa: v === true })}
                  />
                  Conozco mi % de grasa
                </label>
                <Ayuda sobre="porcentaje de grasa">
                  Si no lo indicas, lo estimamos con tu IMC, edad y sexo. Una medición (DEXA o
                  antropometría) afina más el resultado.
                </Ayuda>
              </div>
            </fieldset>

            <fieldset className="min-w-0 space-y-5 border-t-2 border-ink p-5 lg:border-l-2 lg:border-t-0 lg:p-6">
              <legend className="float-left mb-5 w-full font-display text-xl font-semibold">
                Tu entrenamiento
              </legend>
              <Campo
                etiqueta="Experiencia"
                className="clear-both"
                ayuda="Determina la tabla de actividad, el superávit, el músculo que puedes ganar y la corrección de la grasa estimada."
              >
                <Segmented
                  label="Experiencia"
                  value={p.nivel}
                  onChange={(nivel) => onCambiar({ nivel })}
                  items={NIVELES}
                />
              </Campo>
              <Campo
                etiqueta="Actividad"
                htmlFor="actividad"
                ayuda={
                  avanzado
                    ? "Tabla de Eric Helms, para quien ya entrena fuerza de forma estructurada."
                    : "Tabla clásica de Mifflin-St Jeor: multiplica lo que gastas en reposo."
                }
              >
                <Select
                  value={String(p.actividad)}
                  onValueChange={(v) => onCambiar({ actividad: parseFloat(v) })}
                >
                  <SelectTrigger id="actividad">
                    <SelectValue />
                  </SelectTrigger>
                  <SelectContent>
                    {actividades.map((a) => (
                      <SelectItem key={a.value} value={String(a.value)}>
                        {a.label}: {a.hint}
                      </SelectItem>
                    ))}
                  </SelectContent>
                </Select>
              </Campo>
              <Campo etiqueta="Objetivo">
                <Segmented
                  label="Objetivo"
                  value={p.objetivo}
                  onChange={(objetivo) => onCambiar({ objetivo })}
                  activeTone="ember"
                  items={OBJETIVOS}
                />
              </Campo>
              {/* Mismo alto en los dos casos: la ficha no salta al cambiar de objetivo. */}
              <div className="lg:min-h-[96px]">
                {p.objetivo === "mant" ? (
                  <Campo
                    etiqueta="Enfoque"
                    ayuda="Hacia dónde inclinar la balanza: algo más de músculo o algo más de definición."
                  >
                    <Segmented
                      label="Enfoque"
                      value={p.enfoqueRecomp}
                      onChange={(enfoqueRecomp) => onCambiar({ enfoqueRecomp })}
                      items={ENFOQUES_RECOMP.map((e) => ({
                        id: e.id,
                        label: e.label,
                        hint: e.hint,
                        icon: ICONO_ENFOQUE[e.id],
                      }))}
                    />
                  </Campo>
                ) : (
                  <Campo
                    etiqueta="Ritmo del cambio"
                    ayuda="Más rápido no siempre es mejor: sube el riesgo de perder músculo o de ganar grasa."
                  >
                    <Slider
                      aria-label="Ritmo del cambio"
                      aria-valuetext={AGRESIVIDADES[ritmo].label}
                      min={0}
                      max={AGRESIVIDADES.length - 1}
                      value={[ritmo]}
                      onValueChange={([v]) => onCambiar({ agresividad: AGRESIVIDADES[v].id })}
                    />
                    <p className="mt-1 flex justify-between text-sm">
                      <strong className="font-medium first-letter:uppercase">
                        {AGRESIVIDADES[ritmo].label}
                      </strong>
                      <span className="text-ink/75">{porcentaje} de tu gasto</span>
                    </p>
                  </Campo>
                )}
              </div>
            </fieldset>
          </Card>
        </div>

        <aside className="flex flex-col">
          <ComandaDatos perfil={p} />
          <div className="sticky bottom-4 z-20 mt-6">
            {error && (
              <Alert variant="danger" className="mb-3 bg-surface">
                <AlertDescription>{error}</AlertDescription>
              </Alert>
            )}
            <Button type="submit" className="w-full" disabled={cargando}>
              <Calculator size={20} className={cargando ? "animate-pulse" : ""} />
              {cargando ? "Calculando…" : "Calcular"}
            </Button>
          </div>
        </aside>
      </form>
    </Pantalla>
  );
}

/** Resumen en directo de la ficha; en móvil sobra, porque los campos están justo encima. */
function ComandaDatos({ perfil: p }: { perfil: Perfil }) {
  const imc = p.peso / (p.altura / 100) ** 2;
  const objetivo = OBJETIVOS.find((o) => o.id === p.objetivo)!;
  return (
    <div className="hidden flex-1 flex-col lg:flex" aria-hidden>
      <Riel />
      <div className="-mt-2 flex-1 px-3">
        <Papel className="flex flex-col pt-8 font-mono text-[13px]">
          <p className="text-center font-display text-2xl font-semibold">Comanda</p>
          <p className="text-center text-xs">
            {new Date().toLocaleDateString("es-ES", { day: "numeric", month: "long" })}
          </p>
          <Corte />
          <dl className="space-y-1.5">
            <Linea concepto={p.sexo === "M" ? "Hombre" : "Mujer"}>
              <Vivo valor={Number.isFinite(p.edad) ? `${p.edad} años` : "?"} />
            </Linea>
            <Linea concepto="Peso">
              <Vivo valor={Number.isFinite(p.peso) ? `${decimal(p.peso)} kg` : "?"} />
            </Linea>
            <Linea concepto="Altura">
              <Vivo valor={Number.isFinite(p.altura) ? `${p.altura} cm` : "?"} />
            </Linea>
            <Linea concepto="IMC">
              <Vivo valor={Number.isFinite(imc) ? decimal(imc) : "?"} />
            </Linea>
            <Linea concepto="Grasa">
              <Vivo
                valor={
                  p.conoceGrasa
                    ? Number.isFinite(p.grasa)
                      ? `${decimal(p.grasa)} %`
                      : "?"
                    : "estimada"
                }
              />
            </Linea>
            <Linea concepto="Actividad">
              <Vivo valor={`×${decimal2(p.actividad)}`} />
            </Linea>
          </dl>
          <Corte />
          <p>Marchando:</p>
          <p className="font-display text-xl font-semibold leading-tight">
            <Vivo valor={objetivo.label} />
          </p>
          <p className="mt-0.5 text-xs">{minuscula(objetivo.hint)}</p>
          <div className="mt-auto">
            <Corte />
            <Linea concepto="Calorías" className="text-base">
              <span className="inline-block w-[7ch] border-b-2 border-current">&nbsp;</span>
            </Linea>
          </div>
        </Papel>
      </div>
    </div>
  );
}

const decimal2 = (n: number) => n.toLocaleString("es-ES", { maximumFractionDigits: 3 });

/** Valor que se «reimprime» en la comanda cuando cambia. */
function Vivo({ valor }: { valor: string }) {
  return (
    <motion.span
      key={valor}
      className="inline-block"
      initial={{ backgroundColor: "rgba(210, 94, 52, 0.45)" }}
      animate={{ backgroundColor: "rgba(210, 94, 52, 0)" }}
      transition={{ duration: 0.8 }}
    >
      {valor}
    </motion.span>
  );
}
