import { useEffect } from "react";
import { FunctionSquare } from "lucide-react";
import { LayoutGroup, motion } from "motion/react";

import { AvisoPrincipal, Consejos } from "@/components/Avisos";
import { Ayuda } from "@/components/Ayuda";
import { TarjetaIA } from "@/components/BotonIA";
import { Contador } from "@/components/Contador";
import { Explicacion } from "@/components/Explicacion";
import { ImcBar } from "@/components/ImcBar";
import { MacrosCard } from "@/components/MacrosCard";
import { Pantalla, Titulo } from "@/components/Pantalla";
import { Dato, Nota, ResumenPlan } from "@/components/ResumenPlan";
import { Button } from "@/components/ui/button";
import { Card } from "@/components/ui/card";
import {
  Dialog,
  DialogBody,
  DialogContent,
  DialogHeader,
  DialogTrigger,
} from "@/components/ui/dialog";
import { OBJETIVOS } from "@/constants";
import { decimal, entero, minuscula, sinMovimiento } from "@/lib/formato";
import { iaActiva } from "@/lib/ia";
import { cn } from "@/lib/utils";
import type { CalculoInput, CalculoOutput } from "@/types";

const REVELADO_MS = 1900;

interface Props {
  data: CalculoOutput;
  entrada: CalculoInput;
  /** Recién calculado: el número ocupa la pantalla antes de colocarse en su sitio. */
  revelar: boolean;
  onRevelado: () => void;
  tieneMenu: boolean;
  onSeguir: () => void;
}

export function Plan({ data, entrada, revelar, onRevelado, tieneMenu, onSeguir }: Props) {
  useEffect(() => {
    if (!revelar) return;
    if (sinMovimiento()) {
      onRevelado();
      return;
    }
    const espera = setTimeout(onRevelado, REVELADO_MS);
    window.addEventListener("keydown", onRevelado);
    return () => {
      clearTimeout(espera);
      window.removeEventListener("keydown", onRevelado);
    };
  }, [revelar, onRevelado]);

  const objetivo = OBJETIVOS.find((o) => o.id === entrada.objetivo)!;
  const imcObjetivo = data.peso_objetivo / (entrada.altura / 100) ** 2;

  return (
    <LayoutGroup>
      {revelar && (
        <motion.div
          layoutId="panel"
          onClick={onRevelado}
          initial={{ clipPath: "inset(100% 0 0 0)" }}
          animate={{ clipPath: "inset(0% 0 0 0)" }}
          transition={{ duration: 0.45, ease: [0.7, 0, 0.2, 1] }}
          className="fixed inset-0 z-50 flex flex-col items-center justify-center bg-panel text-panel-ink"
        >
          <p className="font-display text-2xl font-semibold sm:text-3xl">Necesitas</p>
          <p className="font-display text-[clamp(96px,24vw,340px)] font-semibold leading-none tabular-nums tracking-tight text-ember">
            <Contador valor={data.calorias_recomendadas} />
          </p>
          <p className="font-mono text-base sm:text-xl">kcal al día</p>
        </motion.div>
      )}

      <Pantalla className={cn("lg:max-h-[860px]", revelar && "invisible")}>
        <div className="flex flex-wrap items-end justify-between gap-x-6 gap-y-3">
          <Titulo>
            Tu plan de <span className="italic text-ember">{minuscula(objetivo.label)}</span>
          </Titulo>
          <div className="flex w-full flex-wrap gap-3 sm:w-auto">
            <Consejos data={data} />
            <Dialog>
              <DialogTrigger asChild>
                <Button variant="ghost" size="sm">
                  <FunctionSquare size={18} /> Cómo se calcula
                </Button>
              </DialogTrigger>
              <DialogContent className="sm:max-w-3xl">
                <DialogHeader titulo="Cómo se calcula" />
                <DialogBody>
                  <Explicacion
                    data={data}
                    peso={entrada.peso}
                    altura={entrada.altura}
                    edad={entrada.edad}
                    sexo={entrada.sexo}
                    actividad={entrada.actividad}
                    objetivo={entrada.objetivo}
                  />
                </DialogBody>
              </DialogContent>
            </Dialog>
          </div>
        </div>

        <AvisoPrincipal data={data} />

        <div className="grid flex-1 gap-4 alto:gap-5 lg:grid-cols-12 lg:grid-rows-[1.15fr_1fr] alto:grid-rows-[1fr_1fr]">
          {revelar ? (
            <div className="order-first lg:order-none lg:col-span-7" />
          ) : (
            <motion.div
              layoutId="panel"
              transition={{ duration: 0.6, ease: [0.3, 0, 0.1, 1] }}
              className="order-first z-10 lg:order-none border-2 border-ink bg-panel text-panel-ink shadow-notchSm sm:shadow-notch lg:col-span-7"
            >
              <PanelCalorias data={data} />
            </motion.div>
          )}

          <Pieza orden={1} titulo="Macros al día" className="lg:col-span-5">
            <MacrosCard macros={data.macros} />
          </Pieza>
          <Pieza
            orden={2}
            titulo={esPrimeraEtapa(data, imcObjetivo) ? "Tu camino: primera etapa" : "Tu camino"}
            className="lg:col-span-4"
          >
            <ResumenPlan data={data} pesoActual={entrada.peso} />
          </Pieza>
          <Pieza orden={3} titulo="Tu cuerpo hoy" className="lg:col-span-4">
            <div className="flex flex-1 flex-col justify-between gap-4">
              <dl className="grid grid-cols-3 gap-3">
                <Dato nombre="IMC">
                  {decimal(data.imc)}
                  <Nota>{data.imc_categoria}</Nota>
                </Dato>
                <Dato
                  nombre={
                    <>
                      Grasa
                      <Ayuda sobre="tu grasa corporal">
                        {data.grasa_es_estimada
                          ? "Estimada con la fórmula de Deurenberg. Si tienes una medición real, indícala en tus datos."
                          : "El porcentaje que has indicado."}
                      </Ayuda>
                    </>
                  }
                >
                  {decimal(data.grasa_estimada)} %
                  <Nota>{data.grasa_es_estimada ? "estimada" : "medida"}</Nota>
                </Dato>
                <Dato
                  nombre={
                    <>
                      Masa magra
                      <Ayuda sobre="la masa magra">Todo lo que pesas menos la grasa.</Ayuda>
                    </>
                  }
                >
                  {decimal(data.masa_magra)} kg
                </Dato>
              </dl>
              <ImcBar imc={data.imc} imcObjetivo={imcObjetivo} />
            </div>
          </Pieza>
          <motion.div
            initial={{ opacity: 0, y: 18 }}
            animate={{ opacity: 1, y: 0 }}
            transition={{ delay: 0.5, duration: 0.45, ease: [0.2, 0.7, 0.3, 1] }}
            className="order-first lg:order-none lg:col-span-4"
          >
            <TarjetaIA
              titulo={tieneMenu ? "Ver el menú que hizo la IA" : "Que la IA prepare tu menú"}
              detalle={
                tieneMenu
                  ? "Tu semana, la compra y el PDF."
                  : `Una semana de platos para tus ${entero(data.calorias_recomendadas)} kcal.`
              }
              proximamente={!iaActiva()}
              onClick={onSeguir}
            />
          </motion.div>
        </div>
      </Pantalla>
    </LayoutGroup>
  );
}

/** Al terminar todavía sobra peso para la meta de grasa, sin que lo frene el IMC mínimo. */
function esPrimeraEtapa({ detalle: d, ...data }: CalculoOutput, imcFinal: number) {
  if (d.grasa_meta === null || d.kg_hasta_meta === null || data.semanas_necesarias === null) {
    return false;
  }
  const perdido = Math.abs(d.cambio_semanal_kg) * data.semanas_necesarias;
  return data.grasa_estimada > d.grasa_meta && d.kg_hasta_meta - perdido > 0.1 && imcFinal > 18.6;
}

function Pieza({
  titulo,
  orden,
  className,
  children,
}: {
  titulo: string;
  orden: number;
  className?: string;
  children: React.ReactNode;
}) {
  return (
    <motion.section
      initial={{ opacity: 0, y: 18 }}
      animate={{ opacity: 1, y: 0 }}
      transition={{ delay: 0.12 * orden, duration: 0.4, ease: [0.2, 0.7, 0.3, 1] }}
      className={className}
    >
      <Card className="flex h-full flex-col p-4 sm:p-5">
        <h2 className="mb-3 font-display text-lg font-semibold leading-none">{titulo}</h2>
        {children}
      </Card>
    </motion.section>
  );
}

function PanelCalorias({ data }: { data: CalculoOutput }) {
  const { tmb, get, calorias_recomendadas: kcal, tipo_ajuste: tipo } = data;
  const diferencia = `${entero(data.ajuste_calorico)} kcal`;
  // Escala con aire a los lados para que quepan las etiquetas.
  const min = Math.min(tmb, kcal) * 0.88;
  const max = Math.max(get, kcal) * 1.08;
  const x = (v: number) => `${((v - min) / (max - min)) * 100}%`;

  return (
    <div className="flex h-full flex-col justify-between gap-5 p-5 sm:p-6">
      <div className="flex flex-wrap items-end justify-between gap-x-6 gap-y-2">
        <div>
          <h2 className="font-display text-lg font-semibold leading-none">Calorías al día</h2>
          <p className="mt-1 font-display text-[clamp(72px,9vw,124px)] font-semibold leading-[0.9] tabular-nums tracking-tight text-ember">
            {entero(kcal)}
          </p>
        </div>
        <p className="max-w-[24ch] pb-1 text-sm leading-relaxed text-panel-ink/85">
          {tipo === "mantener" ? (
            data.detalle.en_mantenimiento ? (
              "Lo mismo que gastas: ahora no te conviene un déficit ni un superávit."
            ) : (
              "Lo mismo que gastas: el cambio viene del entreno y la proteína."
            )
          ) : (
            <>
              <strong className="text-panel-ink">
                {diferencia} {tipo === "reducir" ? "menos" : "más"}
              </strong>{" "}
              de lo que gastas cada día.
            </>
          )}
        </p>
      </div>

      <div className="relative mb-9 mt-1 h-3 border-2 border-panel-ink/80">
        <motion.div
          className="h-full origin-left bg-ember"
          style={{ width: x(kcal) }}
          initial={{ scaleX: 0 }}
          animate={{ scaleX: 1 }}
          transition={{ duration: 0.8, delay: 0.35, ease: [0.2, 0.7, 0.3, 1] }}
        />
        {[
          {
            nombre: "En reposo (TMB)",
            valor: tmb,
            ayuda: "Tasa metabólica basal: lo que gasta tu cuerpo en reposo absoluto.",
          },
          {
            nombre: "Con actividad (GET)",
            valor: get,
            ayuda: `Gasto energético total: tu TMB multiplicada por tu factor de actividad (×${data.factor_actividad.toLocaleString("es-ES", { maximumFractionDigits: 3 })}).`,
          },
        ].map((m) => (
          <div
            key={m.nombre}
            className="absolute -bottom-1.5 -top-1.5 w-0.5 bg-panel-ink"
            style={{ left: x(m.valor) }}
          >
            <div className="absolute left-1/2 top-full mt-1 -translate-x-1/2 whitespace-nowrap text-center text-xs leading-tight text-panel-ink/85">
              <span className="flex items-center gap-1">
                {m.nombre} <Ayuda sobre={m.nombre}>{m.ayuda}</Ayuda>
              </span>
              <span className="block font-mono text-panel-ink">{entero(m.valor)}</span>
            </div>
          </div>
        ))}
      </div>
    </div>
  );
}
