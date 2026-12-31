import { ArrowRight, Pencil } from "lucide-react";
import { motion } from "motion/react";

import { AvisoBanner } from "@/components/AvisoBanner";
import { Ayuda } from "@/components/Ayuda";
import { Explicacion } from "@/components/Explicacion";
import { ImcBar } from "@/components/ImcBar";
import { MacrosCard } from "@/components/MacrosCard";
import { Pantalla } from "@/components/Pantalla";
import { ResumenPlan } from "@/components/ResumenPlan";
import { AnilloMacros, PlatoVacio } from "@/components/plato/Plato";
import { Button } from "@/components/ui/button";
import { entero, num } from "@/lib/formato";
import type { CalculoInput, CalculoOutput } from "@/types";

interface Props {
  data: CalculoOutput;
  entrada: CalculoInput;
  tieneSemana: boolean;
  onEditar: () => void;
  onSeguir: () => void;
}

export function Numeros({ data, entrada, tieneSemana, onEditar, onSeguir }: Props) {
  const altura = entrada.altura / 100;
  const frente =
    data.tipo_ajuste === "mantener" || Math.round(data.ajuste_calorico) === 0
      ? "Comerás lo mismo que gastas"
      : `Son ${entero(data.ajuste_calorico)} kcal ${data.tipo_ajuste === "reducir" ? "menos" : "más"} de las que gastas`;

  return (
    <Pantalla>
      <section className="grid items-center gap-8 rounded-[2rem] bg-panel p-6 text-white sm:p-10 lg:grid-cols-[minmax(0,26rem)_1fr] lg:gap-14 lg:p-12">
        <div className="relative mx-auto w-full max-w-[26rem]">
          <motion.svg
            viewBox="-100 -100 200 200"
            aria-hidden="true"
            initial={{ rotate: -90, scale: 0.92 }}
            animate={{ rotate: 0, scale: 1 }}
            transition={{ type: "spring", stiffness: 70, damping: 15 }}
          >
            <PlatoVacio />
            <AnilloMacros macros={data.macros} grosor={14} />
          </motion.svg>
          <h1
            tabIndex={-1}
            className="absolute inset-0 flex flex-col items-center justify-center text-center text-yema-tinta"
          >
            <span className="text-lg font-semibold sm:text-xl">Te tocan</span>{" "}
            <span className="font-display text-[clamp(4.2rem,17vw,6.6rem)] leading-none">
              {entero(data.calorias_recomendadas)}
            </span>{" "}
            <span className="text-lg font-semibold sm:text-xl">kcal al día</span>
          </h1>
        </div>
        <div>
          <p className="max-w-[38ch] text-xl leading-snug sm:text-2xl">{frente}, repartidas así:</p>
          <div className="my-7">
            <MacrosCard macros={data.macros} sobrePanel />
          </div>
          <div className="flex flex-wrap gap-3">
            <Button variant="yema" size="lg" onClick={onSeguir}>
              {tieneSemana ? "Ver mi semana" : "Convertirlo en un menú"} <ArrowRight aria-hidden />
            </Button>
            <Button variant="ghost" size="lg" className="hover:bg-white/10" onClick={onEditar}>
              <Pencil aria-hidden /> Cambiar mis datos
            </Button>
          </div>
        </div>
      </section>

      {data.avisos.length > 0 && (
        <div className="mt-5 space-y-3">
          {data.avisos.map((a) => (
            <AvisoBanner key={a.mensaje} aviso={a} />
          ))}
        </div>
      )}

      <div className="mt-14 grid gap-14 lg:grid-cols-[1.35fr_1fr] lg:gap-16">
        <section>
          <h2 className="mb-7 font-display text-3xl sm:text-4xl">Hasta dónde llegas</h2>
          <ResumenPlan data={data} pesoActual={entrada.peso} />
        </section>

        <section>
          <h2 className="mb-7 font-display text-3xl sm:text-4xl">Tu cuerpo hoy</h2>
          <dl className="mb-9 divide-y border-y">
            <Fila label="Gasto en reposo" valor={`${entero(data.tmb)} kcal`}>
              Lo que gasta tu cuerpo sin moverse en todo el día (TMB, Mifflin-St Jeor).
            </Fila>
            <Fila label="Gasto con tu actividad" valor={`${entero(data.get)} kcal`}>
              Gasto en reposo multiplicado por tu actividad, ×{num(data.factor_actividad, 3)} (GET).
            </Fila>
            <Fila
              label={data.grasa_es_estimada ? "Grasa corporal estimada" : "Grasa corporal"}
              valor={`${num(data.grasa_estimada)} %`}
            >
              {data.grasa_es_estimada
                ? "Estimada con tu IMC, edad y sexo: puede desviarse varios puntos. Si tienes una medición real, indícala en tus datos."
                : "El valor que has indicado."}
            </Fila>
            <Fila label="Masa sin grasa" valor={`${num(data.masa_magra)} kg`}>
              Tu peso menos la grasa: músculo, huesos, órganos y agua.
            </Fila>
          </dl>
          <ImcBar imc={data.imc} imcObjetivo={data.peso_objetivo / altura ** 2} />
        </section>
      </div>

      <div className="mt-14">
        <Explicacion
          data={data}
          peso={entrada.peso}
          altura={entrada.altura}
          edad={entrada.edad}
          sexo={entrada.sexo}
          actividad={entrada.actividad}
          objetivo={entrada.objetivo}
        />
      </div>
    </Pantalla>
  );
}

function Fila({
  label,
  valor,
  children,
}: {
  label: string;
  valor: string;
  children: React.ReactNode;
}) {
  return (
    <div className="flex items-baseline justify-between gap-4 py-3">
      <dt>
        {label} <Ayuda sobre={label.toLowerCase()}>{children}</Ayuda>
      </dt>
      <dd className="text-lg font-bold whitespace-nowrap tabular-nums">{valor}</dd>
    </div>
  );
}
