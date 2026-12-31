import { entero, num } from "@/lib/formato";
import type { CalculoOutput } from "@/types";

interface Props {
  data: CalculoOutput;
  pesoActual: number;
}

const SIGNO = { reducir: "−", aumentar: "+", mantener: "±" } as const;

export function ResumenPlan({ data, pesoActual }: Props) {
  const { ajuste_recomendado: ar, semanas_necesarias: semanas } = data;
  return (
    <div>
      {semanas != null ? (
        <>
          <div className="flex items-end justify-between gap-4">
            <Extremo titulo="Hoy" peso={pesoActual} />
            <Extremo titulo="Al terminar" peso={data.peso_objetivo} derecha />
          </div>
          <div className="mt-4 flex items-center gap-3" aria-hidden>
            <span className="size-4 rounded-full bg-foreground" />
            <span className="h-1 grow rounded-full bg-border" />
            <span className="rounded-full bg-yema px-4 py-1.5 font-semibold text-yema-tinta">
              {num(semanas)} semanas
            </span>
            <span className="h-1 grow rounded-full bg-border" />
            <span className="size-4 rounded-full border-4 border-foreground bg-yema" />
          </div>
          <p className="mt-5 max-w-[65ch] text-lg leading-relaxed">
            Un cambio de {num(Math.abs(pesoActual - data.peso_objetivo))} kg en {num(semanas)}{" "}
            semanas, a unos {entero(Math.abs(data.detalle.cambio_semanal_kg) * 1000)} g por semana.
            Terminarías con un {num(data.grasa_objetivo)} % de grasa corporal.
          </p>
        </>
      ) : (
        <p className="text-lg leading-relaxed">
          Sin cambio de peso previsto: te mantienes en {num(data.peso_objetivo, 2)} kg.
        </p>
      )}

      <dl className="mt-7 grid grid-cols-2 gap-x-6 gap-y-5 border-t pt-6 sm:grid-cols-3">
        <Dato
          label="Frente a tu gasto"
          valor={`${SIGNO[data.tipo_ajuste]}${entero(data.ajuste_calorico)} kcal`}
        />
        <Dato label="Músculo ganado" valor={`${num(data.ganancia_muscular_kg)} kg`} />
        {data.perdida_grasa_kg > 0 && (
          <Dato label="Grasa perdida" valor={`${num(data.perdida_grasa_kg)} kg`} />
        )}
        {data.ganancia_grasa_kg > 0 && (
          <Dato label="Grasa ganada" valor={`${num(data.ganancia_grasa_kg)} kg`} />
        )}
      </dl>

      {ar && (
        <section className="mt-7 rounded-xl bg-accent p-5">
          <h3 className="text-lg font-bold">Una versión más suave</h3>
          <p className="mt-1 max-w-[70ch]">{ar.motivo}</p>
          <p className="mt-3 max-w-[70ch] tabular-nums">
            <strong>{entero(ar.calorias)} kcal al día</strong> durante al menos {ar.semanas_minimas}{" "}
            semanas, a {entero(ar.gramos_por_semana)} g por semana: {num(ar.macros.proteinas)} g de
            proteínas, {num(ar.macros.grasas)} g de grasas y {num(ar.macros.carbohidratos)} g de
            carbohidratos.
          </p>
        </section>
      )}
    </div>
  );
}

function Extremo({ titulo, peso, derecha }: { titulo: string; peso: number; derecha?: boolean }) {
  return (
    <div className={derecha ? "text-right" : undefined}>
      <div className="text-muted-foreground">{titulo}</div>
      <div className="font-display text-3xl sm:text-5xl">{num(peso)} kg</div>
    </div>
  );
}

function Dato({ label, valor }: { label: string; valor: string }) {
  return (
    <div>
      <dt className="text-muted-foreground">{label}</dt>
      <dd className="mt-0.5 text-xl font-bold tabular-nums">{valor}</dd>
    </div>
  );
}
