import { ChevronDown } from "lucide-react";

import { Card } from "@/components/ui/card";
import type { CalculoOutput, Objetivo } from "@/types";

interface Props {
  data: CalculoOutput;
  peso: number;
  altura: number;
  edad: number;
  sexo: "M" | "F";
  actividad: number;
  objetivo: Objetivo;
}

const fmt = (n: number, d = 2) => (Number.isFinite(n) ? n.toFixed(d).replace(/\.?0+$/, "") : "—");

const signed = (n: number) => (n >= 0 ? `+ ${fmt(n)}` : `− ${fmt(Math.abs(n))}`);

export function Explicacion({ data, peso, altura, edad, sexo, actividad, objetivo }: Props) {
  const d = data.detalle;
  const sexoLabel = sexo === "M" ? "hombre" : "mujer";
  const [pctMin, pctMax] = d.ajuste_rango ?? [0, 0];
  const pctAjuste = pctMin + (pctMax - pctMin) * (d.agresividad_valor ?? 0);
  const ajusteNombre = objetivo === "vol" ? "Superávit" : "Déficit";
  const signoAjuste = objetivo === "vol" ? "+" : "−";
  const ritmo = Math.abs(d.cambio_semanal_kg);
  const alturaM = altura / 100;
  const kcalProt = Math.round(data.macros.proteinas * d.kcal_por_g_proteina);
  const kcalGra = Math.round(data.macros.grasas * d.kcal_por_g_grasa);
  const kcalCarb = Math.round(data.macros.carbohidratos * d.kcal_por_g_carbo);
  const restoKcal = Math.max(0, data.calorias_recomendadas - kcalProt - kcalGra);

  const objetivoTexto: Record<Objetivo, string> = {
    mant: "recomposición corporal (ganar músculo y perder algo de grasa simultáneamente)",
    def: "definición (perder grasa preservando masa muscular)",
    vol: "volumen (ganar masa muscular asumiendo algo de grasa)",
  };

  return (
    <Card className="p-0 overflow-hidden">
      <details className="group">
        <summary className="list-none cursor-pointer select-none p-5 sm:p-6 flex items-center justify-between gap-3 border-b-2 border-transparent group-open:border-ink/15 transition">
          <div className="flex items-baseline gap-3 min-w-0">
            <span className="font-mono text-[10px] uppercase tracking-[0.3em] text-ember">
              ver el detalle
            </span>
            <h3 className="font-display text-xl sm:text-2xl font-semibold truncate">
              Cómo se obtienen los números
            </h3>
          </div>
          <ChevronDown
            size={22}
            className="shrink-0 text-ink/70 transition-transform group-open:rotate-180"
          />
        </summary>

        <div className="p-5 sm:p-6 space-y-4">
          <p className="text-sm text-ink/75 leading-relaxed">
            Cada bloque muestra primero la fórmula con sus constantes y luego el cálculo con tus
            valores ({sexoLabel}, {edad} años, {altura} cm, {peso} kg) para el objetivo{" "}
            <strong>{objetivoTexto[objetivo]}</strong>. Las constantes que dependen del sexo se
            indican explícitamente.
          </p>

          <Block n="1" title="IMC (Índice de Masa Corporal)">
            <Formula>
              IMC = peso / altura² (m)
              <br />= {peso} / ({alturaM.toFixed(2)})² = {peso} / {(alturaM ** 2).toFixed(4)} ={" "}
              <strong>{data.imc}</strong> · {data.imc_categoria}
            </Formula>
          </Block>

          <Block n="2" title="% de grasa corporal">
            {data.grasa_es_estimada ? (
              <>
                <p className="text-sm text-ink/80 mb-2">
                  Estimación de Deurenberg con corrección por nivel de entrenamiento. El término de
                  sexo vale <strong>1 para hombre y 0 para mujer</strong>
                  {d.grasa_edad_efectiva !== edad &&
                    `; la edad deja de sumar a partir de los ${d.grasa_edad_efectiva} años`}
                  .
                </p>
                <Formula>
                  Grasa = {d.grasa_coef_imc}·IMC + {d.grasa_coef_edad}·edad − {d.grasa_coef_sexo}
                  ·sexo − {d.grasa_const} − ajuste_nivel
                  <br />= {d.grasa_coef_imc}·{data.imc} + {d.grasa_coef_edad}·
                  {d.grasa_edad_efectiva} − {d.grasa_coef_sexo}·{d.grasa_sexo_val} − {d.grasa_const}{" "}
                  − {d.grasa_ajuste_nivel}
                  <br />={" "}
                  {d.grasa_sin_acotar !== data.grasa_estimada && (
                    <>{d.grasa_sin_acotar}%, fuera del rango realista → se acota a </>
                  )}
                  <strong>{data.grasa_estimada}%</strong>
                </Formula>
              </>
            ) : (
              <Formula>
                Has indicado <strong>{data.grasa_estimada}%</strong>. Se usa directamente.
              </Formula>
            )}
          </Block>

          <Block n="3" title="Masa magra">
            <Formula>
              Masa magra = peso × (1 − %grasa / 100)
              <br />= {peso} × (1 − {data.grasa_estimada}/100) = {peso} ×{" "}
              {(1 - data.grasa_estimada / 100).toFixed(3)} = <strong>{data.masa_magra} kg</strong>
            </Formula>
          </Block>

          <Block n="4" title="TMB (Mifflin-St Jeor)">
            <p className="text-sm text-ink/80 mb-2">
              El término final depende del sexo: <strong>+5 si hombre · −161 si mujer</strong>. Para
              ti se aplica <strong>{signed(d.tmb_offset)}</strong>.
            </p>
            <Formula>
              TMB = {d.tmb_coef_peso}·peso + {d.tmb_coef_altura}·altura − {d.tmb_coef_edad}·edad{" "}
              {signed(d.tmb_offset)}
              <br />= {d.tmb_coef_peso}·{peso} + {d.tmb_coef_altura}·{altura} − {d.tmb_coef_edad}·
              {edad} {signed(d.tmb_offset)}
              <br />= <strong>{data.tmb} kcal/día</strong>
            </Formula>
          </Block>

          <Block n="5" title="GET (Gasto Energético Total)">
            <Formula>
              GET = TMB × factor de actividad
              <br />= {data.tmb} × {actividad} = <strong>{data.get} kcal/día</strong>
            </Formula>
          </Block>

          <Block n="6" title="Calorías diarias recomendadas">
            {d.en_mantenimiento && (
              <Formula>
                Este objetivo no es recomendable en tu caso (mira el aviso): Calorías = GET ={" "}
                <strong>{data.calorias_recomendadas} kcal/día</strong>
              </Formula>
            )}
            {!d.en_mantenimiento && d.ajuste_rango && d.agresividad_valor != null && (
              <>
                <p className="text-sm text-ink/80 mb-2">
                  {ajusteNombre} de entre el {fmt(d.ajuste_rango[0] * 100)}% y el{" "}
                  {fmt(d.ajuste_rango[1] * 100)}% del GET, según el ritmo elegido (de 0 a 1):{" "}
                  <strong>{d.agresividad_valor}</strong>.
                </p>
                <Formula>
                  % = {fmt(d.ajuste_rango[0] * 100)} + (
                  {fmt((d.ajuste_rango[1] - d.ajuste_rango[0]) * 100)} × {d.agresividad_valor}) ={" "}
                  {fmt(pctAjuste * 100)}%
                  <br />
                  Calorías = GET {signoAjuste} {ajusteNombre.toLowerCase()} = {data.get}{" "}
                  {signoAjuste} {Math.round(data.get * pctAjuste)}
                  {!d.deficit_limitado && (
                    <>
                      {" "}
                      = <strong>{data.calorias_recomendadas} kcal/día</strong>
                    </>
                  )}
                </Formula>
              </>
            )}
            {objetivo === "mant" && !d.en_mantenimiento && d.recomp_pct_get != null && (
              <>
                <p className="text-sm text-ink/80 mb-2">
                  Sesgo según enfoque (músculo +5% · equilibrio 0% · grasa −10%), acotado a ±
                  {d.recomp_ajuste_max} kcal/día.
                </p>
                <Formula>
                  ajuste = GET × %_enfoque = {data.get} × {Math.abs(d.recomp_pct_get)} ={" "}
                  <strong>{Math.round(data.ajuste_calorico)} kcal/día</strong>
                  {data.get * Math.abs(d.recomp_pct_get) > (d.recomp_ajuste_max ?? Infinity) &&
                    " (tope)"}
                  <br />
                  {data.tipo_ajuste === "mantener" ? (
                    <>
                      Calorías = GET = {data.get} kcal ={" "}
                      <strong>{data.calorias_recomendadas} kcal/día</strong>
                    </>
                  ) : (
                    <>
                      Calorías = GET {data.tipo_ajuste === "reducir" ? "−" : "+"} ajuste ={" "}
                      {data.get} {data.tipo_ajuste === "reducir" ? "−" : "+"}{" "}
                      {Math.round(data.ajuste_calorico)} ={" "}
                      <strong>{data.calorias_recomendadas} kcal/día</strong>
                    </>
                  )}
                </Formula>
              </>
            )}
            {!d.en_mantenimiento && d.deficit_limitado && (
              <Formula>
                Mínimo seguro = la mayor entre tu TMB y {sexo === "M" ? 1500 : 1200} kcal ={" "}
                {d.kcal_minimas} → <strong>{data.calorias_recomendadas} kcal/día</strong>
              </Formula>
            )}
          </Block>

          <Block n="7" title="Ganancia muscular semanal">
            <Formula>
              kg/sem = (base / {d.semanas_por_mes} semanas/mes) × aj_agresividad × aj_actividad ×
              f_sexo × f_edad
              <br />= ({d.ganancia_base_mensual} kg/mes ÷ {d.semanas_por_mes}) ×{" "}
              {d.ganancia_aj_agresividad} × {d.ganancia_aj_actividad} × {d.ganancia_factor_sexo} (
              {sexo === "M" ? "hombre" : "mujer"}) × {d.ganancia_factor_edad.toFixed(2)} ({edad}{" "}
              años) = <strong>{d.ganancia_semanal_kg} kg/semana</strong>
              {d.recomp_ganancia_factor != null && (
                <> (factor recomp. {d.recomp_ganancia_factor} incluido)</>
              )}
            </Formula>
          </Block>

          {data.semanas_necesarias == null ? (
            <Block n="8" title="Proyección de la etapa">
              <Formula>
                No hay cambio de peso que planificar: mantienes tus{" "}
                <strong>{data.peso_objetivo} kg</strong>.
              </Formula>
            </Block>
          ) : (
            <>
              <Block n="8" title="Duración">
                {objetivo === "def" && d.grasa_meta != null && d.kg_hasta_meta != null ? (
                  <>
                    <p className="text-sm text-ink/80 mb-2">
                      Se define hasta el {d.grasa_meta}% de grasa ({sexoLabel}), en etapas de como
                      mucho un {d.perdida_max_etapa * 100}% del peso y {d.semanas_max_def} semanas,
                      y sin bajar de un IMC de 18.5.
                    </p>
                    <Formula>
                      kg hasta la meta = peso − masa magra / (1 − {d.grasa_meta}/100)
                      <br />= {peso} − {data.masa_magra} / {(1 - d.grasa_meta / 100).toFixed(2)} ={" "}
                      {d.kg_hasta_meta} kg
                      <br />
                      ritmo = déficit × 7 / {d.kcal_por_kg_grasa} = {data.ajuste_calorico} × 7 /{" "}
                      {d.kcal_por_kg_grasa} = {ritmo} kg/semana
                      <br />
                      semanas = kg / ritmo, con los topes ={" "}
                      <strong>{data.semanas_necesarias}</strong>
                    </Formula>
                  </>
                ) : (
                  <Formula>
                    Duración recomendada para tu objetivo y nivel:{" "}
                    <strong>{data.semanas_necesarias} semanas</strong>.
                  </Formula>
                )}
              </Block>

              <Block n="9" title="Peso al terminar">
                <Formula>
                  peso final = peso ± ajuste diario × 7 × semanas / {d.kcal_por_kg_grasa}
                  <br />= {peso} {d.cambio_semanal_kg < 0 ? "−" : "+"} {data.ajuste_calorico} × 7 ×{" "}
                  {data.semanas_necesarias} / {d.kcal_por_kg_grasa} ={" "}
                  <strong>{data.peso_objetivo} kg</strong>
                </Formula>
              </Block>

              <Block n="10" title="Cambios de composición">
                <Formula>
                  Músculo = kg/sem × semanas = <strong>+{data.ganancia_muscular_kg} kg</strong>
                  {objetivo === "vol" && " (como mucho, el peso ganado)"}
                  <br />
                  Grasa = cambio de peso − músculo ={" "}
                  <strong>
                    {data.perdida_grasa_kg > 0
                      ? `−${data.perdida_grasa_kg}`
                      : `+${data.ganancia_grasa_kg}`}{" "}
                    kg
                  </strong>
                  <br />
                  Grasa corporal al terminar ≈ <strong>{data.grasa_objetivo}%</strong>
                </Formula>
              </Block>
            </>
          )}

          <Block n="11" title="Macronutrientes">
            <p className="text-sm text-ink/80 mb-2">
              Los <strong>g/kg de proteína y grasa dependen del sexo</strong>: en mujeres se sube la
              proteína en recomposición y se mantiene un mínimo de grasa para preservar el eje
              hormonal. Los carbohidratos cubren las calorías restantes ({d.kcal_por_g_proteina}{" "}
              kcal/g proteína, {d.kcal_por_g_grasa} kcal/g grasa, {d.kcal_por_g_carbo} kcal/g
              carbohidrato).
              {d.peso_referencia !== peso &&
                ` Con un IMC superior a 25 se usa el peso ajustado (peso ideal + 25% del exceso): ${d.peso_referencia} kg.`}
            </p>
            <Formula>
              Proteínas = peso × {d.proteina_g_kg} g/kg = {d.peso_referencia} × {d.proteina_g_kg} ={" "}
              <strong>{data.macros.proteinas} g/día</strong> ({kcalProt} kcal)
              <br />
              Grasas = peso × {d.grasa_g_kg} g/kg = {d.peso_referencia} × {d.grasa_g_kg} ={" "}
              <strong>{data.macros.grasas} g/día</strong> ({kcalGra} kcal)
              <br />
              Carbohidratos = (calorías − kcal_prot − kcal_gra) / {d.kcal_por_g_carbo}
              <br />= ({data.calorias_recomendadas} − {kcalProt} − {kcalGra}) / {d.kcal_por_g_carbo}{" "}
              = {restoKcal} / {d.kcal_por_g_carbo} ={" "}
              <strong>{data.macros.carbohidratos} g/día</strong> ({kcalCarb} kcal)
            </Formula>
          </Block>

          <p className="text-xs font-mono text-ink/60 border-t border-ink/10 pt-3">
            Revisa cada 2–4 semanas. Ajusta ±100–200 kcal/día si tu peso, rendimiento o energía se
            desvían de lo esperado.
          </p>
        </div>
      </details>
    </Card>
  );
}

function Block({ n, title, children }: { n: string; title: string; children: React.ReactNode }) {
  return (
    <section className="border-2 border-ink/10 bg-sand/30 p-4">
      <h4 className="font-display text-lg font-semibold mb-2 flex items-center gap-2">
        <span className="inline-flex items-center justify-center w-6 h-6 bg-ember text-white font-mono text-xs">
          {n}
        </span>
        {title}
      </h4>
      {children}
    </section>
  );
}

function Formula({ children }: { children: React.ReactNode }) {
  return (
    <div className="bg-surface border-l-4 border-ember px-4 py-3 font-mono text-sm leading-relaxed whitespace-pre-wrap">
      {children}
    </div>
  );
}
