import { IMC_BANDAS } from "@/constants";
import { decimal } from "@/lib/formato";

interface Props {
  imc: number;
  imcObjetivo?: number | null;
}

const MIN = 15;
const MAX = 45;

const posicion = (v: number) => ((Math.min(Math.max(v, MIN), MAX) - MIN) / (MAX - MIN)) * 100;

export function ImcBar({ imc, imcObjetivo }: Props) {
  const objetivo =
    imcObjetivo != null && Number.isFinite(imcObjetivo) && Math.abs(imcObjetivo - imc) >= 0.05
      ? imcObjetivo
      : null;

  return (
    <div>
      <div className="relative flex h-9 border-2 border-ink">
        {IMC_BANDAS.map((b, i) => (
          <div
            key={b.label}
            className="flex h-full items-center justify-center border-r border-black/30 px-1 text-center font-mono text-[10px] leading-[1.05] text-[#1a1815] last:border-r-0"
            style={{
              width: `${posicion(b.tope) - (i ? posicion(IMC_BANDAS[i - 1].tope) : 0)}%`,
              background: b.color,
            }}
          >
            <span className="lg:hidden xl:inline">{b.label}</span>
            <span className="hidden lg:inline xl:hidden" aria-hidden>
              {b.label.replace("Obesidad", "Ob.").replace("Sobrepeso", "Sobre")}
            </span>
          </div>
        ))}
        {objetivo !== null && (
          <Marca
            valor={objetivo}
            etiqueta={`IMC objetivo ${objetivo.toFixed(2)}`}
            tono="top-full bg-ember"
          />
        )}
        <Marca valor={imc} etiqueta={`IMC actual ${imc.toFixed(2)}`} tono="bottom-full bg-ink" />
      </div>
      <div aria-hidden className="relative mt-3 h-3 font-mono text-[10px] leading-none text-ink/75">
        {IMC_BANDAS.slice(0, -1).map(({ tope }) => (
          <span
            key={tope}
            className="absolute -translate-x-1/2"
            style={{ left: `${posicion(tope)}%` }}
          >
            {decimal(tope)}
          </span>
        ))}
      </div>
      <p className="mt-2 flex gap-5 text-xs text-ink/75">
        <span className="flex items-center gap-1.5">
          <span className="h-3 w-1.5 bg-ink" /> IMC {decimal(imc)}
        </span>
        {objetivo !== null && (
          <span className="flex items-center gap-1.5">
            <span className="h-3 w-1.5 bg-ember" /> Al terminar, {decimal(objetivo)}
          </span>
        )}
      </p>
    </div>
  );
}

function Marca({ valor, etiqueta, tono }: { valor: number; etiqueta: string; tono: string }) {
  return (
    <div
      role="img"
      aria-label={etiqueta}
      className={`absolute h-2.5 w-1.5 ${tono}`}
      style={{ left: `calc(${posicion(valor)}% - 3px)` }}
    />
  );
}
