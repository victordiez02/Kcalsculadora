import { IMC_BANDAS } from "@/constants";
import { num } from "@/lib/formato";
import { cn } from "@/lib/utils";

interface Props {
  imc: number;
  imcObjetivo?: number | null;
}

const MIN = 14;
const MAX = 45;

const posicion = (v: number) => ((Math.min(Math.max(v, MIN), MAX) - MIN) / (MAX - MIN)) * 100;

export function ImcBar({ imc, imcObjetivo }: Props) {
  const conObjetivo =
    imcObjetivo != null && Number.isFinite(imcObjetivo) && Math.abs(imcObjetivo - imc) >= 0.05;
  const banda = IMC_BANDAS.find((b) => imc < b.tope) ?? IMC_BANDAS[IMC_BANDAS.length - 1];

  return (
    <div>
      <h3 className="text-lg font-bold">
        IMC de {num(imc)}: {banda.label.toLowerCase()}
      </h3>
      <p className="mt-1 text-muted-foreground">
        Relaciona peso y altura, sin distinguir músculo de grasa.
        {conObjetivo && ` Al terminar la etapa sería de ${num(imcObjetivo)}.`}
      </p>

      <div className="relative mt-5 flex h-4 gap-0.5">
        {IMC_BANDAS.map((b, i) => (
          <div
            key={b.label}
            title={b.label}
            className={cn(
              "h-full",
              i === 0 && "rounded-l-full",
              i === IMC_BANDAS.length - 1 && "rounded-r-full",
            )}
            style={{
              width: `${posicion(b.tope) - (i === 0 ? 0 : posicion(IMC_BANDAS[i - 1].tope))}%`,
              background: b.color,
            }}
          />
        ))}
        {conObjetivo && (
          <span
            role="img"
            aria-label={`IMC objetivo ${num(imcObjetivo)}`}
            className="absolute top-1/2 size-5 -translate-x-1/2 -translate-y-1/2 rounded-full border-[3px] border-foreground bg-yema"
            style={{ left: `${posicion(imcObjetivo)}%` }}
          />
        )}
        <span
          role="img"
          aria-label={`IMC actual ${num(imc)}`}
          className="absolute top-1/2 size-5 -translate-x-1/2 -translate-y-1/2 rounded-full border-[3px] border-card bg-foreground"
          style={{ left: `${posicion(imc)}%` }}
        />
      </div>
      <div className="relative mt-2 h-5 text-sm text-muted-foreground tabular-nums">
        {IMC_BANDAS.slice(0, -1).map((b) => (
          <span
            key={b.tope}
            className="absolute -translate-x-1/2"
            style={{ left: `${posicion(b.tope)}%` }}
          >
            {num(b.tope)}
          </span>
        ))}
      </div>
      {conObjetivo && (
        <p className="mt-2 flex gap-5 text-sm">
          <span className="flex items-center gap-2">
            <span className="size-3 rounded-full bg-foreground" /> Ahora
          </span>
          <span className="flex items-center gap-2">
            <span className="size-3 rounded-full border-2 border-foreground bg-yema" /> Al terminar
          </span>
        </p>
      )}
    </div>
  );
}
