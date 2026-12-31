import { useId, useState } from "react";
import { Plus, X } from "lucide-react";

import { Label } from "@/components/ui/label";

interface Props {
  etiqueta: string;
  ejemplo: string;
  valores: string[];
  sugerencias: readonly string[];
  onCambiar: (valores: string[]) => void;
}

/** Alimentos escritos a mano o elegidos de las sugerencias. */
export function ListaAlimentos({ etiqueta, ejemplo, valores, sugerencias, onCambiar }: Props) {
  const id = useId();
  const [texto, setTexto] = useState("");

  function anadir(entrada: string) {
    const nuevos = entrada
      .split(",")
      .map((s) => s.trim().toLowerCase())
      .filter(Boolean);
    onCambiar([...new Set([...valores, ...nuevos])]);
    setTexto("");
  }

  return (
    <div>
      <Label htmlFor={id}>{etiqueta}</Label>
      <div className="flex min-h-[46px] flex-wrap items-center gap-1.5 border-2 border-ink bg-sand/50 p-1.5 focus-within:bg-surface focus-within:ring-2 focus-within:ring-ember">
        {valores.map((v) => (
          <span key={v} className="flex items-center bg-ink pl-2.5 font-mono text-xs text-sand">
            {v}
            <button
              type="button"
              onClick={() => onCambiar(valores.filter((x) => x !== v))}
              aria-label={`Quitar ${v}`}
              className="flex h-8 w-8 items-center justify-center hover:text-ember focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember"
            >
              <X size={14} />
            </button>
          </span>
        ))}
        <input
          id={id}
          value={texto}
          placeholder={valores.length ? "" : ejemplo}
          onChange={(e) => setTexto(e.target.value)}
          onBlur={() => texto.trim() && anadir(texto)}
          onKeyDown={(e) => {
            if (e.key === "Enter" || e.key === ",") {
              e.preventDefault();
              anadir(texto);
            } else if (e.key === "Backspace" && !texto) {
              onCambiar(valores.slice(0, -1));
            }
          }}
          className="h-8 min-w-[7rem] flex-1 bg-transparent px-1.5 font-mono text-sm placeholder:text-ink/60 focus:outline-none"
        />
      </div>
      <div className="mt-1.5 flex flex-wrap gap-x-3">
        {sugerencias
          .filter((s) => !valores.includes(s))
          .map((s) => (
            <button
              key={s}
              type="button"
              onClick={() => anadir(s)}
              className="flex min-h-[30px] items-center gap-1 text-[13px] text-ink/75 hover:text-ember focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-ember"
            >
              <Plus size={13} className="text-ember" /> {s}
            </button>
          ))}
      </div>
    </div>
  );
}
