import { useState } from "react";
import { CookingPot, Plus, X } from "lucide-react";

import { Bloque, Campo, Pantalla, Titulo } from "@/components/Pantalla";
import { Alert, AlertDescription } from "@/components/ui/alert";
import { Button } from "@/components/ui/button";
import { Chips } from "@/components/ui/chips";
import { Opciones } from "@/components/ui/opciones";
import {
  INTOLERANCIAS,
  NUM_COMIDAS,
  SUGERENCIAS_EVITAR,
  SUGERENCIAS_FAVORITOS,
  SUPERMERCADOS,
  VARIEDADES,
} from "@/constants";
import type { NumComidas, Preferencias, Supermercado, Variedad } from "@/lib/dieta";
import { entero } from "@/lib/formato";

interface Props {
  kcal: number;
  prefs: Preferencias;
  onCambiar: (cambios: Partial<Preferencias>) => void;
  onGenerar: () => void;
  error: string | null;
}

export function Cocina({ kcal, prefs, onCambiar, onGenerar, error }: Props) {
  return (
    <Pantalla>
      <Titulo>¿Cómo comes tú?</Titulo>
      <p className="mt-4 mb-10 max-w-[60ch] text-lg text-muted-foreground">
        Tus {entero(kcal)} kcal pueden ser muchos menús distintos. Con esto elegimos uno que te
        apetezca cocinar.
      </p>

      <Bloque titulo="La compra" texto="Los productos saldrán de su catálogo.">
        <Campo titulo="Tu súper de siempre">
          <Opciones
            aria-label="Supermercado"
            className="grid-cols-2 sm:grid-cols-4"
            value={prefs.supermercado}
            onChange={(supermercado: Supermercado) => onCambiar({ supermercado })}
            items={SUPERMERCADOS}
          />
        </Campo>
      </Bloque>

      <Bloque titulo="Tu ritmo" texto="Cuántas veces comes y cuánto quieres cocinar.">
        <Campo titulo="Comidas al día">
          <Opciones
            aria-label="Comidas al día"
            className="sm:grid-cols-3"
            value={prefs.numComidas}
            onChange={(numComidas: NumComidas) => onCambiar({ numComidas })}
            items={NUM_COMIDAS}
          />
        </Campo>
        <Campo titulo="Variedad en la semana">
          <Opciones
            aria-label="Variedad en la semana"
            className="sm:grid-cols-3"
            value={prefs.variedad}
            onChange={(variedad: Variedad) => onCambiar({ variedad })}
            items={VARIEDADES}
          />
        </Campo>
      </Bloque>

      <Bloque titulo="Tus gustos" texto="Todo esto es opcional.">
        <Campo titulo="Alergias e intolerancias">
          <Chips
            aria-label="Alergias e intolerancias"
            value={prefs.intolerancias}
            onChange={(v) => onCambiar({ intolerancias: v as Preferencias["intolerancias"] })}
            items={INTOLERANCIAS}
          />
          <p className="mt-3 max-w-[65ch] text-muted-foreground">
            Descartamos los platos que los llevan, pero revisa siempre la etiqueta: puede haber
            trazas.
          </p>
        </Campo>
        <ListaAlimentos
          titulo="No quiero ver"
          ejemplo="Por ejemplo, calabacín"
          valor={prefs.evitar}
          sugerencias={SUGERENCIAS_EVITAR}
          onChange={(evitar) =>
            onCambiar({ evitar, favoritos: prefs.favoritos.filter((f) => !evitar.includes(f)) })
          }
        />
        <ListaAlimentos
          titulo="Me encanta"
          ejemplo="Por ejemplo, garbanzos"
          valor={prefs.favoritos}
          sugerencias={SUGERENCIAS_FAVORITOS}
          onChange={(favoritos) =>
            onCambiar({ favoritos, evitar: prefs.evitar.filter((f) => !favoritos.includes(f)) })
          }
        />
      </Bloque>

      <div className="border-t pt-8 md:pl-[18rem]">
        {error && (
          <Alert variant="danger" className="mb-5">
            <AlertDescription>{error}</AlertDescription>
          </Alert>
        )}
        <Button size="lg" onClick={onGenerar}>
          <CookingPot aria-hidden /> Preparar mi semana
        </Button>
      </div>
    </Pantalla>
  );
}

function ListaAlimentos({
  titulo,
  ejemplo,
  valor,
  sugerencias,
  onChange,
}: {
  titulo: string;
  ejemplo: string;
  valor: string[];
  sugerencias: string[];
  onChange: (v: string[]) => void;
}) {
  const [texto, setTexto] = useState("");

  function anadir(nuevo: string) {
    const limpio = nuevo.trim().toLowerCase();
    if (limpio && !valor.includes(limpio)) onChange([...valor, limpio]);
    setTexto("");
  }

  return (
    <Campo titulo={titulo}>
      <form
        className="flex max-w-md gap-2"
        onSubmit={(e) => {
          e.preventDefault();
          anadir(texto);
        }}
      >
        <input
          type="text"
          value={texto}
          onChange={(e) => setTexto(e.target.value)}
          placeholder={ejemplo}
          aria-label={titulo}
          className="min-h-11 w-full min-w-0 rounded-xl border-2 border-control bg-card px-4 text-base placeholder:text-muted-foreground"
        />
        <Button type="submit" variant="outline" disabled={!texto.trim()}>
          Añadir
        </Button>
      </form>
      <ul className="mt-3 flex flex-wrap gap-2">
        {valor.map((v) => (
          <li key={v}>
            <button
              type="button"
              onClick={() => onChange(valor.filter((x) => x !== v))}
              aria-label={`Quitar ${v}`}
              className="flex min-h-11 items-center gap-1.5 rounded-full bg-primary px-4 font-medium text-primary-foreground"
            >
              {v} <X size={16} aria-hidden />
            </button>
          </li>
        ))}
        {sugerencias
          .filter((s) => !valor.includes(s))
          .map((s) => (
            <li key={s}>
              <button
                type="button"
                onClick={() => anadir(s)}
                aria-label={`Añadir ${s} a «${titulo}»`}
                className="flex min-h-11 items-center gap-1.5 rounded-full border-2 border-dashed border-control px-4 font-medium hover:bg-muted"
              >
                <Plus size={16} aria-hidden /> {s}
              </button>
            </li>
          ))}
      </ul>
    </Campo>
  );
}
