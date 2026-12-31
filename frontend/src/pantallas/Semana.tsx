import { useState } from "react";
import {
  Clock,
  Copy,
  CopyCheck,
  Download,
  Flame,
  FlaskConical,
  RefreshCw,
  Replace,
  SlidersHorizontal,
} from "lucide-react";
import { motion } from "motion/react";
import { Tabs } from "radix-ui";

import { MacrosCard } from "@/components/MacrosCard";
import { Pantalla, Titulo } from "@/components/Pantalla";
import { PlatoIlustrado } from "@/components/plato/Plato";
import { Alert, AlertDescription } from "@/components/ui/alert";
import { Button } from "@/components/ui/button";
import { Checkbox } from "@/components/ui/checkbox";
import { Dialog, DialogContent, DialogDescription, DialogTitle } from "@/components/ui/dialog";
import { SUPERMERCADOS } from "@/constants";
import { alimento, type AlimentoId } from "@/datos/alimentos";
import { plato } from "@/datos/platos";
import {
  alternativas,
  cambiarPlato,
  cantidad,
  cuadra,
  DIAS,
  diasIguales,
  indiceMenu,
  listaCompra,
  totales,
  totalesMenu,
  type Comida,
  type Semana as SemanaDatos,
} from "@/lib/dieta";
import { entero } from "@/lib/formato";
import { cn } from "@/lib/utils";

interface Props {
  semana: SemanaDatos;
  comprado: AlimentoId[];
  onCambiar: (semana: SemanaDatos) => void;
  onComprado: (ids: AlimentoId[]) => void;
  onOtra: () => void;
  onPreferencias: () => void;
}

const enLista = (dias: string[]) =>
  new Intl.ListFormat("es").format(dias.map((d) => `el ${d.toLowerCase()}`));

export function Semana({ semana, comprado, onCambiar, onComprado, onOtra, onPreferencias }: Props) {
  const [aviso, setAviso] = useState("");

  return (
    <Pantalla className="print:hidden">
      <div className="flex flex-wrap items-end justify-between gap-6">
        <Titulo>Tu semana</Titulo>
        <div className="flex flex-wrap gap-2">
          <Button onClick={() => window.print()}>
            <Download aria-hidden /> Guardar en PDF
          </Button>
          <Button variant="outline" onClick={onOtra}>
            <RefreshCw aria-hidden /> Otra semana
          </Button>
          <Button variant="ghost" onClick={onPreferencias}>
            <SlidersHorizontal aria-hidden /> Mis gustos
          </Button>
        </div>
      </div>
      <Alert role="note" className="mt-6">
        <FlaskConical size={20} aria-hidden />
        <AlertDescription>
          Vista previa con platos de ejemplo: la IA todavía no está conectada. Los gramos sí están
          calculados para tus macros.
        </AlertDescription>
      </Alert>

      <Tabs.Root defaultValue="menu" className="mt-8">
        <Tabs.List aria-label="Vista" className="inline-flex gap-1 rounded-full bg-muted p-1">
          {[
            ["menu", "Menú"],
            ["compra", "Lista de la compra"],
          ].map(([valor, texto]) => (
            <Tabs.Trigger
              key={valor}
              value={valor}
              className="min-h-11 rounded-full px-5 font-semibold data-[state=active]:bg-card"
            >
              {texto}
            </Tabs.Trigger>
          ))}
        </Tabs.List>
        <Tabs.Content value="menu" className="mt-8 focus-visible:outline-none">
          <MenuSemanal semana={semana} aviso={aviso} onAviso={setAviso} onCambiar={onCambiar} />
        </Tabs.Content>
        <Tabs.Content value="compra" className="mt-8 focus-visible:outline-none">
          <Compra semana={semana} comprado={comprado} onComprado={onComprado} />
        </Tabs.Content>
      </Tabs.Root>
    </Pantalla>
  );
}

function MenuSemanal({
  semana,
  aviso,
  onAviso,
  onCambiar,
}: {
  semana: SemanaDatos;
  aviso: string;
  onAviso: (texto: string) => void;
  onCambiar: (semana: SemanaDatos) => void;
}) {
  const [dia, setDia] = useState(0);
  const [cambiando, setCambiando] = useState<number | null>(null);
  const menu = indiceMenu(semana, dia);
  const comidas = semana.menus[menu];
  const suma = totalesMenu(comidas);
  const iguales = diasIguales(semana, dia);

  function elegir(id: string) {
    if (cambiando === null) return;
    onCambiar(cambiarPlato(semana, menu, cambiando, id));
    onAviso(`Cambiado por ${plato(id).nombre}. Hemos reajustado los gramos del resto del día.`);
    setCambiando(null);
  }

  return (
    <Tabs.Root
      value={DIAS[dia]}
      onValueChange={(v) => {
        setDia(DIAS.findIndex((d) => d === v));
        onAviso("");
      }}
    >
      <Tabs.List
        aria-label="Día"
        className="-mx-4 flex snap-x gap-1 overflow-x-auto px-4 pb-2 sm:mx-0 sm:grid sm:grid-cols-7 sm:overflow-visible sm:px-0"
      >
        {DIAS.map((nombre, d) => {
          const principal = semana.menus[indiceMenu(semana, d)].find((c) => c.momento === "Comida");
          return (
            <Tabs.Trigger
              key={nombre}
              value={nombre}
              className="group relative w-24 shrink-0 snap-start rounded-2xl px-2 pt-3 pb-2.5 font-semibold sm:w-auto"
            >
              {d === dia && (
                <motion.span
                  layoutId="dia"
                  className="absolute inset-0 rounded-2xl bg-yema"
                  transition={{ type: "spring", stiffness: 380, damping: 32 }}
                />
              )}
              {principal && (
                <PlatoIlustrado
                  id={principal.platoId}
                  className="relative mx-auto w-16 transition-transform group-hover:rotate-12 sm:w-20"
                />
              )}
              <span className={cn("relative mt-2 block", d === dia && "text-yema-tinta")}>
                {nombre}
              </span>
            </Tabs.Trigger>
          );
        })}
      </Tabs.List>

      <Tabs.Content
        value={DIAS[dia]}
        className="mt-8 grid gap-10 focus-visible:outline-none lg:grid-cols-[1fr_18rem] lg:gap-14"
      >
        <div>
          <p role="status" className={cn("font-semibold", aviso && "mb-6")}>
            {aviso}
          </p>
          <div className="space-y-12">
            {comidas.map((comida, i) => (
              <ComidaDia key={comida.momento} comida={comida} onCambiar={() => setCambiando(i)} />
            ))}
          </div>
        </div>

        <aside className="order-first h-fit rounded-2xl bg-card p-6 lg:sticky lg:top-6 lg:order-none">
          <h2 className="font-bold">El {DIAS[dia].toLowerCase()} suma</h2>
          <p className="mt-1 mb-5">
            <span className="font-display text-4xl">{entero(suma.kcal)}</span>{" "}
            <span className="text-muted-foreground">de {entero(semana.objetivos.kcal)} kcal</span>
          </p>
          <MacrosCard macros={suma.macros} objetivo={semana.objetivos.macros} />
          {!cuadra(comidas, semana.objetivos) && (
            <p className="mt-5 rounded-xl bg-accent p-3.5 leading-snug">
              Con estos platos no llegamos justo a tus macros. Cambia alguno para acercarte más.
            </p>
          )}
          {iguales.length > 0 && (
            <p className="mt-6 border-t pt-4 text-muted-foreground">
              Mismo menú que {enLista(iguales)}: si cambias un plato, cambia en todos.
            </p>
          )}
        </aside>
      </Tabs.Content>

      <Dialog open={cambiando !== null} onOpenChange={(abierto) => !abierto && setCambiando(null)}>
        {cambiando !== null && (
          <DialogContent>
            <DialogTitle>¿Qué te apetece más?</DialogTitle>
            <DialogDescription>
              En lugar de «{plato(comidas[cambiando].platoId).nombre}». Los gramos se reajustan
              solos.
            </DialogDescription>
            <Alternativas semana={semana} menu={menu} comida={cambiando} onElegir={elegir} />
          </DialogContent>
        )}
      </Dialog>
    </Tabs.Root>
  );
}

function ComidaDia({ comida, onCambiar }: { comida: Comida; onCambiar: () => void }) {
  const { nombre, minutos, preparacion } = plato(comida.platoId);
  const { kcal, macros } = totales(comida.raciones);
  return (
    <article className="grid gap-5 sm:grid-cols-[11rem_1fr] sm:gap-8">
      <PlatoIlustrado
        key={comida.platoId}
        id={comida.platoId}
        macros={macros}
        animado
        className="w-40 sm:w-full"
      />
      <div>
        <p className="font-semibold text-muted-foreground">{comida.momento}</p>
        <h2 className="mt-0.5 font-display text-[1.7rem] leading-tight">{nombre}</h2>
        <p className="mt-2 flex gap-5 text-muted-foreground">
          <span className="flex items-center gap-1.5">
            <Flame size={17} aria-hidden /> {entero(kcal)} kcal
          </span>
          <span className="flex items-center gap-1.5">
            <Clock size={17} aria-hidden /> {minutos} min
          </span>
        </p>
        <ul className="mt-4 grid gap-x-8 sm:grid-cols-2">
          {comida.raciones.map((r) => (
            <li key={r.id} className="flex justify-between gap-3 border-b py-1.5">
              {alimento(r.id).nombre}
              <strong className="whitespace-nowrap tabular-nums">{cantidad(r)}</strong>
            </li>
          ))}
        </ul>
        <p className="mt-4 max-w-[65ch] leading-relaxed">{preparacion}</p>
        <Button
          variant="outline"
          size="sm"
          className="mt-4"
          onClick={onCambiar}
          aria-label={`Cambiar ${comida.momento.toLowerCase()}: ${nombre}`}
        >
          <Replace aria-hidden /> Cambiar plato
        </Button>
      </div>
    </article>
  );
}

function Alternativas({
  semana,
  menu,
  comida,
  onElegir,
}: {
  semana: SemanaDatos;
  menu: number;
  comida: number;
  onElegir: (id: string) => void;
}) {
  const opciones = alternativas(semana, menu, comida);
  if (opciones.length === 0) {
    return (
      <p className="mt-6">
        No hay más platos para este momento con tus gustos. Quita algún alimento descartado para
        tener dónde elegir.
      </p>
    );
  }
  return (
    <ul className="mt-6 grid gap-3">
      {opciones.map(({ id, nombre, minutos, ingredientes }) => (
        <li key={id}>
          <button
            type="button"
            onClick={() => onElegir(id)}
            className="flex w-full items-center gap-4 rounded-2xl bg-card p-3 text-left transition-colors hover:bg-accent sm:gap-5"
          >
            <PlatoIlustrado id={id} className="w-20 shrink-0 sm:w-24" />
            <span>
              <span className="block font-display text-xl leading-tight">{nombre}</span>
              <span className="mt-1 block text-muted-foreground">
                {minutos} min, con{" "}
                {ingredientes.map(([i]) => alimento(i).nombre.toLowerCase()).join(", ")}
              </span>
            </span>
          </button>
        </li>
      ))}
    </ul>
  );
}

function Compra({
  semana,
  comprado,
  onComprado,
}: Pick<Props, "semana" | "comprado" | "onComprado">) {
  const [copiado, setCopiado] = useState<"si" | "error" | null>(null);
  const secciones = listaCompra(semana);
  const total = secciones.flatMap((s) => s.productos);
  const hechos = total.filter((p) => comprado.includes(p.id)).length;
  const supermercado = SUPERMERCADOS.find((s) => s.id === semana.preferencias.supermercado);

  async function copiar() {
    const texto = secciones
      .map(
        ({ seccion, productos }) =>
          `${seccion}\n${productos.map((p) => `- ${alimento(p.id).nombre}: ${cantidad(p)}`).join("\n")}`,
      )
      .join("\n\n");
    try {
      await navigator.clipboard.writeText(texto);
      setCopiado("si");
    } catch {
      setCopiado("error");
    }
  }

  return (
    <div>
      <div className="flex flex-wrap items-center justify-between gap-4">
        <p className="text-lg">
          Para siete días en {supermercado?.label}. Llevas {hechos} de {total.length} productos.
        </p>
        <Button variant="outline" onClick={copiar}>
          {copiado === "si" ? <CopyCheck aria-hidden /> : <Copy aria-hidden />}
          {copiado === "si" ? "Lista copiada" : "Copiar lista"}
        </Button>
      </div>
      {copiado === "error" && (
        <p role="alert" className="mt-3 text-destructive">
          El navegador no deja copiar. Guarda el PDF: incluye la lista.
        </p>
      )}
      <div className="mt-8 columns-1 gap-12 md:columns-2">
        {secciones.map(({ seccion, productos }) => (
          <section key={seccion} className="mb-10 break-inside-avoid">
            <h2 className="mb-2 font-display text-2xl">{seccion}</h2>
            <ul className="divide-y border-y">
              {productos.map((p) => {
                const hecho = comprado.includes(p.id);
                return (
                  <li key={p.id}>
                    <label
                      className={cn(
                        "flex min-h-12 cursor-pointer items-center gap-3 py-1.5",
                        hecho && "text-muted-foreground line-through",
                      )}
                    >
                      <Checkbox
                        checked={hecho}
                        onCheckedChange={() =>
                          onComprado(
                            hecho ? comprado.filter((id) => id !== p.id) : [...comprado, p.id],
                          )
                        }
                      />
                      <span className="grow">{alimento(p.id).nombre}</span>
                      <strong className="tabular-nums">{cantidad(p)}</strong>
                    </label>
                  </li>
                );
              })}
            </ul>
          </section>
        ))}
      </div>
    </div>
  );
}
