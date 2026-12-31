import { useMemo, useState } from "react";
import { Copy, CopyCheck, Download, FlaskConical, SlidersHorizontal } from "lucide-react";
import { motion } from "motion/react";

import { Riel } from "@/components/Comanda";
import { Colgada, ComandaComida, ComandaDia } from "@/components/ComandaMenu";
import { Pantalla, Titulo } from "@/components/Pantalla";
import { Button } from "@/components/ui/button";
import { Card } from "@/components/ui/card";
import { Checkbox } from "@/components/ui/checkbox";
import { Tabs, TabsContent, TabsList, TabsTrigger } from "@/components/ui/tabs";
import { cantidad, compraComoTexto, DIAS, listaCompra, menuDe, type Dia } from "@/lib/menu";
import { cn } from "@/lib/utils";
import type { SemanaMenu } from "@/types";

interface Props {
  semana: SemanaMenu;
  comprado: string[];
  onComprado: (ingredientes: string[]) => void;
  onGustos: () => void;
}

/** A partir de cuántos productos una sección se parte en dos columnas. */
const LARGA = 8;

type Vista = "semana" | "dia" | "compra";

export function Menu({ semana, comprado, onComprado, onGustos }: Props) {
  const [vista, setVista] = useState<Vista>("semana");
  const [dia, setDia] = useState<Dia>("Lunes");
  const [pdf, setPdf] = useState<"listo" | "creando" | "error">("listo");

  async function descargar() {
    setPdf("creando");
    try {
      // La librería solo se descarga si alguien pide el PDF.
      const { descargarPdf } = await import("@/lib/pdf");
      await descargarPdf(semana);
      setPdf("listo");
    } catch {
      setPdf("error");
    }
  }

  return (
    <Pantalla className="lg:max-h-[820px]">
      <Tabs
        value={vista}
        onValueChange={(v) => setVista(v as Vista)}
        className="flex flex-1 flex-col gap-4"
      >
        <div className="flex flex-wrap items-center gap-x-6 gap-y-3">
          <Titulo className="mr-auto">Tu semana</Titulo>
          <TabsList aria-label="Vista" className="w-full sm:w-auto">
            <TabsTrigger value="semana">Semana</TabsTrigger>
            <TabsTrigger value="dia">Por día</TabsTrigger>
            <TabsTrigger value="compra">Compra</TabsTrigger>
          </TabsList>
          <div className="flex w-full gap-3 sm:w-auto">
            <Button variant="ghost" size="sm" onClick={onGustos}>
              <SlidersHorizontal size={16} /> Gustos
            </Button>
            <Button
              size="sm"
              className="flex-1 text-base"
              onClick={descargar}
              disabled={pdf === "creando"}
            >
              <Download size={18} /> {pdf === "creando" ? "Creando PDF…" : "Descargar PDF"}
            </Button>
          </div>
        </div>

        {pdf === "error" && (
          <p role="alert" className="text-sm font-medium text-clay">
            No se ha podido crear el PDF. Comprueba la conexión y vuelve a intentarlo.
          </p>
        )}
        <p role="note" className="flex items-start gap-2 text-sm text-ink/80">
          <FlaskConical size={16} className="mt-0.5 shrink-0 text-ember" aria-hidden />
          Menú de ejemplo: la IA aún no está conectada, así que no tiene en cuenta tus calorías ni
          tus alergias.
        </p>

        <TabsContent value="semana" className="flex-1 flex-col data-[state=active]:flex">
          {/* En móvil el riel se desliza de lado; en ordenador caben los siete días. */}
          <div className="-mx-4 flex flex-1 snap-x flex-col overflow-x-auto px-4 pb-3 sm:-mx-6 sm:px-6 xl:mx-0 xl:overflow-visible xl:px-0">
            <Riel className="w-[1360px] shrink-0 xl:w-full" />
            <div className="grid w-[1360px] flex-1 grid-cols-7 gap-3 px-3 xl:w-full">
              {DIAS.map((d, i) => (
                <Colgada key={d} orden={i} className="snap-center">
                  <ComandaDia
                    dia={d}
                    menu={menuDe(semana, d)}
                    onAbrir={() => {
                      setDia(d);
                      setVista("dia");
                    }}
                  />
                </Colgada>
              ))}
            </div>
          </div>
        </TabsContent>

        <TabsContent value="dia" className="flex-1 flex-col data-[state=active]:flex">
          <PorDia semana={semana} dia={dia} onDia={setDia} />
        </TabsContent>

        <TabsContent value="compra" className="flex-1 flex-col data-[state=active]:flex">
          <Compra semana={semana} comprado={comprado} onComprado={onComprado} />
        </TabsContent>
      </Tabs>
    </Pantalla>
  );
}

function PorDia({
  semana,
  dia,
  onDia,
}: {
  semana: SemanaMenu;
  dia: Dia;
  onDia: (dia: Dia) => void;
}) {
  const { comidas } = menuDe(semana, dia);
  return (
    <Tabs value={dia} onValueChange={(v) => onDia(v as Dia)} className="flex flex-1 flex-col gap-5">
      <TabsList aria-label="Día" className="overflow-x-auto">
        {DIAS.map((d) => (
          <TabsTrigger
            key={d}
            value={d}
            className="relative px-3 data-[state=active]:bg-transparent"
          >
            {d === dia && (
              <motion.span layoutId="dia" className="absolute inset-0 bg-ink" aria-hidden />
            )}
            <span className="relative">{d}</span>
          </TabsTrigger>
        ))}
      </TabsList>
      <TabsContent
        value={dia}
        className="flex-1 flex-col focus-visible:outline-none data-[state=active]:flex lg:max-h-[520px]"
      >
        <Riel />
        <div
          key={dia}
          className="grid flex-1 gap-x-4 gap-y-6 px-3 sm:grid-cols-2 lg:auto-cols-fr lg:grid-flow-col lg:grid-cols-none"
        >
          {comidas.map((c, i) => (
            <Colgada key={c.nombre} orden={i}>
              <ComandaComida comida={c} />
            </Colgada>
          ))}
        </div>
      </TabsContent>
    </Tabs>
  );
}

function Compra({ semana, comprado, onComprado }: Omit<Props, "onGustos">) {
  const [copiado, setCopiado] = useState<"si" | "error" | null>(null);
  const secciones = useMemo(() => listaCompra(semana), [semana]);
  const total = secciones.reduce((t, s) => t + s.productos.length, 0);

  async function copiar() {
    try {
      await navigator.clipboard.writeText(compraComoTexto(semana));
      setCopiado("si");
    } catch {
      setCopiado("error");
    }
  }

  return (
    <Card className="flex flex-1 flex-col">
      <div className="flex flex-wrap items-center gap-x-6 gap-y-2 border-b-2 border-ink px-5 py-3">
        <p className="font-display text-lg font-semibold tabular-nums">
          {comprado.length} de {total} en el carro
        </p>
        <div className="h-2.5 min-w-[8rem] flex-1 border-2 border-ink bg-ink/10" aria-hidden>
          <motion.div
            className="h-full bg-ember"
            initial={false}
            animate={{ width: `${(comprado.length / total) * 100}%` }}
          />
        </div>
        <Button variant="link" size="sm" className="px-0" onClick={copiar}>
          {copiado === "si" ? <CopyCheck size={16} /> : <Copy size={16} />}
          {copiado === "si" ? "Copiada" : "Copiar lista"}
        </Button>
        {copiado === "error" && (
          <p role="alert" className="w-full text-sm font-medium text-clay">
            El navegador no deja copiar. Descarga el PDF: incluye la lista.
          </p>
        )}
      </div>
      <div className="grid flex-1 gap-x-8 gap-y-6 p-5 sm:grid-cols-2 lg:grid-cols-4 xl:grid-cols-6 xl:gap-x-6">
        {secciones.map(({ seccion, productos }) => (
          <section key={seccion} className={productos.length > LARGA ? "xl:col-span-2" : ""}>
            <h2 className="mb-1 font-display text-lg font-semibold">{seccion}</h2>
            {/* Las largas, a dos columnas: así la lista cabe sin scroll. */}
            <ul className={productos.length > LARGA ? "gap-6 xl:columns-2" : ""}>
              {productos.map((p) => {
                const hecho = comprado.includes(p.ingrediente);
                return (
                  <li key={p.ingrediente} className="break-inside-avoid">
                    <label
                      className={cn(
                        "flex min-h-[44px] cursor-pointer items-center gap-2.5 text-sm transition-opacity lg:min-h-[32px]",
                        hecho && "line-through opacity-60",
                      )}
                    >
                      <Checkbox
                        checked={hecho}
                        onCheckedChange={() =>
                          onComprado(
                            hecho
                              ? comprado.filter((x) => x !== p.ingrediente)
                              : [...comprado, p.ingrediente],
                          )
                        }
                      />
                      <span>{p.ingrediente}</span>
                      <span aria-hidden className="guia" />
                      <span className="whitespace-nowrap font-mono text-[13px] tabular-nums">
                        {cantidad(p)}
                      </span>
                    </label>
                  </li>
                );
              })}
            </ul>
          </section>
        ))}
      </div>
    </Card>
  );
}
