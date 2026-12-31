import { PlatoIlustrado } from "@/components/plato/Plato";
import { SUPERMERCADOS } from "@/constants";
import { alimento } from "@/datos/alimentos";
import { plato } from "@/datos/platos";
import {
  cantidad,
  DIAS,
  indiceMenu,
  listaCompra,
  totales,
  totalesMenu,
  type Semana,
} from "@/lib/dieta";
import { entero } from "@/lib/formato";

/** Versión para el PDF: solo existe al imprimir. Un menú por página y la compra al final. */
export function PlanImprimible({ semana }: { semana: Semana }) {
  const { kcal, macros } = semana.objetivos;
  const supermercado = SUPERMERCADOS.find((s) => s.id === semana.preferencias.supermercado);
  return (
    <div className="hidden text-[10.5pt] leading-snug print:block" data-testid="imprimible">
      {semana.menus.map((menu, m) => {
        const suma = totalesMenu(menu);
        const dias = DIAS.filter((_, d) => indiceMenu(semana, d) === m);
        return (
          <section key={m} className="break-after-page">
            <header className="mb-5 flex items-end justify-between gap-6 border-b-2 border-foreground pb-3">
              <h2 className="font-display text-[24pt] leading-none">
                {new Intl.ListFormat("es").format(dias)}
              </h2>
              <p className="text-right whitespace-nowrap">
                <strong>{entero(suma.kcal)} kcal</strong> (objetivo {entero(kcal)})
                <br />
                Proteínas {entero(suma.macros.proteinas)} g, grasas {entero(suma.macros.grasas)} g,
                carbohidratos {entero(suma.macros.carbohidratos)} g
              </p>
            </header>
            <div className="space-y-5">
              {menu.map((comida) => {
                const { nombre, minutos, preparacion } = plato(comida.platoId);
                const t = totales(comida.raciones);
                return (
                  <article
                    key={comida.momento}
                    className="grid break-inside-avoid grid-cols-[30mm_1fr] gap-5"
                  >
                    <PlatoIlustrado id={comida.platoId} macros={t.macros} />
                    <div>
                      <p className="text-muted-foreground">
                        {comida.momento}, {entero(t.kcal)} kcal, {minutos} min
                      </p>
                      <h3 className="font-display text-[15pt] leading-tight">{nombre}</h3>
                      <ul className="mt-1.5 grid grid-cols-2 gap-x-6">
                        {comida.raciones.map((r) => (
                          <li key={r.id} className="flex justify-between border-b py-0.5">
                            {alimento(r.id).nombre} <strong>{cantidad(r)}</strong>
                          </li>
                        ))}
                      </ul>
                      <p className="mt-1.5">{preparacion}</p>
                    </div>
                  </article>
                );
              })}
            </div>
          </section>
        );
      })}

      <section>
        <header className="mb-5 border-b-2 border-foreground pb-3">
          <h2 className="font-display text-[24pt] leading-none">Lista de la compra</h2>
          <p className="mt-2">Para siete días en {supermercado?.label}.</p>
        </header>
        <div className="columns-2 gap-10">
          {listaCompra(semana).map(({ seccion, productos }) => (
            <section key={seccion} className="mb-5 break-inside-avoid">
              <h3 className="mb-1 font-display text-[14pt]">{seccion}</h3>
              <ul>
                {productos.map((p) => (
                  <li key={p.id} className="flex items-center gap-2 border-b py-1">
                    <span className="size-3 shrink-0 rounded-sm border border-foreground" />
                    <span className="grow">{alimento(p.id).nombre}</span>
                    <strong>{cantidad(p)}</strong>
                  </li>
                ))}
              </ul>
            </section>
          ))}
        </div>
        <p className="mt-6 text-muted-foreground">
          Menú de ejemplo calculado para {entero(kcal)} kcal al día: {entero(macros.proteinas)} g de
          proteínas, {entero(macros.grasas)} g de grasas y {entero(macros.carbohidratos)} g de
          carbohidratos. Pesos en crudo. Es orientativo y no sustituye a un profesional sanitario.
        </p>
      </section>
    </div>
  );
}
