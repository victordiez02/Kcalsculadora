import { useCallback, useEffect, useRef, useState } from "react";
import { motion } from "motion/react";

import { generarSemana } from "@/api/dieta";
import { calcular } from "@/api/plan";
import { BarraInferior, Cabecera, Pie } from "@/components/Navegacion";
import { PlanImprimible } from "@/components/PlanImprimible";
import type { AlimentoId } from "@/datos/alimentos";
import { borrar, guardar, leer } from "@/lib/almacen";
import {
  reajustarSemana,
  type Objetivos,
  type Preferencias,
  type Semana as SemanaDatos,
} from "@/lib/dieta";
import { aEntrada, PERFIL_INICIAL, validar, type Perfil } from "@/lib/perfil";
import { useRuta, type Ruta } from "@/lib/use-ruta";
import { useTheme } from "@/lib/use-theme";
import { Cocina } from "@/pantallas/Cocina";
import { Datos } from "@/pantallas/Datos";
import { Inicio } from "@/pantallas/Inicio";
import { Numeros } from "@/pantallas/Numeros";
import { Preparando } from "@/pantallas/Preparando";
import { Semana } from "@/pantallas/Semana";
import type { CalculoInput, CalculoOutput } from "@/types";

const CLAVE_PERFIL = "kcals:form:v2";
const CLAVE_SESION = "kcals:sesion:v1";

interface Sesion {
  /** El resultado va con los datos que lo produjeron: el formulario puede cambiar después. */
  calculo: { entrada: CalculoInput; data: CalculoOutput } | null;
  prefs: Preferencias;
  semana: SemanaDatos | null;
  comprado: AlimentoId[];
  /** Cuántas semanas se han pedido, para que «Otra semana» dé platos nuevos. */
  vuelta: number;
}

const SESION_INICIAL: Sesion = {
  calculo: null,
  prefs: {
    supermercado: "mercadona",
    numComidas: "4",
    variedad: "media",
    intolerancias: [],
    evitar: [],
    favoritos: [],
  },
  semana: null,
  comprado: [],
  vuelta: 0,
};

const TITULOS: Record<Ruta, string> = {
  inicio: "Kcalsculadora",
  datos: "Tus datos | Kcalsculadora",
  numeros: "Tus números | Kcalsculadora",
  cocina: "Tu cocina | Kcalsculadora",
  // También es el nombre que propone el navegador al guardar el PDF.
  semana: "Menú semanal | Kcalsculadora",
};

const objetivosDe = (data: CalculoOutput): Objetivos => ({
  kcal: data.calorias_recomendadas,
  macros: data.macros,
});

const mensaje = (e: unknown) => (e instanceof Error ? e.message : "Error desconocido");

export default function App() {
  const { ruta: pedida, ir } = useRuta();
  const { theme, toggle } = useTheme();
  const [perfil, setPerfil] = useState<Perfil>(() => ({
    ...PERFIL_INICIAL,
    ...leer<Partial<Perfil>>(CLAVE_PERFIL, {}),
  }));
  const [sesion, setSesion] = useState<Sesion>(() => ({
    ...SESION_INICIAL,
    ...leer<Partial<Sesion>>(CLAVE_SESION, {}),
  }));
  const [calculando, setCalculando] = useState(false);
  const [paso, setPaso] = useState<number | null>(null);
  // Cada error se queda en la pantalla donde se puede resolver.
  const [error, setError] = useState<{ ruta: Ruta; texto: string } | null>(null);

  const { calculo, prefs, semana } = sesion;
  const disponibles: Record<Ruta, boolean> = {
    inicio: true,
    datos: true,
    numeros: calculo !== null,
    cocina: calculo !== null,
    semana: semana !== null,
  };
  // Un enlace a una etapa sin datos lleva a la última que sí se puede ver.
  const ruta = disponibles[pedida] ? pedida : calculo ? "cocina" : "datos";

  useEffect(() => guardar(CLAVE_PERFIL, perfil), [perfil]);
  useEffect(() => guardar(CLAVE_SESION, sesion), [sesion]);

  const contenido = useRef<HTMLElement>(null);
  const preparando = paso !== null;
  const primeraVez = useRef(true);
  useEffect(() => {
    document.title = TITULOS[ruta];
    if (primeraVez.current) {
      primeraVez.current = false;
      return;
    }
    window.scrollTo({ top: 0, behavior: "instant" });
    contenido.current?.querySelector("h1")?.focus({ preventScroll: true });
  }, [ruta, preparando]);

  const cambiarPerfil = useCallback(
    (cambios: Partial<Perfil>) => setPerfil((p) => ({ ...p, ...cambios })),
    [],
  );
  const cambiarSesion = (cambios: Partial<Sesion>) => setSesion((s) => ({ ...s, ...cambios }));

  async function alCalcular() {
    const problema = validar(perfil);
    setError(problema ? { ruta: "datos", texto: problema } : null);
    if (problema) return;
    setCalculando(true);
    try {
      const entrada = aEntrada(perfil);
      const data = await calcular(entrada);
      setSesion((s) => ({
        ...s,
        calculo: { entrada, data },
        semana: s.semana && reajustarSemana(s.semana, objetivosDe(data)),
      }));
      ir("numeros");
    } catch (e) {
      setError({ ruta: "datos", texto: mensaje(e) });
    } finally {
      setCalculando(false);
    }
  }

  async function alGenerar(vuelta: number) {
    if (!calculo) return;
    setError(null);
    try {
      const nueva = await generarSemana(
        { objetivos: objetivosDe(calculo.data), preferencias: prefs, vuelta },
        setPaso,
      );
      cambiarSesion({ semana: nueva, comprado: [], vuelta });
      ir("semana");
    } catch (e) {
      ir("cocina");
      setError({ ruta: "cocina", texto: mensaje(e) });
    } finally {
      setPaso(null);
    }
  }

  function reiniciar() {
    setPerfil(PERFIL_INICIAL);
    setSesion(SESION_INICIAL);
    setError(null);
    borrar(CLAVE_PERFIL);
    borrar(CLAVE_SESION);
  }

  const errorAqui = error?.ruta === ruta ? error.texto : null;
  const nav = { ruta, disponibles, bloqueada: preparando, onIr: ir };

  return (
    <div className="flex min-h-dvh flex-col">
      <Cabecera {...nav} theme={theme} onToggleTheme={toggle} />
      <main ref={contenido} className="grow overflow-x-clip print:overflow-visible">
        <motion.div
          key={preparando ? "preparando" : ruta}
          initial={{ opacity: 0 }}
          animate={{ opacity: 1 }}
          transition={{ duration: 0.25 }}
        >
          {preparando ? (
            <Preparando paso={paso} />
          ) : (
            <>
              {ruta === "inicio" && (
                <Inicio
                  tieneSemana={semana !== null}
                  onEmpezar={() => ir("datos")}
                  onVerSemana={() => ir("semana")}
                />
              )}
              {ruta === "datos" && (
                <Datos
                  perfil={perfil}
                  onCambiar={cambiarPerfil}
                  onCalcular={alCalcular}
                  onReiniciar={reiniciar}
                  cargando={calculando}
                  error={errorAqui}
                />
              )}
              {ruta === "numeros" && calculo && (
                <Numeros
                  data={calculo.data}
                  entrada={calculo.entrada}
                  tieneSemana={semana !== null}
                  onEditar={() => ir("datos")}
                  onSeguir={() => ir(semana ? "semana" : "cocina")}
                />
              )}
              {ruta === "cocina" && calculo && (
                <Cocina
                  kcal={calculo.data.calorias_recomendadas}
                  prefs={prefs}
                  onCambiar={(cambios) => cambiarSesion({ prefs: { ...prefs, ...cambios } })}
                  onGenerar={() => alGenerar(sesion.vuelta)}
                  error={errorAqui}
                />
              )}
              {ruta === "semana" && semana && (
                <>
                  <Semana
                    semana={semana}
                    comprado={sesion.comprado}
                    onCambiar={(nueva) => cambiarSesion({ semana: nueva })}
                    onComprado={(comprado) => cambiarSesion({ comprado })}
                    onOtra={() => alGenerar(sesion.vuelta + 1)}
                    onPreferencias={() => ir("cocina")}
                  />
                  <PlanImprimible semana={semana} />
                </>
              )}
            </>
          )}
        </motion.div>
      </main>
      <Pie />
      <BarraInferior {...nav} />
    </div>
  );
}
