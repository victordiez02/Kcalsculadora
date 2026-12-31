import { useCallback, useEffect, useRef, useState } from "react";
import { motion } from "motion/react";

import { generarSemana } from "@/api/dieta";
import { calcular } from "@/api/plan";
import { Cabecera } from "@/components/Cabecera";
import { ACTIVIDADES_HELMS, ACTIVIDADES_MIFFLIN } from "@/constants";
import { borrar, guardar, leer } from "@/lib/almacen";
import { iaActiva } from "@/lib/ia";
import { aEntrada, PERFIL_INICIAL, validar, type Perfil } from "@/lib/perfil";
import { useRuta, type Ruta } from "@/lib/use-ruta";
import { useTheme } from "@/lib/use-theme";
import { Cocina } from "@/pantallas/Cocina";
import { Datos } from "@/pantallas/Datos";
import { Menu } from "@/pantallas/Menu";
import { Plan } from "@/pantallas/Plan";
import { Portada } from "@/pantallas/Portada";
import { Preparando } from "@/pantallas/Preparando";
import type { CalculoInput, CalculoOutput, PreferenciasDieta, SemanaMenu } from "@/types";

const CLAVE_PERFIL = "kcals:form:v2";
const CLAVE_SESION = "kcals:menu:v2";

interface Sesion {
  /** El resultado va con los datos que lo produjeron: la ficha puede cambiar después. */
  calculo: { entrada: CalculoInput; data: CalculoOutput } | null;
  prefs: PreferenciasDieta;
  semana: SemanaMenu | null;
  comprado: string[];
}

const SESION_INICIAL: Sesion = {
  calculo: null,
  prefs: {
    supermercado: "mercadona",
    num_comidas: 4,
    variedad: "alta",
    intolerancias: [],
    evitar: [],
    favoritos: [],
  },
  semana: null,
  comprado: [],
};

const TITULOS: Record<Ruta, string> = {
  inicio: "Kcalsculadora",
  datos: "Tus datos | Kcalsculadora",
  plan: "Tu plan | Kcalsculadora",
  cocina: "Tu cocina | Kcalsculadora",
  menu: "Tu semana | Kcalsculadora",
};

const mensaje = (e: unknown) => (e instanceof Error ? e.message : "Error desconocido");

/** Cada nivel usa una tabla de actividad: si el factor no está en la suya, pasa al primero. */
function conActividadValida(p: Perfil): Perfil {
  const tabla: readonly { value: number }[] =
    p.nivel === "avanzado" ? ACTIVIDADES_HELMS : ACTIVIDADES_MIFFLIN;
  return tabla.some((a) => a.value === p.actividad) ? p : { ...p, actividad: tabla[0].value };
}

export default function App() {
  const { ruta: pedida, ir } = useRuta();
  const { theme, toggle } = useTheme();
  const [perfil, setPerfil] = useState<Perfil>(() =>
    conActividadValida({ ...PERFIL_INICIAL, ...leer<Partial<Perfil>>(CLAVE_PERFIL, {}) }),
  );
  const [sesion, setSesion] = useState<Sesion>(() => ({
    ...SESION_INICIAL,
    ...leer<Partial<Sesion>>(CLAVE_SESION, {}),
  }));
  const [calculando, setCalculando] = useState(false);
  const [revelar, setRevelar] = useState(false);
  const [pregunta, setPregunta] = useState(0);
  const [paso, setPaso] = useState<number | null>(null);
  // Cada error se queda en la pantalla donde se puede resolver.
  const [error, setError] = useState<{ ruta: Ruta; texto: string } | null>(null);
  const generacion = useRef<AbortController | null>(null);

  const { calculo, prefs, semana } = sesion;
  const disponibles: Record<Ruta, boolean> = {
    inicio: true,
    datos: true,
    plan: calculo !== null,
    cocina: iaActiva() && calculo !== null,
    menu: iaActiva() && semana !== null,
  };
  // Un enlace a un paso sin datos lleva al último que sí se puede ver.
  const ruta = disponibles[pedida]
    ? pedida
    : disponibles.cocina
      ? "cocina"
      : disponibles.plan
        ? "plan"
        : "datos";
  const preparando = paso !== null;

  useEffect(() => guardar(CLAVE_PERFIL, perfil), [perfil]);
  useEffect(() => guardar(CLAVE_SESION, sesion), [sesion]);

  const contenido = useRef<HTMLElement>(null);
  const primeraVez = useRef(true);
  useEffect(() => {
    document.title = TITULOS[ruta];
    if (primeraVez.current) {
      primeraVez.current = false;
      return;
    }
    window.scrollTo({ top: 0, behavior: "instant" });
    if (contenido.current) contenido.current.scrollTop = 0;
    contenido.current?.querySelector("h1")?.focus({ preventScroll: true });
  }, [ruta, preparando]);

  // Al salir de la cocina (p. ej. con el botón de atrás) se abandona la generación.
  useEffect(() => {
    if (ruta !== "cocina") generacion.current?.abort();
  }, [ruta]);

  const cambiarPerfil = useCallback(
    (cambios: Partial<Perfil>) => setPerfil((p) => conActividadValida({ ...p, ...cambios })),
    [],
  );
  const cambiarSesion = (cambios: Partial<Sesion>) => setSesion((s) => ({ ...s, ...cambios }));
  const terminarRevelado = useCallback(() => setRevelar(false), []);

  async function alCalcular() {
    const problema = validar(perfil);
    setError(problema ? { ruta: "datos", texto: problema } : null);
    if (problema) return;
    setCalculando(true);
    try {
      const entrada = aEntrada(perfil);
      const data = await calcular(entrada);
      cambiarSesion({ calculo: { entrada, data } });
      setRevelar(true);
      ir("plan");
    } catch (e) {
      setError({ ruta: "datos", texto: mensaje(e) });
    } finally {
      setCalculando(false);
    }
  }

  async function alGenerar() {
    if (!calculo) return;
    const control = new AbortController();
    generacion.current = control;
    setError(null);
    try {
      const nueva = await generarSemana(
        {
          ...prefs,
          kcal_objetivo: calculo.data.calorias_recomendadas,
          macros_objetivo: calculo.data.macros,
          objetivo: calculo.entrada.objetivo,
        },
        (n) => !control.signal.aborted && setPaso(n),
        control.signal,
      );
      cambiarSesion({ semana: nueva, comprado: [] });
      ir("menu");
    } catch (e) {
      if (!control.signal.aborted) setError({ ruta: "cocina", texto: mensaje(e) });
    } finally {
      if (generacion.current === control) setPaso(null);
    }
  }

  function irACocina() {
    setPregunta(0);
    ir("cocina");
  }

  function cancelar() {
    generacion.current?.abort();
    setPaso(null);
  }

  function reiniciar() {
    setPerfil(PERFIL_INICIAL);
    setSesion(SESION_INICIAL);
    setError(null);
    borrar(CLAVE_PERFIL);
    borrar(CLAVE_SESION);
  }

  const errorAqui = error?.ruta === ruta ? error.texto : null;

  return (
    // En ordenador la ventana no se desplaza: si algo no cabe, lo hace solo el contenido.
    <div className="flex min-h-dvh flex-col lg:h-full lg:min-h-0">
      <Cabecera
        ruta={ruta}
        disponibles={disponibles}
        bloqueada={preparando}
        onIr={ir}
        theme={theme}
        onToggleTheme={toggle}
      />
      <main
        ref={contenido}
        className="flex min-h-0 flex-1 flex-col overflow-x-clip lg:overflow-y-auto lg:overflow-x-hidden"
      >
        <motion.div
          key={preparando ? "preparando" : ruta}
          className="flex shrink-0 grow flex-col"
          initial={{ opacity: 0 }}
          animate={{ opacity: 1 }}
          transition={{ duration: 0.25 }}
        >
          {preparando && calculo ? (
            <Preparando
              paso={paso}
              kcal={calculo.data.calorias_recomendadas}
              onCancelar={cancelar}
            />
          ) : (
            <>
              {ruta === "inicio" && (
                <Portada
                  tieneMenu={disponibles.menu}
                  onEmpezar={() => ir("datos")}
                  onVerMenu={() => ir("menu")}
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
              {ruta === "plan" && calculo && (
                <Plan
                  data={calculo.data}
                  entrada={calculo.entrada}
                  revelar={revelar}
                  onRevelado={terminarRevelado}
                  tieneMenu={disponibles.menu}
                  onSeguir={() => (semana ? ir("menu") : irACocina())}
                />
              )}
              {ruta === "cocina" && calculo && (
                <Cocina
                  kcal={calculo.data.calorias_recomendadas}
                  macros={calculo.data.macros}
                  prefs={prefs}
                  onCambiar={(cambios) => cambiarSesion({ prefs: { ...prefs, ...cambios } })}
                  onGenerar={alGenerar}
                  paso={pregunta}
                  onPaso={setPregunta}
                  error={errorAqui}
                />
              )}
              {ruta === "menu" && semana && (
                <Menu
                  semana={semana}
                  comprado={sesion.comprado}
                  onComprado={(comprado) => cambiarSesion({ comprado })}
                  onGustos={irACocina}
                />
              )}
            </>
          )}
        </motion.div>
      </main>
    </div>
  );
}
