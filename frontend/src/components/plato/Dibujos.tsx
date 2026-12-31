import type { ReactNode } from "react";

import type { AlimentoId } from "@/datos/alimentos";

/* Alimentos vistos desde arriba. Cada dibujo ocupa un círculo de radio 50. */

const AUREO = Math.PI * (3 - Math.sqrt(5));

/** Reparte `n` puntos de forma regular en un círculo de radio `radio`. */
function repartir(n: number, radio: number) {
  return Array.from({ length: n }, (_, i) => {
    const r = radio * Math.sqrt((i + 0.5) / n);
    const a = i * AUREO;
    return { x: r * Math.cos(a), y: r * Math.sin(a), giro: (i * 67) % 180 };
  });
}

const MONTON = "M-46 4C-48-20-30-44-4-45 22-47 45-28 46-3 47 24 27 44 2 45-24 46-45 28-46 4Z";

function Granos({
  fondo,
  grano,
  n = 60,
  rx = 5,
  ry = 2.2,
}: {
  fondo: string;
  grano: string;
  n?: number;
  rx?: number;
  ry?: number;
}) {
  return (
    <>
      <path d={MONTON} fill={fondo} />
      {repartir(n, 42).map(({ x, y, giro }, i) => (
        <ellipse
          key={i}
          rx={rx}
          ry={ry}
          fill={grano}
          transform={`translate(${x} ${y}) rotate(${giro})`}
        />
      ))}
    </>
  );
}

/** Piezas sueltas repartidas por el hueco. */
function Trozos({
  n,
  radio = 34,
  children,
}: {
  n: number;
  radio?: number;
  children: (i: number) => ReactNode;
}) {
  return (
    <>
      {repartir(n, radio).map(({ x, y, giro }, i) => (
        <g key={i} transform={`translate(${x} ${y}) rotate(${giro})`}>
          {children(i)}
        </g>
      ))}
    </>
  );
}

function Filete({ color, marca, borde }: { color: string; marca: string; borde: string }) {
  return (
    <g transform="rotate(-18)">
      <path
        d="M-48 6C-50-16-28-32-4-32 24-33 48-22 49-2 50 16 34 22 18 25-2 29-14 34-28 30-40 26-47 18-48 6Z"
        fill={borde}
      />
      <path
        d="M-44 3C-45-16-26-29-4-29 22-30 45-20 45-3 46 12 32 18 17 21-2 25-14 30-27 26-37 23-43 15-44 3Z"
        fill={color}
      />
      <g stroke={marca} strokeWidth="5" strokeLinecap="round">
        <path d="M-30-14-18 18M-10-22 4 16M12-23 25 10" />
      </g>
    </g>
  );
}

function Rodajas({
  piel,
  carne,
  centro,
  n = 6,
}: {
  piel: string;
  carne: string;
  centro: string;
  n?: number;
}) {
  return (
    <Trozos n={n}>
      {() => (
        <>
          <circle r="17" fill={piel} />
          <circle r="14.5" fill={carne} />
          <circle r="6" fill={centro} />
        </>
      )}
    </Trozos>
  );
}

function Dados({ color, sombra, n = 8 }: { color: string; sombra: string; n?: number }) {
  return (
    <Trozos n={n} radio={36}>
      {() => (
        <>
          <rect x="-12" y="-10" width="25" height="24" rx="5" fill={sombra} />
          <rect x="-12" y="-13" width="25" height="23" rx="5" fill={color} />
        </>
      )}
    </Trozos>
  );
}

function Crema({ color, onda }: { color: string; onda: string }) {
  return (
    <>
      <circle r="50" fill={color} />
      <path
        d="M-30 8C-32-18-8-34 12-26 30-18 30 8 14 16 0 22-14 12-8 0"
        fill="none"
        stroke={onda}
        strokeWidth="5"
        strokeLinecap="round"
      />
    </>
  );
}

function Frutos({ color, veta, n }: { color: string; veta: string; n: number }) {
  return (
    <Trozos n={n} radio={32}>
      {() => (
        <>
          <path d="M-16 0C-12-11 6-13 16 0 6 13-12 11-16 0Z" fill={color} />
          <path d="M-9 0H9M-5-4 6-3M-5 4 6 3" stroke={veta} strokeWidth="1.6" />
        </>
      )}
    </Trozos>
  );
}

const DIBUJOS: Record<Exclude<AlimentoId, "aceite">, ReactNode> = {
  pollo: <Filete color="#f0bd74" marca="#a9642c" borde="#d1934c" />,
  pavo: <Filete color="#f3cda0" marca="#b67a48" borde="#d9a675" />,
  ternera: <Filete color="#9c4a38" marca="#5e241c" borde="#793224" />,
  salmon: (
    <g transform="rotate(-14)">
      <path
        d="M-49 2C-46-20-20-29 10-27 36-25 50-12 49 4 48 20 26 27-2 27-30 27-51 20-49 2Z"
        fill="#c9512f"
      />
      <path
        d="M-45-1C-42-19-18-26 10-24 34-22 46-11 45 1 44 15 24 21-2 21-28 21-47 15-45-1Z"
        fill="#ff8a5c"
      />
      <g fill="none" stroke="#ffc6a6" strokeWidth="3.5" strokeLinecap="round">
        <path d="M-28-16Q-18 0-30 15M-10-20Q2 0-10 18M9-20Q21 0 9 18M27-16Q36-1 27 13" />
      </g>
    </g>
  ),
  merluza: (
    <g transform="rotate(-14)">
      <path
        d="M-49 2C-46-20-20-29 10-27 36-25 50-12 49 4 48 20 26 27-2 27-30 27-51 20-49 2Z"
        fill="#c9b48e"
      />
      <path
        d="M-45-1C-42-19-18-26 10-24 34-22 46-11 45 1 44 15 24 21-2 21-28 21-47 15-45-1Z"
        fill="#f7e8cb"
      />
      <g fill="none" stroke="#dcc49a" strokeWidth="3" strokeLinecap="round">
        <path d="M-28-15Q-18 0-30 14M-10-19Q2 0-10 17M9-19Q21 0 9 17M27-15Q36-1 27 12" />
      </g>
    </g>
  ),
  atun: (
    <Trozos n={7}>
      {() => (
        <>
          <path d="M-17 3C-14-12 6-15 17-5 18 8 4 14-8 13Z" fill="#c98d78" />
          <path d="M-9 3 7-7M-3 9 12 0" stroke="#a8685a" strokeWidth="2.4" strokeLinecap="round" />
        </>
      )}
    </Trozos>
  ),
  gambas: (
    <Trozos n={6} radio={35}>
      {() => (
        <>
          <path
            d="M-10-12C10-16 18 2 6 13"
            fill="none"
            stroke="#f07a55"
            strokeWidth="12"
            strokeLinecap="round"
          />
          <path
            d="M-4-17-4-8M8-13 2-5M15-2 6 0M12 9 4 6"
            stroke="#ffd0ba"
            strokeWidth="2.6"
            strokeLinecap="round"
          />
        </>
      )}
    </Trozos>
  ),
  huevo: (
    <>
      <path
        d="M-44 6C-50-18-26-30-14-40 4-50 24-36 34-24 50-10 48 16 32 28 16 46-6 38-20 36-34 34-42 22-44 6Z"
        fill="#e6d6b0"
      />
      <path
        d="M-40 5C-45-16-24-27-13-36 3-45 21-33 31-22 45-9 43 14 29 25 14 41-5 34-18 32-31 30-38 19-40 5Z"
        fill="#fffaf0"
      />
      <circle r="17" cx="-2" cy="-3" fill="#f59e0b" />
      <circle r="14" cx="-3" cy="-4" fill="#ffc31f" />
    </>
  ),
  claras: (
    <>
      <path d={MONTON} fill="#e6d6b0" />
      <path d={MONTON} fill="#fffaf0" transform="scale(.93)" />
      <path
        d="M-24-8Q-10-22 4-10M-8 14Q8 2 24 14"
        fill="none"
        stroke="#ecdcb6"
        strokeWidth="4"
        strokeLinecap="round"
      />
    </>
  ),
  tofu: <Dados color="#f6e3b8" sombra="#cf9f55" />,
  skyr: <Crema color="#fdf6ea" onda="#e9dac3" />,
  yogur: <Crema color="#fffaf0" onda="#eadcc6" />,
  quesoFresco: <Crema color="#fbf3f4" onda="#e8d5da" />,
  feta: <Dados color="#fffaf0" sombra="#dccfb4" n={6} />,
  arroz: <Granos fondo="#e9d9b8" grano="#fffbf0" />,
  quinoa: <Granos fondo="#d9b57c" grano="#f3dfb4" n={85} rx={2.8} ry={2.8} />,
  cuscus: <Granos fondo="#e0a944" grano="#f8d584" n={95} rx={2.6} ry={2.6} />,
  avena: <Granos fondo="#d7b27c" grano="#f0dab3" n={46} rx={5.5} ry={4} />,
  pasta: (
    <Trozos n={16} radio={38}>
      {() => (
        <>
          <path
            d="M-11 5Q0-9 11 5"
            fill="none"
            stroke="#c98b35"
            strokeWidth="11"
            strokeLinecap="round"
          />
          <path
            d="M-11 4Q0-10 11 4"
            fill="none"
            stroke="#f0c06a"
            strokeWidth="7"
            strokeLinecap="round"
          />
        </>
      )}
    </Trozos>
  ),
  pan: (
    <g transform="rotate(-10)">
      <path
        d="M-38-22C-46-44-16-46 0-46S46-44 38-22V34Q38 44 28 44H-28Q-38 44-38 34Z"
        fill="#a5642c"
      />
      <path
        d="M-32-20C-38-38-14-40 0-40S38-38 32-20V31Q32 38 25 38H-25Q-32 38-32 31Z"
        fill="#eec58c"
      />
      <g fill="#c98f4f">
        {repartir(14, 28).map(({ x, y, giro }, i) => (
          <ellipse key={i} rx="2.8" ry="1.6" transform={`translate(${x} ${y}) rotate(${giro})`} />
        ))}
      </g>
    </g>
  ),
  tortitas: (
    <>
      {[
        [-15, -14],
        [17, -2],
        [-6, 18],
      ].map(([x, y]) => (
        <g key={x} transform={`translate(${x} ${y})`}>
          <circle r="30" fill="#d9a441" />
          <circle r="27" fill="#fbe08f" />
          {repartir(16, 23).map((p, i) => (
            <circle key={i} cx={p.x} cy={p.y} r="2.6" fill="#eec25a" />
          ))}
        </g>
      ))}
    </>
  ),
  lentejas: <Granos fondo="#6b3f22" grano="#a8693a" n={75} rx={4.2} ry={3.2} />,
  garbanzos: (
    <>
      <path d={MONTON} fill="#b9803a" />
      <Trozos n={26} radio={41}>
        {() => (
          <>
            <circle r="7.5" fill="#edc27c" />
            <path d="M-3-3Q0-6 3-3" fill="none" stroke="#c18c45" strokeWidth="1.8" />
          </>
        )}
      </Trozos>
    </>
  ),
  hummus: (
    <g transform="scale(.9)">
      <Crema color="#e6c388" onda="#c99c55" />
      <circle cx="-3" cy="-3" r="5" fill="#d93a26" />
    </g>
  ),
  patata: (
    <Trozos n={8} radio={37}>
      {() => (
        <>
          <path d="M-20 6Q-4-18 20-6 14 14-20 6Z" fill="#c78a2d" />
          <path d="M-17 4Q-3-14 17-5 11 9-17 4Z" fill="#f8d673" />
        </>
      )}
    </Trozos>
  ),
  boniato: <Dados color="#f58d33" sombra="#b9551a" />,
  brocoli: (
    <Trozos n={5}>
      {() => (
        <>
          <path d="M-5 4H5L4 21H-4Z" fill="#a9c76b" />
          <g fill="#2c6e3f">
            <circle cx="-11" cy="1" r="10" />
            <circle cx="11" cy="1" r="10" />
            <circle cy="-9" r="12" />
          </g>
          <g fill="#4a9a58">
            <circle cx="-9" cy="-2" r="4.5" />
            <circle cx="8" cy="-3" r="4.5" />
            <circle cy="-12" r="5" />
          </g>
        </>
      )}
    </Trozos>
  ),
  espinacas: (
    <Trozos n={9} radio={32}>
      {(i) => (
        <>
          <path
            d="M-22 0C-14-17 10-15 22 0 10 15-14 17-22 0Z"
            fill={i % 2 ? "#2f7d45" : "#4b9d57"}
          />
          <path d="M-20 0H14" stroke="#a5d08c" strokeWidth="2" strokeLinecap="round" />
        </>
      )}
    </Trozos>
  ),
  judias: (
    <g transform="rotate(-24)" fill="none" strokeLinecap="round">
      {[-28, -17, -6, 6, 17, 28].map((y, i) => (
        <g key={y}>
          <path
            d={`M${-38 + (i % 3) * 5} ${y}Q0 ${y - 9} ${36 - (i % 2) * 8} ${y + 2}`}
            stroke="#2f7d45"
            strokeWidth="9"
          />
          <path
            d={`M${-36 + (i % 3) * 5} ${y - 1}Q0 ${y - 10} ${34 - (i % 2) * 8} ${y + 1}`}
            stroke="#6bb35c"
            strokeWidth="4"
          />
        </g>
      ))}
    </g>
  ),
  calabacin: <Rodajas piel="#2f6e3b" carne="#e3efb4" centro="#cbdf8f" />,
  zanahoria: <Rodajas piel="#d9601a" carne="#ff9138" centro="#ffb163" n={7} />,
  pimiento: (
    <g transform="rotate(20)" fill="none" strokeLinecap="round">
      {[-30, -16, -2, 12, 26].map((y, i) => (
        <g key={y}>
          <path
            d={`M${-32 + (i % 2) * 8} ${y + 6}Q0 ${y - 16} ${32 - (i % 2) * 6} ${y + 6}`}
            stroke="#a81f16"
            strokeWidth="11"
          />
          <path
            d={`M${-32 + (i % 2) * 8} ${y + 4}Q0 ${y - 18} ${32 - (i % 2) * 6} ${y + 4}`}
            stroke="#ea4b35"
            strokeWidth="7"
          />
        </g>
      ))}
    </g>
  ),
  tomate: (
    <Trozos n={6}>
      {() => (
        <>
          <circle r="16.5" fill="#b92317" />
          <circle r="14" fill="#f0523c" />
          <g fill="#ffb39a">
            <ellipse cy="-7" rx="4.6" ry="3.4" />
            <ellipse cx="-6.5" cy="4.5" rx="4" ry="3.6" />
            <ellipse cx="6.5" cy="4.5" rx="4" ry="3.6" />
          </g>
        </>
      )}
    </Trozos>
  ),
  aguacate: (
    <g transform="rotate(28)">
      <path
        d="M0-48C16-48 20-28 27-10 38 18 24 46 0 46S-38 18-27-10C-20-28-16-48 0-48Z"
        fill="#2f5a32"
      />
      <path
        d="M0-43C13-43 16-26 23-9 33 16 21 41 0 41S-33 16-23-9C-16-26-13-43 0-43Z"
        fill="#a9c957"
      />
      <path
        d="M0-35C9-35 12-21 17-7 26 14 16 34 0 34S-26 14-17-7C-12-21-9-35 0-35Z"
        fill="#eaeea4"
      />
      <circle cy="13" r="15" fill="#6b3a1e" />
      <circle cx="-4" cy="8" r="4.5" fill="#99603a" />
    </g>
  ),
  platano: <Rodajas piel="#e0b84a" carne="#fff1bf" centro="#f3d98a" n={7} />,
  manzana: (
    <Trozos n={6}>
      {() => (
        <>
          <path d="M-22 5Q0-26 22 5 0 15-22 5Z" fill="#c42a22" />
          <path d="M-20 6Q0-17 20 6 0 14-20 6Z" fill="#fff3cd" />
          <ellipse cy="5" rx="2.4" ry="3.6" fill="#7a4522" />
        </>
      )}
    </Trozos>
  ),
  naranja: (
    <Trozos n={4} radio={30}>
      {() => (
        <>
          <circle r="22" fill="#e9780f" />
          <circle r="19" fill="#ffe2b0" />
          {[0, 60, 120, 180, 240, 300].map((a) => (
            <path key={a} d="M0-2-7-15Q0-19 7-15Z" fill="#ffa032" transform={`rotate(${a})`} />
          ))}
        </>
      )}
    </Trozos>
  ),
  frutosRojos: (
    <Trozos n={9} radio={38}>
      {(i) =>
        i % 3 === 0 ? (
          <>
            <path d="M-13-9Q0-17 13-9 14 8 0 18-14 8-13-9Z" fill="#e0342b" />
            <path d="M-9-12 0-7 9-12 0-17Z" fill="#3f8d4b" />
            <g fill="#ffd9a0">
              <circle cx="-5" cy="0" r="1.4" />
              <circle cx="5" cy="0" r="1.4" />
              <circle cy="8" r="1.4" />
            </g>
          </>
        ) : (
          <>
            <circle r="9.5" fill="#3b4a94" />
            <circle r="3.4" cx="-1" cy="-1" fill="#6878c4" />
          </>
        )
      }
    </Trozos>
  ),
  nueces: <Frutos color="#a86f3a" veta="#6d421d" n={5} />,
  almendras: <Frutos color="#bf7a42" veta="#8d5226" n={7} />,
};

export function DibujoAlimento({ id }: { id: Exclude<AlimentoId, "aceite"> }) {
  return DIBUJOS[id];
}
