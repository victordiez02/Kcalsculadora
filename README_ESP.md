<p align="center">
  <img src="frontend/public/logo.svg" alt="Kcalsculadora" width="100" />
</p>

<h1 align="center">Kcalsculadora</h1>

<p align="center">
  Calculadora nutricional para definición, recomposición y volumen.<br/>
  Calorías, macros, peso objetivo y duración de etapa a partir de
  composición corporal, nivel y objetivo.
</p>

<p align="center">
  <a href="https://kcalsculadora.vercel.app/"><img src="https://img.shields.io/badge/Abrir%20app-e46c44?style=for-the-badge" alt="Abrir app"></a>
  &nbsp;
  <a href="https://kcalsculadora-backend.vercel.app/docs"><img src="https://img.shields.io/badge/API%20docs-1f2937?style=for-the-badge" alt="API docs"></a>
</p>

<p align="center">
  <img src="https://img.shields.io/badge/React-18-61DAFB?logo=react&logoColor=white" />
  <img src="https://img.shields.io/badge/TypeScript-6-3178C6?logo=typescript&logoColor=white" />
  <img src="https://img.shields.io/badge/Vite-5-646CFF?logo=vite&logoColor=white" />
  <img src="https://img.shields.io/badge/Tailwind-3-38BDF8?logo=tailwindcss&logoColor=white" />
  <img src="https://img.shields.io/badge/FastAPI-Python-009688?logo=fastapi&logoColor=white" />
  <img src="https://img.shields.io/badge/Python-3.13-3776AB?logo=python&logoColor=white" />
</p>

---

## Qué es esto

Una App en React + TypeScript con una API en FastAPI. Mantiene la misma lógica de cálculo pero separada
en módulos atómicos y testeables, con un único endpoint agregador (`/plan`)
que es el que consume el front.

Calcula, a partir de peso, altura, edad, sexo, nivel y objetivo:

- % de grasa corporal (Deurenberg con variante para >36 años) si no se conoce.
- TMB con Mifflin–St Jeor y GET ajustado por actividad
  (multiplicadores de Mifflin para principiante/intermedio, Helms para avanzado).
- Calorías y macros según objetivo y agresividad del plan.
- Duración, peso final y composición de la etapa a partir del balance
  energético (7700 kcal/kg). Las definiciones se dividen en etapas de hasta
  16 semanas o un 10 % del peso.
- Límites de seguridad: sin déficit por debajo de 1200/1500 kcal (mujer/hombre), en menores de edad ni con bajo peso.
- Avisos cuando la combinación no tiene mucho sentido (p. ej. volumen
  partiendo de grasa alta o definición con grasa muy baja).

### El menú semanal (mock)

El recorrido es Datos → Plan → Cocina → Menú. En Cocina se responden cinco
preguntas (súper, comidas, variedad, alergias y gustos) y en Menú aparece la
semana, con la lista de la compra y la descarga en PDF.

**La IA todavía no está conectada**: siempre se devuelve la misma semana de ejemplo
([`semana-ejemplo.json`](frontend/src/datos/semana-ejemplo.json)), sin tener en
cuenta las respuestas. Por eso la tarjeta de la IA
aparece como «Próximamente»: para probar el mock, define `VITE_IA_ACTIVA=true` en
`frontend/.env`. Para conectarla hay que cambiar `generarSemana` en
[`dieta.ts`](frontend/src/api/dieta.ts).

Todas las fórmulas, multiplicadores y umbrales están en un solo sitio:
[`backend/app/constants.py`](backend/app/constants.py).

## Estructura

```
backend/app/
├── constants.py        # fórmulas, multiplicadores, umbrales
├── schemas.py          # modelos Pydantic
├── core/               # un módulo por cálculo + plan.py (orquestador)
├── routers/            # /calc/* atómicos y /plan agregador
└── main.py

frontend/src/
├── App.tsx             # estado y navegación entre pantallas
├── pantallas/          # Portada, Datos, Plan, Cocina, Preparando y Menu
├── components/         # comandas, gráficos y primitives shadcn/ui
├── api/                # plan.ts (real) y dieta.ts (mock)
├── datos/              # semana de ejemplo
├── lib/                # compra, PDF, perfil, rutas y tema
└── types.ts · constants.ts
```

La lista completa de endpoints con sus esquemas está en `/docs` (Swagger UI
que monta FastAPI).

## Desarrollo local

Necesitas Python 3.13, Node 24, pnpm 9+ (`corepack enable`) y GNU Make.

Todos los comandos se lanzan desde la raíz del proyecto:

```bash
make entorno   # instala y sincroniza las dependencias de back y front
make back      # API en http://localhost:8000 (Swagger en /docs)
make front     # web en http://localhost:5173 (en otra terminal)
```

El servidor de Vite reenvía `/api/*` al backend local, así que no hace falta ningún `.env`.

## Despliegue

Dos proyectos de Vercel sobre este repositorio:

| Proyecto | Directorio raíz | Variable de entorno                               |
| -------- | --------------- | ------------------------------------------------- |
| Frontend | `frontend/`     | `VITE_API_URL`: URL pública de la API             |
| Backend  | `backend/`      | `ALLOWED_ORIGINS`: orígenes web, separados por comas |

Vercel instala las dependencias del backend desde `backend/pyproject.toml`.

## Calidad del código

```bash
make test      # pytest + Vitest
make lint      # ruff, Pyright, ESLint, Prettier y tipos de TypeScript
make format    # ruff format + Prettier
```

Los tres admiten `back` o `front` para ejecutar solo una parte, p. ej. `make test front`.

GitHub Actions ejecuta dos pipelines ([backend](.github/workflows/backend.yml) y
[frontend](.github/workflows/frontend.yml)) con tests, formato y tipos en todas
las ramas. Vercel solo publica en producción si pasan los dos jobs de tests.

## Licencia

[`LICENSE.txt`](LICENSE.txt).
