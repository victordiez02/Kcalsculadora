<p align="center">
  <img src="frontend/public/logo.svg" alt="Kcalsculadora" width="100" />
</p>

<h1 align="center">Kcalsculadora</h1>

<p align="center">
  From your data to your menu: calculates calories and macros and turns them into<br/>
  a week of dishes, with exact weights and a shopping list.
</p>

<p align="center">
  <a href="https://kcalsculadora.vercel.app/"><img src="https://img.shields.io/badge/Open%20App-e46c44?style=for-the-badge" alt="Open App"></a>
  &nbsp;
  <a href="https://kcalsculadora-backend.vercel.app/docs"><img src="https://img.shields.io/badge/API%20Docs-1f2937?style=for-the-badge" alt="API Docs"></a>
</p>

<p align="center">
  <img src="https://img.shields.io/badge/React-18-61DAFB?logo=react&logoColor=white" />
  <img src="https://img.shields.io/badge/TypeScript-6-3178C6?logo=typescript&logoColor=white" />
  <img src="https://img.shields.io/badge/Vite-5-646CFF?logo=vite&logoColor=white" />
  <img src="https://img.shields.io/badge/Tailwind-4-38BDF8?logo=tailwindcss&logoColor=white" />
  <img src="https://img.shields.io/badge/FastAPI-Python-009688?logo=fastapi&logoColor=white" />
  <img src="https://img.shields.io/badge/Python-3.13-3776AB?logo=python&logoColor=white" />
</p>

---

## Overview

Kcalsculadora is a full-stack web application built with React, TypeScript and FastAPI.

The project translates established nutrition and body composition formulas into modular and testable backend components exposed through a single aggregation endpoint (`/plan`). The frontend consumes this endpoint and presents a complete nutrition plan based on the user's profile and goals.

Given a user's weight, height, age, sex, training level and objective, the application calculates:

- Body fat percentage using the Deurenberg equation (including an adjusted variant for users over 36 years old).
- Basal Metabolic Rate (Mifflin-St Jeor) and Total Daily Energy Expenditure adjusted by activity level.
- Daily calorie and macronutrient targets.
- Phase duration, final weight and body composition from the energy balance (7700 kcal/kg). Cuts are split into phases of up to 16 weeks or 10% of body weight.
- Safety limits: no deficit below 1200/1500 kcal (women/men), for minors, or when underweight.
- Contextual warnings when the selected objective may not be appropriate for the user's body composition.

### Weekly menu (mock)

The flow is Data → Numbers → Kitchen → Week. Users pick supermarket, meals per day, variety, allergies and tastes, then browse the menu, swap dishes, tick off the shopping list and save it all as a PDF (through the browser's print dialog).

**The AI is not connected yet**: dishes come from a sample catalogue (`frontend/src/datos/platos.ts`) and the supermarket does not change the products. Weights are computed to match the user's macros. To plug in the real API, replace `generarSemana` in `frontend/src/api/dieta.ts`.

All formulas, constants and thresholds are centralized in:

```text
backend/app/constants.py
```

---

## Key Features

- Full-stack architecture using React, TypeScript and FastAPI.
- Modular backend design with atomic calculation services.
- Centralized business rules and nutrition formulas.
- Single aggregation endpoint for complete nutrition planning.
- Input validation through Pydantic schemas.
- Interactive frontend for data entry and result visualization.

---

## Architecture

```text
backend/app/
├── constants.py        # formulas, multipliers and thresholds
├── schemas.py          # Pydantic models
├── core/               # calculation modules and plan orchestrator
├── routers/            # atomic endpoints and aggregated /plan endpoint
└── main.py

frontend/src/
├── App.tsx             # state and navigation between screens
├── pantallas/          # one file per screen
├── components/         # illustrated plate, charts, PDF and shadcn/ui primitives
├── datos/              # sample foods and dishes
├── lib/dieta.ts        # picks dishes, adjusts weights and adds up the shopping
├── api/                # calculation (real) and diet (mock)
└── types.ts · constants.ts
```

FastAPI automatically exposes interactive API documentation through Swagger UI at:

```text
/docs
```

---

## Local Development

Requirements:

- Python 3.13
- Node.js 24
- pnpm 9+ (`corepack enable`)
- GNU Make

All commands run from the project root:

```bash
make entorno   # install and sync backend and frontend dependencies
make back      # API at http://localhost:8000
make front     # web app at http://localhost:5173 (in another terminal)
```

The Vite dev server proxies `/api/*` to the local backend, so no `.env` file is needed.

---

## Deployment

Two Vercel projects from this repository:

| Project  | Root directory | Environment variable                                 |
| -------- | -------------- | ---------------------------------------------------- |
| Frontend | `frontend/`    | `VITE_API_URL`: public URL of the API                |
| Backend  | `backend/`     | `ALLOWED_ORIGINS`: web origins, separated by commas |

Vercel installs the backend dependencies from `backend/pyproject.toml`.

---

## Code Quality

```bash
make test      # pytest + Vitest
make lint      # ruff, Pyright, ESLint, Prettier and TypeScript checks
make format    # ruff format + Prettier
```

Each of these accepts `back` or `front` to run only one side, e.g. `make test front`.

GitHub Actions runs two pipelines ([backend](.github/workflows/backend.yml) and
[frontend](.github/workflows/frontend.yml)) with tests, formatting and type checks
on every branch. Vercel only releases to production when both test jobs pass.

---

## Tech Stack

| Layer | Technologies |
|---------|---------|
| Frontend | React 18, TypeScript, Vite, Tailwind CSS |
| Backend | Python 3.13, FastAPI, Pydantic |
| Validation | Pydantic |
| Deployment | Static Hosting + FastAPI Backend |

---

## License

See `LICENSE.txt`.
