<p align="center">
  <img src="frontend/public/logo.svg" alt="" width="88" />
</p>

<h1 align="center">Kcalsculadora</h1>

<p align="center">
  How much to eat to cut, build muscle or recomp.<br/>
  Fill in your details and get your plan right away, no sign-up.
</p>

<p align="center">
  <a href="https://kcalsculadora.vercel.app/"><img src="https://img.shields.io/badge/Open%20the%20app-d25e34?style=for-the-badge" alt="Open the app"></a>
  &nbsp;
  <a href="https://kcalsculadora-backend.vercel.app/docs"><img src="https://img.shields.io/badge/See%20the%20API-3b3129?style=for-the-badge" alt="See the API"></a>
</p>

<p align="center">
  <a href="README_ESP.md">Español</a> · <b>English</b><br/>
  <sub>The app itself is in Spanish.</sub>
</p>

<p align="center">
  <a href="https://kcalsculadora.vercel.app/">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="docs/capturas/plan-oscuro.png">
      <img src="docs/capturas/plan-claro.png" alt="Plan screen: daily calories, macros, phase length and body composition" width="100%">
    </picture>
  </a>
</p>

## How it works

<table>
  <tr>
    <td width="50%" valign="top">
      <picture>
        <source media="(prefers-color-scheme: dark)" srcset="docs/capturas/datos-oscuro.png">
        <img src="docs/capturas/datos-claro.png" alt="Form with body data, training and goal">
      </picture>
      <p align="center"><b>Fill in your details</b><br/>Body, training and goal.</p>
    </td>
    <td width="50%" valign="top">
      <picture>
        <source media="(prefers-color-scheme: dark)" srcset="docs/capturas/calculo-oscuro.png">
        <img src="docs/capturas/calculo-claro.png" alt="Step-by-step breakdown of each calculation">
      </picture>
      <p align="center"><b>Check the maths</b><br/>Every result, with its formula and your numbers.</p>
    </td>
  </tr>
</table>

```mermaid
flowchart LR
    A["Your details"] --> B["What you burn<br/>rest × activity"]
    B --> C["Your calories<br/>based on your goal"]
    C --> D["Your macros"]
    C --> E["Duration and<br/>final weight"]
    style C fill:#d25e34,stroke:#3b3129,color:#fff
```

## What you get

| In your plan            | What you see                                                           |
| ----------------------- | ---------------------------------------------------------------------- |
| **Calories and macros** | Daily kcal and grams of protein, fat and carbs.                        |
| **Your path**           | How many weeks the phase lasts and where you end up.                   |
| **Your body today**     | BMI, body fat (estimated if you don't know it) and lean mass.          |
| **Safe limits**         | A deficit never takes you below 1200 kcal (women) or 1500 (men), and is never applied to minors or if underweight. |

> **Coming soon:** AI will turn your plan into a week of meals, with its shopping list.

The formulas come from Mifflin-St Jeor, Deurenberg and Eric Helms. Every value
lives in [`constants.py`](backend/app/constants.py).

## Under the hood

A **React + TypeScript** web app that calls a **Python (FastAPI)** API, both
deployed on Vercel.

<details>
<summary><b>Run it locally</b></summary>
<br/>

You need Python 3.13, Node 24, pnpm 9+ (`corepack enable`) and GNU Make. From the root:

```bash
make entorno   # install the dependencies
make back      # API at http://localhost:8000
make front     # web app at http://localhost:5173 (in another terminal)
```

No `.env` file is needed. To check the code: `make test`, `make lint` and `make format`.

</details>

<details>
<summary><b>Deploy it</b></summary>
<br/>

Two Vercel projects from this repository:

| Root directory | Environment variable                                |
| -------------- | --------------------------------------------------- |
| `frontend/`    | `VITE_API_URL`: public URL of the API               |
| `backend/`     | `ALLOWED_ORIGINS`: web origins, separated by commas |

</details>

---

<p align="center">
  Made by <a href="https://github.com/victordiez02">Víctor Díez</a> · <a href="LICENSE.txt">License</a>
</p>
