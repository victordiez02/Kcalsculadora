<p align="center">
  <img src="frontend/public/logo.svg" alt="" width="88" />
</p>

<h1 align="center">Kcalsculadora</h1>

<p align="center">
  Cuánto comer para definir, ganar músculo o recomponer.<br/>
  Rellenas tus datos y tienes tu plan al momento, sin registro.
</p>

<p align="center">
  <a href="https://kcalsculadora.vercel.app/"><img src="https://img.shields.io/badge/Abrir%20la%20app-d25e34?style=for-the-badge" alt="Abrir la app"></a>
  &nbsp;
  <a href="https://kcalsculadora-backend.vercel.app/docs"><img src="https://img.shields.io/badge/Ver%20la%20API-3b3129?style=for-the-badge" alt="Ver la API"></a>
</p>

<p align="center">
  <b>Español</b> · <a href="README_ENG.md">English</a>
</p>

<p align="center">
  <a href="https://kcalsculadora.vercel.app/">
    <picture>
      <source media="(prefers-color-scheme: dark)" srcset="docs/capturas/plan-oscuro.png">
      <img src="docs/capturas/plan-claro.png" alt="Pantalla del plan: calorías al día, macros, duración de la etapa y composición corporal" width="100%">
    </picture>
  </a>
</p>

## Cómo funciona

<table>
  <tr>
    <td width="50%" valign="top">
      <picture>
        <source media="(prefers-color-scheme: dark)" srcset="docs/capturas/datos-oscuro.png">
        <img src="docs/capturas/datos-claro.png" alt="Ficha con los datos del cuerpo, el entrenamiento y el objetivo">
      </picture>
      <p align="center"><b>Rellenas tu ficha</b><br/>Cuerpo, entrenamiento y objetivo.</p>
    </td>
    <td width="50%" valign="top">
      <picture>
        <source media="(prefers-color-scheme: dark)" srcset="docs/capturas/calculo-oscuro.png">
        <img src="docs/capturas/calculo-claro.png" alt="Explicación paso a paso de cada cálculo">
      </picture>
      <p align="center"><b>Revisas las cuentas</b><br/>Cada resultado, con su fórmula y tus números.</p>
    </td>
  </tr>
</table>

```mermaid
flowchart LR
    A["Tu ficha"] --> B["Lo que gastas<br/>reposo × actividad"]
    B --> C["Tus calorías<br/>según el objetivo"]
    C --> D["Tus macros"]
    C --> E["Duración y<br/>peso final"]
    style C fill:#d25e34,stroke:#3b3129,color:#fff
```

## Qué te llevas

| En tu plan            | Qué ves                                                                     |
| --------------------- | --------------------------------------------------------------------------- |
| **Calorías y macros** | Kcal al día y gramos de proteína, grasa y carbohidratos.                    |
| **Tu camino**         | Cuántas semanas dura la etapa y cómo la terminas.                           |
| **Tu cuerpo hoy**     | IMC, % de grasa (estimado si no lo sabes) y masa magra.                     |
| **Límites seguros**   | El déficit nunca te baja de 1200 kcal (mujer) o 1500 (hombre), y no se aplica a menores ni con bajo peso. |

> **Próximamente:** una IA convertirá tu plan en una semana de platos, con su lista de la compra.

Las fórmulas son las de Mifflin-St Jeor, Deurenberg y Eric Helms. Todos los
valores están en [`constants.py`](backend/app/constants.py).

## Por dentro

Una web en **React + TypeScript** que consulta una API en **Python (FastAPI)**,
las dos publicadas en Vercel.

<details>
<summary><b>Ejecutarlo en local</b></summary>
<br/>

Necesitas Python 3.13, Node 24, pnpm 9+ (`corepack enable`) y GNU Make. Desde la raíz:

```bash
make entorno   # instala las dependencias
make back      # API en http://localhost:8000
make front     # web en http://localhost:5173 (en otra terminal)
```

No hace falta ningún `.env`. Para comprobar el código: `make test`, `make lint` y `make format`.

</details>

<details>
<summary><b>Publicarlo</b></summary>
<br/>

Son dos proyectos de Vercel sobre este repositorio:

| Directorio raíz | Variable de entorno                                  |
| --------------- | ---------------------------------------------------- |
| `frontend/`     | `VITE_API_URL`: URL pública de la API                |
| `backend/`      | `ALLOWED_ORIGINS`: orígenes web, separados por comas |

</details>

---

<p align="center">
  Hecho por <a href="https://github.com/victordiez02">Víctor Díez</a> · <a href="LICENSE.txt">Licencia</a>
</p>
