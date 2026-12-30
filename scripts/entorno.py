"""Deja los entornos de backend y frontend tal y como dicen sus ficheros de dependencias.

Instala lo que falta, corrige versiones, quita lo que sobra y rehace los entornos
rotos (por ejemplo, tras mover el proyecto de carpeta o desinstalar un Python).

Uso: python scripts/entorno.py   (o `make entorno`)
"""

from __future__ import annotations

import json
import os
import re
import shutil
import subprocess
import sys
import tomllib
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
BACKEND = ROOT / "backend"
FRONTEND = ROOT / "frontend"
VENV = BACKEND / ".venv"
VENV_PY = VENV / ("Scripts/python.exe" if os.name == "nt" else "bin/python")
# La misma versión que usan Vercel y GitHub Actions.
PYTHON = (BACKEND / ".python-version").read_text(encoding="utf-8").strip()
# Paquetes que trae el propio venv y no se deben desinstalar.
BASE_VENV = {"pip", "setuptools", "wheel"}


def run(*cmd: str | Path, cwd: Path) -> None:
    subprocess.run([str(c) for c in cmd], cwd=cwd, check=True)


# --- Backend ---------------------------------------------------------------


def version(info: tuple[int, ...]) -> str:
    return f"{info[0]}.{info[1]}"


def venv_sirve() -> bool:
    """El venv arranca, tiene la versión correcta y se creó en esta misma ruta."""
    codigo = "import pip, sys; print('%d.%d' % sys.version_info[:2])"
    try:
        salida = subprocess.run(
            [str(VENV_PY), "-c", codigo], check=True, capture_output=True, text=True
        ).stdout.strip()
    except (OSError, subprocess.CalledProcessError):
        return False
    if salida != PYTHON:
        return False

    # pyvenv.cfg anota el comando con el que se creó el venv.
    for linea in (VENV / "pyvenv.cfg").read_text(encoding="utf-8").splitlines():
        clave, _, valor = linea.partition("=")
        if clave.strip() == "command":
            return os.path.normcase(valor.strip()).endswith(os.path.normcase(str(VENV)))
    return True


def requisitos() -> list[str]:
    """Las dependencias de la app y las de desarrollo, según pyproject.toml."""
    pyproject = tomllib.loads((BACKEND / "pyproject.toml").read_text(encoding="utf-8"))
    return [*pyproject["project"]["dependencies"], *pyproject["dependency-groups"]["dev"]]


def paquetes_sobrantes() -> list[str]:
    """Paquetes instalados que nadie pide. Debe ejecutarse con el Python del venv."""
    from importlib.metadata import distributions

    from pip._vendor.packaging.requirements import Requirement
    from pip._vendor.packaging.utils import canonicalize_name

    instalados = {canonicalize_name(d.metadata["Name"]): d for d in distributions()}
    raices = [Requirement(texto) for texto in requisitos()]
    pendientes = [(canonicalize_name(r.name), frozenset(r.extras)) for r in raices]
    vistos: set[tuple[str, frozenset[str]]] = set()

    # Recorre el árbol de dependencias a partir de esas raíces.
    while pendientes:
        actual = pendientes.pop()
        if actual in vistos:
            continue
        vistos.add(actual)
        nombre, extras = actual
        distribucion = instalados.get(nombre)
        if distribucion is None:
            continue
        for texto in distribucion.requires or []:
            r = Requirement(texto)
            if r.marker is None or any(r.marker.evaluate({"extra": e}) for e in {"", *extras}):
                pendientes.append((canonicalize_name(r.name), frozenset(r.extras)))

    necesarios = {nombre for nombre, _ in vistos} | BASE_VENV
    return sorted(set(instalados) - necesarios)


def backend() -> None:
    print("\n== Backend ==", flush=True)
    if not venv_sirve():
        if VENV.exists():
            print("El entorno virtual está roto: se rehace.", flush=True)
            shutil.rmtree(VENV)
        run(sys.executable, "-m", "venv", VENV, cwd=BACKEND)

    pip = [VENV_PY, "-m", "pip", "--disable-pip-version-check"]
    run(*pip, "install", "-q", *requisitos(), cwd=BACKEND)

    salida = subprocess.run(
        [str(VENV_PY), __file__, "--sobrantes"], check=True, capture_output=True, text=True
    ).stdout.split()
    if salida:
        print(f"Se desinstalan los paquetes que sobran: {', '.join(salida)}", flush=True)
        run(*pip, "uninstall", "-y", "-q", *salida, cwd=BACKEND)
    print("Backend listo.", flush=True)


# --- Frontend --------------------------------------------------------------


def node_modules_desajustado() -> bool:
    """Falta alguna dependencia, sobra alguna o hay enlaces que apuntan fuera."""
    node_modules = FRONTEND / "node_modules"
    if not node_modules.exists():
        return False

    package = json.loads((FRONTEND / "package.json").read_text(encoding="utf-8"))
    declaradas = set(package.get("dependencies", {})) | set(package.get("devDependencies", {}))

    instaladas: set[str] = set()
    for entrada in node_modules.iterdir():
        if entrada.name.startswith("."):
            continue
        if entrada.name.startswith("@"):
            instaladas |= {f"{entrada.name}/{sub.name}" for sub in entrada.iterdir()}
        else:
            instaladas.add(entrada.name)

    # pnpm sube a la raíz algunos paquetes transitivos (eslint, prettier...) y los
    # marca como "public" en .modules.yaml.
    try:
        metadatos = (node_modules / ".modules.yaml").read_text(encoding="utf-8")
    except OSError:
        return True
    publicas = set(re.findall(r"""([@\w./-]+)["']?: ["']?public\b""", metadatos))

    for nombre in declaradas:
        ruta = node_modules / nombre
        if not (ruta / "package.json").is_file():
            return True
        if not ruta.resolve().is_relative_to(node_modules.resolve()):
            return True

    return bool(instaladas - declaradas - publicas)


def frontend() -> None:
    print("\n== Frontend ==", flush=True)
    pnpm = shutil.which("pnpm")
    if pnpm is None:
        sys.exit("No se encuentra pnpm. Instálalo con: corepack enable")

    if node_modules_desajustado():
        print("node_modules no coincide con package.json: se rehace.", flush=True)
        shutil.rmtree(FRONTEND / "node_modules")

    run(pnpm, "install", "--frozen-lockfile", cwd=FRONTEND)
    print("Frontend listo.", flush=True)


def main() -> None:
    if "--sobrantes" in sys.argv:
        print("\n".join(paquetes_sobrantes()))
        return
    if version(sys.version_info) != PYTHON:
        sys.exit(f"Ejecuta este script con Python {PYTHON} (ver backend/.python-version).")
    try:
        backend()
        frontend()
    except subprocess.CalledProcessError as error:
        sys.exit(f"Ha fallado: {' '.join(map(str, error.cmd))}")


if __name__ == "__main__":
    main()
