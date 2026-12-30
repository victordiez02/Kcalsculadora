# Comandos de desarrollo de Kcalsculadora. Se lanzan desde la raíz del proyecto.
#
#   make entorno             instala y sincroniza las dependencias de back y front
#   make test   [back|front] tests
#   make lint   [back|front] lint, formato y tipos (no modifica nada)
#   make format [back|front] formatea el código
#   make back                levanta la API en http://localhost:8000
#   make front               levanta la web en http://localhost:5173

ifeq ($(OS),Windows_NT)
  PYTHON ?= py -3
  VENV_PY := ".venv/Scripts/python.exe"
else
  PYTHON ?= python3
  VENV_PY := .venv/bin/python
endif

# Con test, lint o format, "front" y "back" solo eligen la parte (make test front).
# Sin ellos, levantan el servidor correspondiente (make front).
ACCIONES := test lint format

.PHONY: entorno test test-back test-front lint lint-back lint-front \
        format format-back format-front back front

entorno:
	$(PYTHON) scripts/entorno.py

ifneq ($(filter $(ACCIONES),$(MAKECMDGOALS)),)

PARTES := $(or $(filter back front,$(MAKECMDGOALS)),back front)
# Si falla el back, el front se comprueba igualmente.
MAKEFLAGS += --keep-going

back front:
	@cd .

else

PARTES := back front

# El back lee backend/.env si existe; si no, permite el origen del front local.
ifeq ($(wildcard backend/.env),)
back: export ALLOWED_ORIGINS ?= http://localhost:5173
else
ENV_FILE := --env-file .env
endif

back:
	cd backend && $(VENV_PY) -m uvicorn app.main:app --reload --port 8000 $(ENV_FILE)

# Vacío = el front usa el proxy de Vite contra el back local, aunque
# frontend/.env apunte a producción. Para otra API: make front API_URL=https://...
API_URL ?=
front: export VITE_API_URL = $(API_URL)

front:
	cd frontend && pnpm dev

endif

test: $(addprefix test-,$(PARTES))

test-back:
	cd backend && $(VENV_PY) -m pytest

test-front:
	cd frontend && pnpm test

lint: $(addprefix lint-,$(PARTES))

lint-back:
	cd backend && $(VENV_PY) -m ruff check .
	cd backend && $(VENV_PY) -m ruff format --check .
	cd backend && $(VENV_PY) -m pyright --pythonpath $(VENV_PY)

lint-front:
	cd frontend && pnpm lint
	cd frontend && pnpm format:check
	cd frontend && pnpm typecheck

format: $(addprefix format-,$(PARTES))

format-back:
	cd backend && $(VENV_PY) -m ruff check --select I --fix .
	cd backend && $(VENV_PY) -m ruff format .

format-front:
	cd frontend && pnpm format
