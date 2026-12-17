.PHONY: build unit lint fix test start clean help

SHELL := /bin/bash

help:   # prints all make targets
	@cat Makefile | grep '^[^ ]*:' | grep -v '.PHONY' | grep -v help | sed 's/:.*#/#/' | column -s "#" -t

start: # runs the svc
	@python ustreasury_rates/main.py

unit: export ENVIRONMENT=testing
unit: export POSTGRES_HOST=localhost
unit: export POSTGRES_PORT=5433
unit: 
	pytest -s .

lint: # lints all files
	@../scripts/run-standard-linter.sh
	@../scripts/run-python-linter.sh

fix:
	@../scripts/run-standard-formatter.sh
	@../scripts/run-python-formatter.sh


test: clean lint unit    # runs all tests

clean:
	@find . -name '*.pyc' -exec rm -f {} +
	@find . -name '*.pyo' -exec rm -f {} +
	@find . -name '*~' -exec rm -f {} +
	@find . -name '__pycache__' -exec rm -fr {} +
	@rm -rf build/
	@rm -rf dist/
	@rm -rf .eggs/
	@rm -rf .pytest_cache

# The following targets are to support work in development environments
alembic-upgrade:
	sh -c "POSTGRES_HOST=localhost POSTGRES_PORT=5432 alembic upgrade head "

alembic-downgrade-1:
	sh -c "POSTGRES_HOST=localhost POSTGRES_PORT=5432 alembic downgrade -1 "

POSTGRES_HOST=localhost
POSTGRES_USER=finadmin
create-table-statements:
	python -c 'from ustreasury_rates.db.session import engine; from sqlalchemy import CreateTable; from ustreasury_rates.dto.JobId import JobId; print(CreateTable(JobId.__table__).compile(engine))' 
	python -c 'from ustreasury_rates.db.session import engine; from sqlalchemy import CreateTable; from ustreasury_rates.dto.YieldCurve import YieldCurve; print(CreateTable(YieldCurve.__table__).compile(engine))' 
