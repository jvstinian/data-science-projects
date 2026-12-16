.PHONY: build unit lint fix test start clean help

SHELL := /bin/bash

help:   # prints all make targets
	@cat Makefile | grep '^[^ ]*:' | grep -v '.PHONY' | grep -v help | sed 's/:.*#/#/' | column -s "#" -t

start: # runs the svc
	@python sec_edgar/main.py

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

#	@../scripts/run-python-formatter.sh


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
	python -c 'from sec_edgar.db.session import engine; from sqlalchemy import CreateTable; from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany; print(CreateTable(SECEdgarCompany.__table__).compile(engine))' 
	python -c 'from sec_edgar.db.session import engine; from sqlalchemy import CreateTable; from sec_edgar.dto.SECEdgarFiling import SECEdgarFiling; print(CreateTable(SECEdgarFiling.__table__).compile(engine))' 
	python -c 'from sec_edgar.db.session import engine; from sqlalchemy import CreateTable; from sec_edgar.dto.SECEdgarReportedValuesStock import SECEdgarReportedValuesStock; print(CreateTable(SECEdgarReportedValuesStock.__table__).compile(engine))' 
	python -c 'from sec_edgar.db.session import engine; from sqlalchemy import CreateTable; from sec_edgar.dto.SECEdgarReportedValuesFlow import SECEdgarReportedValuesFlow; print(CreateTable(SECEdgarReportedValuesFlow.__table__).compile(engine))' 
	python -c 'from sec_edgar.db.session import engine; from sqlalchemy import CreateTable; from sec_edgar.dto.SECEdgarReportPrefix import SECEdgarReportPrefix; print(CreateTable(SECEdgarReportPrefix.__table__).compile(engine))' 
	python -c 'from sec_edgar.db.session import engine; from sqlalchemy import CreateTable; from sec_edgar.dto.SECEdgarUnit import SECEdgarUnit; print(CreateTable(SECEdgarUnit.__table__).compile(engine))' 
	python -c 'from sec_edgar.db.session import engine; from sqlalchemy import CreateTable; from sec_edgar.dto.SECEdgarTicker import SECEdgarTicker; print(CreateTable(SECEdgarTicker.__table__).compile(engine))' 
	python -c 'from sec_edgar.db.session import engine; from sqlalchemy.schema import CreateIndex; from sec_edgar.dto.SECEdgarTicker import SECEdgarTicker; [print(CreateIndex(idx)) for idx in SECEdgarTicker.__table__.indexes]'
	python -c 'from sec_edgar.db.session import engine; from sqlalchemy import CreateTable; from sec_edgar.dto.SECEdgarReportedValuesErrors import SECEdgarReportedValuesErrors; print(CreateTable(SECEdgarReportedValuesErrors.__table__).compile(engine))' 
