from typing import Any

from alembic import command  # type: ignore
from alembic.config import Config as AlembicConfig  # type: ignore
from sqlalchemy import create_engine
from sqlalchemy.orm import sessionmaker

from ustreasury_rates import config
from ustreasury_rates.logs import get_level_from_environment, setup_logging

setup_logging(level=get_level_from_environment(config.ENVIRONMENT))

connect_args = {"connect_timeout": config.POSTGRES_CONN_TIMEOUT}

engine_args = dict(
    connect_args=connect_args,
    pool_pre_ping=True,
    echo=config.SQLECHO,
    echo_pool=config.SQLECHO,
    pool_recycle=config.POSTGRES_CONN_MAX_IDLE,
    max_overflow=config.POSTGRES_CONN_MAX_OPEN,
    pool_size=config.POSTGRES_CONN_MAX_IDLE,
    pool_timeout=config.POSTGRES_CONN_TIMEOUT,
)

defined_engine_args: dict = {k: v for k, v in engine_args.items() if v is not None}

engine = create_engine(config.DATABASE_URL, **defined_engine_args)

LocalSession = sessionmaker(autocommit=False, autoflush=False, bind=engine)


def migrate():
    with engine.begin() as connection:
        alembic_cfg = AlembicConfig("./alembic.ini")
        alembic_cfg.attributes["connection"] = connection
        command.upgrade(alembic_cfg, "head")


class DatabaseError(Exception):
    pass


def get_sqlalchemy_connection(autocommit=False) -> Any:
    """Get connection from pool
    :return:
    :raises: DatabaseError
    """
    conn = engine.connect()
    if not conn:
        raise DatabaseError("Unable to get database connection")

    if autocommit:
        conn = conn.execution_options(autocommit=autocommit)

    return conn
