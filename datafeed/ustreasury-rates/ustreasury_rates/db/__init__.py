# ustreasury_rates/db/__init__.py
from typing import Type, Any
import psycopg2  # type: ignore
import logging

from .session import get_sqlalchemy_connection

from ustreasury_rates.logs import get_logger

logger = get_logger("ustreasury-rates-datafeed")


def get_db_connection(autocommit=False) -> Any:
    try:
        conn = get_sqlalchemy_connection(autocommit=autocommit)
    except psycopg2.Error as e:
        logger.error(e, exc_info=True)
        raise
    except Exception as e:
        logger.error(e, exc_info=True)
        raise

    return conn.connection


def pg_error_logger(logger: logging.Logger, e: Type[psycopg2.Error], message: str) -> None:
    """
    Handle logging of errors specific to psycopg2
    :param logger:
    :param e:
    :param message:
    :return:
    """
    code, error = e.pgcode, e.pgerror
    logger.error(f"{message}: {code}, error: {error}")


# pylint: disable=unused-argument
def close_db(conn, e: Exception = None):
    """
    close db - set to on context teardown
    :param conn: The postgresql database connection
    :param e: Exceptions passed here by flask (not used currently)
    :return:
    """
    after_error = False
    if e is not None and isinstance(e, psycopg2.DatabaseError):
        after_error = True
        logger.warn("Closing connection because of error cd")

    if conn is not None:
        try:
            if after_error:
                conn.rollback()
        except psycopg2.DatabaseError as err:
            pg_error_logger(logger, err, "Error closing connection after shutdown.")
        else:
            if after_error:
                logger.info("Successfully rolled back and shutdown after error.")
        finally:
            try:
                conn.close()
            except psycopg2.DatabaseError as err:
                pg_error_logger(logger, err, "Error closing db connection.")
            else:
                logger.debug("Shut down connection.")
