# sec_edgar/config.py
import os
from sqlalchemy.engine.url import URL


def fromenv(key, default=None, cast=None):
    val = os.environ.get(key, default)
    if cast is not None and val is not None:
        return cast(val)
    else:
        return val


PROJECT_NAME = "US Treasury yield curve data feed"

ENVIRONMENT = fromenv("ENVIRONMENT", default="development")
DB_HOST = fromenv("POSTGRES_HOST", default="localhost", cast=str)
DB_PORT = fromenv("POSTGRES_PORT", default="5432", cast=str)
DB_NAME = fromenv("POSTGRES_DB", default="ustreasury", cast=str)
DB_USER = fromenv("POSTGRES_USER", default="finadmin", cast=str)
DB_PASS = fromenv("POSTGRES_PASSWORD", default="p@ssw0rD", cast=str)
DB_SSL = fromenv("POSTGRES_SSL", default="prefer", cast=str)

POSTGRES_CONN_TIMEOUT = fromenv("POSTGRES_CONN_TIMEOUT", default=None, cast=int)
POSTGRES_CONN_MAX_IDLE = fromenv("POSTGRES_CONN_MAX_IDLE", default=None, cast=int)
POSTGRES_CONN_MAX_OPEN = fromenv("POSTGRES_CONN_MAX_OPEN", default=None, cast=int)
POSTGRES_CONN_MAX_LIFE = fromenv("POSTGRES_CONN_MAX_LIFE", default=None, cast=int)

TESTING = fromenv("TESTING", cast=bool, default=False)

SQLECHO = fromenv("SQLECHO", default=None, cast=bool)

DATABASE_URL: URL = URL(
    "postgresql+psycopg2", username=DB_USER, password=DB_PASS, host=DB_HOST, port=DB_PORT, database=DB_NAME, query={"sslmode": DB_SSL}
)

# TODO
# SEC Edgar API bulk data base URL
# EDGAR_XBRL_URL = "https://www.sec.gov/Archives/edgar/daily-index/xbrl"
# EDGAR_BULK_DATA_URL = "https://www.sec.gov/Archives/edgar/daily-index/bulkdata"
