"""Adding ticker table.

Revision ID: 553d7c5a5903
Revises: 49964befe4b8
Create Date: 2026-12-08 18:11:42.400532+00:00

"""
from alembic import op
import sqlalchemy as sa


# revision identifiers, used by Alembic.
revision = '553d7c5a5903'
down_revision = '49964befe4b8'
branch_labels = None
depends_on = None


def upgrade():
    op.execute(
        """
    CREATE TABLE tickers (
        "jobId" UUID NOT NULL, 
        "createdAt" TIMESTAMP WITHOUT TIME ZONE, 
        ticker_id SERIAL NOT NULL, 
        cik BIGINT NOT NULL, 
        ticker VARCHAR(16) NOT NULL, 
        exchange VARCHAR(16) NOT NULL, 
        active BOOLEAN NOT NULL, 
        PRIMARY KEY (ticker_id), 
        CONSTRAINT tickers_cik_fkey FOREIGN KEY(cik) REFERENCES companies (cik)
    );
    CREATE INDEX ix_tickers_cik ON tickers (cik)
        """
    )


def downgrade():
    pass
    op.execute(
        """
    -- ALTER TABLE tickers DROP INDEX ix_tickers_cik;
    ALTER TABLE tickers DROP CONSTRAINT tickers_cik_fkey;
    DROP TABLE tickers;
        """
    )
