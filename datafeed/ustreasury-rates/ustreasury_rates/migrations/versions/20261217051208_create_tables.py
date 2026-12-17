"""Create tables.

Revision ID: 0bcb2854df4c
Revises: 
Create Date: 2026-12-17 05:12:08.792026+00:00

"""
from alembic import op
import sqlalchemy as sa


# revision identifiers, used by Alembic.
revision = '0bcb2854df4c'
down_revision = None
branch_labels = None
depends_on = None


def upgrade():
    op.execute("""
    CREATE EXTENSION IF NOT EXISTS "pgcrypto";
        """)
    op.execute("""
    CREATE TABLE job_ids (
        job_id UUID NOT NULL, 
        created_at TIMESTAMP WITHOUT TIME ZONE, 
        PRIMARY KEY (job_id), 
        UNIQUE (job_id)
    )
    """)
    op.execute("""
    CREATE TABLE treasury_yield_curve (
        job_id UUID NOT NULL, 
        created_at TIMESTAMP WITHOUT TIME ZONE, 
        record_id INT, 
        curve_date DATE NOT NULL, 
        rate_id VARCHAR(32) NOT NULL, 
        rate DOUBLE PRECISION NOT NULL, 
        PRIMARY KEY (curve_date, rate_id)
    )
    """)


def downgrade():
    op.execute("""
    DROP TABLE treasury_yield_curve;
    DROP TABLE job_ids;
        """)
    op.execute("""
    DROP EXTENSION IF EXISTS "pgcrypto";
        """)
