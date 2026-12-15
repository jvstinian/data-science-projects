"""Table for recording errors with reported values.

Revision ID: 368366bed7c5
Revises: 817dbbb2611c
Create Date: 2026-12-15 14:03:24.381086+00:00

"""
from alembic import op
import sqlalchemy as sa


# revision identifiers, used by Alembic.
revision = '368366bed7c5'
down_revision = '817dbbb2611c'
branch_labels = None
depends_on = None


def upgrade():
    op.execute(
        """
    CREATE TABLE reported_values_errors (
            "jobId" UUID NOT NULL, 
            "createdAt" TIMESTAMP WITHOUT TIME ZONE, 
            error_id SERIAL NOT NULL,
            cik BIGINT, 
            accn CHAR(20) NOT NULL, 
            report_id INTEGER NOT NULL, 
            metric_id INTEGER NOT NULL, 
            unit_id INTEGER NOT NULL, 
            error_desc VARCHAR(512) NOT NULL, 
            PRIMARY KEY (error_id),
            CONSTRAINT reported_values_errors_cik_fkey FOREIGN KEY(cik) REFERENCES companies (cik)
    )
        """
    )


def downgrade():
    op.execute(
        """
    DROP TABLE reported_values_errors;
        """
    )

