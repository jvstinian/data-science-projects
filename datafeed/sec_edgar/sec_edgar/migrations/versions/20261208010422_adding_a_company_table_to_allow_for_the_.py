"""Adding a company table to allow for the cik to be used as a stand-alone foreign key.

Revision ID: a89bc54e7cbd
Revises: 49964befe4b8
Create Date: 2026-12-08 01:04:22.340025+00:00

"""
from alembic import op
import sqlalchemy as sa


# revision identifiers, used by Alembic.
revision = 'a89bc54e7cbd'
down_revision = '49964befe4b8'
branch_labels = None
depends_on = None


def upgrade():
    op.execute(
        """
    CREATE TABLE companies (
        "jobId" UUID NOT NULL, 
        "createdAt" TIMESTAMP WITHOUT TIME ZONE, 
        cik BIGINT NOT NULL, 
        name VARCHAR(256) NOT NULL, 
        -- website VARCHAR(1024) NOT NULL, 
        PRIMARY KEY ("jobId", cik)
    );
        """
    )


def downgrade():
    op.execute(
        """
    DROP TABLE companies;
        """
    )
