"""Introducing numeric type for values.

Revision ID: 817dbbb2611c
Revises: f7a2c1b438fd
Create Date: 2026-12-14 21:12:46.474312+00:00

"""
from alembic import op
import sqlalchemy as sa


# revision identifiers, used by Alembic.
revision = '817dbbb2611c'
down_revision = 'f7a2c1b438fd'
branch_labels = None
depends_on = None


def upgrade():
    op.execute(
        """
    ALTER TABLE reported_values_flow ALTER COLUMN val TYPE NUMERIC(24, 4);
    ALTER TABLE reported_values_stock ALTER COLUMN val TYPE NUMERIC(24, 4);
        """
    )


def downgrade():
    pass
