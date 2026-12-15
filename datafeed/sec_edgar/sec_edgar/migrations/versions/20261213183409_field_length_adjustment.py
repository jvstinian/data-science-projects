"""Field length adjustment

Revision ID: f7a2c1b438fd
Revises: 553d7c5a5903
Create Date: 2026-12-13 18:34:09.925824+00:00

"""
from alembic import op
import sqlalchemy as sa


# revision identifiers, used by Alembic.
revision = 'f7a2c1b438fd'
down_revision = '553d7c5a5903'
branch_labels = None
depends_on = None


def upgrade():
    op.execute(
        """
    ALTER TABLE filings ALTER COLUMN "filmNumber" TYPE VARCHAR(512);
    ALTER TABLE filings ALTER COLUMN items TYPE VARCHAR(128);
        """
    )


def downgrade():
    pass
