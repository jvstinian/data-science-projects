"""Create job table

Revision ID: 66ebe10689e4
Revises: 
Create Date: 2026-11-30 16:10:17.567977+00:00

"""
from alembic import op
import sqlalchemy as sa


# revision identifiers, used by Alembic.
revision = '66ebe10689e4'
down_revision = None
branch_labels = None
depends_on = None


def upgrade():
    # conn = op.get_bind()
    op.execute(
        """
    CREATE EXTENSION IF NOT EXISTS "pgcrypto";
        """
    )
    op.execute(
        """
    CREATE TABLE job_ids (
            job_id UUID NOT NULL, 
            created_at TIMESTAMP WITHOUT TIME ZONE, 
            PRIMARY KEY (job_id), 
            UNIQUE (job_id)
    );
        """
    )
    op.execute(
        """
    CREATE TABLE company_attributes (
            "jobId" UUID NOT NULL, 
            "createdAt" TIMESTAMP WITHOUT TIME ZONE, 
            cik BIGINT NOT NULL, 
            "entityType" VARCHAR(32) NOT NULL, 
            sic SMALLINT, 
            "sicDescription" VARCHAR(256) NOT NULL, 
            "ownerOrg" VARCHAR(32) NOT NULL, 
            insdr_trans_owner BOOLEAN NOT NULL, 
            insdr_trans_issuer BOOLEAN NOT NULL, 
            name VARCHAR(256) NOT NULL, 
            category VARCHAR(256) NOT NULL, 
            "fiscalYearEnd" CHAR(4), 
            state_incorp CHAR(2) NOT NULL, 
            state_incorp_desc VARCHAR(128) NOT NULL, 
            ein BIGINT, 
            active BOOLEAN NOT NULL, 
            PRIMARY KEY ("jobId", cik)
    )
        """
    )

    op.execute(
        """
    CREATE TABLE companies (
        "jobId" UUID NOT NULL, 
        "createdAt" TIMESTAMP WITHOUT TIME ZONE, 
        cik BIGINT NOT NULL, 
        name VARCHAR(256) NOT NULL, 
        -- website VARCHAR(1024) NOT NULL, 
        PRIMARY KEY (cik)
    );
        """
    )

    op.execute(
        """
    CREATE TABLE filings (
        "jobId" UUID NOT NULL, 
        "createdAt" TIMESTAMP WITHOUT TIME ZONE, 
        cik BIGINT NOT NULL, 
        "accessionNumber" CHAR(20) NOT NULL, 
        "filingDate" DATE NOT NULL, 
        "reportDate" DATE, 
        "acceptanceDateTime" TIMESTAMP WITHOUT TIME ZONE NOT NULL, 
        act VARCHAR(16) NOT NULL, 
        form VARCHAR(32) NOT NULL, 
        "fileNumber" VARCHAR(12), 
        "filmNumber" BIGINT, 
        items VARCHAR(64), 
        core_type VARCHAR(32) NOT NULL, 
        size BIGINT, 
        "isXBRL" BOOLEAN NOT NULL, 
        "isInlineXBRL" BOOLEAN NOT NULL, 
        "isXBRLNumeric" BOOLEAN, 
        "primaryDocument" VARCHAR(128) NOT NULL, 
        "primaryDocDescription" VARCHAR(128) NOT NULL, 
        PRIMARY KEY (cik, "accessionNumber"),
        CONSTRAINT filings_cik_fkey FOREIGN KEY(cik) REFERENCES companies (cik)
    );
        """
    )


def downgrade():
    op.execute(
        """
    ALTER TABLE filings DROP CONSTRAINT filings_cik_fkey;
    DROP TABLE filings;
    
    DROP TABLE companies;

    DROP TABLE company_attributes;

    DROP TABLE job_ids;
        """
    )
    op.execute(
        """
    DROP EXTENSION IF EXISTS "pgcrypto";
        """
    )

