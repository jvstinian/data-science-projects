from sqlalchemy.ext.declarative import declarative_base
from sqlalchemy import Column, DateTime, func
from sqlalchemy.dialects.postgresql import UUID

import uuid

Base = declarative_base()


class SECEdgarJobId(Base):
    __tablename__ = "job_ids"

    job_id = Column(UUID(as_uuid=True), primary_key=True, default=uuid.uuid4, unique=True)
    created_at = Column(DateTime, default=func.now())

    def __repr__(self):
        return f"<SECEdgarJobId(job_id='{self.job_id}', created_at='{self.created_at}')>"
