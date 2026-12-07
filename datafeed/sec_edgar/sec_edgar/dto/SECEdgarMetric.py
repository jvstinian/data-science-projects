from sqlalchemy import Column, Text, String, Numeric, Integer, DateTime, func, Identity
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base

import uuid


class SECEdgarMetric(Base):
    __tablename__ = "metrics"

    jobId = Column(UUID(as_uuid=True), default=uuid.uuid4, primary_key=True)
    createdAt = Column(DateTime, default=func.now())

    metric_id   = Column(Integer, Identity(start=100, increment=1), primary_key=True)
    metric      = Column(String(256) , nullable=False)
    label       = Column(String(1024) , nullable=True)
    description = Column(String(4096), nullable=True)

    def __repr__(self):
        return (
            "<SECEdgarMetric("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"metric='{self.metric}',"
            "...)>"
        )

    # @classmethod
    # def from_dict(cls, job_id: uuid.UUID, cik: int, accninfo: dict):
    #     return cls(
    #         jobId=job_id,
    #         cik=cik,
    #         **adjfiling
    #     )
