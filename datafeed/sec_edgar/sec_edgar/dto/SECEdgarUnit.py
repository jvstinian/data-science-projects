from sqlalchemy import Column, Text, String, Numeric, Integer, DateTime, func, Identity
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base

import uuid


class SECEdgarUnit(Base):
    __tablename__ = "units"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    unit_id    = Column(Integer, Identity(start=10, increment=1), primary_key=True)
    unit       = Column(String(16))

    def __repr__(self):
        return (
            "<SECEdgarUnit("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"unit_id='{self.unit_id}',"
            f"unit='{self.unit}',"
            "...)>"
        )

    # @classmethod
    # def from_dict(cls, job_id: uuid.UUID, cik: int, accninfo: dict):
    #     return cls(
    #         jobId=job_id,
    #         cik=cik,
    #         **adjfiling
    #     )


