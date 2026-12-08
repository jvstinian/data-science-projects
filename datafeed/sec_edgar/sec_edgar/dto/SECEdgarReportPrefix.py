from sqlalchemy import Column, Text, String, Numeric, Integer, DateTime, func, Identity
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base

import uuid


class SECEdgarReportPrefix(Base):
    __tablename__ = "report_prefixes"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    report_id    = Column(Integer, Identity(start=10, increment=1), primary_key=True)
    reportprefix = Column(String(16))

    def __repr__(self):
        return (
            "<SECEdgarReportPrefix("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"report_id='{self.report_id}',"
            f"reportprefix='{self.reportprefix}',"
            "...)>"
        )

    # @classmethod
    # def from_dict(cls, job_id: uuid.UUID, cik: int, accninfo: dict):
    #     return cls(
    #         jobId=job_id,
    #         cik=cik,
    #         **adjfiling
    #     )

