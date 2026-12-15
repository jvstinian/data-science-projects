from sqlalchemy import Column, String, Integer, BigInteger, DateTime, func, ForeignKey, ForeignKeyConstraint
from sqlalchemy.types import CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany

import uuid


class SECEdgarReportedValuesErrors(Base):
    __tablename__ = "reported_values_errors"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    error_id   = Column(Integer    , primary_key=True)
    cik        = Column(BigInteger , nullable=False)
    accn       = Column(CHAR(20)   , nullable=False)
    report_id  = Column(Integer    , nullable=False)
    metric_id  = Column(Integer    , nullable=False)
    unit_id    = Column(Integer    , nullable=False)
    error_desc = Column(String(512), nullable=False)

    __table_args__ = (
        ForeignKeyConstraint(
            ["cik"],
            ["companies.cik"],
            name="reported_values_errors_cik_fkey"
        ),
    )

    def __repr__(self):
        return (
            "<SECEdgarReportedValuesErrors("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"error_id='{self.error_id}',"
            f"cik='{self.cik}',"
            f"accn='{self.accn}',"
            f"report_id='{self.report_id}',"
            f"metric_id='{self.metric_id}',"
            f"unit_id='{self.unit_id}',"
            f"error_desc='{self.error_desc}',"
            ")>"
        )

    # @classmethod
    # def from_dict(cls, job_id: uuid.UUID, cik: int, report_id: int, metric_id: int, unit_id: int, error_desc: str, valinfo: dict):
    #     return cls(
    #         jobId=job_id,
    #         cik=cik,
    #         accn=valinfo["accn"],
    #         report_id=report_id,
    #         metric_id=metric_id,
    #         unit_id=unit_id,
    #         desc=error_desc,
    #     )

