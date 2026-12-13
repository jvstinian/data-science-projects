from sqlalchemy import Column, String, Integer, BigInteger, Date, DateTime, func, ForeignKey, ForeignKeyConstraint
from sqlalchemy.types import CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany

import uuid
from datetime import date


class SECEdgarReportedValuesStock(Base):
    __tablename__ = "reported_values_stock"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    cik       = Column(BigInteger, primary_key=True)
    accn      = Column(CHAR(20)  , primary_key=True)
    report_id = Column(Integer   , primary_key=True)
    metric_id = Column(Integer   , primary_key=True)
    unit_id   = Column(Integer   , primary_key=True)
    end       = Column(Date      , primary_key=True)
    val       = Column(BigInteger, nullable=False)

    __table_args__ = (
        ForeignKeyConstraint(
            ["cik"],
            ["companies.cik"],
            name="reported_values_stock_cik_fkey"
        ),
    )

    def __repr__(self):
        return (
            "<SECEdgarReportedValuesStock("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"cik='{self.cik}',"
            f"accn='{self.accn}',"
            f"report_id='{self.report_id}',"
            f"metric_id='{self.metric_id}',"
            f"unit_id='{self.unit_id}',"
            f"end='{self.end}',"
            f"val='{self.val}'"
            ")>"
        )

    @classmethod
    def from_dict(cls, job_id: uuid.UUID, cik: int, report_id: int, metric_id: int, unit_id: int, valinfo: dict):
        adjvalinfo = valinfo
        adjvalinfo["val"] = int(valinfo["val"])
        adjvalinfo["end"] = date.fromisoformat(valinfo["end"])

        return cls(
            jobId=job_id,
            cik=cik,
            report_id=report_id,
            metric_id=metric_id,
            unit_id=unit_id,
            **adjvalinfo
        )
