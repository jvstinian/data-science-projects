from sqlalchemy import Column, String, Integer, BigInteger, Date, DateTime, func, ForeignKey, ForeignKeyConstraint
from sqlalchemy.types import CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompanyAttributes import SECEdgarCompanyAttributes

import uuid
from datetime import date


class SECEdgarReportedValuesFlow(Base):
    __tablename__ = "reported_values_flow"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    cik = Column(BigInteger)

    accn         = Column(CHAR(20)  , primary_key=True)
    reportprefix = Column(String(16), primary_key=True)
    metric_id    = Column(Integer   , primary_key=True)
    unit         = Column(String(16), primary_key=True)
    start        = Column(Date      , primary_key=True)
    end          = Column(Date      , primary_key=True)
    val          = Column(BigInteger, nullable=False)

    __table_args__ = (
        ForeignKeyConstraint(
            ["jobId", "cik"],
            ["company_attributes.jobId", "company_attributes.cik"],
            name="reported_values_flow_jobId_cik_fkey"
        ),
    )

    # def __repr__(self):
    #     return (
    #         "<SECEdgarReportedValuesStock("
    #         f"jobId='{self.jobId}',"
    #         f"createdAt='{self.createdAt}',"
    #         f"cik='{self.cik}',"
    #         f"accn='{self.accn}',"
    #         f"fy='{self.fy}',"
    #         f"fp='{self.fp}'"
    #         ")>"
    #     )

    @classmethod
    def from_dict(cls, job_id: uuid.UUID, cik: int, reportprefix: str, metric_id: int, unit: str, valinfo: dict):
        if len(unit) > 16:
            print(f"Unit {unit} is too long")

        adjvalinfo = valinfo
        adjvalinfo["val"] = int(valinfo["val"])
        adjvalinfo["start"] = date.fromisoformat(valinfo["start"])
        adjvalinfo["end"] = date.fromisoformat(valinfo["end"])

        return cls(
            jobId=job_id,
            cik=cik,
            reportprefix=reportprefix,
            metric_id=metric_id,
            unit=unit,
            **adjvalinfo
        )
