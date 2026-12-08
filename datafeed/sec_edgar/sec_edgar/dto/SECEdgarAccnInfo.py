from sqlalchemy import Column, Text, String, Numeric, SmallInteger, BigInteger, Date, DateTime, func, ForeignKey, ForeignKeyConstraint
from sqlalchemy.types import ARRAY, CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompanyAttributes import SECEdgarCompanyAttributes

import uuid
from copy import deepcopy
from datetime import date


class SECEdgarAccnInfo(Base):
    __tablename__ = "accninfo"

    jobId = Column(UUID(as_uuid=True), default=uuid.uuid4, primary_key=True)
    createdAt = Column(DateTime, default=func.now())

    cik = Column(BigInteger)

    accn  = Column(CHAR(20)    , primary_key=True)
    form  = Column(String(32)  , nullable=False)
    filed = Column(Date        , nullable=False)
    fy    = Column(SmallInteger, nullable=True)
    fp    = Column(String(2)   , nullable=False)

    __table_args__ = (
        ForeignKeyConstraint(
            ["jobId", "cik"],
            ["company_attributes.jobId", "company_attributes.cik"],
            name="accninfo_jobId_cik_fkey"
        ),
    )

    def __repr__(self):
        return (
            "<SECEdgarAccnInfo("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"cik='{self.cik}',"
            f"accn='{self.accn}',"
            f"fy='{self.fy}',"
            f"fp='{self.fp}'"
            ")>"
        )

    @classmethod
    def from_dict(cls, job_id: uuid.UUID, cik: int, accninfo: dict):
        adjaccninfo = deepcopy(accninfo)
        adjaccninfo["filed"] = date.fromisoformat(accninfo["filed"])
        adjaccninfo["fy"] = int(accninfo["fy"])

        return cls(
            jobId=job_id,
            cik=cik,
            **adjaccninfo
        )
