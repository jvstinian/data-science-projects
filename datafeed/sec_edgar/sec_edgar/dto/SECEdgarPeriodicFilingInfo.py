from sec_edgar.config import ENVIRONMENT
from sec_edgar.logs import get_level_from_environment, setup_logging, get_logger
from sqlalchemy import Column, Text, String, Numeric, SmallInteger, BigInteger, Date, DateTime, func, ForeignKey, ForeignKeyConstraint
from sqlalchemy.types import ARRAY, CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany

import uuid
from copy import deepcopy
from datetime import date


logger = get_logger("sec-edgar-dto-periodic-filing-info")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

class SECEdgarPeriodicFilingInfo(Base):
    __tablename__ = "periodic_filing_info"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    cik   = Column(BigInteger  , primary_key=True)
    accn  = Column(CHAR(20)    , primary_key=True)
    form  = Column(String(32)  , nullable=False)
    filed = Column(Date        , nullable=False)
    fy    = Column(SmallInteger, nullable=True)
    fp    = Column(String(2)   , nullable=False)

    __table_args__ = (
        ForeignKeyConstraint(
            ["cik"],
            ["companies.cik"],
            name="periodic_filing_info_cik_fkey"
        ),
    )

    def __repr__(self):
        return (
            "<SECEdgarPeriodicFilingInfo("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"cik='{self.cik}',"
            f"accn='{self.accn}',"
            f"fy='{self.fy}',"
            f"fp='{self.fp}'"
            ")>"
        )

    @classmethod
    def from_dict(cls, job_id: uuid.UUID, cik: int, pfinfo: dict):
        adjpfinfo = deepcopy(pfinfo)
        adjpfinfo["filed"] = date.fromisoformat(pfinfo["filed"])
        adjpfinfo["fy"] = int(pfinfo["fy"])
        if (adjpfinfo["fy"] < -32768) or (adjpfinfo["fy"] > 32767):
            fy = adjpfinfo["fy"]
            logger.error(f"Got unexpectedly large fiscal year value {fy}, setting to -9999")
            adjpfinfo["fy"] = -9999

        return cls(
            jobId=job_id,
            cik=cik,
            **adjpfinfo
        )
