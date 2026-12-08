from sqlalchemy.ext.declarative import declarative_base
from sqlalchemy import Column, String, BigInteger, DateTime, func
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base

import uuid


class SECEdgarCompany(Base):
    __tablename__ = "companies"

    jobId = Column(UUID(as_uuid=True), primary_key=True)
    createdAt = Column(DateTime, default=func.now())

    cik                = Column(BigInteger  , primary_key=True)
    name               = Column(String(256) , nullable=False)
    # website            = Column(String(1024), nullable=False)

    def __repr__(self):
        return (
            "<SECEdgarCompany("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"cik='{self.cik}',"
            f"name='{self.name}',"
            "...)>"
        )
