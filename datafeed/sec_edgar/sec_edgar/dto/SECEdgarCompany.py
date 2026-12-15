from sqlalchemy.ext.declarative import declarative_base
from sqlalchemy import Column, String, BigInteger, DateTime, func
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base

import uuid


# This DTO is for creating a table to hold general company information.
# It isn't really necessary as it is a subset of SECEdgarCompanyAttributes.
# The purpose is to allow for cik to be used as a foreign key without requiring
# a composite involving jobId or some other field.
class SECEdgarCompany(Base):
    __tablename__ = "companies"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    cik                = Column(BigInteger  , primary_key=True)
    name               = Column(String(256) , nullable=False)

    def __repr__(self):
        return (
            "<SECEdgarCompany("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"cik='{self.cik}',"
            f"name='{self.name}',"
            "...)>"
        )
