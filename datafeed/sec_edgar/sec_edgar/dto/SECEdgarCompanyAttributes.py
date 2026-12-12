from sec_edgar.config import ENVIRONMENT
from sec_edgar.logs import get_level_from_environment, setup_logging, get_logger
from sqlalchemy.ext.declarative import declarative_base
from sqlalchemy import Column, Boolean, Text, String, Numeric, SmallInteger, Integer, BigInteger, Date, DateTime, func
from sqlalchemy.types import ARRAY, CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base

import uuid


logger = get_logger("sec-edgar-dto-company-attributes")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

class SECEdgarCompanyAttributes(Base):
    __tablename__ = "company_attributes"

    jobId = Column(UUID(as_uuid=True), default=uuid.uuid4, primary_key=True)
    createdAt = Column(DateTime, default=func.now())

    cik                = Column(BigInteger  , primary_key=True)
    entityType         = Column(String(32)  , nullable=False)
    sic                = Column(SmallInteger, nullable=True)
    sicDescription     = Column(String(256) , nullable=False)
    ownerOrg           = Column(String(64)  , nullable=True)
    insdr_trans_owner  = Column(Boolean     , nullable=False)
    insdr_trans_issuer = Column(Boolean     , nullable=False)
    name               = Column(String(256) , nullable=False)

    category           = Column(String(256) , nullable=False)
    fiscalYearEnd      = Column(CHAR(4)     , nullable=True)
    
    state_incorp       = Column(CHAR(2)     , nullable=False)
    state_incorp_desc  = Column(String(128) , nullable=False)
    ein                = Column(String(16)  , nullable=True)

    active             = Column(Boolean     , default=True, nullable=False)

    # Other fields not included:
    # * lei
    # * description
    # * website
    # * investorWebsite
    # 
    # I've looked at the data, and lei appears to be rarely populated.
    # description, website, and investorWebsite appear to never be populated.

    def __repr__(self):
        return (
            "<SECEdgarCompanyAttributes("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"cik='{self.cik}',"
            f"name='{self.name}',"
            f"entityType='{self.entityType}',"
            f"sic='{self.sic}',"
            f"category='{self.category}',"
            f"fiscalYearEnd='{self.fiscalYearEnd}',"
            "...)>"
        )

    @classmethod
    def from_dict(cls, job_id: uuid.UUID, data: dict):
        if len(data["stateOfIncorporation"]) > 2:
            cik = data['cik']
            soc = data['stateOfIncorporation']
            logger.error("stateOfIncorporation {soc} for cik {cik} is more than 2 characters")
        if len(data["stateOfIncorporationDescription"]) > 128:
            cik = data['cik']
            socdesc = data['stateOfIncorporationDescription']
            logger.error("stateOfIncorporationDescription {socdesc} for cik {cik} is more than 128 characters")

        key_map = {
            "cik": "cik",
            "entityType": "entityType",
            "sic": "sic",
            "sicDescription": "sicDescription",
            "ownerOrg": "ownerOrg",
            "insdr_trans_owner": "insiderTransactionForOwnerExists",
            "insdr_trans_issuer": "insiderTransactionForIssuerExists",
            "name": "name",
            "category": "category",
            "fiscalYearEnd": "fiscalYearEnd",
            "state_incorp": "stateOfIncorporation",
            "state_incorp_desc": "stateOfIncorporationDescription",
            "ein": "ein",
        }
        adj_data = { k: data[key_map[k]] for k in key_map }

        adj_data["cik"] = int(data["cik"].lstrip("0"))
        # adj_data["ein"] = int(data["ein"]) if data["ein"] != "" else None
        adj_data["sic"] = int(data["sic"]) if data["sic"] != "" else None

        return cls(jobId=job_id, **adj_data)
