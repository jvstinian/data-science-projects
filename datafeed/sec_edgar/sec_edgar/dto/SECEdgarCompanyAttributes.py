from sqlalchemy.ext.declarative import declarative_base
from sqlalchemy import Column, Boolean, Text, String, Numeric, SmallInteger, Integer, BigInteger, Date, DateTime, func
from sqlalchemy.types import ARRAY, CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base

import uuid


class SECEdgarCompanyAttributes(Base):
    __tablename__ = "company_attributes"

    jobId = Column(UUID(as_uuid=True), default=uuid.uuid4, primary_key=True)
    createdAt = Column(DateTime, default=func.now())

    cik                = Column(BigInteger  , primary_key=True)
    entityType         = Column(String(32)  , nullable=False)
    sic                = Column(SmallInteger, nullable=True)
    sicDescription     = Column(String(256) , nullable=False)
    ownerOrg           = Column(String(32)  , nullable=False)
    insdr_trans_owner  = Column(Boolean     , nullable=False)
    insdr_trans_issuer = Column(Boolean     , nullable=False)
    name               = Column(String(256) , nullable=False)

    category           = Column(String(256) , nullable=False)
    fiscalYearEnd      = Column(CHAR(4)     , nullable=True)
    
    state_incorp       = Column(CHAR(2)     , nullable=False)
    state_incorp_desc  = Column(String(128) , nullable=False)

    # tickers: ['GOOGL', 'GOOG', 'GOOGM', 'GOOGN']
    # exchanges: ['Nasdaq', 'Nasdaq', 'Nasdaq', 'Nasdaq']
    # ein: 611767919
    # lei: None
    # description: 
    # website: 
    # investorWebsite: 

    # def __repr__(self):
    #     return (
    #         "<SECEdgarCompanyAttributes("
    #         f"id='{self.id}',"
    #         f"createdAt='{self.createdAt}',"
    #         f"systemId='{self.systemId}',"
    #         f"systemType='{self.systemType}',"
    #         f"lastEditedDate='{self.lastEditedDate}',"
    #         f"states='{self.states}',"
    #         "...)>"
    #     )

    @classmethod
    def from_dict(cls, job_id: uuid.UUID, data: dict):
        if len(data["stateOfIncorporation"]) > 2:
            # TODO: Log
            print(f"cik: {data['cik']} - stateOfIncorporation {data['stateOfIncorporation']} is too long")
        if len(data["stateOfIncorporationDescription"]) > 128:
            # TODO: Log
            print(f"cik: {data['cik']} - stateOfIncorporationDescription {data['stateOfIncorporationDescription']} is too long")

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
        }
        adj_data = { k: data[key_map[k]] for k in key_map }

        adj_data["cik"] = int(data["cik"].lstrip("0"))
        adj_data["sic"] = int(data["sic"]) if data["sic"] != "" else None

        return cls(jobId=job_id, **adj_data)
