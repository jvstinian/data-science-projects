from sec_edgar.config import ENVIRONMENT
from sec_edgar.logs import get_level_from_environment, setup_logging, get_logger
from sqlalchemy import Column, String, Boolean, Integer, BigInteger, Date, DateTime, func, ForeignKey, ForeignKeyConstraint
from sqlalchemy.types import CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany

import uuid
from datetime import date


logger = get_logger("sec-edgar-dto-filing")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

class SECEdgarFiling(Base):
    __tablename__ = "filings"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    # NOTE (JS): I've found an instance of an accession number for two ciks.
    #            For this reason I've added cik to the primary key.
    cik                   = Column(BigInteger , primary_key=True)
    accessionNumber       = Column(CHAR(20)   , primary_key=True)
    filingDate            = Column(Date       , nullable=False)
    reportDate            = Column(Date       , nullable=True)
    acceptanceDateTime    = Column(DateTime   , nullable=False)
    act                   = Column(String(16) , nullable=True)
    form                  = Column(String(32) , nullable=False)
    fileNumber            = Column(String(512), nullable=True)
    filmNumber            = Column(String(512), nullable=True)
    items                 = Column(String(128), nullable=True)
    core_type             = Column(String(32) , nullable=True)
    size                  = Column(BigInteger , nullable=True)
    isXBRL                = Column(Boolean    , nullable=False)
    isInlineXBRL          = Column(Boolean    , nullable=False)
    isXBRLNumeric         = Column(Boolean    , nullable=True)
    primaryDocument       = Column(String(128), nullable=False)
    primaryDocDescription = Column(String(128), nullable=False)

    __table_args__ = (
        ForeignKeyConstraint(
            ["cik"],
            ["companies.cik"],
            name="filings_cik_fkey"
        ),
    )

    def __repr__(self):
        return (
            "<SECEdgarFiling("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"accessionNumber='{self.accessionNumber}',"
            f"filingDate='{self.filingDate}',"
            f"form='{self.form}',"
            "...)>"
        )

    @classmethod
    def from_dict_list(cls, job_id: uuid.UUID, cik: int, recentfilings: dict):
        # key_map = {
        #     "accessionNumber": "accessionNumber",
        #     "filingDate": "filingDate",
        #     "reportDate": "reportDate",
        #     "acceptanceDateTime": "acceptanceDateTime",
        #     "act": "act",
        #     "form": "form",
        #     "fileNumber": "fileNumber",
        #     "filmNumber": "filmNumber",
        #     "items": "items",
        #     "core_type": "core_type",
        #     "size": "size",
        # }
        filing_fields = [
            "accessionNumber",
            "filingDate",
            "reportDate",
            "acceptanceDateTime",
            "act",
            "form",
            "fileNumber",
            "filmNumber",
            "items",
            "core_type",
            "size",
            "isXBRL",
            "isInlineXBRL",
            "isXBRLNumeric",
            "primaryDocument",
            "primaryDocDescription"
        ]
        zippedfilings = zip(
            *[recentfilings[fld] for fld in filing_fields]
        )
        adjfilings = [
            dict(zip(filing_fields, list(zfiling))) for zfiling in zippedfilings
        ]
        for d in adjfilings:
            d["filingDate"] = date.fromisoformat(d["filingDate"])

            if d["reportDate"] == "":
                d["reportDate"] = None
            else:
                d["reportDate"] = date.fromisoformat(d["reportDate"])
            # if k in ["items", "filmNumber"]:
            #     if d[k] == "":
            #         d[k] = None

            if d["size"] == "":
                d["size"] = None
            # else:
            #     try:
            #         d[k] = int(d[k])
            #     except (ValueError, TypeError):
            #         logger.error(f"For CIK {cik}, the value {d[k]} for key {k} is not an integer")
            #         d[k] = None

            if d["isXBRLNumeric"] == "":
                d["isXBRLNumeric"] = None
            else:
                d["isXBRLNumeric"] = bool(d["isXBRLNumeric"])

            for k in ["isXBRL", "isInlineXBRL"]:
                # We coerce from the integer value to boolean
                d[k] = bool(d[k])

            if len(d["form"]) > 32:
                form = d["form"]
                logger.error(f"Got form {form} of length {len(form)} which exceeds length 32")

            if len(d["fileNumber"]) > 512:
                fileNumber = d["fileNumber"]
                logger.error(f"Got file number {fileNumber} of length {len(fileNumber)} which exceeds length 512")

            if d["core_type"] is not None and (len(d["core_type"]) > 32):
                core_type = d["core_type"]
                logger.error(f"Got core_type {core_type} of length {len(core_type)} which exceeds length 32")

            if d["filmNumber"] is not None and (len(d["filmNumber"]) > 512):
                filmNumber = d["filmNumber"]
                logger.error(f"Got filmNumber {filmNumber} of length {len(filmNumber)} which exceeds length 512")

            if d["items"] is not None and (len(d["items"]) > 128):
                items = d["items"]
                logger.error(f"Got items {items} of length {len(items)} which exceeds length 128")

        filings = [
            cls(
                jobId=job_id,
                cik=cik,
                **adjfiling
            )
            for adjfiling in adjfilings
        ]
        return filings
