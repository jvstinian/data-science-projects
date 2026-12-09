from sqlalchemy import Column, Text, String, Numeric, Integer, BigInteger, Date, DateTime, func, ForeignKey, ForeignKeyConstraint
from sqlalchemy.types import ARRAY, CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany

import uuid


class SECEdgarFiling(Base):
    __tablename__ = "filings"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    # NOTE (JS): I've found an instance of an accession number for two ciks.
    #            For this reason I've added cik to the primary key.
    cik = Column(BigInteger, primary_key=True)

    accessionNumber    = Column(CHAR(20)  , primary_key=True)
    filingDate         = Column(Date      , nullable=False)
    reportDate         = Column(Date      , nullable=True)
    acceptanceDateTime = Column(DateTime  , nullable=False)
    act                = Column(String(16), nullable=True)
    form               = Column(String(32), nullable=False)
    fileNumber         = Column(String(12) , nullable=True)
    filmNumber         = Column(BigInteger, nullable=True)
    items              = Column(String(64), nullable=True)
    core_type          = Column(String(32), nullable=False)
    size               = Column(BigInteger, nullable=True)

    __table_args__ = (
        ForeignKeyConstraint(
            ["cik"],
            ["company_attributes.cik"],
            name="filings_cik_fkey"
        ),
    )

    # isXBRL                     int64
    # isInlineXBRL               int64
    # isXBRLNumeric            float64
    # primaryDocument              str
    # primaryDocDescription        str

    #     accessionNumber    filingDate    reportDate    acceptanceDateTime    act    form    fileNumber    filmNumber    items    core_type    size    isXBRL    isInlineXBRL    isXBRLNumeric    primaryDocument    primaryDocDescription
    # 0    0001921094-26-001121    2026-10-29        2026-10-29T20:17:01.000Z    33    144    001-37580    261502049        144    6056    0    0    0.0    xsl144X01/primary_doc.xml    
    # 1    0001652044-26-000084    2026-10-29    2026-09-30    2026-10-29T00:29:06.000Z    34    10-Q    001-37580    261497085        XBRL    15294960    1    1    1.0    goog-20260930.htm    10-Q
    # 2    0001652044-26-000080    2026-10-28    2026-10-28    2026-10-28T20:01:33.000Z    34    8-K    001-37580    261495664    2.02,9.01    XBRL    814625    1    1    0.0    goog-20261028.htm    8-K
    # 3    0001193125-26-434846    2026-10-27    2026-10-25    2026-10-28T01:35:07.000Z        4                4    31554    0    0    0.0    xslF345X06/ownership.xml    4
    # 4    0001193125-26-434841    2026-10-27    2026-10-25    2026-10-28T01:32:36.000Z        4                4    11218    0    0    0.0    xslF345X06/ownership.xml    4
    
    # counties = Column(Text, default=None)
    # femaCommunity = Column(ARRAY(Text), default=[])
    # designFrequency = Column(Numeric, default=None)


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
            # "isXBRL",
            # "isInlineXBRL",
            # "isXBRLNumeric",
            # "primaryDocument",
            # "primaryDocDescription"
        ]
        zippedfilings = zip(
            *[recentfilings[fld] for fld in filing_fields]
        )
        adjfilings = [
            dict(zip(filing_fields, list(zfiling))) for zfiling in zippedfilings
        ]
        for d in adjfilings:
            if d["reportDate"] == "":
                d["reportDate"] = None
            for k in ["filmNumber", "items", "size"]:
                if d[k] == "":
                    d[k] = None
            if len(d["fileNumber"]) > 10:
                # TODO: address or properly log
                fileNumber = d["fileNumber"]
                print(f"Got file number {fileNumber} of length {len(fileNumber)}")

        filings = [
            cls(
                jobId=job_id,
                cik=cik,
                **adjfiling
            )
            for adjfiling in adjfilings
        ]
        return filings
