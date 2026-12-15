from sec_edgar.config import ENVIRONMENT
from sec_edgar.logs import get_level_from_environment, setup_logging, get_logger
from sqlalchemy.ext.declarative import declarative_base
from sqlalchemy import Column, String, Integer, BigInteger, Boolean, DateTime, func, ForeignKeyConstraint
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany

import uuid


logger = get_logger("sec-edgar-dto-ticker")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

class SECEdgarTicker(Base):
    __tablename__ = "tickers"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    # We just use an auto-incrementing counter as the primary key
    ticker_id = Column(Integer   , primary_key=True)
    cik       = Column(BigInteger, nullable=False, index=True)
    ticker    = Column(String(16), nullable=False)
    exchange  = Column(String(16), nullable=False)
    active    = Column(Boolean   , default=True, nullable=False)

    __table_args__ = (
        ForeignKeyConstraint(
            ["cik"],
            ["companies.cik"],
            name="tickers_cik_fkey"
        ),
    )

    def __repr__(self):
        return (
            "<SECEdgarTicker("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"cik='{self.cik}',"
            f"ticker='{self.ticker}',"
            f"exchange='{self.exchange}',"
            f"active='{self.active}',"
            "...)>"
        )
    
    @classmethod
    def from_lists(cls, job_id: uuid.UUID, cik: int, exchanges: list, tickers: list):
        ticker_records = []
        for ex, tk in zip(exchanges, tickers):
            if ex is None:
                logger.warn(f"Got null-value for exchange for CIK {cik} (ticker {tk}), skipping...")
                continue

            ticker_records.append(
                cls(jobId=job_id, cik=cik, ticker=tk, exchange=ex)
            )
        return ticker_records
