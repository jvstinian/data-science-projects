from sqlalchemy.ext.declarative import declarative_base
from sqlalchemy import Column, String, Integer, Double, Date, DateTime, func
from sqlalchemy.dialects.postgresql import UUID

import uuid


Base = declarative_base()


class YieldCurve(Base):
    __tablename__ = "treasury_yield_curve"

    job_id = Column(UUID(as_uuid=True), nullable=False)
    created_at = Column(DateTime, default=func.now())

    record_id = Column(Integer, nullable=True)
    curve_date = Column(Date, nullable=False, primary_key=True)
    rate_id = Column(String(32), primary_key=True)
    rate = Column(Double, nullable=False)

    def __repr__(self):
        return (
            "<YieldCurve("
            f"job_id='{self.job_id}',"
            f"created_at='{self.created_at}',"
            f"record_id='{self.record_id}',"
            f"curve_date='{self.curve_date}',"
            f"rate_id='{self.rate_id}',"
            f"rate='{self.rate}',"
            ")>"
        )
