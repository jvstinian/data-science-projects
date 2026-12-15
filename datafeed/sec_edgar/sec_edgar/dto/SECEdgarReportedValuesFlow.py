from sec_edgar.config import ENVIRONMENT
from sec_edgar.logs import get_level_from_environment, setup_logging, get_logger
from sqlalchemy import Column, String, Integer, BigInteger, Date, DateTime, func, ForeignKeyConstraint
from sqlalchemy.types import CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany

import uuid
from datetime import date


logger = get_logger("sec-edgar-dto-reported-values-flow")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

class SECEdgarReportedValuesFlow(Base):
    __tablename__ = "reported_values_flow"

    jobId = Column(UUID(as_uuid=True), nullable=False)
    createdAt = Column(DateTime, default=func.now())

    cik       = Column(BigInteger, primary_key=True)
    accn      = Column(CHAR(20)  , primary_key=True)
    report_id = Column(Integer   , primary_key=True)
    metric_id = Column(Integer   , primary_key=True)
    unit_id   = Column(Integer   , primary_key=True)
    start     = Column(Date      , primary_key=True)
    end       = Column(Date      , primary_key=True)
    val       = Column(BigInteger, nullable=False)

    __table_args__ = (
        ForeignKeyConstraint(
            ["cik"],
            ["companies.cik"],
            name="reported_values_flow_cik_fkey"
        ),
    )

    def __repr__(self):
        return (
            "<SECEdgarReportedValuesFlow("
            f"jobId='{self.jobId}',"
            f"createdAt='{self.createdAt}',"
            f"cik='{self.cik}',"
            f"accn='{self.accn}',"
            f"report_id='{self.report_id}',"
            f"metric_id='{self.metric_id}',"
            f"unit_id='{self.unit_id}',"
            f"start='{self.start}',"
            f"end='{self.end}',"
            f"val='{self.val}'"
            ")>"
        )

    @staticmethod
    def validate_val(cik: int, report_id: int, metric_id: int, unit_id: int, valinfo: dict):
        val = int(valinfo["val"])
        if (val < (-2**63)) or (val > (2**63 - 1)):
            accn = valinfo["accn"]
            logger.error(f"Value {val} for CIK {cik}, accn {accn}, report ID {report_id}, metric ID {metric_id}, and unit ID {unit_id} can not be represented with a BigInteger")
            return False
        return True

    @classmethod
    def from_dict(cls, job_id: uuid.UUID, cik: int, report_id: int, metric_id: int, unit_id: int, valinfo: dict):
        adjvalinfo = valinfo
        # adjvalinfo["val"] = int(valinfo["val"])
        adjvalinfo["start"] = date.fromisoformat(valinfo["start"])
        adjvalinfo["end"] = date.fromisoformat(valinfo["end"])

        # val = int(adjvalinfo["val"])
        # if (val < (-2**63)) or (val > (2**63 - 1)):
        #     accn = adjvalinfo["accn"]
        #     logger.error(f"Value {val} for CIK {cik}, accn {accn}, report ID {report_id}, metric ID {metric_id}, and unit ID {unit_id} can not be represented with a BigInteger")

        return cls(
            jobId=job_id,
            cik=cik,
            report_id=report_id,
            metric_id=metric_id,
            unit_id=unit_id,
            **adjvalinfo
        )
