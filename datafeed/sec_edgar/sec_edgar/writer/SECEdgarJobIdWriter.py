import uuid

from sec_edgar.dto.SECEdgarJobId import SECEdgarJobId
# from usace_levee.dto.USACESystemType import USACESystemType


def createNewDataVersionId(session) -> uuid.UUID:
    new_job_id = SECEdgarJobId()
    session.add(new_job_id)
    session.commit()
    return new_job_id.job_id  # type: ignore


# def writeUSACESystemType(session, system: USACESystemType) -> None:
#     session.add(system)
