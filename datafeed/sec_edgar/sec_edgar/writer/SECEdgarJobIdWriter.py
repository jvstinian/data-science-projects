import uuid

from sec_edgar.dto.SECEdgarJobId import SECEdgarJobId


def createNewDataVersionId(session) -> uuid.UUID:
    new_job_id = SECEdgarJobId()
    session.add(new_job_id)
    session.commit()
    return new_job_id.job_id  # type: ignore
