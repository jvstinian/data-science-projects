# main.py
from sqlalchemy.orm import sessionmaker
import zipfile
import argparse
import tempfile
from pathlib import Path
import urllib.request
import shutil
from itertools import batched
from sec_edgar.config import ENVIRONMENT, EDGAR_BULK_DATA_URL, EDGAR_XBRL_URL
from sec_edgar.logs import get_level_from_environment, setup_logging, get_logger
from sec_edgar.db.session import migrate, engine
from sec_edgar.transform.Submissions import (
    processCompanySubmissions, getCIKs,
    processCompanySubmissionsFromZipfile, getCIKsFromZipfile
)
from sec_edgar.transform.CompanyFacts import (
        preprocessFieldIds, processCompanyFacts,
        preprocessFieldIdsFromZipfile, processCompanyFactsFromZipfile
)


logger = get_logger("sec-edgar-datafeed")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

def extractSECEdgarData(submissions_filename: str, facts_filename: str, ciks: set[int] | None):
    logger.info("extractSECEdgarData: starting")

    Session = sessionmaker(bind=engine)
    session = Session()
    logger.info(f"Type of Session: {type(Session)}")
    # rollbak from previous failed sessions
    session.rollback()
 
    try:
        job_id, new_accn_nos = processCompanySubmissions(session, submissions_filename, ciks)
        preprocessFieldIds(session, job_id, facts_filename, set(ciks))
        processCompanyFacts(session, job_id, facts_filename, new_accn_nos, set(ciks))
        session.flush()
    except Exception as ex:
        session.rollback()
        raise(ex)
    else:
        session.commit()

    session.close()
    
    logger.info("extractSECEdgarData: completed")
    

def batchExtractSECEdgarData(submissions_filename: str, facts_filename: str, ciks: list[int]):
    logger.info("batchExtractSECEdgarData: starting")

    Session = sessionmaker(bind=engine)
    session = Session()
    # rollbak from previous failed sessions
    session.rollback()
 
    with zipfile.ZipFile(submissions_filename, "r") as submissions_ziphandle:
        with zipfile.ZipFile(facts_filename, "r") as facts_ziphandle:
            # TODO Overwriting ciks.  Experimenting with the CIKs that only appear in the submissions file.
            logger.info("TODO - getting CIKs that only appear in the submissions file")
            sbmsn_ciks = getCIKsFromZipfile(submissions_ziphandle)
            facts_ciks = getCIKsFromZipfile(facts_ziphandle)
            ciks1 = list(set(ciks) & set(facts_ciks))
            # End of TODO
            ciks_chunks = list(batched(ciks1, 5000))  # TODO: Revert to 250
            num_chunks = len(ciks_chunks)
            for chunk_idx, ciks_chunk in enumerate(ciks_chunks):
                logger.info(f"Processing chunk {chunk_idx} of {num_chunks}")
                local_ciks = set(ciks_chunk)
                try:
                    job_id, new_accn_nos_map = processCompanySubmissionsFromZipfile(session, submissions_ziphandle, local_ciks)
                    preprocessFieldIdsFromZipfile(session, job_id, facts_ziphandle, local_ciks)
                    processCompanyFactsFromZipfile(session, job_id, facts_ziphandle, new_accn_nos_map, local_ciks)
                    logger.info(f"Committing updates for CIKs {ciks_chunk[0]} to {ciks_chunk[-1]}")
                except Exception as ex:
                    logger.error(f"Caught error while processing records: {ex}")
                    logger.error("Rolling back")
                    session.rollback()
                    # raise(ex) # keep going
                else:
                    try:
                        session.commit()
                    except Exception as ex:
                        logger.error(f"Caught error during commit: {ex}")
                        logger.error("Rolling back")
                        session.rollback()
            
            ciks2 = list(set(ciks) & (set(sbmsn_ciks) - set(facts_ciks)))
            ciks_chunks = list(batched(ciks2, 20000))
            num_chunks = len(ciks_chunks)
            for chunk_idx, ciks_chunk in enumerate(ciks_chunks):
                logger.info(f"Processing chunk {chunk_idx} of {num_chunks}")
                local_ciks = set(ciks_chunk)
                try:
                    _, _ = processCompanySubmissionsFromZipfile(session, submissions_ziphandle, local_ciks)
                    # preprocessFieldIdsFromZipfile(session, job_id, facts_ziphandle, local_ciks)
                    # processCompanyFactsFromZipfile(session, job_id, facts_ziphandle, new_accn_nos_map, local_ciks)
                    logger.info(f"Committing updates for CIKs {ciks_chunk[0]} to {ciks_chunk[-1]}")
                except Exception as ex:
                    logger.error(f"Caught error while processing records: {ex}")
                    logger.error("Rolling back")
                    session.rollback()
                    # raise(ex) # keep going
                else:
                    try:
                        session.commit()
                    except Exception as ex:
                        logger.error(f"Caught error during commit: {ex}")
                        logger.error("Rolling back")
                        session.rollback()
            

    session.close()
    
    logger.info("batchExtractSECEdgarData: completed")
    

def main_cli():
    logger.info("main_cli starting")
    # Get arguments from the command line
    parser = argparse.ArgumentParser(
        description="Run a single optimization for hardening options based on a JSON file"
    )
    parser.add_argument(
        "--ciks",
        type=int,
        nargs='+',
        required=False,
        help="CIKs for which to extract updated SEC Edgar data",
    )
    parser.add_argument(
        "--submissions-file",
        type=str,
        nargs=1,
        required=False,
        help="The submissions file pulled from the SEC Edgar site",
    )
    parser.add_argument(
        "--companyfacts-file",
        type=str,
        nargs=1,
        required=False,
        help="The company facts file pulled from the SEC Edgar site",
    )
    parser.add_argument(
        "--batch-ciks",
        action="store_true",
        help="Load groups of 50,000 CIKs at a time, used for initial database poplation",
    )
    args = parser.parse_args()
    ciks = args.ciks
    if ciks is not None:
        # Convert list to set
        ciks = set(ciks)
    if (
        ((args.submissions_file is not None) and (args.companyfacts_file is     None)) or 
        ((args.submissions_file is     None) and (args.companyfacts_file is not None))
    ):
        logger.error(
            "If one of the SEC files (submissions or company facts) is specified"
            "the other must be specified as well"
        )

    # run migrations
    logger.info("Running migrations")
    migrate()

    if (args.submissions_file is not None) or (args.companyfacts_file is not None):
        submissions_filename = args.submissions_file[0]
        facts_filename = args.companyfacts_file[0]

        if args.batch_ciks:
            all_ciks = getCIKs(submissions_filename) if ciks is None else list(ciks)
            # ciks0 = all_ciks[0:min(2000, len(all_ciks))]
            batchExtractSECEdgarData(submissions_filename, facts_filename, all_ciks)
        else:
            extractSECEdgarData(submissions_filename, facts_filename, ciks)
    else:
        with tempfile.TemporaryDirectory(prefix="secedgar_") as tmpdir:
            custom_headers = {
                "User-Agent": "jvstinian.com jvstinian@gmail.com"
            }

            submissions_url = f"{EDGAR_BULK_DATA_URL}/submissions.zip"
            submissions_filename = Path(tmpdir).joinpath("submissions.zip")
            logger.info(f"Downloading {submissions_url} to {submissions_filename}")
            req = urllib.request.Request(
                submissions_url, 
                headers=custom_headers
            )
            with urllib.request.urlopen(req) as response, open(submissions_filename, "wb") as outfile:
                shutil.copyfileobj(response, outfile)

            facts_url = f"{EDGAR_XBRL_URL}/companyfacts.zip"
            facts_filename = Path(tmpdir).joinpath("companyfacts.zip")
            logger.info(f"Downloading {facts_url} to {facts_filename}")
            req = urllib.request.Request(
                facts_url, 
                headers=custom_headers
            )
            with urllib.request.urlopen(req) as response, open(facts_filename, "wb") as outfile:
                shutil.copyfileobj(response, outfile)

            extractSECEdgarData(submissions_filename, facts_filename, ciks)

    # TODO: What do we want for a return from the following?
    # pullEdgarCompanyFilingsData()

    logger.info("main_cli exiting")


def pullEdgarCompanyFilingsData() -> list[str]:
    ciks = [
        1045810, # NVDA
        1181412, # SPCX 
        1652044, # GOOG
        1018724, # AMZN
        1341439, # ORCL
        1769628, # CRWV
        1083301, # WULF
        1878848, # IREN
        1513845, # NBIS
        1065521, # SFTBF, OTC shares, not SFTBY\n",
        2130357, # ANT
        1315098, # RBLX
        1596532, # ANET
        50863,   # INTC
        1528396, # GWRE        
        789019,  # MSFT
        937966,  # ASML
    ]
    filename = "./data/submissions.zip"
    factsfilename = "./data/companyfacts.zip"
    extractSECEdgarData(filename, factsfilename, ciks)


if __name__ == "__main__":
    main_cli()

