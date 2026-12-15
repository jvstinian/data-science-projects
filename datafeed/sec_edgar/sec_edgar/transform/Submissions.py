from sec_edgar.config import ENVIRONMENT
from sec_edgar.logs import get_level_from_environment, setup_logging, get_logger
from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany
from sec_edgar.dto.SECEdgarCompanyAttributes import SECEdgarCompanyAttributes
from sec_edgar.dto.SECEdgarFiling import SECEdgarFiling
from sec_edgar.dto.SECEdgarTicker import SECEdgarTicker
from sec_edgar.writer.SECEdgarJobIdWriter import createNewDataVersionId

import uuid
import zipfile
import json
import re
from collections import defaultdict
from datetime import date, timedelta


logger = get_logger("sec-edgar-transform-submissions")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

def getCIKs(filename: str) -> list[int]:
    ret = []
    with zipfile.ZipFile(filename, "r") as z:
        for company_filename in z.namelist():
            cik_match = re.fullmatch(r"CIK(\d{10,})\.json", company_filename)
            if cik_match:
                ret.append(int(cik_match.group(1).lstrip("0")))
    return ret

def processCompanySubmissions(session, filename: str, ciks: set[int] | None) -> tuple[uuid.UUID, list[str]]:
    job_id = createNewDataVersionId(session)

    prev_company_attributes = session.query(SECEdgarCompanyAttributes).all()
    logger.debug(f"Found {len(prev_company_attributes)} company attributes records")
    prev_company_attr_ids = [ attr.cik for attr in prev_company_attributes ]

    accn_nos = session.query(SECEdgarFiling.accessionNumber).all()
    prev_accn_nos = [ accn_no_tuple[0] for accn_no_tuple in accn_nos ]
    # TODO
    # if USE_MOCK_INVENTORY_READ:
    #     system_types_list = mockReadUSACESystemTypes(job_id)
    # else:
    #     system_types_list = readUSACESystemTypes(USACE_LEVEE_API_URL, job_id)
    # if NEW_RECORD_LIMIT is not None:
    #     system_types_list = system_types_list[:min(len(system_types_list), NEW_RECORD_LIMIT)]

    prev_tickers = (
            session.query(SECEdgarTicker)
                   .where(SECEdgarTicker.active)
                   .order_by(SECEdgarTicker.cik, SECEdgarTicker.exchange, SECEdgarTicker.ticker)
                   .all()
    )

    prev_tickers_map = defaultdict(list)
    for rec in prev_tickers:
        prev_tickers_map[rec.cik].append(
            (rec.exchange, rec.ticker)
        )

    companies = []
    company_attributes = []
    filing_records = []
    company_submissions = None
    tickers = []
    with zipfile.ZipFile(filename, "r") as z:
        # file_names = z.namelist()
        for company_filename in z.namelist():
            cik_match = re.fullmatch(r"CIK(\d{10,})\.json", company_filename)
            if cik_match:
                cik = int(cik_match.group(1).lstrip("0"))
                if ciks is not None and (cik not in ciks):
                    continue

                additional_files = []
                cik = None
                with z.open(company_filename) as company_fh:
                    company_submissions = json.load(company_fh)
                    cattr = SECEdgarCompanyAttributes.from_dict(job_id=job_id, data=company_submissions)
                    # TODO: This should be handled another way
                    cik = cattr.cik
                    if cattr.cik not in prev_company_attr_ids:
                        company_attributes.append(cattr)

                    if cattr.cik not in prev_tickers_map:
                        tickers.extend(
                            SECEdgarTicker.from_lists(
                                job_id,
                                cattr.cik,
                                company_submissions.get("exchanges", []),
                                company_submissions.get("tickers", [])
                            )
                        )
            
                    recent_filing_records = SECEdgarFiling.from_dict_list(
                        job_id=job_id,
                        cik=cattr.cik,
                        recentfilings=company_submissions["filings"]["recent"]
                    )
                    for filing in recent_filing_records:
                        # TODO
                        if filing.accessionNumber == "0001045810-26-000008":
                            print(f"Got accession number 0001045810-26-000008 for {cattr.cik}")
                            print("Filing: ", filing)

                        if filing.accessionNumber not in prev_accn_nos:
                            filing_records.append(filing)

                    additional_files.extend(company_submissions["filings"].get("files", []))

                while len(additional_files) > 0:
                    additional_file_info = additional_files.pop(0)
                    additional_filename = additional_file_info["name"]
                    filing_count = additional_file_info["filingCount"]
                    filing_from = additional_file_info["filingFrom"]
                    filing_to = additional_file_info["filingTo"]
                    # I'm seeing some overlapping accession numbers in the previous submission file
                    acc_accn_nos = prev_accn_nos + [ filing.accessionNumber for filing in filing_records ]
                    logger.info(f"Processing addition file {additional_filename} with count {filing_count} from {filing_from} to {filing_to}")
                    with z.open(additional_filename) as filing_fh:
                        company_filings = json.load(filing_fh)
                        more_filing_records = SECEdgarFiling.from_dict_list(
                            job_id=job_id,
                            cik=cik,
                            recentfilings=company_filings
                        )
                        for filing in more_filing_records:
                            if filing.accessionNumber not in acc_accn_nos:
                                filing_records.append(filing)

    for cattr in company_attributes:
        companies.append(
            SECEdgarCompany(
                jobId=cattr.jobId,
                cik=cattr.cik,
                name=cattr.name
            )
        )
    session.add_all(companies)

    session.add_all(tickers)

    logger.debug(f"Found {len(company_attributes)} new companies")
    session.add_all(company_attributes)
    logger.debug(f"Found {len(filing_records)} new filings")
    session.add_all(filing_records)
    session.flush()

    new_accn_nos = [ rec.accessionNumber for rec in filing_records ]

    return job_id, new_accn_nos


def getCIKsFromZipfile(ziphandle) -> list[int]:
    ret = []
    for company_filename in ziphandle.namelist():
        cik_match = re.fullmatch(r"CIK(\d{10,})\.json", company_filename)
        if cik_match:
            ret.append(int(cik_match.group(1).lstrip("0")))
    return ret

def processCompanySubmissionsFromZipfile(session, submission_ziphandle: str, ciks: set[int]) -> tuple[uuid.UUID, dict[int, set[str]]]:
    job_id = createNewDataVersionId(session)

    prev_company_attributes = session.query(SECEdgarCompanyAttributes).all()
    logger.debug(f"Found {len(prev_company_attributes)} company attributes records")
    prev_company_attr_ids = [ attr.cik for attr in prev_company_attributes ]

    cik_accn_nos = session.query(SECEdgarFiling.cik, SECEdgarFiling.accessionNumber, SECEdgarFiling.filingDate).filter(SECEdgarFiling.cik.in_(ciks)).all()
    prev_accn_nos_map = defaultdict(set)
    last_obs_filing_date_map = {}
    for accn_no_tuple in cik_accn_nos:
        cik = accn_no_tuple[0]
        # Add to set of observed accession numbers
        prev_accn_nos_map[cik].add(accn_no_tuple[1])
        # Last filing date
        if cik in last_obs_filing_date_map:
            last_obs_filing_date_map[cik] = max(
                last_obs_filing_date_map[cik],
                accn_no_tuple[2]
            )
        else:
            last_obs_filing_date_map[cik] = accn_no_tuple[2]

    # TODO
    # if USE_MOCK_INVENTORY_READ:
    #     system_types_list = mockReadUSACESystemTypes(job_id)
    # else:
    #     system_types_list = readUSACESystemTypes(USACE_LEVEE_API_URL, job_id)
    # if NEW_RECORD_LIMIT is not None:
    #     system_types_list = system_types_list[:min(len(system_types_list), NEW_RECORD_LIMIT)]

    prev_tickers = (
            session.query(SECEdgarTicker)
                   .where(SECEdgarTicker.active)
                   .order_by(SECEdgarTicker.cik, SECEdgarTicker.exchange, SECEdgarTicker.ticker)
                   .all()
    )

    prev_tickers_map = defaultdict(list)
    for rec in prev_tickers:
        prev_tickers_map[rec.cik].append(
            (rec.exchange, rec.ticker)
        )

    companies = []
    company_attributes = []
    filing_records = []
    company_submissions = None
    tickers = []

    # submission_ziphandle is a handle for the open zipfile
    # This function should be called within a context manager.
    for cik in ciks:
        company_filename = f"CIK{cik:010d}.json"
        if company_filename in submission_ziphandle.namelist():
            prev_accn_nos = prev_accn_nos_map[cik]
            last_obs_filing_date = last_obs_filing_date_map.get(cik, None)
            # print(prev_accn_nos)
            additional_files = []
            with submission_ziphandle.open(company_filename) as company_fh:
                company_submissions = json.load(company_fh)
                cattr = SECEdgarCompanyAttributes.from_dict(job_id=job_id, data=company_submissions)
                # TODO: This should be handled another way
                # cik = cattr.cik
                if cattr.cik not in prev_company_attr_ids:
                    company_attributes.append(cattr)

                if cattr.cik not in prev_tickers_map:
                    tickers.extend(
                        SECEdgarTicker.from_lists(
                            job_id,
                            cattr.cik,
                            company_submissions.get("exchanges", []),
                            company_submissions.get("tickers", [])
                        )
                    )
        
                recent_filing_records = SECEdgarFiling.from_dict_list(
                    job_id=job_id,
                    cik=cattr.cik,
                    recentfilings=company_submissions["filings"]["recent"]
                )
                for filing in recent_filing_records:
                    # TODO
                    # logger.info(f"TODO processing filing {filing.accessionNumber} with date {filing.filingDate}")
                    if filing.accessionNumber == "0001045810-26-000008":
                        print(f"Got accession number 0001045810-26-000008 for {cattr.cik}")
                        print("Filing: ", filing)

                    # We assume the filings are reverse ordered by filing date.
                    # We consider all filings with dates greater than or equal to the last filing date
                    # we observed.  The reason we use the non-strict inequality is to allow the possibility
                    # that some filings submitted on the last observed filing date were not included
                    # in the previously downloaded data set.
                    if (last_obs_filing_date is not None and (filing.filingDate < last_obs_filing_date)):
                        # logger.info(f"TODO - truncating submission processing based on observed filing dates")
                        break
                    
                    # NOTE (JS): Since we've added the last_observed_filing_date logic, it is probably
                    #            possible to improve the following logic.
                    #            We now only need to track those accession numbers that occur exactly
                    #            on last_obs_filing_date and filter against those.
                    #            I'm not entirely sure the assumption about reverse ordering by filingDate
                    #            holds, so I'm not going to make this adjustment yet.
                    if filing.accessionNumber not in prev_accn_nos:
                        filing_records.append(filing)

                potential_additional_file_info = company_submissions["filings"].get("files", [])
                for afileinfo in potential_additional_file_info:
                    fdate_ub = date.fromisoformat(afileinfo["filingTo"])
                    if (last_obs_filing_date is None or (fdate_ub >= last_obs_filing_date)):
                        additional_files.append(afileinfo)

            while len(additional_files) > 0:
                additional_file_info = additional_files.pop(0)
                additional_filename = additional_file_info["name"]
                filing_count = additional_file_info["filingCount"]
                filing_from = additional_file_info["filingFrom"]
                filing_to = additional_file_info["filingTo"]
                # I'm seeing some overlapping accession numbers in the previous submission file
                acc_accn_nos = prev_accn_nos | set([ filing.accessionNumber for filing in filing_records ])
                logger.info(f"Processing addition file {additional_filename} with count {filing_count} from {filing_from} to {filing_to}")
                with submission_ziphandle.open(additional_filename) as filing_fh:
                    company_filings = json.load(filing_fh)
                    more_filing_records = SECEdgarFiling.from_dict_list(
                        job_id=job_id,
                        cik=cik,
                        recentfilings=company_filings
                    )
                    for filing in more_filing_records:
                        if filing.accessionNumber not in acc_accn_nos:
                            filing_records.append(filing)

    # End of zipfile process.
    # We now persist the new records

    for cattr in company_attributes:
        companies.append(
            SECEdgarCompany(
                jobId=cattr.jobId,
                cik=cattr.cik,
                name=cattr.name
            )
        )
    session.add_all(companies)

    session.add_all(tickers)

    logger.debug(f"Found {len(company_attributes)} new companies")
    session.add_all(company_attributes)
    logger.debug(f"Found {len(filing_records)} new filings")
    session.add_all(filing_records)
    session.flush()

    new_accn_nos_map = defaultdict(set)
    # new_accn_nos = [ rec.accessionNumber for rec in filing_records ]
    for rec in filing_records:
        new_accn_nos_map[rec.cik].add(rec.accessionNumber)

    return job_id, new_accn_nos_map

