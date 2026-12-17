# main.py
from sqlalchemy.orm import sessionmaker

import tempfile
from pathlib import Path
import urllib.request
import shutil
from ustreasury_rates.config import ENVIRONMENT # , EDGAR_BULK_DATA_URL, EDGAR_XBRL_URL
from ustreasury_rates.logs import get_level_from_environment, setup_logging, get_logger
from ustreasury_rates.db.session import migrate, engine
from ustreasury_rates.dto.JobId import JobId
from ustreasury_rates.dto.YieldCurve import YieldCurve
# from sec_edgar.transform.Submissions import (
#     processCompanySubmissions, getCIKs,
#     processCompanySubmissionsFromZipfile, getCIKsFromZipfile
# )
import json
from urllib import request
from urllib.parse import quote, urlencode
from datetime import date, datetime
import time
# import datetime

import xml.etree.ElementTree as ET


logger = get_logger("ustreasury-rates-datafeed")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

def createNewDataVersionId(session) -> uuid.UUID:
    new_job_id = JobId()
    session.add(new_job_id)
    session.commit()
    return new_job_id.job_id


def extractLoadYieldCurveFromFile(job_id: uuid.UUID, filename: str) -> list[YieldCurve]:
    records = []
    tree = None
    namespaces = {}
    with open(filename, "rb") as fh:
        tree = ET.parse(fh)
        # Rewind the file and read the namespaces
        fh.seek(0)
        namespaces = {
            prefix: uri 
            for event, (prefix, uri) in ET.iterparse(fh, events=['start-ns'])
        }
    
    root = tree.getroot()

    for entry in root.findall('entry', namespaces):
        for content in entry.findall('content', namespaces):
            for props in content:
                record_id = None 
                curve_date = None
                metrics = []
                for prop in props:
                    proptag_ns = namespaces['d']
                    proptag_ns_len = len(proptag_ns) + 2 # + 2 for curly braces
                    attrib_ns = namespaces['m']
                    # print(f"{prop.tag[proptag_ns_len:]}: {prop.text}")
                    # We have to use {{ and }} for a single bracket and {attrib_ns} to interpolate
                    # the value between the brackets.
                    # print("prop attrib: ", prop.attrib[f"{{{attrib_ns}}}type"])
                    proptag_adj = prop.tag[proptag_ns_len:]
                    if proptag_adj == "NEW_DATE":
                        assert(prop.attrib[f"{{{attrib_ns}}}type"] == "Edm.DateTime")
                        # recd["date"] = datetime.fromisoformat(prop.text)
                        curve_date = datetime.fromisoformat(prop.text).date()
                    elif proptag_adj == "Id":
                        # Older records have an Id field.  We simply do nothing here
                        # recd["feed_id"] = int(prop.text)
                        record_id = int(prop.text)
                    else:
                        assert(prop.attrib[f"{{{attrib_ns}}}type"] == "Edm.Double")
                        # recd[proptag_adj] = float(prop.text)
                        metrics.append(
                            (proptag_adj, float(prop.text))
                        )
                # if record_id >= 0 and (curve_date is not None)
                if curve_date is not None:
                    for metric_record in metrics:
                        records.append(
                            YieldCurve(
                                job_id=job_id, curve_date=curve_date,
                                record_id=record_id,
                                rate_id=metric_record[0],
                                rate=metric_record[1],
                            )
                        )
                else:
                    # NOTE (JS): Possibly log this error
                    pass

    return records


def extractLoadYieldCurveFromHistoryPage(job_id: uuid.UUID, page: int) -> list[YieldCurve]:
    records = []
    url = f"https://home.treasury.gov/resource-center/data-chart-center/interest-rates/pages/xml?data=daily_treasury_yield_curve&field_tdr_date_value=all&page={page}"

    with tempfile.TemporaryDirectory(prefix="ustreasury_rates_") as tmpdir:
        # submissions_url = f"{EDGAR_BULK_DATA_URL}/submissions.zip"
        # logger.info(f"Downloading {submissions_url} to {submissions_filename}")
        filename = Path(tmpdir).joinpath(f"rates_page{page}.xml")
        req = urllib.request.Request(
            url, 
            # headers=custom_headers
        )
        req = request.Request(url)
        
        with urllib.request.urlopen(req) as response, open(filename, "wb") as outfile:
            shutil.copyfileobj(response, outfile)

        records = extractLoadYieldCurveFromFile(job_id, filename)

    return records


def extractLoadYieldCurveForMonth(job_id: uuid.UUID, yyyymm: int) -> list[YieldCurve]:
    records = []
    url = f"https://home.treasury.gov/resource-center/data-chart-center/interest-rates/pages/xml?data=daily_treasury_yield_curve&field_tdr_date_value_month={yyyymm}"

    with tempfile.TemporaryDirectory(prefix="ustreasury_rates_") as tmpdir:
        # submissions_url = f"{EDGAR_BULK_DATA_URL}/submissions.zip"
        # logger.info(f"Downloading {submissions_url} to {submissions_filename}")
        filename = Path(tmpdir).joinpath(f"rates_{yyyymm}.xml")
        req = urllib.request.Request(
            url,
            # headers=custom_headers
        )
        req = request.Request(url)
        
        with urllib.request.urlopen(req) as response, open(filename, "wb") as outfile:
            shutil.copyfileobj(response, outfile)

        records = extractLoadYieldCurveFromFile(job_id, filename)
        # temp_records = extractLoadYieldCurveFromFile(job_id)
        # for rec in temp_records:
        #     if rec.curve_date > last_curve_date:
        #         records.append(rec)

    return records


def first_of_next_month(d: date) -> date:
    next_year = d.year
    next_month = d.month + 1
    if next_month >= 13:
        next_year += 1
        next_month -= 12
    return d.replace(year=next_year, month=next_month)


def extractLoadYieldCurve(session):
    job_id = createNewDataVersionId(session)

    last_curve_date = (
        session.query(YieldCurve.curve_date)
               .order_by(YieldCurve.curve_date.desc())
               .limit(1)
               .scalar()
    )
    logger.info(f"last curve date is {last_curve_date}")

    page = 0
    records = []

    if last_curve_date is not None:
        todays_date = date.today()
        curve_month = last_curve_date.replace(day=1)
        while curve_month <= todays_date:
            yyyymm = curve_month.year * 100 + curve_month.month
            logger.info(f"pulling monthly data for {yyyymm}")
            new_records = extractLoadYieldCurveForMonth(job_id, yyyymm)
            # We filter for new records
            records.extend([rec for rec in new_records if rec.curve_date > last_curve_date])
            curve_month = first_of_next_month(curve_month)
    else:
        while True:
            logger.info(f"pulling historical data for page {page}")
            new_records = extractLoadYieldCurveFromHistoryPage(job_id, page)
            if len(new_records) > 0:
                records.extend(new_records)
                page += 1
                time.sleep(0.25)
            else:
                break

    session.add_all(records)
    session.flush()


def runYieldCurveTransform():
    logger.info("runYieldCurveTransform: starting")

    Session = sessionmaker(bind=engine)
    session = Session()
    # rollbak from previous failed sessions
    session.rollback()

    try:
        extractLoadYieldCurve(session)
    except Exception as ex:
        logger.error(f"Caught error while processing records: {ex}\nRolling back")
        session.rollback()
    else:
        try:
            session.commit()
        except Exception as ex:
            logger.error(f"Caught error during commit: {ex}\nRolling back")
            session.rollback()

    session.close()

    logger.info("runYieldCurveTransform: completed")


def main_cli():
    logger.info("main_cli starting")
    # run migrations
    logger.info("Running migrations")
    migrate()

    runYieldCurveTransform()

    logger.info("main_cli exiting")


if __name__ == "__main__":
    main_cli()
