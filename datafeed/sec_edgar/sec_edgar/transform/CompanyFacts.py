from sec_edgar.config import ENVIRONMENT
from sec_edgar.logs import get_level_from_environment, setup_logging, get_logger
from sec_edgar.dto.SECEdgarMetric import SECEdgarMetric
from sec_edgar.dto.SECEdgarReportPrefix import SECEdgarReportPrefix
from sec_edgar.dto.SECEdgarUnit import SECEdgarUnit
from sec_edgar.dto.SECEdgarPeriodicFilingInfo import SECEdgarPeriodicFilingInfo
from sec_edgar.dto.SECEdgarReportedValuesStock import SECEdgarReportedValuesStock
from sec_edgar.dto.SECEdgarReportedValuesFlow import SECEdgarReportedValuesFlow
from sec_edgar.dto.SECEdgarReportedValuesErrors import SECEdgarReportedValuesErrors

import uuid
import zipfile
import json
import re


logger = get_logger("sec-edgar-transform-companyfacts")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

def preprocessFieldIds(session, job_id: uuid.UUID, factsfilename: str, ciks: set[int] | None):
        # TODO: We need to exit early or something similar to the following in the future
        # if ((len(company_attributes) == 0) and (len(filing_records) == 0)):
        #     return []

        # prev_accns = session.query(SECEdgarPeriodicFilingInfo.accn).all()
        # prev_accn_nos = [ rec.accn for rec in prev_accns ]
        prev_metrics = session.query(SECEdgarMetric).all()
        prev_metric_map = { rec.metric: rec.metric_id for rec in prev_metrics }
        new_metrics_map = {}
        
        prev_report_prefixes = session.query(SECEdgarReportPrefix).all()
        prev_report_prefixes_map = { rec.reportprefix: rec.report_id for rec in prev_report_prefixes }
        new_report_prefixes_map = {}

        prev_units = session.query(SECEdgarUnit).all()
        prev_units_map = { rec.unit: rec.unit_id for rec in prev_units }
        new_units_map = {}

        with zipfile.ZipFile(factsfilename, "r") as z:
            for company_filename in z.namelist():
                cik_match = re.fullmatch(r"CIK(\d{10,})\.json", company_filename)
                if cik_match:
                    cik = int(cik_match.group(1).lstrip("0"))
                    if ciks is not None and (cik not in ciks):
                        print(f"CIK {cik} not in list of CIKs for processing, skipping...")
                        continue
                else:
                    continue

                with z.open(company_filename) as company_fh:
                    company_data = json.load(company_fh)
                    if "facts" in company_data:
                        for reportprefix in company_data["facts"]:
                            if (reportprefix not in prev_report_prefixes_map) and (reportprefix not in new_report_prefixes_map):
                                new_report_prefixes_map[reportprefix] = SECEdgarReportPrefix(
                                    jobId=job_id, reportprefix=reportprefix
                                )

                            for metric in company_data["facts"][reportprefix]:
                                if (metric not in prev_metric_map) and (metric not in new_metrics_map):
                                    metric_label = company_data["facts"][reportprefix][metric]["label"]
                                    metric_desc = company_data["facts"][reportprefix][metric]["description"]
                                    new_metrics_map[metric] = SECEdgarMetric(
                                        jobId=job_id, metric=metric, label=metric_label, description=metric_desc
                                    )

                                for unit in company_data["facts"][reportprefix][metric]["units"]:
                                    if (unit not in prev_units_map) and (unit not in new_units_map):
                                        new_units_map[unit] = SECEdgarUnit(
                                            jobId=job_id, unit=unit
                                        )
                    else:
                        logger.error(f"{company_filename} does not have key \"facts\"")
 
        new_metrics = new_metrics_map.values()
        if (len(new_metrics_map) > 0):
            session.add_all(new_metrics)
            session.flush()

        for mrec in new_metrics:
            logger.debug(f"New metric {mrec.metric} has ID {mrec.metric_id}")
        
        # updated_metrics = session.query(SECEdgarMetric).all()
        # updated_metric_map = { rec.metric: rec.metric_id for rec in updated_metrics }

        new_report_prefixes = new_report_prefixes_map.values()
        if (len(new_report_prefixes_map) > 0):
            session.add_all(new_report_prefixes)
            session.flush()

        for rprec in new_report_prefixes:
            logger.debug(f"New report prefix {rprec.reportprefix} has ID {rprec.report_id}")
        
        # updated_report_prefixes = session.query(SECEdgarReportPrefix).all()
        # updated_report_prefixes_map = { rec.reportprefix: rec.report_id for rec in updated_report_prefixes }

        new_units = new_units_map.values()
        if (len(new_units_map) > 0):
            session.add_all(new_units)
            session.flush()

        for urec in new_units:
            logger.debug(f"New unit {urec.unit} has ID {urec.unit_id}")
 
        # updated_units = session.query(SECEdgarUnit).all()
        # updated_units_map = { rec.unit: rec.unit_id for rec in updated_units }


def processCompanyFacts(session, job_id: uuid.UUID, factsfilename: str, new_accn_nos: list[str], ciks: set[int] | None):
    updated_metrics = session.query(SECEdgarMetric).all()
    updated_metric_map = { rec.metric: rec.metric_id for rec in updated_metrics }

    updated_report_prefixes = session.query(SECEdgarReportPrefix).all()
    updated_report_prefixes_map = { rec.reportprefix: rec.report_id for rec in updated_report_prefixes }

    updated_units = session.query(SECEdgarUnit).all()
    updated_units_map = { rec.unit: rec.unit_id for rec in updated_units }

    # Company Facts
    new_periodic_accn_nos = set()
    periodic_filing_info = []
    report_values_stock = []
    report_values_flow = []

    with zipfile.ZipFile(factsfilename, "r") as z:
        for company_filename in z.namelist():
            cik_match = re.fullmatch(r"CIK(\d{10,})\.json", company_filename)
            if cik_match:
                cik = int(cik_match.group(1).lstrip("0"))
                if ciks is not None and (cik not in ciks):
                    print(f"CIK {cik} not in list of CIKs for processing, skipping...")
                    continue

                with z.open(company_filename) as company_fh:
                    company_data = json.load(company_fh)
                    if "facts" in company_data:
                        for reportprefix in company_data["facts"]:
                            report_id = updated_report_prefixes_map[reportprefix]
                            for metric in company_data["facts"][reportprefix]:
                                metric_id = updated_metric_map[metric]
                                for unit in company_data["facts"][reportprefix][metric]["units"]:
                                    unit_id = updated_units_map[unit]
                                    for valrec in company_data["facts"][reportprefix][metric]["units"][unit]:
                                        if valrec["accn"] in new_accn_nos:
                                            if (
                                                    (valrec["accn"] not in new_periodic_accn_nos) and
                                                    (valrec["fy"] is not None) and
                                                    (valrec["fp"] is not None)
                                            ):
                                                pfinfo = { k: valrec[k] for k in [
                                                        "accn", "form", "filed", "fy", "fp"
                                                    ]
                                                }
                                                periodic_filing_info.append(
                                                    SECEdgarPeriodicFilingInfo.from_dict(
                                                        job_id=job_id,
                                                        cik=cik,
                                                        pfinfo=pfinfo
                                                    )
                                                )
                                                # To avoid repeated records
                                                new_periodic_accn_nos.add(valrec["accn"])
                                            if "start" in valrec and (valrec["start"] is not None):
                                                valinfo = { k: valrec[k] for k in [
                                                        "accn", "start", "end", "val"
                                                    ]
                                                }
                                                report_values_flow.append(
                                                    SECEdgarReportedValuesFlow.from_dict(
                                                        job_id=job_id,
                                                        cik=cik,
                                                        report_id=report_id,
                                                        metric_id=metric_id,
                                                        unit_id=unit_id,
                                                        valinfo=valinfo
                                                    )
                                                )
                                            else:
                                                valinfo = { k: valrec[k] for k in [
                                                        "accn", "end", "val"
                                                    ]
                                                }
                                                report_values_stock.append(
                                                    SECEdgarReportedValuesStock.from_dict(
                                                        job_id=job_id,
                                                        cik=cik,
                                                        report_id=report_id,
                                                        metric_id=metric_id,
                                                        unit_id=unit_id,
                                                        valinfo=valinfo
                                                    )
                                                )
                    else:
                        logger.error(f"{company_filename} does not have key \"facts\"")

    logger.info(f"Found {len(periodic_filing_info)} new periodic filing information records")
    session.add_all(periodic_filing_info)

    logger.info(f"Found {len(report_values_stock)} new stock records")
    session.add_all(report_values_stock)

    logger.info(f"Found {len(report_values_flow)} new flow records")
    session.add_all(report_values_flow)
    # session.flush()


def preprocessFieldIdsFromZipfile(session, job_id: uuid.UUID, facts_ziphandle, ciks: set[int]):
        # TODO: We need to exit early or something similar to the following in the future
        # if ((len(company_attributes) == 0) and (len(filing_records) == 0)):
        #     return []

        # prev_accns = session.query(SECEdgarPeriodicFilingInfo.accn).all()
        # prev_accn_nos = [ rec.accn for rec in prev_accns ]
        prev_metrics = session.query(SECEdgarMetric).all()
        prev_metric_map = { rec.metric: rec.metric_id for rec in prev_metrics }
        new_metrics_map = {}
        
        prev_report_prefixes = session.query(SECEdgarReportPrefix).all()
        prev_report_prefixes_map = { rec.reportprefix: rec.report_id for rec in prev_report_prefixes }
        new_report_prefixes_map = {}

        prev_units = session.query(SECEdgarUnit).all()
        prev_units_map = { rec.unit: rec.unit_id for rec in prev_units }
        new_units_map = {}

        # facts_ziphandle is a handle for the open zipfile
        # This function should be called within a context manager.
        for cik in ciks:
            company_filename = f"CIK{cik:010d}.json"
            if company_filename in facts_ziphandle.namelist():
                with facts_ziphandle.open(company_filename) as company_fh:
                    company_data = json.load(company_fh)
                    if "facts" in company_data:
                        for reportprefix in company_data["facts"]:
                            if (reportprefix not in prev_report_prefixes_map) and (reportprefix not in new_report_prefixes_map):
                                new_report_prefixes_map[reportprefix] = SECEdgarReportPrefix(
                                    jobId=job_id, reportprefix=reportprefix
                                )

                            for metric in company_data["facts"][reportprefix]:
                                if (metric not in prev_metric_map) and (metric not in new_metrics_map):
                                    metric_label = company_data["facts"][reportprefix][metric]["label"]
                                    metric_desc = company_data["facts"][reportprefix][metric]["description"]
                                    new_metrics_map[metric] = SECEdgarMetric(
                                        jobId=job_id, metric=metric, label=metric_label, description=metric_desc
                                    )

                                for unit in company_data["facts"][reportprefix][metric]["units"]:
                                    if (unit not in prev_units_map) and (unit not in new_units_map):
                                        new_units_map[unit] = SECEdgarUnit(
                                            jobId=job_id, unit=unit
                                        )
                    else:
                        logger.error(f"{company_filename} does not have key \"facts\"")

        # End of file processing.  We persist the new records.

        new_metrics = new_metrics_map.values()
        if (len(new_metrics_map) > 0):
            session.add_all(new_metrics)
            session.flush()

        for mrec in new_metrics:
            logger.debug(f"New metric {mrec.metric} has ID {mrec.metric_id}")
        
        # updated_metrics = session.query(SECEdgarMetric).all()
        # updated_metric_map = { rec.metric: rec.metric_id for rec in updated_metrics }

        new_report_prefixes = new_report_prefixes_map.values()
        if (len(new_report_prefixes_map) > 0):
            session.add_all(new_report_prefixes)
            session.flush()

        for rprec in new_report_prefixes:
            logger.debug(f"New report prefix {rprec.reportprefix} has ID {rprec.report_id}")
        
        # updated_report_prefixes = session.query(SECEdgarReportPrefix).all()
        # updated_report_prefixes_map = { rec.reportprefix: rec.report_id for rec in updated_report_prefixes }

        new_units = new_units_map.values()
        if (len(new_units_map) > 0):
            session.add_all(new_units)
            session.flush()

        for urec in new_units:
            logger.debug(f"New unit {urec.unit} has ID {urec.unit_id}")
 
        # updated_units = session.query(SECEdgarUnit).all()
        # updated_units_map = { rec.unit: rec.unit_id for rec in updated_units }


def processCompanyFactsFromZipfile(session, job_id: uuid.UUID, facts_ziphandle, new_accn_nos_map: dict[int, set[str]], ciks: set[int]):
    updated_metrics = session.query(SECEdgarMetric).all()
    updated_metric_map = { rec.metric: rec.metric_id for rec in updated_metrics }

    updated_report_prefixes = session.query(SECEdgarReportPrefix).all()
    updated_report_prefixes_map = { rec.reportprefix: rec.report_id for rec in updated_report_prefixes }

    updated_units = session.query(SECEdgarUnit).all()
    updated_units_map = { rec.unit: rec.unit_id for rec in updated_units }

    # Company Facts
    new_periodic_accn_nos = set()
    periodic_filing_info = []
    report_values_stock = []
    report_values_flow = []
    report_values_errors = []

    for cik in ciks:
        company_filename = f"CIK{cik:010d}.json"
        if company_filename in facts_ziphandle.namelist():
            with facts_ziphandle.open(company_filename) as company_fh:
                company_data = json.load(company_fh)
                if "facts" in company_data:
                    # logger.info(f"TODO: processing facts for CIK {cik}") # TODO
                    new_accn_nos: set[str] = new_accn_nos_map[cik]
                    for reportprefix in company_data["facts"]:
                        report_id = updated_report_prefixes_map[reportprefix]
                        for metric in company_data["facts"][reportprefix]:
                            metric_id = updated_metric_map[metric]
                            for unit in company_data["facts"][reportprefix][metric]["units"]:
                                unit_id = updated_units_map[unit]
                                for valrec in company_data["facts"][reportprefix][metric]["units"][unit]:
                                    if valrec["accn"] in new_accn_nos:
                                        if (
                                                (valrec["accn"] not in new_periodic_accn_nos) and
                                                (valrec["fy"] is not None) and
                                                (valrec["fp"] is not None)
                                        ):
                                            pfinfo = { k: valrec[k] for k in [
                                                    "accn", "form", "filed", "fy", "fp"
                                                ]
                                            }
                                            periodic_filing_info.append(
                                                SECEdgarPeriodicFilingInfo.from_dict(
                                                    job_id=job_id,
                                                    cik=cik,
                                                    pfinfo=pfinfo
                                                )
                                            )
                                            # To avoid repeated records
                                            new_periodic_accn_nos.add(valrec["accn"])
                                        if "start" in valrec and (valrec["start"] is not None):
                                            valinfo = { k: valrec[k] for k in [
                                                    "accn", "start", "end", "val"
                                                ]
                                            }
                                            if SECEdgarReportedValuesFlow.validate_val(cik, report_id, metric_id, unit_id, valinfo):
                                                report_values_flow.append(
                                                    SECEdgarReportedValuesFlow.from_dict(
                                                        job_id=job_id,
                                                        cik=cik,
                                                        report_id=report_id,
                                                        metric_id=metric_id,
                                                        unit_id=unit_id,
                                                        valinfo=valinfo
                                                    )
                                                )
                                            else:
                                                report_values_errors.append(
                                                    SECEdgarReportedValuesErrors(
                                                        jobId=job_id,
                                                        cik=cik,
                                                        accn=valinfo["accn"],
                                                        report_id=report_id,
                                                        metric_id=metric_id,
                                                        unit_id=unit_id,
                                                        error_desc=f"val {valinfo['val']} out of range"
                                                    )
                                                )
                                        else:
                                            valinfo = { k: valrec[k] for k in [
                                                    "accn", "end", "val"
                                                ]
                                            }
                                            if SECEdgarReportedValuesStock.validate_val(cik, report_id, metric_id, unit_id, valinfo):
                                                report_values_stock.append(
                                                    SECEdgarReportedValuesStock.from_dict(
                                                        job_id=job_id,
                                                        cik=cik,
                                                        report_id=report_id,
                                                        metric_id=metric_id,
                                                        unit_id=unit_id,
                                                        valinfo=valinfo
                                                    )
                                                )
                                            else:
                                                report_values_errors.append(
                                                    SECEdgarReportedValuesErrors(
                                                        jobId=job_id,
                                                        cik=cik,
                                                        accn=valinfo["accn"],
                                                        report_id=report_id,
                                                        metric_id=metric_id,
                                                        unit_id=unit_id,
                                                        error_desc=f"val {valinfo['val']} out of range"
                                                    )
                                                )
                else:
                    logger.error(f"{company_filename} does not have key \"facts\"")

    logger.info(f"Found {len(periodic_filing_info)} new periodic filing information records")
    session.add_all(periodic_filing_info)

    logger.info(f"Found {len(report_values_stock)} new stock records")
    session.add_all(report_values_stock)

    logger.info(f"Found {len(report_values_flow)} new flow records")
    session.add_all(report_values_flow)
    # session.flush()
    
    logger.info(f"Found {len(report_values_errors)} new errors in reported values records")
    session.add_all(report_values_errors)
