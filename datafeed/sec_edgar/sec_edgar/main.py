# main.py
from sqlalchemy.orm import sessionmaker
# import zipfile
# import json
# import re
# from collections import defaultdict

from sec_edgar.config import ENVIRONMENT, EDGAR_BULK_DATA_URL
from sec_edgar.logs import get_level_from_environment, setup_logging, get_logger
from sec_edgar.db.session import migrate, engine
# from sec_edgar.dto.SECEdgarCompany import SECEdgarCompany
# from sec_edgar.dto.SECEdgarCompanyAttributes import SECEdgarCompanyAttributes
# from sec_edgar.dto.SECEdgarFiling import SECEdgarFiling
# from sec_edgar.dto.SECEdgarPeriodicFilingInfo import SECEdgarPeriodicFilingInfo
# from sec_edgar.dto.SECEdgarMetric import SECEdgarMetric
# from sec_edgar.dto.SECEdgarReportedValuesStock import SECEdgarReportedValuesStock
# from sec_edgar.dto.SECEdgarReportedValuesFlow import SECEdgarReportedValuesFlow
# from sec_edgar.dto.SECEdgarReportPrefix import SECEdgarReportPrefix
# from sec_edgar.dto.SECEdgarUnit import SECEdgarUnit
# from sec_edgar.dto.SECEdgarTicker import SECEdgarTicker
# from sec_edgar.writer.SECEdgarJobIdWriter import createNewDataVersionId
from sec_edgar.transform.Submissions import processCompanySubmissions
from sec_edgar.transform.CompanyFacts import preprocessFieldIds, processCompanyFacts


logger = get_logger("sec-edgar-datafeed")

setup_logging(level=get_level_from_environment(ENVIRONMENT))

def pullEdgarCompanyFilingsData() -> list[str]:
    logger.info("pullEdgarData: starting")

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
    files_to_extract = [
        f"CIK{cik:010d}.json" for cik in ciks
    ]

    Session = sessionmaker(bind=engine)
    session = Session()
    logger.info(f"Type of Session: {type(Session)}")
    # rollbak from previous failed sessions
    session.rollback()
 
    job_id = None # declaration
    system_ids = []

    try:
        job_id, new_accn_nos = processCompanySubmissions(session, filename, ciks)
        # job_id = createNewDataVersionId(session)

        # prev_company_attributes = session.query(SECEdgarCompanyAttributes).all()
        # logger.debug(f"Found {len(prev_company_attributes)} company attributes records")
        # prev_company_attr_ids = [ attr.cik for attr in prev_company_attributes ]

        # accn_nos = session.query(SECEdgarFiling.accessionNumber).all()
        # prev_accn_nos = [ accn_no_tuple[0] for accn_no_tuple in accn_nos ]

        # prev_tickers = (
        #         session.query(SECEdgarTicker)
        #                .where(SECEdgarTicker.active)
        #                .order_by(SECEdgarTicker.cik, SECEdgarTicker.exchange, SECEdgarTicker.ticker)
        #                .all()
        # )

        # prev_tickers_map = defaultdict(list)
        # for rec in prev_tickers:
        #     prev_tickers_map[rec.cik].append(
        #         (rec.exchange, rec.ticker)
        #     )

        # companies = []
        # company_attributes = []
        # filing_records = []
        # company_submissions = None
        # tickers = []
        # with zipfile.ZipFile(filename, "r") as z:
        #     # file_names = z.namelist()
        #     for company_filename in files_to_extract:
        #         if company_filename in z.namelist():
        #             additional_files = []
        #             cik = None
        #             with z.open(company_filename) as company_fh:
        #                 company_submissions = json.load(company_fh)
        #                 cattr = SECEdgarCompanyAttributes.from_dict(job_id=job_id, data=company_submissions)
        #                 # TODO: This should be handled another way
        #                 cik = cattr.cik
        #                 if cattr.cik not in prev_company_attr_ids:
        #                     company_attributes.append(cattr)

        #                 if cattr.cik not in prev_tickers_map:
        #                     tickers.extend(
        #                         SECEdgarTicker.from_lists(
        #                             job_id,
        #                             cattr.cik,
        #                             company_submissions.get("exchanges", []),
        #                             company_submissions.get("tickers", [])
        #                         )
        #                     )
        #         
        #                 recent_filing_records = SECEdgarFiling.from_dict_list(
        #                     job_id=job_id,
        #                     cik=cattr.cik,
        #                     recentfilings=company_submissions["filings"]["recent"]
        #                 )
        #                 for filing in recent_filing_records:
        #                     # TODO
        #                     if filing.accessionNumber == "0001045810-26-000008":
        #                         print(f"Got accession number 0001045810-26-000008 for {cattr.cik}")
        #                         print("Filing: ", filing)

        #                     if filing.accessionNumber not in prev_accn_nos:
        #                         filing_records.append(filing)

        #                 additional_files.extend(company_submissions["filings"].get("files", []))

        #             while len(additional_files) > 0:
        #                 additional_file_info = additional_files.pop(0)
        #                 additional_filename = additional_file_info["name"]
        #                 filing_count = additional_file_info["filingCount"]
        #                 filing_from = additional_file_info["filingFrom"]
        #                 filing_to = additional_file_info["filingTo"]
        #                 # I'm seeing some overlapping accession numbers in the previous submission file
        #                 acc_accn_nos = prev_accn_nos + [ filing.accessionNumber for filing in filing_records ]
        #                 logger.info(f"Processing addition file {additional_filename} with count {filing_count} from {filing_from} to {filing_to}")
        #                 with z.open(additional_filename) as filing_fh:
        #                     company_filings = json.load(filing_fh)
        #                     more_filing_records = SECEdgarFiling.from_dict_list(
        #                         job_id=job_id,
        #                         cik=cik,
        #                         recentfilings=company_filings
        #                     )
        #                     for filing in more_filing_records:
        #                         if (filing.accessionNumber not in acc_accn_nos):
        #                             filing_records.append(filing)


        # for cattr in company_attributes:
        #     companies.append(
        #         SECEdgarCompany(
        #             jobId=cattr.jobId,
        #             cik=cattr.cik,
        #             name=cattr.name
        #         )
        #     )
        # session.add_all(companies)

        # session.add_all(tickers)

        # logger.debug(f"Found {len(company_attributes)} new companies")
        # session.add_all(company_attributes)
        # logger.debug(f"Found {len(filing_records)} new filings")
        # session.add_all(filing_records)
        # session.flush()

        # new_accn_nos = [ rec.accessionNumber for rec in filing_records ]
  
        preprocessFieldIds(session, job_id, factsfilename, set(ciks))

        # # TODO: We need to exit early or something similar to the following in the future
        # # if ((len(company_attributes) == 0) and (len(filing_records) == 0)):
        # #     return []

        # # prev_accns = session.query(SECEdgarPeriodicFilingInfo.accn).all()
        # # prev_accn_nos = [ rec.accn for rec in prev_accns ]
        # prev_metrics = session.query(SECEdgarMetric).all()
        # prev_metric_map = { rec.metric: rec.metric_id for rec in prev_metrics }
        # new_metrics_map = {}
        # 
        # prev_report_prefixes = session.query(SECEdgarReportPrefix).all()
        # prev_report_prefixes_map = { rec.reportprefix: rec.report_id for rec in prev_report_prefixes }
        # new_report_prefixes_map = {}

        # prev_units = session.query(SECEdgarUnit).all()
        # prev_units_map = { rec.unit: rec.unit_id for rec in prev_units }
        # new_units_map = {}

        # with zipfile.ZipFile(factsfilename, "r") as z:
        #     for company_filename in files_to_extract:
        #         if company_filename in z.namelist():
        #             with z.open(company_filename) as company_fh:
        #                 company_data = json.load(company_fh)
        #                 for reportprefix in company_data["facts"]:
        #                     if (reportprefix not in prev_report_prefixes_map) and (reportprefix not in new_report_prefixes_map):
        #                         new_report_prefixes_map[reportprefix] = SECEdgarReportPrefix(
        #                             jobId=job_id, reportprefix=reportprefix
        #                         )

        #                     for metric in company_data["facts"][reportprefix]:
        #                         if (metric not in prev_metric_map) and (metric not in new_metrics_map):
        #                             metric_label = company_data["facts"][reportprefix][metric]["label"]
        #                             metric_desc = company_data["facts"][reportprefix][metric]["description"]
        #                             new_metrics_map[metric] = SECEdgarMetric(
        #                                 jobId=job_id, metric=metric, label=metric_label, description=metric_desc
        #                             )

        #                         for unit in company_data["facts"][reportprefix][metric]["units"]:
        #                             if (unit not in prev_units_map) and (unit not in new_units_map):
        #                                 print(f"New unit {unit} for cik {cik}")
        #                                 new_units_map[unit] = SECEdgarUnit(
        #                                     jobId=job_id, unit=unit
        #                                 )
        # 
        # new_metrics = new_metrics_map.values()
        # if (len(new_metrics_map) > 0):
        #     session.add_all(new_metrics)
        #     session.flush()

        # for mrec in new_metrics:
        #     logger.debug(f"New metric {mrec.metric} has ID {mrec.metric_id}")
        # 
        # updated_metrics = session.query(SECEdgarMetric).all()
        # updated_metric_map = { rec.metric: rec.metric_id for rec in updated_metrics }

        # new_report_prefixes = new_report_prefixes_map.values()
        # if (len(new_report_prefixes_map) > 0):
        #     session.add_all(new_report_prefixes)
        #     session.flush()

        # for rprec in new_report_prefixes:
        #     logger.debug(f"New report prefix {rprec.reportprefix} has ID {rprec.report_id}")
        # 
        # updated_report_prefixes = session.query(SECEdgarReportPrefix).all()
        # updated_report_prefixes_map = { rec.reportprefix: rec.report_id for rec in updated_report_prefixes }

        # new_units = new_units_map.values()
        # if (len(new_units_map) > 0):
        #     # TODO
        #     print("Adding new units")
        #     session.add_all(new_units)
        #     session.flush()
        #     # TODO
        #     for nunit in new_units:
        #         print(f"Unit {nunit.unit}, unit id {nunit.unit_id}")

        # for urec in new_units:
        #     logger.debug(f"New unit {urec.unit} has ID {urec.unit_id}")
        # 
        # updated_units = session.query(SECEdgarUnit).all()
        # updated_units_map = { rec.unit: rec.unit_id for rec in updated_units }

        # session.flush()
        processCompanyFacts(session, job_id, factsfilename, new_accn_nos, set(ciks))

        # # Company Facts
        # new_periodic_accn_nos = set()
        # periodic_filing_info = []
        # report_values_stock = []
        # report_values_flow = []

        # with zipfile.ZipFile(factsfilename, "r") as z:
        #     for company_filename in files_to_extract:
        #         cik_match = re.fullmatch(r"CIK(\d{10,})\.json", company_filename)
        #         if cik_match:
        #             cik = int(cik_match.group(1).lstrip("0"))
        #             if company_filename in z.namelist():
        #                 with z.open(company_filename) as company_fh:
        #                     company_data = json.load(company_fh)
        #                     for reportprefix in company_data["facts"]:
        #                         report_id = updated_report_prefixes_map[reportprefix]
        #                         for metric in company_data["facts"][reportprefix]:
        #                             metric_id = updated_metric_map[metric]
        #                             for unit in company_data["facts"][reportprefix][metric]["units"]:
        #                                 unit_id = updated_units_map[unit]
        #                                 for valrec in company_data["facts"][reportprefix][metric]["units"][unit]:
        #                                     if valrec["accn"] in new_accn_nos:
        #                                         if (
        #                                                 (valrec["accn"] not in new_periodic_accn_nos) and
        #                                                 (valrec["fy"] is not None) and
        #                                                 (valrec["fp"] is not None)
        #                                         ):
        #                                             pfinfo = { k: valrec[k] for k in [
        #                                                     "accn", "form", "filed", "fy", "fp"
        #                                                 ]
        #                                             }
        #                                             periodic_filing_info.append(
        #                                                 SECEdgarPeriodicFilingInfo.from_dict(
        #                                                     job_id=job_id,
        #                                                     cik=cik,
        #                                                     pfinfo=pfinfo
        #                                                 )
        #                                             )
        #                                             # To avoid repeated records
        #                                             new_periodic_accn_nos.add(valrec["accn"])
        #                                         if "start" in valrec and (valrec["start"] is not None):
        #                                             valinfo = { k: valrec[k] for k in [
        #                                                     "accn", "start", "end", "val"
        #                                                 ]
        #                                             }
        #                                             report_values_flow.append(
        #                                                 SECEdgarReportedValuesFlow.from_dict(
        #                                                     job_id=job_id,
        #                                                     cik=cik,
        #                                                     report_id=report_id,
        #                                                     metric_id=metric_id,
        #                                                     unit_id=unit_id,
        #                                                     valinfo=valinfo
        #                                                 )
        #                                             )
        #                                         else:
        #                                             valinfo = { k: valrec[k] for k in [
        #                                                     "accn", "end", "val"
        #                                                 ]
        #                                             }
        #                                             report_values_stock.append(
        #                                                 SECEdgarReportedValuesStock.from_dict(
        #                                                     job_id=job_id,
        #                                                     cik=cik,
        #                                                     report_id=report_id,
        #                                                     metric_id=metric_id,
        #                                                     unit_id=unit_id,
        #                                                     valinfo=valinfo
        #                                                 )
        #                                             )
        # 
        # logger.info(f"Found {len(periodic_filing_info)} new periodic filing information records")
        # session.add_all(periodic_filing_info)

        # logger.info(f"Found {len(report_values_stock)} new stock records")
        # session.add_all(report_values_stock)

        # logger.info(f"Found {len(report_values_flow)} new flow records")
        # session.add_all(report_values_flow)
        session.flush()
    except Exception as ex:
        session.rollback()
        raise(ex)
    else:
        session.commit()

    session.close()
    
    logger.info("pullEdgarData: completed")
    
    return system_ids

def main_cli():
    logger.info("main_cli starting")

    # run migrations
    logger.info("Running migrations")
    migrate()

    # TODO: What do we want for a return from the following?
    pullEdgarCompanyFilingsData()

    logger.info("main_cli exiting")

if __name__ == "__main__":
    main_cli()

