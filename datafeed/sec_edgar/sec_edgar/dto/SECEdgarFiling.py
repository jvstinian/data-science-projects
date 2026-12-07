from sqlalchemy import Column, Text, String, Numeric, Integer, BigInteger, Date, DateTime, func, ForeignKey, ForeignKeyConstraint
from sqlalchemy.types import ARRAY, CHAR
from sqlalchemy.dialects.postgresql import UUID
from sec_edgar.dto.base import Base
from sec_edgar.dto.SECEdgarCompanyAttributes import SECEdgarCompanyAttributes

import uuid


class SECEdgarFiling(Base):
    __tablename__ = "filings"

    jobId = Column(UUID(as_uuid=True), default=uuid.uuid4, primary_key=True)
    createdAt = Column(DateTime, default=func.now())

    cik = Column(BigInteger) # , ForeignKey(["company_attributes.jobId", "company_attributes.cik"]))
    # cik = Column(BigInteger, ForeignKey("company_attributes.cik"))

    accessionNumber    = Column(CHAR(20)  , primary_key=True)
    filingDate         = Column(Date      , nullable=False)
    reportDate         = Column(Date      , nullable=True)
    acceptanceDateTime = Column(DateTime  , nullable=False)
    act                = Column(String(16), nullable=True)
    form               = Column(String(32), nullable=False)
    fileNumber         = Column(String(10) , nullable=True)
    filmNumber         = Column(BigInteger, nullable=True)
    items              = Column(String(64), nullable=True)
    core_type          = Column(String(32), nullable=False)
    size               = Column(BigInteger, nullable=True)

    __table_args__ = (
        ForeignKeyConstraint(
            ["jobId", "cik"],
            ["company_attributes.jobId", "company_attributes.cik"],
        ),
    )

    # accessionNumber              str
    # filingDate                   str Date
    # reportDate                   str 
    # acceptanceDateTime           str
    # act                          str
    # form                         str
    # fileNumber                   str
    # filmNumber                   str
    # items                        str
    # core_type                    str
    # size                       int64
    # isXBRL                     int64
    # isInlineXBRL               int64
    # isXBRLNumeric            float64
    # primaryDocument              str
    # primaryDocDescription        str

    #     accessionNumber    filingDate    reportDate    acceptanceDateTime    act    form    fileNumber    filmNumber    items    core_type    size    isXBRL    isInlineXBRL    isXBRLNumeric    primaryDocument    primaryDocDescription
    # 0    0001921094-26-001121    2026-10-29        2026-10-29T20:17:01.000Z    33    144    001-37580    261502049        144    6056    0    0    0.0    xsl144X01/primary_doc.xml    
    # 1    0001652044-26-000084    2026-10-29    2026-09-30    2026-10-29T00:29:06.000Z    34    10-Q    001-37580    261497085        XBRL    15294960    1    1    1.0    goog-20260930.htm    10-Q
    # 2    0001652044-26-000080    2026-10-28    2026-10-28    2026-10-28T20:01:33.000Z    34    8-K    001-37580    261495664    2.02,9.01    XBRL    814625    1    1    0.0    goog-20261028.htm    8-K
    # 3    0001193125-26-434846    2026-10-27    2026-10-25    2026-10-28T01:35:07.000Z        4                4    31554    0    0    0.0    xslF345X06/ownership.xml    4
    # 4    0001193125-26-434841    2026-10-27    2026-10-25    2026-10-28T01:32:36.000Z        4                4    11218    0    0    0.0    xslF345X06/ownership.xml    4
    
    # counties = Column(Text, default=None)
    # states = Column(Text, default=None)
    # femaCommunity = Column(ARRAY(Text), default=[])
    # usaceDistrict = Column(ARRAY(Text), default=[])
    # usaceDivision = Column(ARRAY(Text), default=[])
    # femaRegion = Column(ARRAY(Integer), default=[])
    # congdist = Column(ARRAY(Text), default=[])
    # aiannh = Column(ARRAY(Text), default=[])
    # sponsors = Column(Text, default=None)
    # organizationRoles = Column(Text, default=None)
    # organizationTypes = Column(Text, default=None)
    # hasRiReport = Column(Text, default=None)
    # hasPiReport = Column(Text, default=None)
    # riReportName = Column(Text, default=None)
    # piReportName = Column(Text, default=None)
    # authorizationCategoryId = Column(Integer, default=None)
    # comments = Column(String(255), default="")
    # constructionEndDate = Column(DateTime, default=None)
    # constructionStartDate = Column(DateTime, default=None)
    # designFlow = Column(Integer, default=None)
    # designFrequency = Column(Numeric, default=None)
    # emergencyPhoneNumber = Column(String(20), default="")
    # floodReductionChannelId = Column(Integer, default=None)
    # historicFloodwallSeepageId = Column(Integer, default=None)
    # historicEmbankmentSandBoilsId = Column(Integer, default=None)
    # historicEmbankmentSeepageId = Column(Integer, default=None)
    # historicFloodwallSandBoilsId = Column(Integer, default=None)
    # embankmentSettingId = Column(Integer, default=None)
    # primaryEmbankmentTypeId = Column(Integer, default=None)
    # primaryFloodwallTypeId = Column(Integer, default=None)
    # floodwallMiles = Column(Numeric, default=0)
    # miles = Column(Numeric, default=0)
    # nonProjMiles = Column(Numeric, default=0)
    # freeboard = Column(Numeric, default=0)
    # lastEditedDate = Column(DateTime, default=None)
    # crestWidth = Column(Numeric, default=None)
    # isUsace = Column(Integer, default=0)
    # lastEditedUserId = Column(Integer, default=None)
    # leveeMiles = Column(Numeric, default=0)
    # name = Column(String(100), default="")
    # nonFederalIeiDate = Column(DateTime, default=None)
    # lastPeriodicInspectionRating = Column(Integer, default=None)
    # lastPeriodicInspectionDate = Column(DateTime, default=None)
    # lastRoutineInspectionRating = Column(Integer, default=None)
    # lastRoutineInspectionDate = Column(DateTime, default=None)
    # palStatusId = Column(Integer, default=None)
    # potentialHazardId = Column(Integer, default=None)
    # priorIds = Column(String(200), default="")
    # ripStatus = Column(Integer, default=None)
    # systemId = Column(BigInteger, nullable=False)
    # lisAlias = Column(String(20), default="")
    # beginLatitude = Column(Numeric, default=None)
    # beginLongitude = Column(Numeric, default=None)
    # endLatitude = Column(Numeric, default=None)
    # endLongitude = Column(Numeric, default=None)
    # lsacRatingName = Column(String(20), default="")
    # nonProj = Column(Integer, default=None)
    # bpotCount = Column(Numeric, default=0)
    # breachCount = Column(Integer, default=0)
    # overtopBreachCount = Column(Integer, default=0)
    # overtopCount = Column(Integer, default=0)
    # performanceEventCount = Column(Integer, default=0)
    # systemName = Column(String(75), default="")
    # stewardOrgIds = Column(ARRAY(Integer), default=[])
    # stationPointCount = Column(Integer, default=0)
    # riskType = Column(Integer, default=None)
    # riskAssessmentDate = Column(DateTime, default=None)
    # negativeInspectionFindings = Column(String(4000), default="")
    # negativeSlraFindings = Column(String(4000), default="")
    # systemTypeId = Column(Integer, default=None)
    # systemType = Column(Text, default=None)
    # interestedAgencyId = Column(Integer, default=None)
    # interestedAgency = Column(String(4000), default="")
    # minHeight = Column(Numeric, default=None)
    # maxHeight = Column(Numeric, default=None)
    # riskActionsOM = Column(String(4000), default="")
    # riskActionsRiskFactors = Column(String(4000), default="")
    # riskActionsUnaccomplished = Column(String(4000), default="")
    # riskConditionsOldFactors = Column(String(4000), default="")
    # riskConditionsNewFactors = Column(String(4000), default="")
    # riskConditionsOther = Column(String(4000), default="")
    # riskConditionsFloodPerformance = Column(String(4000), default="")
    # riskConditionsRecentInspection = Column(String(4000), default="")
    # negativeInspectionFindingsId = Column(Integer, default=None)
    # negativeSlraFindingsId = Column(Integer, default=None)
    # floodSources = Column(String(4000), default="")
    # waterSide = Column(String(10), default="")
    # landSide = Column(String(10), default="")
    # localEmergencyManagementAgency = Column(String(255), default="")
    # minCrestWidth = Column(Numeric, default=0)
    # maxCrestWidth = Column(Numeric, default=0)
    # gageCodes = Column(String(4000), default="")


    # def __repr__(self):
    #     return (
    #         "<USACESegment("
    #         f"id='{self.id}',"
    #         f"createdAt='{self.createdAt}',"
    #         f"systemId='{self.systemId}',"
    #         f"systemType='{self.systemType}',"
    #         f"lastEditedDate='{self.lastEditedDate}',"
    #         f"states='{self.states}',"
    #         "...)>"
    #     )

    @classmethod
    def from_dict_list(cls, job_id: uuid.UUID, cik: int, recentfilings: dict):
        # key_map = {
        #     "accessionNumber": "accessionNumber",
        #     "filingDate": "filingDate",
        #     "reportDate": "reportDate",
        #     "acceptanceDateTime": "acceptanceDateTime",
        #     "act": "act",
        #     "form": "form",
        #     "fileNumber": "fileNumber",
        #     "filmNumber": "filmNumber",
        #     "items": "items",
        #     "core_type": "core_type",
        #     "size": "size",
        # }
        filing_fields = [
            "accessionNumber",
            "filingDate",
            "reportDate",
            "acceptanceDateTime",
            "act",
            "form",
            "fileNumber",
            "filmNumber",
            "items",
            "core_type",
            "size",
            # "isXBRL",
            # "isInlineXBRL",
            # "isXBRLNumeric",
            # "primaryDocument",
            # "primaryDocDescription"
        ]
        zippedfilings = zip(
            *[recentfilings[fld] for fld in filing_fields]
        )
        adjfilings = [
            dict(zip(filing_fields, list(zfiling))) for zfiling in zippedfilings
        ]
        for d in adjfilings:
            if d["reportDate"] == "":
                d["reportDate"] = None
            for k in ["filmNumber", "items", "size"]:
                if d[k] == "":
                    d[k] = None
            if len(d["fileNumber"]) > 9:
                # TODO: address or properly log
                fileNumber = d["fileNumber"]
                print(f"Got file number {fileNumber} of length {len(fileNumber)}")

        filings = [
            cls(
                jobId=job_id,
                cik=cik,
                **adjfiling
            )
            for adjfiling in adjfilings
        ]
        return filings
