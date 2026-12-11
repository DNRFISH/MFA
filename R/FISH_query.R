#' FISH_query
#'
#'@description
#' Reads in data from FISHub dynamically to reduce memory burden. Can specify whether to query survey or efforts.
#' Filters allow you to filter by waterbody, surveyID, survey category, year, or gear type
#'
#' @param con A DBI connection to the FISHub database. The connection must
#'   be active when function is called.
#'
#' @param QueryType Character string specifying the type of data to return.
#'   Must be one of `"Survey"`, `"Efforts"`, or `"Catch"`. Defaults to
#'   `"Survey"`.
#'
#' @param MDNRID Character or numeric vector specifying one or more MDNRIDs
#'   to include in the query. If `NULL`, data for all waterbodies are
#'   included, subject to the other filters.
#'
#' @param WaterBodyName Character vector specifying one or more
#'   partial waterbody names to include in the query. Matching is
#'   case-insensitive and returns waterbodies containing any of the
#'   specified text strings. If `NULL`, all waterbodies are included,
#'   subject to the other filters.
#'   
#'@param FMU Character vector specifying one or more Fisheries Management Unit
#'   codes to include in the query. Must be one of: `"LS"`, `"NLM"`, `"CLM"`,
#'   `"SLM"`, `"NLH"`, `"SLH"`, and `"LE"`. If `NULL`, all FMUs are
#'   included, subject to the other filters.
#'
#'@param WaterTypeAbbr Character vector specifying one or more waterbody
#'   types to include in the query. Must be one of: `"GL"` (Great Lakes), 
#'   `"IL"` (Inland Lake), and `"ISR"` (Inland Stream). If `NULL`, all waterbody 
#'   types are included, subject to the other filters.
#'
#'@param SiteName Character vector specifying one or more
#'   partial site names to include in the query. Matching is
#'   case-insensitive and returns surveys at sites containing any of the
#'   specified text strings. If `NULL`, all sites are included,
#'   subject to the other filters.
#'   
#' @param SurveyId Numeric vector specifying one or more Survey IDs to
#'   include in the query. If `NULL`, all surveys matching the other
#'   filters are included.
#'
#' @param SurveyCategory Character vector specifying one or more survey categories 
#' to include in the query. Values must match the survey categories in FISHub. 
#' As of 2026, the only available options for FISHub data entry are `"Status & Trends"`,  
#' `"Discretionary Survey"`, and `"Management Evaluation"` , with more details 
#' provided in the `"SurveyPurpose"` field. **Older data may have other labels**, 
#' including `"Creel Census"`, `"Fish Community"`, `"General Survey"`, `"Limnology"`, 
#' `"Population Estimate"`, `"Population Reduction"`, `"Recruitment Evaluation"`, 
#' `"Recruitment v Evaluation"`, `"Research Project"`, `"Special Study"`, 
#' `"Species Evaluation"`, and `"Stocking Evaluation"`. If `NULL`, surveys of all 
#' categories are included. If you don't find the surveys you are looking
#'   for, try to search the SurveyPurpose.
#'   
#' @param SurveyPurpose Character vector specifying one or more survey
#'   purposes to include in the query. Values must match the survey purposes
#'    in FISHub. As of 2026, the only available options for FISHub data entry are 
#'    `"Creel Survey"`, `"Fish Community"`, `"Fish Kill Investigation"`, `"Habitat Evaluation"`, 
#'    `"Limnology"`, `"Population Reduction"`, `"Population Reduction Evaluation"`,  
#'    `"Regulations Evaluation"`,  `"Research Section Study"`, `"Species Evaluation"`, 
#'    `"Status & Trends"`, and `"Stocking Evaluation"`. **Older data may have other labels**, 
#'    including `"General Survey"`, `"Population Estimate"`, `"Population Reduction Evaluation"`, 
#'    `"Recruitment Evaluation"`,`"Research Project"`, or `"Special Study"`. If `NULL`, 
#'    surveys of all purposes are included. If you don't find the surveys you are looking
#'    for, try to search the SurveyCategory.
#'   
#' @param SurveyProtocol Character vector specifying one or more survey
#'   protocols to include in the query. Values must match the survey protocols
#'   in FISHub. Must be one of `"Single Pass"`,`"Status and Trends"`, or `"Northern Pike Population Estimate"`. 
#'   If `NULL`, surveys of all purposes are included. Note: not all surveys in FISHub have a specified protocol.
#'   For missing surveys, first check whether the SurveyProtocol is listed in FISHub.
#'
#' @param Year Numeric vector specifying one or more years to include in
#'   the query. The year is determined from `SurveyBeginTimestamp`. If
#'   `NULL`, surveys from all years are included, subject to the other
#'   filters.
#'   
#' @param FiscalYear Character vector specifying one or more fiscal years to include in
#'   the query (e.g., `"2025/26"`). If `NULL`, surveys from all years are included, subject to the other
#'   filters.
#'
#' @param GearType Character vector specifying one or more gear types to
#'   include in the query. If `NULL`, efforts using all gear types are
#'   included. When specified, only surveys and efforts associated with the
#'   selected gear types are returned. Must be one of
#'   `"EXPGNET"`, `"TRAPNET"`, `"BOOMSHK"`, `"LMFYKE"`, `"BACKSHK"`,
#'   `"OTHER"`, `"GLGNET"`, `"SMFYKE"`, `"SEINE"`, `"ANGLING"`,
#'   `"LIMNO"`, `"TRAWL"`, `"STRMSHK"`, `"Envelop"`, `"PhotoPt"`,
#'   `"PLNKNET"`, `"VGNET"`, `"TOXSAM"`, `"MNWTRAP"`, `"SRGNET"`,
#'   and `"SETHKS"`. `NA` is also permitted.
#'
#' @param Species Character vector specifying one or more species names to
#'   include in the query. Species names must match the corresponding
#'   species values in FISHub. If `NULL`, records for all species are
#'   included. When specified, the query returns only surveys and efforts
#'   associated with catch records for the selected species; efforts with
#'   no recorded catch of the selected species will therefore be excluded.
#' 
#' 
#' @param Special_Legal_Sizes An optional named numeric vector specifying
#'   species-specific legal-size overrides when summarizing catch data. 
#'   Names must correspond to species names in the FISHub \code{SpeciesStrain} 
#'   table and values must be legal sizes in inches. For example,
#'   \code{c("Largemouth Bass" = 10, "Brook Trout" = 12)} will replace the
#'   default legal sizes for those species. Species not included in this
#'   vector retain their default legal size, if one is defined.
#'   
#'   
#' @details
#' `FISH_query()` dynamically queries FISHub using the supplied filters and
#' collects only the resulting records into R. This approach is intended to
#' reduce memory use compared with retrieving complete database tables.
#'
#' The query combines information from the `WaterBody`, `Survey`,
#' `SurveyPurpose`,`SurveySecondaryPurpose`, `SurveyStatus`, `SurveyEffort`, 
#' `SurveyEffortDetail`, and `Gear` tables. Catch information is subsequently 
#' added using [catchByEffort()].
#'
#' All filter arguments are optional. When multiple filter values are
#' supplied, records matching any of the specified values are retained
#' within each filter, while different filters are applied simultaneously.
#' For example, specifying multiple `SurveyId` values returns data for any
#' of those surveys, while also applying any specified `Year` or `GearType`
#' filters.
#'
#' The `QueryType` argument determines the level of data returned. `"Survey"`
#' returns one row per unique survey, `"Efforts"` returns survey effort-level
#' records, and `"Catch"` returns the combined survey, effort, and catch data.
#'
#' When `GearType` is specified, only surveys and efforts associated with the
#' specified gear types are retained. When `Species` is specified, only
#' surveys and efforts with recorded catch of the specified species are
#' retained. Consequently, specifying `Species` excludes efforts in which
#' the selected species was not caught or was not recorded. This should be
#' considered when using the returned data to calculate catch rates or CPUE.
#'
#' If no records match the specified filters, an empty data frame is returned
#' and a message is printed indicating that no data were found.
#' 
#' Large vectors supplied to filters (e.g., MDNRID) can cause SQL Server
#' query-planning "42000" errors. If encountered, do a query of all data and
#' filter the collected data in R (GitHub issue #22).
#' 
#' @return
#' A data frame containing the requested FISHub data. The structure of the
#' returned data depends on `QueryType`:
#'
#' \itemize{
#'   \item `"Survey"`: One row per unique survey, including waterbody,
#'     survey category, purpose, status, survey dates, and survey-level attributes.
#'   \item `"Efforts"`: Survey- and effort-level records, including survey
#'     information, gear type, effort dates, number of gears used, and
#'     effort quantities and measurements.
#'   \item `"Catch"`: Combined survey-, effort-, and catch-level data,
#'     including species and catch information.
#' }
#'
#' The returned data frame contains only records matching the supplied
#' filter arguments. If no records match the filters, an empty data frame
#' is returned.
#' 
#' @examples
#' \dontrun{
#' #connect to database
#' con <- FISHub_connect()
#' 
#' #single survey; note different query types
#' FISH_Data <- FISH_query(con,QueryType = "Survey",SurveyId = 805)
#' FISH_Data <- FISH_query(con,QueryType = "Efforts",SurveyId = 805)
#' FISH_Data <- FISH_query(con,QueryType = "Catch",SurveyId = 805)
#' 
#' #specify length limits for catch summary 
#' FISH_Data <- FISH_query(
#' con,
#' QueryType = "Catch",
#' SurveyId = 805,
#' Special_Legal_Sizes = c("Largemouth Bass" = 10)
#' )
#' 
#' #all surveys from a waterbody
#' FISH_Data <- FISH_query(con,QueryType = "Survey",WaterBodyName = "Lake Orion")
#' 
#' #all surveys from a FMU
#' FISH_Data <- FISH_query(con,QueryType = "Survey",FMU = "CLM")
#' 
#' #all SnT surveys from 2025
#' FISH_Data <- FISH_query(con,QueryType = "Survey",SurveyCategory = "Status & Trends",Year=2025)
#' 
#' #all surveys that caught bowfin in 2025
#' FISH_Data <- FISH_query(con,QueryType = "Survey",Species="Bowfin",Year=2025)
#' 
#' #disconnect from database
#' DBI::dbDisconnect(con)
#' }
#' 
#' @importFrom dplyr tbl filter select distinct left_join rename inner_join full_join collect compute semi_join
#' @importFrom lubridate year
#' @importFrom rlang .data .env
#' 
#' @export
#'

FISH_query <- function(con,
                       QueryType="Survey",
                       MDNRID = NULL,
                       WaterBodyName = NULL,
                       FMU=NULL,
                       WaterTypeAbbr=NULL,
                       SiteName=NULL,
                       SurveyId=NULL,
                       SurveyCategory=NULL,
                       SurveyPurpose=NULL,
                       SurveyProtocol=NULL,
                       Year=NULL,
                       FiscalYear=NULL,
                       GearType=NULL,
                       Species=NULL,
                       Special_Legal_Sizes = NULL) {

  #check to confirm query type is valid
  if (!QueryType %in% c("Survey", "Efforts", "Catch")) {
    stop("Invalid QueryType. Must be one of: 'Survey', 'Efforts', or 'Catch'.")
  }
  
  
  # --- Begin query ---
  #WaterBody
  WaterBody<-tbl(con, "WaterBody") |>
    filter(IsActive==TRUE)|> #filter out inactive rows to avoid duplicates Issue #1
    left_join(tbl(con, "EntityOrganizationalUnit")|>select(EntityOrganizationalUnitId,UnitReportId),by = "EntityOrganizationalUnitId")|>
    left_join(tbl(con, "Water")|>select(WaterId,WaterTypeId),by = "WaterId")|>
    left_join(tbl(con, "WaterType")|>select(WaterTypeId,Name),by = "WaterTypeId")|>
    left_join(tbl(con, "County")|>select(CountyId,CountyName),by = "CountyId")|>
    mutate(
      FMU = case_when(
        UnitReportId == "NH  " ~ "NLH",
        UnitReportId == "SM  " ~ "SLM",
        UnitReportId == "SH  " ~ "SLH",
        UnitReportId == "ER  " ~ "LE",
        UnitReportId == "CM  " ~ "CLM",
        UnitReportId == "NM  " ~ "NLM",
        UnitReportId == "ES  " ~ "LS",
        UnitReportId == "WS  " ~ "LS",
        TRUE ~ UnitReportId
      )
    )|>
    select(MDNRID,WaterBodyName,FMU,CountyName,Name)|>
    rename(WaterTypeAbbr=Name)|>
    distinct(MDNRID, WaterBodyName, .keep_all = TRUE)#*should we carry over old waterbody ID for unlocated ones?
  
  if(!is.null(MDNRID)){
    WaterBody<-WaterBody|>filter(.data$MDNRID %in% .env$MDNRID)
  }
  
  if (!is.null(WaterBodyName)) {
    
    # Create a fixed-pattern match for each supplied name
    patterns <- lapply(tolower(WaterBodyName), function(x) {
      rlang::expr(
        stringr::str_detect(
          tolower(.data$WaterBodyName),
          stringr::fixed(!!x)
        )
      )
    })
    
    # Combine multiple names using OR
    combined <- Reduce(
      function(x, y) rlang::expr(!!x | !!y),
      patterns
    )
    
    WaterBody <- WaterBody |>
      filter(!!combined)
  }
  
  if(!is.null(FMU)){
    WaterBody<-WaterBody|>filter(.data$FMU %in% .env$FMU)
  }
  if(!is.null(WaterTypeAbbr)){
    WaterBody<-WaterBody|>filter(.data$WaterTypeAbbr %in% .env$WaterTypeAbbr)
  }
  
  #Survey, SurveyCategory, and SurveyStatus ID
  #note differences between front end and back end labels
  #Survey Purpose (backend) = Survey Category (frontend)
  #Survey Secondary Purpose (backend) = Survey Purpose (frontend)
  Survey<-tbl(con, "Survey")|>
    left_join(tbl(con, "Site")|>select(SiteName,SiteId),by = "SiteId")|>
    left_join(tbl(con, "SurveyPurpose")|>select(SurveyPurposeId,Descriptions),by = "SurveyPurposeId")|>
    rename(SurveyCategory=Descriptions)|>
    left_join(tbl(con, "SurveySecondaryPurpose")|>select(SurveySecondaryPurposeId,Descriptions),by = "SurveySecondaryPurposeId")|>
    rename(SurveyPurpose=Descriptions)|>
    left_join(tbl(con, "SurveyStatus")|>select(SurveyStatusId,Descriptions),by = "SurveyStatusId")|>
    rename(SurveyStatus=Descriptions)|>
    mutate(Year=lubridate::year(SurveyBeginTimestamp))|>
    left_join(tbl(con, "FiscalYear")|>select(FiscalYearId,FiscalYearName),by = "FiscalYearId")|>
    rename(FiscalYear=FiscalYearName)|>
    left_join(tbl(con, "SurveyProtocol")|>select(SurveyProtocolId,Name),by = "SurveyProtocolId")|>
    rename(SurveyProtocol=Name)|>
    select(SurveyId,MDNRID,SiteName,SurveyCategory,SurveyPurpose,SurveyStatus,Year,FiscalYear,SurveyBeginTimestamp,SurveyProtocol,FixedOrRandom,SurveyPurposeDescription)
  
  if (!is.null(SiteName)) {
    
    # Create a fixed-pattern match for each supplied name
    patterns <- lapply(tolower(SiteName), function(x) {
      rlang::expr(
        stringr::str_detect(
          tolower(.data$SiteName),
          stringr::fixed(!!x)
        )
      )
    })
    
    # Combine multiple names using OR
    combined <- Reduce(
      function(x, y) rlang::expr(!!x | !!y),
      patterns
    )
    
    Survey <- Survey |>
      filter(!!combined)
  }
  
  if(!is.null(SurveyId)){
      Survey<-Survey|>filter(.data$SurveyId %in% .env$SurveyId)
    }
  if(!is.null(SurveyCategory)){
    if(!any(SurveyCategory%in%c("Creel Census", "Discretionary Survey", "Fish Community", "General Survey", 
                                "Limnology", "Management Evaluation", "Population Estimate", 
                                "Population Reduction", "Recruitment Evaluation", "Recruitment v Evaluation", 
                                "Research Project", "Special Study", "Species Evaluation", "Status & Trends", 
                                "Stocking Evaluation"))){
      stop("Invalid SurveyCategory. Must be one of: Creel Census, Discretionary Survey, Fish Community, General Survey,Limnology,
      Management Evaluation, Population Estimate,Population Reduction, Recruitment Evaluation, Recruitment v Evaluation,
      Research Project, Special Study, Species Evaluation, Status & Trends,Stocking Evaluation")
    }
    Survey<-Survey|>filter(.data$SurveyCategory %in% .env$SurveyCategory)
  }
  if(!is.null(SurveyPurpose)){
    if(!any(SurveyPurpose%in%c("Creel Survey", "Fish Community", "Fish Kill Investigation", 
                               "General Survey", "Habitat Evaluation", "Limnology", "Population Estimate", 
                               "Population Reduction", "Population Reduction Evaluation", "Recruitment Evaluation", 
                               "Regulations Evaluation", "Research Project", "Research Section Study", 
                               "Special Study", "Species Evaluation", "Status & Trends", "Stocking Evaluation"))){
      stop("Invalid SurveyPurpose Must be one of: Creel Survey, Fish Community, Fish Kill Investigation, General Survey,
      Habitat Evaluation, Limnology, Population Estimate, Population Reduction, Population Reduction Evaluation, Recruitment Evaluation,
      Regulations Evaluation, Research Project, Research Section Study, 
      Special Study, Species Evaluation, Status & Trends, Stocking Evaluation")
    }
    Survey<-Survey|>filter(.data$SurveyPurpose %in% .env$SurveyPurpose)
  }
  
  if(!is.null(SurveyProtocol)){
    if(!any(SurveyProtocol%in%c("Single Pass","Status and Trends", "Northern Pike Population Estimate"))){
      stop("Invalid SurveyProtocol Must be one of: Single Pass,Status and Trends, or Northern Pike Population Estimate")
    }
    Survey<-Survey|>filter(.data$SurveyProtocol %in% .env$SurveyProtocol)
  }
  if(!is.null(Year)){
    Survey<-Survey|>filter(.data$Year %in% .env$Year)
  }
  
  if(!is.null(FiscalYear)){
    Survey<-Survey|>
      mutate(FiscalYear=trimws(FiscalYear)) |> 
      filter(.data$FiscalYear %in% .env$FiscalYear)
  }
  
  #join survey and waterbody data
  surveyDat<-WaterBody|>
    inner_join(Survey,by="MDNRID")
  
  #query and export data as needed based on filters and query type
  if (QueryType=="Survey"&&is.null(Species)&&is.null(GearType)) {
    #if it's a survey query and doesn't need catch/effort filters, create output data here
    outDat<-surveyDat|>collect()
  }else{
    #read in effort data
    #SurveyEffort, SurveyEffortDetail and, Gear (issue #9)
    Effort<-tbl(con, "SurveyEffort") |>
      select(SurveyId,SurveyEffortId,SurveyEffortKey,ModuleId)|>
      left_join(tbl(con, "SurveyEffortDetail"),by="SurveyEffortId")|>
      left_join(tbl(con, "Gear") |>select(GearId, GearType),by="GearId")|>
      mutate(GearType=trimws(GearType))|>
      select(SurveyId,SurveyEffortId,SurveyEffortKey,ModuleId,BeginningEffortTimestamp, EndingEffortTimestamp, GearType,EffortNumberofGearUsed, EffortTotalQuantity, 
             EffortTotalMeasurement, EffortAlternateQuantity, EffortAlternateMeasurement)
    
    if(!is.null(GearType)){
      if(!all(GearType%in%c("ANGLING", "BACKSHK", "BOOMSHK", "Envelop", "EXPGNET", "GLGNET",
                        "LMFYKE", "LIMNO", "MNWTRAP", "OTHER", "PhotoPt", "PLNKNET",
                        "SEINE", "SETHKS", "SMFYKE", "SRGNET", "STRMSHK", "TOXSAM",
                        "TRAPNET", "TRAWL", "VGNET"))){
        stop("GearType must be one of ANGLING,BACKSHK,BOOMSHK,Envelop,EXPGNET,GLGNET,LMFYKE,LIMNO,MNWTRAP,OTHER,PhotoPt,PLNKNET,SEINE,SETHKS,SMFYKE,SRGNET,STRMSHK,TOXSAM,TRAPNET,TRAWL,VGNET")
      }
      Effort<-Effort|>filter(.data$GearType %in% .env$GearType)
    }
    
    #join survey and effort data
    surveyEffortDat<-suppressMessages(surveyDat|>
                                        left_join(Effort,by="SurveyId")|>
                                        dplyr::compute())
    
    # Survey query without Species filter
    if (QueryType == "Survey" && is.null(Species)) {
      
      matchingSurveys <- surveyEffortDat |>
        filter(!is.na(GearType)) |>
        distinct(SurveyId)
      
      outDat <- surveyDat |>
        inner_join(matchingSurveys, by = "SurveyId") |>
        collect() |>
        distinct()
    }
    # Efforts query without Species filter
    if (QueryType == "Efforts" && is.null(Species)) {
      outDat<-surveyEffortDat |>
        collect() |>
        distinct()
    }
    # Retrieve catch data if needed
    if (QueryType == "Catch" || !is.null(Species)) {
      
      # Read in catch data
      catchDat <- catchByEffort(
        con,
        surveyEffortDat,
        Special_Legal_Sizes = Special_Legal_Sizes
      ) |>
        collect()
      
      # Filter catch data for Survey and Efforts queries
      if (!is.null(Species)) {
        speciesDat <- catchDat |>
          filter(.data$Species %in% .env$Species)
        
        message(
          "Query only returns surveys/efforts that caught the specified species. It is missing efforts with no capture. Be cautious when calculating CPUE!"
        )
      }
      
      # Survey query
      if (QueryType == "Survey") {
        speciesSurveys <- speciesDat |>
          distinct(SurveyId)
        
        outDat <- surveyDat |>
          collect() |>
          inner_join(speciesSurveys, by = "SurveyId") |>
          distinct()
      }
      
      # Efforts query
      if (QueryType == "Efforts") {
        speciesEfforts <- speciesDat |>
          distinct(SurveyId, ModuleId)
        
        outDat <- surveyEffortDat |>
          collect() |>
          inner_join(
            speciesEfforts,
            by = c("SurveyId", "ModuleId")
          ) |>
          distinct()
      }
      
      # Catch query
      if (QueryType == "Catch") {
        outDat <- surveyEffortDat |>
          collect() |>
          full_join(catchDat, by = c("SurveyId", "ModuleId"))
        
        if (!is.null(Species)) {
          outDat <- outDat |>
            filter(.data$Species %in% .env$Species)
        }
        
        outDat <- outDat |>
          filter(is.na(GearType)|trimws(GearType) != "LIMNO")
        
        if (0 %in% outDat$TotalNumberCaught) {
          warning(
            "Query contains potential presence/absence data, identified with zeros (0). Be cautious when using data!"
          )
        }
      }
    }
  }


  
  ##############################################################################
  ###look for catch discrepancies (see issue #17)
  ##############################################################################
  if(QueryType=="Survey"){
    catchDiscrepancy <- outDat |>
      dplyr::semi_join(
        Catch_discrepancies,
      by = c("SurveyId"))

      if (nrow(catchDiscrepancy) > 0) {
        warning(
          "DO NOT USE THESE DATA UNTIL VERIFIED!!!",
          "\n\nThe following SurveyIDs were identified with catch discrepancies: \n\n",
          paste0(paste(sort(catchDiscrepancy$SurveyId)),collapse = ", "),
          "\n\nSee data(Catch_discrepancies) for reference. Contact MFA team for more information.",
          "\n\nWARNED YOU HAVE BEEN"
        )
      }

    }else{
      catchDiscrepancy <- outDat |>
        dplyr::semi_join(
          Catch_discrepancies,
          by = c("SurveyId","SurveyEffortKey")
          )|>
        select(SurveyId,SurveyEffortKey)|>
        unique()

        if (nrow(catchDiscrepancy) > 0) {
          warning(
            "DO NOT USE THESE DATA UNTIL VERIFIED!!!",
            "\n\nThe following SurveyID-SurveyEffortKey combinations were identified with catch discrepancies: \n\n",
            catchDiscrepancy |>
              arrange(SurveyId, SurveyEffortKey) |>
              with(paste(paste(SurveyId, SurveyEffortKey, sep = "-"), collapse = ", ")),
            "\n\nSee data(Catch_discrepancies) for reference. Contact MFA team for more information.",
            "\n\nWARNED YOU HAVE BEEN"
          )
        }
      }






  ##############################################################################
  ###status and trends surveys with extra efforts (see issue #19)
  ##############################################################################
  #if it's a survey query, just print the warning; no catch/effort data exported yet, so not an issue
  if(QueryType=="Survey"){
    #flag surveys
    SnT_extraEfforts_Surveys <- outDat |>
      mutate(SurveyId=SurveyId)|>
      dplyr::semi_join(
        Status_and_Trends_extra_efforts,
        by = c("SurveyId"))

      if (nrow(SnT_extraEfforts_Surveys) > 0) {
        warning(
          "The following SurveyIDs were identified as S&T surveys with extra (non S&T) efforts: \n\n",
          paste(paste(sort(SnT_extraEfforts_Surveys$SurveyId)),collapse = ", "),
          "\n\nDO NOT USE as part of S&T surveys. Use SurveyCategory='Status & Trends' to filter out.",
          "\nSee data(Status_and_Trends_extra_efforts) for reference. Contact MFA team for more information."
        )
      }
  }else{
    #get extra survey-effort keys
    SnT_extraEfforts <- outDat |>
      mutate(SurveyId=SurveyId)|>
      dplyr::semi_join(
        Status_and_Trends_extra_efforts,
        by = c("SurveyId","SurveyEffortKey") #didn't both with species since the codes are slightly different
      )|>
      select(SurveyId,SurveyEffortKey)|>
      unique()

    if (nrow(SnT_extraEfforts) > 0) {
      #if it's a S&T survey, filter out the extra surveys and print a warning
      if(isTRUE(SurveyCategory == "Status & Trends") ||
         isTRUE(SurveyPurpose == "Status & Trends")){
          outDat<-outDat |>
            mutate(SurveyId=SurveyId)|>
            dplyr::anti_join(
              Status_and_Trends_extra_efforts,
              by = c("SurveyId","SurveyEffortKey") #didn't both with species since the codes are slightly different
            )
          warning("Extra efforts removed from query: ",
                  SnT_extraEfforts |>
                    arrange(SurveyId, SurveyEffortKey) |>
                    with(paste(paste(SurveyId, SurveyEffortKey, sep = "-"), collapse = ", "))
                  )
      }else{
        warning("The following SurveyID-SurveyEffortKey combinations were identified as S&T surveys with extra (non S&T) efforts:\n\n",
                SnT_extraEfforts |>
                  arrange(SurveyId, SurveyEffortKey) |>
                  with(paste(paste(SurveyId, SurveyEffortKey, sep = "-"), collapse = ", ")),
                "\n\nDO NOT USE as part of S&T surveys. Use SurveyCategory='Status & Trends' to filter out.",
                "\n\nWARNED YOU HAVE BEEN")
      }
    }
  }
  ################################################################################
  #print if no data found
  if(nrow(outDat)==0){
    message("No data found. Confirm spelling of query and that data are in FISHub. Contact MFA team for assistance if you believe there are missing data.")
  }
  return(outDat)
}

