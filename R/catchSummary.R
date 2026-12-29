#' catchSummary
#'
#' Summarizes catch data returned by [FISH_query()] to produce one row
#' for each survey and species combination. The summary includes total
#' catch, weighted average length, minimum and maximum length, and the
#' number and percentage of fish meeting the statewide or other specified
#' legal minimum size limit.
#'
#' @param catchData A data frame returned by [FISH_query()] with
#'   `QueryType = "Catch"`. The data must contain `SurveyId`, `Species`,
#'   `GearType`, `TotalNumberCaught`, `LengthAverage`, `LengthMinimum`,
#'   `LengthMaximum`, and `N_legal`.
#'   
#' @return A data frame with one row per survey and species combination.
#'   Columns include total catch, weighted average length, minimum and
#'   maximum length, number of legal fish, and percentage of fish that
#'   meet  statewide or other specified legal minimum size limit.
#'
#' @examples
#' \dontrun{
#' #connect to database
#' con <- FISHub_connect()
#' 
#' catchData<-FISH_query(con,QueryType = "Catch",SurveyId = 805)
#' catchSum <- catchSummary(catchData)
#' 
#' #' #disconnect from database
#' DBI::dbDisconnect(con)
#' }
#' 
#' @importFrom dplyr filter mutate group_by summarize '%>%'
#' 
#' @export



#NOTE: avg length doesn't currently line up with SFRs because of data issues identifed during FISH development

catchSummary <- function(catchData) {
  
  if(!"TotalNumberCaught" %in% names(catchData)){
    stop("No catch data included. Need to provide catch data from FISH_query")
  }
  
  #do a check to see if multiple efforts are included in the table
  if (length(unique(catchData$GearType)) > 1) {
    message(paste0("Warning: ",
                   length(unique(catchData$GearType)),
                   " different gears included in catch summary data"))
  }
  
  #Check for potential P/A data
  nZerosOnly <- catchData %>%
    filter(!is.na(Species), TotalNumberCaught == 0) %>%
    nrow()
  
  if (nZerosOnly > 0) {
    warning(
      paste0(
        nZerosOnly,
        " catch records have a species with zero fish reported. ",
        "These may represent presence-only records. ",
        "Verify interpretation of zeros before using data!"
      ),
      call. = FALSE
    )
  }
  
  outTab <- catchData %>%
    filter(!is.na(TotalNumberCaught)) %>%
    mutate(w = TotalNumberCaught) %>%
    group_by(SurveyId, Species) %>%
    summarize(
      ZeroCatch = any(w == 0),
      TotalNumberCaught = if (ZeroCatch) NA_real_ else sum(w),
      LengthAverage = if (ZeroCatch || all(is.na(LengthAverage))) {
        NA_real_
      } else {
        round(weighted.mean(LengthAverage, w, na.rm = TRUE), 2)
      },
      LengthMinimum = if (ZeroCatch || all(is.na(LengthMinimum))) {
        NA_real_
      } else {
        min(LengthMinimum, na.rm = TRUE)
      },
      LengthMaximum = if (ZeroCatch || all(is.na(LengthMaximum))) {
        NA_real_
      } else {
        max(LengthMaximum, na.rm = TRUE)
      },
      N_legal = if (ZeroCatch || all(is.na(N_legal))) {
        NA_real_
      } else {
        sum(N_legal, na.rm = TRUE)
      },
      PctLegal = round(100 * N_legal / TotalNumberCaught, 0),
      .groups = "drop"
    )
  
  # Issue a single warning
  if (any(outTab$ZeroCatch)) {
    warning(
      "One or more species have zero catch records indicating potential presence-only data. Summary statistics have been set to NA.",
      call. = FALSE
    )
  }
  
  # Remove temporary flag
  outTab <- outTab %>%
    select(-ZeroCatch)
  
  return(outTab)
}


