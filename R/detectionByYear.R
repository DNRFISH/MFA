#' Summarize species detections by year
#'
#' Creates a species detection timeline or table from catch data
#' returned by \code{\link{FISH_query}}. A species is considered
#' detected when the total number caught during a year is greater
#' than zero.
#'
#' The output also includes the number of unique surveys and
#' sampling efforts conducted during each year.
#'
#' @param catchData A data frame containing catch data,
#'   returned by \code{\link{FISH_query}}.
#' @param OutputType Character string specifying the output type.
#'   Options are \code{"Figure"} (default) or \code{"Table"}.
#'
#' @details
#' Records with missing GearType or a GearType of LIMNO are
#' excluded. Survey year is determined from SurveyBeginTimestamp.
#'
#' Detections are summarized across all included surveys within
#' each year. Years without fishing records are not displayed.
#'
#' Y indicates that a species was detected. N indicates that a
#' species was not detected in the included catch data and does
#' not necessarily indicate species absence.
#'
#' Survey and effort counts are calculated across all included
#' species. An effort is identified by the combination of
#' SurveyId and SurveyEffortKey.
#'
#' If multiple waterbodies are included, a warning is issued
#' because detections are combined across waterbodies.
#'
#' @return A ggplot object when OutputType = "Figure", or a
#'   data frame when OutputType = "Table".
#'
#' @examples
#' \dontrun{
#' # Connect to database
#' con<-FISHub_connect()
#' 
#' #Query data
#' catchData<-FISH_query(con,QueryType = "Catch",WaterBodyName = "Fremont Lake")
#' 
#' # Generate detection timeline
#' detectionByYear(catchData)
#'
#' # Generate detection table
#' detectionByYear(catchData, OutputType = "Table")
#' }
#'
#' @importFrom rlang .data
#' @export

detectionByYear <- function(catchData=NULL,OutputType = "Figure") {
  
  # ----------------------------------------------------------
  # 1. VALIDATE INPUTS
  # ----------------------------------------------------------
  
  OutputType <- match.arg(
    OutputType,
    choices = c("Figure", "Table")
  )
  
  requiredCols <- c(
    "MDNRID",
    "GearType",
    "SurveyBeginTimestamp",
    "Species",
    "TotalNumberCaught",
    "SurveyId",
    "SurveyEffortKey"
  )
  
  missingCols <- setdiff(requiredCols, names(catchData))
  
  if (length(missingCols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missingCols, collapse = ", ")
    )
  }
  
  if (dplyr::n_distinct(catchData$MDNRID, na.rm = TRUE) > 1) {
    warning(
      "Yearly detection summary includes multiple waterbodies."
    )
  }
  
  # ----------------------------------------------------------
  # 2. PREPARE CATCH DATA
  # ----------------------------------------------------------
  
  catchData <- catchData |>
    dplyr::filter(
      !is.na(.data$GearType),
      .data$GearType != "LIMNO"
    ) |>
    dplyr::mutate(
      Year = lubridate::year(.data$SurveyBeginTimestamp),
      Species = as.character(.data$Species)
    ) |>
    dplyr::filter(!is.na(.data$Year))
  
  if (nrow(catchData) == 0) {
    stop("No records with valid survey years found.")
  }
  
  surveyYears <- sort(unique(catchData$Year))
  
  speciesNames <- sort(unique(
    catchData$Species[
      !is.na(catchData$Species) &
        trimws(catchData$Species) != ""
    ]
  ))
  
  # ----------------------------------------------------------
  # 3. SUMMARIZE DETECTIONS BY SPECIES AND YEAR
  # ----------------------------------------------------------
  
  plotData <- catchData |>
    dplyr::filter(
      !is.na(.data$Species),
      trimws(.data$Species) != ""
    ) |>
    dplyr::group_by(.data$Species, .data$Year) |>
    dplyr::summarise(
      Detected = sum(
        .data$TotalNumberCaught,
        na.rm = TRUE
      ) > 0,
      .groups = "drop"
    ) |>
    
    # Include all species-year combinations
    tidyr::complete(
      Species = speciesNames,
      Year = surveyYears,
      fill = list(Detected = FALSE)
    ) |>
    
    # Create detection labels
    dplyr::mutate(
      Detection = ifelse(.data$Detected, "Y", "N"),
      Status = ifelse(
        .data$Detected,
        "Detected",
        "Not detected"
      )
    )
  
  # ----------------------------------------------------------
  # 4. SUMMARIZE SURVEYS AND EFFORTS BY YEAR
  # ----------------------------------------------------------
  
  effortSummary <- catchData |>
    dplyr::group_by(.data$Year) |>
    dplyr::summarise(
      N_Surveys = dplyr::n_distinct(
        .data$SurveyId,
        na.rm = TRUE
      ),
      N_Efforts = dplyr::n_distinct(
        .data$SurveyId,
        .data$SurveyEffortKey,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
  
  summaryData <- effortSummary |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(c("N_Surveys", "N_Efforts")),
      names_to = "Species",
      values_to = "Value"
    ) |>
    dplyr::mutate(
      Species = dplyr::recode(
        .data$Species,
        "N_Surveys" = "N Surveys",
        "N_Efforts" = "N Efforts"
      ),
      Value = as.character(.data$Value)
    )
  
  # ----------------------------------------------------------
  # 5. RETURN TABLE IF REQUESTED
  # ----------------------------------------------------------
  
  if (OutputType == "Table") {
    
    detectionTable <- plotData |>
      dplyr::select(
        Species,
        Year,
        Value = Detection
      )
    
    summaryTable <- summaryData |>
      dplyr::select(
        Species,
        Year,
        Value
      )
    
    out <- dplyr::bind_rows(
      detectionTable,
      summaryTable
    ) |>
      tidyr::pivot_wider(
        names_from = Year,
        values_from = Value,
        names_sort = TRUE
      ) |>
      dplyr::mutate(
        Species = factor(
          .data$Species,
          levels = c(
            speciesNames,
            "N Surveys",
            "N Efforts"
          )
        )
      ) |>
      dplyr::arrange(.data$Species) |>
      dplyr::mutate(
        Species = as.character(.data$Species)
      )
    
    return(as.data.frame(out))
  }
  
  # ----------------------------------------------------------
  # 6. SET FIGURE ROW AND COLUMN ORDER
  # ----------------------------------------------------------
  
  # ggplot displays y-axis levels from bottom to top
  speciesLevels <- c(
    "N Efforts",
    "N Surveys",
    rev(speciesNames)
  )
  
  plotData <- plotData |>
    dplyr::mutate(
      Species = factor(
        .data$Species,
        levels = speciesLevels
      ),
      Year = factor(
        .data$Year,
        levels = surveyYears
      )
    )
  
  summaryData <- summaryData |>
    dplyr::mutate(
      Species = factor(
        .data$Species,
        levels = speciesLevels
      ),
      Year = factor(
        .data$Year,
        levels = surveyYears
      )
    )
  
  # ----------------------------------------------------------
  # 7. CREATE DETECTION TIMELINE
  # ----------------------------------------------------------
  
  p <- ggplot2::ggplot() +
    
    # Detection tiles
    ggplot2::geom_tile(
      data = plotData,
      ggplot2::aes(
        x = .data$Year,
        y = .data$Species,
        fill = .data$Status
      ),
      color = "white",
      linewidth = 0.5
    ) +
    
    # Y/N detection labels
    ggplot2::geom_text(
      data = plotData,
      ggplot2::aes(
        x = .data$Year,
        y = .data$Species,
        label = .data$Detection,
        color = .data$Status
      ),
      size = 3.5
    ) +
    
    # Survey and effort counts
    ggplot2::geom_text(
      data = summaryData,
      ggplot2::aes(
        x = .data$Year,
        y = .data$Species,
        label = .data$Value
      ),
      fontface = "bold",
      size = 3.5
    ) +
    
    # Detection colors
    ggplot2::scale_fill_manual(
      values = c(
        "Detected" = "#277C78",
        "Not detected" = "#E5E5E5"
      ),
      breaks = c("Detected", "Not detected"),
      limits = c("Detected", "Not detected"),
      drop = FALSE
    ) +
    
    # Contrasting text colors
    ggplot2::scale_color_manual(
      values = c(
        "Detected" = "white",
        "Not detected" = "black"
      ),
      guide = "none"
    ) +
    
    # Explicit axis ordering
    ggplot2::scale_y_discrete(
      limits = speciesLevels,
      drop = FALSE
    ) +
    
    ggplot2::scale_x_discrete(
      limits = as.character(surveyYears),
      drop = FALSE,
      position = "top"
    ) +
    
    # Figure labels
    ggplot2::labs(
      title = "Species Detection by Year",
      subtitle = "Y = Detected; N = Not detected",
      x = NULL,
      y = NULL,
      fill = "Detection Status",
      caption = paste(
        "Non-detection does not necessarily",
        "indicate species absence."
      ),
      alt = paste(
        "Species detection timeline for",
        length(speciesNames),
        "species across",
        length(surveyYears),
        "surveyed years.",
        "Survey and effort totals appear below",
        "the species detection history."
      )
    ) +
    
    # Figure theme
    ggplot2::theme_minimal(base_size = 12) +
    
    ggplot2::theme(
      panel.grid = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(
        size = 10
      ),
      legend.position = "none",
      plot.title = ggplot2::element_text(
        face = "bold"
      ),
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.caption = ggplot2::element_text(hjust = 0)
    )
  
  return(p)
}


