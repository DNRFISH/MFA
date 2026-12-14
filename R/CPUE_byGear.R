#' CPUE_byGear
#'
#' Calculate catch per unit effort (CPUE) by gear, species, and effort unit
#'
#' Calculates catch per unit effort by survey or survey effort key using
#' catch and effort data returned by \code{\link{FISH_query}}.
#'
#' Primary and alternate effort measurements are treated equally.
#' CPUE is calculated independently for each effort unit using only
#' the catch associated with efforts having valid measurements for
#' that unit.
#'
#' @param catchData A data frame containing catch and effort data,
#'   typically returned by \code{\link{FISH_query}} with
#'   \code{QueryType = "Catch"}.
#'
#' @param SummaryLevel Character string specifying the level of
#'   summarization. Either \code{"Survey"} or \code{"Effort"}.
#'   The default is \code{"Survey"}.
#'
#' @param OutputType Character string specifying the type of output.
#'   Either \code{"Table"} or \code{"Figure"}.
#'   The default is \code{"Table"}.
#'
#' @param Format Character string specifying the table format.
#'   Either \code{"Wide"} or \code{"Long"}.
#'   The default is \code{"Wide"}. Ignored when OutputType is
#'   \code{"Figure"}.
#'
#' @param Unit Optional character vector specifying effort units
#'   to include. The default, \code{NULL}, includes all available
#'   effort units. Units are specified after standardization
#'   (e.g., \code{"Minutes"} rather than \code{"Seconds"}).
#'
#' @return If \code{OutputType = "Table"}, a data frame containing
#'   CPUE summaries by waterbody, survey, gear type, species,
#'   and effort unit.
#'
#'   Long-format output contains the following columns:
#'   \describe{
#'     \item{WaterBodyName}{Name of the waterbody.}
#'     \item{SurveyId}{FISHub survey identifier.}
#'     \item{SurveyEffortKey}{Survey effort key, included when
#'       SummaryLevel is "Effort".}
#'     \item{GearType}{Gear type used to collect the catch.}
#'     \item{Species}{Species associated with the catch.}
#'     \item{Unit}{Standardized effort measurement unit.}
#'     \item{N_efforts}{Number of unique survey effort keys
#'       contributing to the CPUE estimate.}
#'     \item{TotalNumberCaught}{Total catch associated with
#'       efforts having valid measurements for the specified unit.}
#'     \item{TotalEffort}{Total valid effort for the specified unit.}
#'     \item{CPUE}{TotalNumberCaught divided by TotalEffort.}
#'   }
#'
#'   Wide-format output contains separate columns for each
#'   available effort unit, including CPUE, total catch,
#'   total effort, and number of efforts.
#'
#'   If \code{OutputType = "Figure"}, a ggplot object showing
#'   CPUE with separate panels for gear types and effort units.
#'
#' @details
#' Primary and alternate effort measurements are evaluated
#' independently. Missing, non-finite, zero, or negative effort
#' quantities and missing or blank effort units are excluded.
#'
#' Effort measurements reported in seconds are converted to
#' minutes before summarization.
#'
#' When primary and alternate measurements have the same
#' standardized unit and equivalent quantities, only one
#' measurement is retained. Conflicting quantities for the
#' same effort and unit generate an error.
#'
#' Efforts with no valid measurements are excluded and reported
#' in a warning. Limnological sampling records ("LIMNO") are
#' excluded without a warning.
#'
#' Species detected within a survey are included for all valid
#' sampling efforts within that survey. Efforts where a species
#' was not recorded are assigned a catch of zero for that species.
#'
#' CPUE is calculated independently for each effort unit:
#'
#' \deqn{CPUE_u = \frac{\sum C_i}{\sum E_{i,u}}}
#'
#' where the sums include only efforts with valid measurements
#' for effort unit u.
#'
#' Catch totals across different effort units should not be
#' summed because the same catch may contribute to multiple
#' CPUE estimates.
#'
#' CPUE is not standardized across gear types or sampling methods.
#'
#' @examples
#' \dontrun{
#' catchData <- FISH_query(
#'   con,
#'   QueryType = "Catch",
#'   SurveyId = 1162
#' )
#'
#' # Wide-format summary
#' CPUE_byGear(catchData)
#'
#' # Long-format summary
#' CPUE_byGear(catchData, Format = "Long")
#'
#' # Effort-level summary
#' CPUE_byGear(catchData, SummaryLevel = "Effort")
#'
#' # Filter by effort unit
#' CPUE_byGear(catchData, Unit = "Minutes")
#'
#' # Return figure
#' CPUE_byGear(catchData, OutputType = "Figure")
#' }
#'
#' @importFrom dplyr filter mutate if_else select group_by summarize
#' @importFrom dplyr distinct across all_of left_join inner_join
#' @importFrom dplyr anti_join bind_rows coalesce arrange n_distinct first
#' @importFrom tidyr pivot_wider
#' @importFrom ggplot2 ggplot geom_col aes facet_wrap theme_classic
#' @importFrom ggplot2 scale_fill_viridis_d labs theme element_text
#'
#' @export

CPUE_byGear <- function(
    catchData,
    SummaryLevel = "Survey",
    OutputType = "Table",
    Format = "Wide",
    Unit = NULL
) {
  
  # ------------------------------------------------------------
  # 1. Validate arguments
  # ------------------------------------------------------------
  
  SummaryLevel <- match.arg(
    SummaryLevel,
    c("Survey", "Effort")
  )
  
  OutputType <- match.arg(
    OutputType,
    c("Table", "Figure")
  )
  
  Format <- match.arg(
    Format,
    c("Wide", "Long")
  )
  
  # Preserve requested units separately from data column
  selected_units <- Unit
  
  if (!is.null(selected_units)) {
    if (!is.character(selected_units) ||
        anyNA(selected_units) ||
        any(trimws(selected_units) == "")) {
      stop("Unit must be NULL or a character vector of effort units.")
    }
  }
  
  # Required columns
  required_cols <- c(
    "WaterBodyName",
    "SurveyId",
    "SurveyEffortId",
    "SurveyEffortKey",
    "GearType",
    "Species",
    "TotalNumberCaught",
    "EffortNumberofGearUsed",
    "EffortTotalQuantity",
    "EffortTotalMeasurement",
    "EffortAlternateQuantity",
    "EffortAlternateMeasurement"
  )
  
  missing_cols <- setdiff(required_cols, names(catchData))
  
  if (length(missing_cols) > 0) {
    stop(
      "Missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }
  
  
  # ------------------------------------------------------------
  # 2. Remove limnological sampling records
  # ------------------------------------------------------------
  
  catchDataClean <- catchData |>
    mutate(GearType = trimws(GearType)) |>
    filter(GearType != "LIMNO")
  
  if (nrow(catchDataClean) == 0) {
    stop("No fishing effort records are available.")
  }
  
  
  # ------------------------------------------------------------
  # 3. Define grouping variables
  # ------------------------------------------------------------
  
  # Identify individual sampling efforts
  effort_vars <- c(
    "WaterBodyName",
    "SurveyId",
    "SurveyEffortId",
    "SurveyEffortKey",
    "GearType"
  )
  
  # Identify final summary groups
  group_vars <- c(
    "WaterBodyName",
    "SurveyId",
    "GearType"
  )
  
  if (SummaryLevel == "Effort") {
    group_vars <- c(group_vars, "SurveyEffortKey")
  }
  
  
  # ------------------------------------------------------------
  # 4. Extract unique effort records
  # ------------------------------------------------------------
  
  effortData <- catchDataClean |>
    select(
      all_of(effort_vars),
      EffortNumberofGearUsed,
      EffortTotalQuantity,
      EffortTotalMeasurement,
      EffortAlternateQuantity,
      EffortAlternateMeasurement
    ) |>
    distinct()
  
  # Retain all effort identifiers for later validation
  allEfforts <- effortData |>
    select(all_of(effort_vars)) |>
    distinct()
  
  
  # ------------------------------------------------------------
  # 5. Combine primary and alternate measurements
  # ------------------------------------------------------------
  
  effortPrimary <- effortData |>
    select(
      all_of(effort_vars),
      Effort = EffortTotalQuantity,
      Unit = EffortTotalMeasurement
    )
  
  effortAlternate <- effortData |>
    select(
      all_of(effort_vars),
      Effort = EffortAlternateQuantity,
      Unit = EffortAlternateMeasurement
    )
  
  effortLong <- bind_rows(
    effortPrimary,
    effortAlternate
  ) |>
    mutate(
      Unit = trimws(as.character(Unit)),
      Effort = as.numeric(Effort)
    )
  
  
  # ------------------------------------------------------------
  # 6. Remove invalid measurements
  # ------------------------------------------------------------
  
  effortLong <- effortLong |>
    filter(
      !is.na(Effort),
      is.finite(Effort),
      Effort > 0,
      !is.na(Unit),
      Unit != ""
    )
  
  
  # ------------------------------------------------------------
  # 7. Standardize effort units
  # ------------------------------------------------------------
  
  # Convert seconds to minutes before summarizing
  effortLong <- effortLong |>
    mutate(
      Effort = if_else(
        tolower(Unit) == "seconds",
        Effort / 60,
        Effort
      ),
      Unit = if_else(
        tolower(Unit) %in% c("seconds", "minutes"),
        "Minutes",
        Unit
      )
    )
  
  
  # ------------------------------------------------------------
  # 8. Check for duplicate or conflicting measurements
  # ------------------------------------------------------------
  
  # Check whether the same effort and unit have different
  # quantities after standardization.
  #
  # Use a small tolerance to accommodate floating-point
  # differences when converting seconds to minutes.
  
  effortCheck <- effortLong |>
    group_by(across(all_of(c(effort_vars, "Unit")))) |>
    summarize(
      MinEffort = min(Effort),
      MaxEffort = max(Effort),
      .groups = "drop"
    ) |>
    filter(
      abs(MaxEffort - MinEffort) >
        sqrt(.Machine$double.eps) *
        pmax(abs(MaxEffort), abs(MinEffort))
    )
  
  if (nrow(effortCheck) > 0) {
    
    problem_keys <- paste0(effortCheck$SurveyId,"-",unique(effortCheck$SurveyEffortKey))
    
    stop(
      nrow(effortCheck),
      " conflicting effort measurement(s) found for the ",
      "same effort and unit. Review Survey-SurveyEffortKey(s): ",
      paste(problem_keys, collapse = ", ")
    )
  }
  
  # Retain only one measurement per effort and unit
  effortLong <- effortLong |>
    group_by(across(all_of(c(effort_vars, "Unit")))) |>
    summarize(
      Effort = dplyr::first(Effort),
      .groups = "drop"
    )
  
  
  # ------------------------------------------------------------
  # 9. Identify efforts without valid measurements
  # ------------------------------------------------------------
  
  validEfforts <- effortLong |>
    select(all_of(effort_vars)) |>
    distinct()
  
  invalidEfforts <- allEfforts |>
    anti_join(
      validEfforts,
      by = effort_vars
    )
  
  if (nrow(invalidEfforts) > 0) {
    
    warning(
      nrow(invalidEfforts),
      " effort record(s) removed from CPUE calculation ",
      "because no valid effort measurements were available."
    )
  }
  
  if (nrow(effortLong) == 0) {
    stop("No valid effort measurements are available.")
  }
  
  
  # ------------------------------------------------------------
  # 10. Filter requested effort units
  # ------------------------------------------------------------
  
  available_units <- sort(unique(effortLong$Unit))
  
  if (!is.null(selected_units)) {
    
    selected_units <- trimws(selected_units)
    
    missing_units <- setdiff(
      selected_units,
      available_units
    )
    
    if (length(missing_units) > 0) {
      
      warning(
        "Requested effort unit(s) not available: ",
        paste(missing_units, collapse = ", "),
        ". Available units: ",
        paste(available_units, collapse = ", ")
      )
    }
    
    effortLong <- effortLong |>
      filter(Unit %in% selected_units)
  }
  
  if (nrow(effortLong) == 0) {
    stop("No valid effort measurements match the selected units.")
  }
  
  
  # ------------------------------------------------------------
  # 11. Summarize catch by individual effort and species
  # ------------------------------------------------------------
  
  catchByEffort <- catchDataClean |>
    filter(!is.na(Species)) |>
    group_by(
      across(all_of(c(effort_vars, "Species")))
    ) |>
    summarize(
      TotalNumberCaught = sum(
        TotalNumberCaught,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
  
  
  # ------------------------------------------------------------
  # 12. Identify species detected within each survey
  # ------------------------------------------------------------
  
  # Use all survey catch records, including those associated
  # with invalid effort measurements, to identify species
  # detected within a survey.
  
  speciesBySurvey <- catchByEffort |>
    distinct(SurveyId, Species)
  
  if (nrow(speciesBySurvey) == 0) {
    stop("No species records are available for CPUE calculation.")
  }
  
  
  # ------------------------------------------------------------
  # 13. Match catch to each valid effort measurement
  # ------------------------------------------------------------
  
  # Create a record for each valid effort-unit combination
  # and each species detected within that survey.
  #
  # This retains zero catches and ensures that catch and
  # effort are matched before survey-level summarization.
  
  fullDat <- effortLong |>
    inner_join(
      speciesBySurvey,
      by = "SurveyId",
      relationship = "many-to-many"
    ) |>
    left_join(
      catchByEffort,
      by = c(effort_vars, "Species"),
      relationship = "many-to-one"
    ) |>
    mutate(
      TotalNumberCaught = coalesce(
        TotalNumberCaught,
        0
      )
    )
  
  if (nrow(fullDat) == 0) {
    stop("No matching species and valid effort records are available.")
  }
  
  
  # ------------------------------------------------------------
  # 14. Summarize catch and effort by unit
  # ------------------------------------------------------------
  
  allDat <- fullDat |>
    group_by(
      across(
        all_of(
          c(group_vars, "Species", "Unit")
        )
      )
    ) |>
    summarize(
      N_efforts = n_distinct(SurveyEffortKey),
      TotalNumberCaught = sum(TotalNumberCaught),
      TotalEffort = sum(Effort),
      .groups = "drop"
    ) |>
    mutate(
      CPUE = round(
        TotalNumberCaught / TotalEffort,
        2
      )
    ) |>
    select(
      all_of(group_vars),
      Species,
      Unit,
      TotalNumberCaught,
      N_efforts,
      TotalEffort,
      CPUE
    ) |>
    arrange(
      across(all_of(group_vars)),
      Species,
      Unit
    )
  
  
  # ------------------------------------------------------------
  # 15. Return table
  # ------------------------------------------------------------
  
  if (OutputType == "Table") {
    
    # Long format
    if (Format == "Long") {
      return(allDat)
    }
    
    # Wide format
    if (Format == "Wide") {
      
      # Convert unit names into valid column name suffixes
      unitLookup <- data.frame(
        Unit = sort(unique(allDat$Unit))
      )
      
      unitLookup$UnitName <- make.names(
        gsub(
          "[^[:alnum:]]+",
          "_",
          unitLookup$Unit
        ),
        unique = TRUE
      )
      
      wideDat <- allDat |>
        left_join(
          unitLookup,
          by = "Unit",
          relationship = "many-to-one"
        ) |>
        select(-Unit) |>
        pivot_wider(
          id_cols = all_of(
            c(group_vars, "Species")
          ),
          names_from = UnitName,
          values_from = c(
            TotalNumberCaught,
            N_efforts,
            TotalEffort,
            CPUE
          ),
          names_glue = "{.value}_{UnitName}",
          names_vary = "slowest",
          names_sort = TRUE
        )
      
      return(wideDat)
    }
  }
  
  
  # ------------------------------------------------------------
  # 16. Return figure
  # ------------------------------------------------------------
  
  if (OutputType == "Figure") {
    
    if (SummaryLevel == "Survey") {
      
      plotOut <- ggplot(allDat) +
        geom_col(
          aes(
            x = Species,
            y = CPUE,
            fill = factor(SurveyId)
          ),
          position = "dodge"
        ) +
        facet_wrap(
          ~ GearType + Unit,
          scales = "free"
        ) +
        scale_fill_viridis_d() +
        labs(
          x = "Species",
          y = "Catch per unit effort",
          fill = "Survey"
        )
      
    } else {
      
      plotOut <- ggplot(allDat) +
        geom_col(
          aes(
            x = factor(SurveyEffortKey),
            y = CPUE,
            fill = Species
          ),
          position = "dodge"
        ) +
        facet_wrap(
          ~ SurveyId + GearType + Unit,
          scales = "free"
        ) +
        scale_fill_viridis_d() +
        labs(
          x = "Survey Effort Key",
          y = "Catch per unit effort",
          fill = "Species"
        )
    }
    
    plotOut <- plotOut +
      theme_classic() +
      theme(
        axis.text.x = element_text(
          angle = 90,
          vjust = 0.5,
          hjust = 1
        )
      )
    
    return(plotOut)
  }
}
