#' Identify surveys and efforts with known data issues
#'
#' Identifies surveys and survey efforts with known data issues
#' based on internally maintained MFA reference datasets.
#'
#' @param data Optional data frame containing SurveyId and,
#'   if available, SurveyEffortKey. If SurveyEffortKey is
#'   present, issues are matched at the effort level.
#' @param SurveyId Optional vector of SurveyIds to evaluate.
#' @param Issue Optional character vector specifying issue types.
#'   Options are "Catch discrepancy" and "Extra S&T effort".
#'   Defaults to all issue types.
#' @param SummaryLevel Character. Return issues at the "Effort"
#'   or "Survey" level. Defaults to "Effort".
#'
#' @return A data frame identifying surveys or efforts with
#'   known issues, including the issue type, severity,
#'   description, and reference dataset.
#'
#' @details
#' Catch discrepancies that have been resolved are excluded.
#' Extra Status and Trends efforts are not necessarily erroneous
#' data, but should not be included in Status and Trends analyses.
#' This function identifies issues but does not modify input data
#' or issue warnings.
#'
#' @examples
#' problemSurveys()
#' problemSurveys(SummaryLevel = "Survey")
#' problemSurveys(SurveyId = c(805, 142))
#' problemSurveys(Issue = "Catch discrepancy")
#'
#' 
#' @export
problemSurveys <- function(data = NULL,SurveyId = NULL,Issue = NULL, SummaryLevel = c("Effort", "Survey")) {
  
  SummaryLevel <- match.arg(SummaryLevel)
  
  # Validate input
  if (!is.null(data)) {
    if (!is.data.frame(data)) {
      stop("data must be a data frame.")
    }
    
    if (!"SurveyId" %in% names(data)) {
      stop("data must contain a SurveyId column.")
    }
  }
  
  # Available issue types
  issueTypes <- c(
    "Catch discrepancy",
    "Extra S&T effort"
  )
  
  if (!is.null(Issue)) {
    Issue <- match.arg(
      Issue,
      choices = issueTypes,
      several.ok = TRUE
    )
  }
  
  ##################################################################
  # Catch discrepancies (GitHub issue #17)
  ##################################################################
  
  catchIssues <- Catch_discrepancies |>
    dplyr::filter(Updated == "No" | is.na(Updated)) |>
    dplyr::transmute(
      SurveyId = as.integer(SurveyId),
      SurveyEffortKey = as.integer(SurveyEffortKey),
      Issue = "Catch discrepancy",
      Description = "Do not use these data until verified.",
      Reference = "Catch_discrepancies"
    )
  
  ##################################################################
  # Status and Trends extra efforts (GitHub issue #19)
  ##################################################################
  
  SnTissues <- Status_and_Trends_extra_efforts |>
    dplyr::transmute(
      SurveyId = as.integer(SurveyId),
      SurveyEffortKey = as.integer(SurveyEffortKey),
      Issue = "Extra S&T effort",
      Description = paste(
        "Extra non-S&T effort.",
        "Do not include in Status and Trends analyses unless extra efforts are removed."
      ),
      Reference = "Status_and_Trends_extra_efforts"
    )
  
  ##################################################################
  # Combine all known issues
  ##################################################################
  
  out <- dplyr::bind_rows(
    catchIssues,
    SnTissues
  ) |>
    dplyr::filter(!is.na(SurveyId)) |>
    dplyr::distinct()
  
  ##################################################################
  # Filter by issue type
  ##################################################################
  
  if (!is.null(Issue)) {
    out <- out |>
      dplyr::filter(.data$Issue %in% .env$Issue)
  }
  
  ##################################################################
  # Filter by SurveyId
  ##################################################################
  
  if (!is.null(SurveyId)) {
    out <- out |>
      dplyr::filter(
        .data$SurveyId %in% as.integer(.env$SurveyId)
      )
  }
  
  ##################################################################
  # Match issues to supplied data
  ##################################################################
  
  if (!is.null(data)) {
    
    if ("SurveyEffortKey" %in% names(data)) {
      
      queryKeys <- data |>
        dplyr::transmute(
          SurveyId = as.integer(SurveyId),
          SurveyEffortKey = as.integer(SurveyEffortKey)
        ) |>
        dplyr::distinct()
      
      out <- out |>
        dplyr::semi_join(
          queryKeys,
          by = c("SurveyId", "SurveyEffortKey"),
          na_matches = "never"
        )
      
    } else {
      
      queryKeys <- data |>
        dplyr::transmute(
          SurveyId = as.integer(SurveyId)
        ) |>
        dplyr::distinct()
      
      out <- out |>
        dplyr::semi_join(
          queryKeys,
          by = "SurveyId",
          na_matches = "never"
        )
    }
  }
  
  ##################################################################
  # Summarize at requested level
  ##################################################################
  
  if (SummaryLevel == "survey") {
    
    out <- out |>
      dplyr::group_by(
        SurveyId,
        Issue,
        Description,
        Reference
      ) |>
      dplyr::summarise(
        N_efforts = dplyr::n_distinct(
          SurveyEffortKey,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) |>
      dplyr::arrange(SurveyId, Issue)
    
  } else {
    
    out <- out |>
      dplyr::arrange(SurveyId, SurveyEffortKey, Issue)
  }
  
  return(out)
}
