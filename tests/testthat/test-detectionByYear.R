# ------------------------------------------------------------
# SETUP: QUERY LIVE FISHUB DATA
# ------------------------------------------------------------

con <- FISHub_connect()

expect_warning(catchData <-FISH_query(con,QueryType = "Catch",WaterBodyName = "Fremont Lake"),"zeros")


# Prepare reference data for testing
referenceData <- catchData |>
  dplyr::filter(
    !is.na(GearType),
    GearType != "LIMNO"
  ) |>
  dplyr::mutate(
    Year = lubridate::year(SurveyBeginTimestamp)
  ) |>
  dplyr::filter(!is.na(Year))

years <- sort(unique(referenceData$Year))


# ------------------------------------------------------------
# TEST 1: LIVE DATA
# ------------------------------------------------------------

test_that("Fremont Lake contains valid historical catch data", {
  
  expect_gt(nrow(catchData), 0)
  
  expect_equal(
    dplyr::n_distinct(catchData$MDNRID, na.rm = TRUE),
    1L
  )
  
  expect_gt(nrow(referenceData), 0)
  
  expect_gt(length(years), 1)
  
})


# ------------------------------------------------------------
# TEST 2: FIGURE OUTPUT
# ------------------------------------------------------------

test_that("detectionByYear returns a valid figure", {
  
  # Default output
  fig <- detectionByYear(catchData)
  
  expect_s3_class(fig, "ggplot")
  
  # Explicit figure output
  figExplicit <- detectionByYear(
    catchData,
    OutputType = "Figure"
  )
  
  expect_s3_class(figExplicit, "ggplot")
  
  # Confirm figure builds and renders
  expect_no_error(ggplot2::ggplot_build(fig))
  
  expect_no_error(ggplot2::ggplotGrob(fig))
  
})


# ------------------------------------------------------------
# TEST 3: TABLE STRUCTURE
# ------------------------------------------------------------

test_that("detectionByYear returns a correctly formatted table", {
  
  out <- detectionByYear(
    catchData,
    OutputType = "Table"
  )
  
  expect_s3_class(out, "data.frame")
  
  expect_gt(nrow(out), 2)
  
  # Correct columns and chronological year order
  expect_equal(
    names(out),
    c("Species", as.character(years))
  )
  
  # Summary rows at bottom
  expect_equal(
    tail(out$Species, 2),
    c("N Surveys", "N Efforts")
  )
  
  # No duplicate species
  expect_equal(anyDuplicated(out$Species), 0L)
  
  speciesData <- out |>
    dplyr::filter(
      !Species %in% c("N Surveys", "N Efforts")
    )
  
  # Species ordered alphabetically
  expect_equal(
    speciesData$Species,
    sort(speciesData$Species)
  )
  
  # All expected species are included
  expectedSpecies <- referenceData |>
    dplyr::filter(!is.na(Species), Species != "") |>
    dplyr::pull(Species) |>
    unique() |>
    sort()
  
  expect_equal(
    speciesData$Species,
    expectedSpecies
  )
  
  # All detection values are Y or N
  detectionValues <- unlist(
    speciesData[, -1, drop = FALSE],
    use.names = FALSE
  )
  
  expect_true(all(detectionValues %in% c("Y", "N")))
  
  expect_false(anyNA(detectionValues))
  
})


# ------------------------------------------------------------
# TEST 4: DETECTION ACCURACY
# ------------------------------------------------------------

test_that("detectionByYear correctly identifies species detections", {
  
  out <- detectionByYear(
    catchData,
    OutputType = "Table"
  )
  
  speciesData <- out |>
    dplyr::filter(
      !Species %in% c("N Surveys", "N Efforts")
    )
  
  # Independently calculate detections for every species-year
  for (yr in years) {
    
    for (sp in speciesData$Species) {
      
      totalCatch <- sum(
        referenceData$TotalNumberCaught[
          which(
            referenceData$Year == yr &
              referenceData$Species == sp
          )
        ],
        na.rm = TRUE
      )
      
      expected <- ifelse(totalCatch > 0, "Y", "N")
      
      observed <- speciesData[
        speciesData$Species == sp,
        as.character(yr)
      ]
      
      expect_equal(
        observed,
        expected,
        info = paste("Species:", sp, "| Year:", yr)
      )
      
    }
    
  }
  
})


# ------------------------------------------------------------
# TEST 5: SURVEY COUNTS
# ------------------------------------------------------------

test_that("detectionByYear correctly calculates annual survey counts", {
  
  out <- detectionByYear(
    catchData,
    OutputType = "Table"
  )
  
  for (yr in years) {
    
    yearData <- referenceData |>
      dplyr::filter(Year == yr)
    
    expected <- length(
      unique(
        yearData$SurveyId[!is.na(yearData$SurveyId)]
      )
    )
    
    observed <- as.numeric(
      out[
        out$Species == "N Surveys",
        as.character(yr)
      ]
    )
    
    expect_equal(
      observed,
      expected,
      info = paste("Survey count | Year:", yr)
    )
    
  }
  
})


# ------------------------------------------------------------
# TEST 6: EFFORT COUNTS
# ------------------------------------------------------------

test_that("detectionByYear correctly calculates annual effort counts", {
  
  out <- detectionByYear(
    catchData,
    OutputType = "Table"
  )
  
  for (yr in years) {
    
    expected <- referenceData |>
      dplyr::filter(
        Year == yr,
        !is.na(SurveyId),
        !is.na(SurveyEffortKey)
      ) |>
      dplyr::distinct(
        SurveyId,
        SurveyEffortKey
      ) |>
      nrow()
    
    observed <- as.numeric(
      out[
        out$Species == "N Efforts",
        as.character(yr)
      ]
    )
    
    expect_equal(
      observed,
      expected,
      info = paste("Effort count | Year:", yr)
    )
    
  }
  
})


# ------------------------------------------------------------
# TEST 7: FIGURE AXIS ORDER
# ------------------------------------------------------------

test_that("detectionByYear figure axes are correctly ordered", {
  
  fig <- detectionByYear(catchData)
  
  builtPlot <- ggplot2::ggplot_build(fig)
  
  yLevels <- builtPlot$layout$panel_scales_y[[1]]$get_limits()
  
  xLevels <- builtPlot$layout$panel_scales_x[[1]]$get_limits()
  
  # Summary rows appear at bottom
  expect_equal(
    head(yLevels, 2),
    c("N Efforts", "N Surveys")
  )
  
  # Species appear alphabetically from top to bottom
  speciesLevels <- rev(yLevels[-c(1, 2)])
  
  expect_equal(
    speciesLevels,
    sort(speciesLevels)
  )
  
  # Years appear chronologically
  expect_equal(
    xLevels,
    as.character(years)
  )
  
})


# ------------------------------------------------------------
# TEST 8: FIGURE LABELS
# ------------------------------------------------------------

test_that("detectionByYear figure contains correct label types", {
  
  fig <- detectionByYear(catchData)
  
  builtPlot <- ggplot2::ggplot_build(fig)
  
  out <- detectionByYear(
    catchData,
    OutputType = "Table"
  )
  
  nSpecies <- nrow(out) - 2
  
  # Detection text layer
  figureDetections <- builtPlot$data[[2]]$label
  
  expect_true(
    all(figureDetections %in% c("Y", "N"))
  )
  
  expect_equal(
    length(figureDetections),
    nSpecies * length(years)
  )
  
  # Survey and effort text layer
  figureCounts <- builtPlot$data[[3]]$label
  
  expect_true(
    all(grepl("^[0-9]+$", figureCounts))
  )
  
  expect_equal(
    length(figureCounts),
    2 * length(years)
  )
  
})


# ------------------------------------------------------------
# TEST 9: MULTIPLE WATERBODIES
# ------------------------------------------------------------

test_that("detectionByYear warns when multiple waterbodies are included", {
  
  multiWaterData <- catchData
  
  multiWaterData$MDNRID <- as.character(
    multiWaterData$MDNRID
  )
  
  multiWaterData$MDNRID[1] <- "TEST_WATERBODY"
  
  expect_warning(
    detectionByYear(multiWaterData),
    "multiple waterbodies"
  )
  
})


# ------------------------------------------------------------
# TEST 10: INVALID INPUTS
# ------------------------------------------------------------

test_that("detectionByYear handles invalid inputs", {
  
  # Invalid output type
  expect_error(
    detectionByYear(
      catchData,
      OutputType = "Invalid"
    )
  )
  
  # Missing required column
  expect_error(
    detectionByYear(
      dplyr::select(catchData, -Species)
    ),
    "Missing required columns"
  )
  
  # Empty data
  expect_error(
    detectionByYear(catchData[0, ]),
    "No records"
  )
  
  # No fish data
  limnoData <- catchData
  limnoData$GearType <- "LIMNO"
  
  expect_error(
    detectionByYear(limnoData),
    "No records"
  )
  
})

# ------------------------------------------------------------
# TEST 11: KNOWN SPECIES DETECTIONS - Note some data not in FISHub
# ------------------------------------------------------------

test_that("detectionByYear matches known species detections", {
  
  out <- detectionByYear(
    catchData,
    OutputType = "Table"
  )
  
  knownDetections <- data.frame(
    Species = rep(
      c("Black Crappie", "Smallmouth Bass", "Warmouth"),
      each = 8
    ),
    Year = rep(
      c(1981, 1983, 1984, 1985, 1990, 1997, 2009, 2025),
      times = 3
    ),
    Detection = c(
      # Black Crappie
      "Y", "N", "Y", "Y", "Y", "Y", "Y", "Y",
      # Smallmouth Bass
      "N", "Y", "Y", "N", "N", "Y", "Y", "Y",
      # Warmouth
      "N", "N", "N", "Y", "N", "N", "N", "N"
    )
  )
  
  for (i in seq_len(nrow(knownDetections))) {
    
    sp <- knownDetections$Species[i]
    yr <- as.character(knownDetections$Year[i])
    expected <- knownDetections$Detection[i]
    
    observed <- out[out$Species == sp, yr]
    
    expect_equal(
      observed,
      expected,
      info = paste("Species:", sp, "| Year:", yr)
    )
    
  }
  
})

DBI::dbDisconnect(con)