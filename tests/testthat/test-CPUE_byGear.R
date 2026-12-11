
# ------------------------------------------------------------
# CPUE_byGear tests
# ------------------------------------------------------------

library(dplyr)

con <- FISHub_connect()

# Query live FISHub data
#survey verified by JB
catch8914 <- FISH_query(
  con,
  QueryType = "Catch",
  SurveyId = 8914
)

#survey verified by JB
catchMultiple <- FISH_query(
  con,
  QueryType = "Catch",
  SurveyId = c(8913, 8914)
)

#survey verified by AM
catch149 <- FISH_query(
  con,
  QueryType = "Catch",
  SurveyId = 149
)

#snt survey with alternate units
catch424 <- FISH_query(
  con,
  QueryType = "Catch",
  SurveyId = 424
)

# ------------------------------------------------------------
# 1. Known CPUE value
# ------------------------------------------------------------

test_that("Bluegill CPUE in large-mesh fyke nets is correct", {
  
  result <- CPUE_byGear(catch8914)
  
  bg <- result |>
    filter(
      Species == "Bluegill",
      GearType == "LMFYKE"
    )
  
  expect_equal(nrow(bg), 1L)
  
  # Previously verified value from JB
  expect_equal(round(bg$CPUE_Net_Nights, 1), 14.2)
})


# ------------------------------------------------------------
# 2. Multiple surveys do not affect individual survey CPUE
# ------------------------------------------------------------

test_that("CPUE is consistent when multiple surveys are queried", {
  
  single <- CPUE_byGear(
    catch8914,
    Format = "Long"
  )
  
  multiple <- CPUE_byGear(
    catchMultiple,
    Format = "Long"
  ) |>
    filter(SurveyId == 8914)
  
  expect_gt(nrow(single), 0L)
  
  expect_equal(single, multiple)
  
  bg <- multiple |>
    filter(
      Species == "Bluegill",
      GearType == "LMFYKE",
      Unit == "Net Nights"
    )
  
  expect_equal(nrow(bg), 1L)
  expect_equal(round(bg$CPUE, 1), 14.2)
})


# ------------------------------------------------------------
# 3. Effort-level output has unique rows
# ------------------------------------------------------------

test_that("Effort-level CPUE has unique effort-species-unit rows", {
  
  result <- CPUE_byGear(
    catch8914,
    SummaryLevel = "Effort",
    Format = "Long"
  )
  
  expect_gt(nrow(result), 0L)
  
  expect_equal(
    n_distinct(result$SurveyEffortKey),
    8L
  )
  
  expect_equal(
    nrow(result),
    nrow(
      result |>
        distinct(
          SurveyId,
          SurveyEffortKey,
          GearType,
          Species,
          Unit
        )
    )
  )
  
  expect_true(all(result$N_efforts == 1))
})


# ------------------------------------------------------------
# 4. Zero catches are explicitly represented
# ------------------------------------------------------------

test_that("Zero catches are retained in experimental gill nets", {
  
  result <- CPUE_byGear(
    catch8914,
    SummaryLevel = "Effort",
    Format = "Long"
  )
  
  expGill <- result |>
    filter(
      GearType == "EXPGNET",
      Unit == "Net Nights"
    )
  
  expect_equal(nrow(expGill), 5L)
  
  expect_true(all(expGill$TotalEffort == 1))
  expect_true(all(expGill$TotalNumberCaught == 0))
  expect_true(all(expGill$CPUE == 0))
})


# ------------------------------------------------------------
# 5. Zero-catch efforts contribute to survey-level CPUE
# ------------------------------------------------------------

test_that("Zero-catch efforts contribute to survey-level CPUE", {
  
  # Independently calculate total electrofishing effort
  rawEffort <- catch149 |>
    filter(GearType == "BOOMSHK") |>
    distinct(
      SurveyEffortId,
      SurveyEffortKey,
      EffortTotalMeasurement,
      EffortTotalQuantity
    ) |>
    filter(
      is.finite(EffortTotalQuantity),
      EffortTotalQuantity > 0,
      EffortTotalMeasurement %in% c("Seconds", "Minutes")
    ) |>
    mutate(
      Minutes = if_else(
        EffortTotalMeasurement == "Seconds",
        EffortTotalQuantity / 60,
        EffortTotalQuantity
      )
    )
  
  expectedEffort <- sum(rawEffort$Minutes)
  
  # Independently calculate Muskellunge catch
  expectedCatch <- catch149 |>
    filter(
      GearType == "BOOMSHK",
      Species == "Muskellunge"
    ) |>
    semi_join(
      rawEffort,
      by = c("SurveyEffortId", "SurveyEffortKey")
    ) |>
    summarize(
      Catch = sum(TotalNumberCaught, na.rm = TRUE)
    ) |>
    pull(Catch)
  
  # Confirm that the survey actually contains zero-catch
  # efforts for Muskellunge
  # Identify efforts with positive Muskellunge catches
  positiveEfforts <- catch149 |>
    filter(
      GearType == "BOOMSHK",
      Species == "Muskellunge",
      TotalNumberCaught > 0
    ) |>
    distinct(SurveyEffortId, SurveyEffortKey)
  
  # Identify valid efforts where no Muskellunge were caught
  zeroEfforts <- rawEffort |>
    anti_join(
      positiveEfforts,
      by = c("SurveyEffortId", "SurveyEffortKey")
    )
  
  # Confirm that zero-catch efforts exist
  expect_gt(nrow(zeroEfforts), 0L)
  
  result <- CPUE_byGear(
    catch149,
    SummaryLevel = "Survey",
    Format = "Long"
  )
  
  mus <- result |>
    filter(
      GearType == "BOOMSHK",
      Species == "Muskellunge",
      Unit == "Minutes"
    )
  
  expect_equal(nrow(mus), 1L)
  
  expect_equal(mus$TotalEffort, expectedEffort)
  
  expect_equal(mus$TotalNumberCaught, expectedCatch)
  
  expect_equal(
    mus$N_efforts,
    n_distinct(rawEffort$SurveyEffortKey)
  )
  
  expect_equal(
    mus$CPUE,
    round(expectedCatch / expectedEffort, 2)
  )
})


# ------------------------------------------------------------
# 6. Multiple effort units are handled independently
# ------------------------------------------------------------

test_that("CPUE correctly matches catch and effort for each unit", {

  # Identify unique raw effort records
  rawEffort <- catch424 |>
    distinct(
      SurveyId,
      SurveyEffortId,
      SurveyEffortKey,
      GearType,
      EffortTotalQuantity,
      EffortTotalMeasurement,
      EffortAlternateQuantity,
      EffortAlternateMeasurement
    )
  
  # Identify available units directly from raw data
  rawUnits <- bind_rows(
    rawEffort |>
      transmute(
        SurveyId,
        GearType,
        Quantity = EffortTotalQuantity,
        Unit = EffortTotalMeasurement
      ),
    rawEffort |>
      transmute(
        SurveyId,
        GearType,
        Quantity = EffortAlternateQuantity,
        Unit = EffortAlternateMeasurement
      )
  ) |>
    filter(
      is.finite(Quantity),
      Quantity > 0,
      !is.na(Unit),
      trimws(Unit) != ""
    ) |>
    mutate(
      Unit = trimws(Unit),
      Unit = if_else(
        tolower(Unit) %in% c("seconds", "minutes"),
        "Minutes",
        Unit
      )
    ) |>
    distinct(SurveyId, GearType, Unit)
  
  # Find survey-gear combinations with multiple units
  multiUnit <- rawUnits |>
    count(SurveyId, GearType, name = "N_units") |>
    filter(N_units > 1)
  
  # Fail if the selected surveys do not actually test
  # multiple effort units
  expect_gt(
    nrow(multiUnit),
    0L
  )
  
  result <- CPUE_byGear(
    catch424,
    Format = "Long"
  )
  
  multiResult <- result |>
    semi_join(
      multiUnit,
      by = c("SurveyId", "GearType")
    )
  
  expect_gt(nrow(multiResult), 0L)
  
  # Independently verify each species-gear-unit estimate
  for (i in seq_len(nrow(multiResult))) {
    
    row <- multiResult[i, ]
    
    survey <- row$SurveyId
    gear <- row$GearType
    species <- row$Species
    unit <- row$Unit
    
    # Extract raw effort for this survey and gear
    effort <- rawEffort |>
      filter(
        SurveyId == survey,
        GearType == gear
      )
    
    # Standardize primary and alternate quantities
    effort <- effort |>
      mutate(
        PrimaryQuantity = if_else(
          tolower(trimws(EffortTotalMeasurement)) == "seconds",
          EffortTotalQuantity / 60,
          EffortTotalQuantity
        ),
        AlternateQuantity = if_else(
          tolower(trimws(EffortAlternateMeasurement)) == "seconds",
          EffortAlternateQuantity / 60,
          EffortAlternateQuantity
        ),
        PrimaryUnit = if_else(
          tolower(trimws(EffortTotalMeasurement)) %in%
            c("seconds", "minutes"),
          "Minutes",
          trimws(EffortTotalMeasurement)
        ),
        AlternateUnit = if_else(
          tolower(trimws(EffortAlternateMeasurement)) %in%
            c("seconds", "minutes"),
          "Minutes",
          trimws(EffortAlternateMeasurement)
        )
      )
    
    # Select the appropriate quantity for the target unit
    # without counting both measurements
    validEffort <- effort |>
      mutate(
        Quantity = case_when(
          PrimaryUnit == unit &
            is.finite(PrimaryQuantity) &
            PrimaryQuantity > 0 ~ PrimaryQuantity,
          
          AlternateUnit == unit &
            is.finite(AlternateQuantity) &
            AlternateQuantity > 0 ~ AlternateQuantity,
          
          TRUE ~ NA_real_
        )
      ) |>
      filter(!is.na(Quantity)) |>
      distinct(
        SurveyEffortId,
        SurveyEffortKey,
        Quantity
      )
    
    expectedEffort <- sum(validEffort$Quantity)
    
    # Include catch only from efforts with the target unit
    expectedCatch <- catch424 |>
      filter(
        SurveyId == survey,
        GearType == gear,
        Species == species
      ) |>
      semi_join(
        validEffort,
        by = c("SurveyEffortId", "SurveyEffortKey")
      ) |>
      summarize(
        Catch = sum(TotalNumberCaught, na.rm = TRUE)
      ) |>
      pull(Catch)
    
    expect_equal(
      row$TotalEffort,
      expectedEffort
    )
    
    expect_equal(
      row$TotalNumberCaught,
      expectedCatch
    )
    
    expect_equal(
      row$N_efforts,
      n_distinct(validEffort$SurveyEffortKey)
    )
    
    expect_equal(
      row$CPUE,
      round(expectedCatch / expectedEffort, 2)
    )
  }
})


# ------------------------------------------------------------
# 7. Filtering by gear does not change CPUE
# ------------------------------------------------------------

test_that("Filtering catch data by gear preserves CPUE estimates", {
  
  full <- CPUE_byGear(
    catch8914,
    Format = "Long"
  )
  
  filteredData <- catch8914 |>
    filter(GearType == "LMFYKE")
  
  filtered <- CPUE_byGear(
    filteredData,
    Format = "Long"
  )
  
  expect_gt(nrow(filtered), 0L)
  
  expect_true(all(filtered$GearType == "LMFYKE"))
  
  # Species availability may differ after filtering.
  # Compare species represented in both outputs.
  expected <- full |>
    filter(GearType == "LMFYKE") |>
    semi_join(
      filtered,
      by = c(
        "SurveyId",
        "GearType",
        "Species",
        "Unit"
      )
    )
  
  expect_equal(filtered, expected)
})


# ------------------------------------------------------------
# 8. Filtering by species does not change CPUE
#***this one currently doesn't match because it filters by catch... do we want it to??'
# ------------------------------------------------------------

# test_that("Filtering CPUE output by species preserves estimates", {
#   
#   full <- CPUE_byGear(
#     catch149,
#     Format = "Long"
#   )
#   
#   # Retain effort records when filtering by species
#   catch149_musFilter <- FISH_query(con,QueryType = "Catch",Species = "Muskellunge",GearType = "BOOMSHK",SurveyId = 149)
#   
#   filtered <- CPUE_byGear(
#     catch149_musFilter,
#     Format = "Long"
#   )
#   
#   expected <- full |>
#     filter(Species == "Muskellunge",GearType=="BOOMSHK")
#   
#   expect_gt(nrow(filtered), 0L)
#   
#   expect_true(all(filtered$Species == "Muskellunge"))
#   
#   expect_equal(filtered, expected)
# })


# ------------------------------------------------------------
# 9. Combined gear and species filtering - update this one based on #8
# ------------------------------------------------------------

# test_that("Combined gear and species filtering preserves CPUE", {
#   
#   full <- CPUE_byGear(
#     catch8914,
#     Format = "Long"
#   )
#   
#   filteredData <- catch8914 |>
#     filter(GearType == "LMFYKE") |>
#     mutate(
#       TotalNumberCaught = if_else(
#         !is.na(Species) & Species == "Bluegill",
#         TotalNumberCaught,
#         0
#       ),
#       Species = if_else(
#         Species == "Bluegill",
#         Species,
#         NA_character_
#       )
#     )
#   
#   filtered <- CPUE_byGear(
#     filteredData,
#     Format = "Long"
#   )
#   
#   expected <- full |>
#     filter(
#       GearType == "LMFYKE",
#       Species == "Bluegill"
#     )
#   
#   expect_equal(nrow(filtered), nrow(expected))
#   expect_gt(nrow(filtered), 0L)
#   
#   expect_equal(filtered, expected)
#   
#   expect_equal(round(filtered$CPUE[
#     filtered$Unit == "Net Nights"
#   ], 1), 14.2)
})


## ** haven't finished testing these yet** 

# # ------------------------------------------------------------
# # 10. Filtering by effort unit
# # ------------------------------------------------------------
# 
# test_that("Filtering by effort unit preserves CPUE estimates", {
#   
#   dat <- bind_rows(catchMultiple, catch149)
#   
#   full <- CPUE_byGear(
#     dat,
#     Format = "Long"
#   )
#   
#   availableUnits <- unique(full$Unit)
#   
#   expect_gt(length(availableUnits), 1L)
#   
#   # Test each available unit individually
#   for (unit in availableUnits) {
#     
#     filtered <- CPUE_byGear(
#       dat,
#       Format = "Long",
#       Unit = unit
#     )
#     
#     expected <- full |>
#       filter(Unit == unit)
#     
#     expect_gt(nrow(filtered), 0L)
#     
#     expect_true(all(filtered$Unit == unit))
#     
#     expect_equal(filtered, expected)
#   }
#   
#   # Test selection of multiple units
#   selectedUnits <- availableUnits[1:2]
#   
#   filtered <- CPUE_byGear(
#     dat,
#     Format = "Long",
#     Unit = selectedUnits
#   )
#   
#   expected <- full |>
#     filter(Unit %in% selectedUnits)
#   
#   expect_equal(filtered, expected)
# })
# 
# 
# # ------------------------------------------------------------
# # 11. Wide and long formats are equivalent
# # ------------------------------------------------------------
# 
# test_that("Wide and long CPUE outputs contain equivalent values", {
#   
#   dat <- bind_rows(catchMultiple, catch149)
#   
#   for (level in c("Survey", "Effort")) {
#     
#     wide <- CPUE_byGear(
#       dat,
#       SummaryLevel = level,
#       Format = "Wide"
#     )
#     
#     long <- CPUE_byGear(
#       dat,
#       SummaryLevel = level,
#       Format = "Long"
#     )
#     
#     # Identify columns defining each row
#     idCols <- c(
#       "WaterBodyName",
#       "SurveyId",
#       "GearType",
#       "Species"
#     )
#     
#     if (level == "Effort") {
#       idCols <- c(idCols, "SurveyEffortKey")
#     }
#     
#     units <- sort(unique(long$Unit))
#     
#     unitNames <- make.names(
#       gsub("[^[:alnum:]]+", "_", units),
#       unique = TRUE
#     )
#     
#     for (i in seq_along(units)) {
#       
#       unit <- units[i]
#       suffix <- unitNames[i]
#       
#       expected <- long |>
#         filter(Unit == unit)
#       
#       comparison <- expected |>
#         left_join(
#           wide,
#           by = idCols,
#           relationship = "many-to-one"
#         )
#       
#       for (metric in c(
#         "CPUE",
#         "TotalNumberCaught",
#         "TotalEffort",
#         "N_efforts"
#       )) {
#         
#         wideColumn <- paste0(metric, "_", suffix)
#         
#         expect_true(wideColumn %in% names(wide))
#         
#         expect_equal(
#           comparison[[metric]],
#           comparison[[wideColumn]]
#         )
#       }
#     }
#   }
# })
# 
# 
# # ------------------------------------------------------------
# # 12. Missing measurements are not treated as zero catches
# # ------------------------------------------------------------
# 
# test_that("Unavailable effort units are represented by NA", {
#   
#   dat <- bind_rows(catchMultiple, catch149)
#   
#   wide <- CPUE_byGear(dat, Format = "Wide")
#   long <- CPUE_byGear(dat, Format = "Long")
#   
#   units <- sort(unique(long$Unit))
#   
#   unitNames <- make.names(
#     gsub("[^[:alnum:]]+", "_", units),
#     unique = TRUE
#   )
#   
#   idCols <- c(
#     "WaterBodyName",
#     "SurveyId",
#     "GearType",
#     "Species"
#   )
#   
#   for (i in seq_along(units)) {
#     
#     validRows <- long |>
#       filter(Unit == units[i])
#     
#     missingRows <- wide |>
#       anti_join(
#         validRows,
#         by = idCols
#       )
#     
#     cpueColumn <- paste0("CPUE_", unitNames[i])
#     
#     expect_true(
#       all(is.na(missingRows[[cpueColumn]]))
#     )
#   }
# })
# 
# 
# # ------------------------------------------------------------
# # 13. All CPUE estimates are valid
# # ------------------------------------------------------------
# 
# test_that("CPUE estimates have valid catch and effort values", {
#   
#   dat <- bind_rows(catchMultiple, catch149)
#   
#   for (level in c("Survey", "Effort")) {
#     
#     result <- CPUE_byGear(
#       dat,
#       SummaryLevel = level,
#       Format = "Long"
#     )
#     
#     expect_gt(nrow(result), 0L)
#     
#     expect_true(all(is.finite(result$CPUE)))
#     expect_true(all(result$CPUE >= 0))
#     
#     expect_true(all(is.finite(result$TotalEffort)))
#     expect_true(all(result$TotalEffort > 0))
#     
#     expect_true(all(result$TotalNumberCaught >= 0))
#     expect_true(all(result$N_efforts > 0))
#     
#     expect_false(anyNA(result$Unit))
#     
#     expect_equal(
#       result$CPUE,
#       round(
#         result$TotalNumberCaught / result$TotalEffort,
#         2
#       )
#     )
#   }
# })
# 
# 
# # ------------------------------------------------------------
# # 14. Survey and effort summaries are consistent
# # ------------------------------------------------------------
# 
# test_that("Effort-level totals agree with survey-level totals", {
#   
#   dat <- bind_rows(catchMultiple, catch149)
#   
#   survey <- CPUE_byGear(
#     dat,
#     SummaryLevel = "Survey",
#     Format = "Long"
#   )
#   
#   effort <- CPUE_byGear(
#     dat,
#     SummaryLevel = "Effort",
#     Format = "Long"
#   )
#   
#   expected <- effort |>
#     group_by(
#       WaterBodyName,
#       SurveyId,
#       GearType,
#       Species,
#       Unit
#     ) |>
#     summarize(
#       ExpectedCatch = sum(TotalNumberCaught),
#       ExpectedEffort = sum(TotalEffort),
#       ExpectedN = n_distinct(SurveyEffortKey),
#       .groups = "drop"
#     )
#   
#   comparison <- survey |>
#     left_join(
#       expected,
#       by = c(
#         "WaterBodyName",
#         "SurveyId",
#         "GearType",
#         "Species",
#         "Unit"
#       ),
#       relationship = "one-to-one"
#     )
#   
#   expect_equal(nrow(survey), nrow(expected))
#   
#   expect_false(anyNA(comparison$ExpectedEffort))
#   
#   expect_equal(
#     comparison$TotalNumberCaught,
#     comparison$ExpectedCatch
#   )
#   
#   expect_equal(
#     comparison$TotalEffort,
#     comparison$ExpectedEffort
#   )
#   
#   expect_equal(
#     comparison$N_efforts,
#     comparison$ExpectedN
#   )
#   
#   expect_equal(
#     comparison$CPUE,
#     round(
#       comparison$ExpectedCatch /
#         comparison$ExpectedEffort,
#       2
#     )
#   )
# })
# 
# 
# # ------------------------------------------------------------
# # 15. Figures are generated successfully
# # ------------------------------------------------------------
# 
# test_that("Survey and effort figures are generated successfully", {
#   
#   dat <- bind_rows(catchMultiple, catch149)
#   
#   surveyPlot <- CPUE_byGear(
#     dat,
#     OutputType = "Figure",
#     SummaryLevel = "Survey"
#   )
#   
#   effortPlot <- CPUE_byGear(
#     dat,
#     OutputType = "Figure",
#     SummaryLevel = "Effort"
#   )
#   
#   expect_s3_class(surveyPlot, "ggplot")
#   expect_s3_class(effortPlot, "ggplot")
#   
#   expect_no_error(
#     ggplot2::ggplot_build(surveyPlot)
#   )
#   
#   expect_no_error(
#     ggplot2::ggplot_build(effortPlot)
#   )
# })


# ------------------------------------------------------------
# Close database connection
# ------------------------------------------------------------

DBI::dbDisconnect(con)
