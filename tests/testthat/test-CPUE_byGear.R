
# ------------------------------------------------------------
# CPUE_byGear tests
# ------------------------------------------------------------

suppressPackageStartupMessages(library(dplyr))

con <- FISHub_connect()

# 1. All CPUE estimates are valid
# 2. Effort-level output has unique rows
# 3. Wide and long formats are equivalent
# 4. Survey and effort summaries are consistent
# 5. Known CPUE value
# 6. Multiple effort units are handled independently
# 7. Multiple surveys do not affect individual survey CPUE
# 8. Efforts with zero catch are explicitly represented
# 9. Zero-catch efforts contribute to survey-level CPUE
# 10. Missing measurements are not treated as zero catches
# 11. Filtering by effort unit
# 12. Filtering by gear does not change CPUE
# 13. Filtering by species does not change CPUE
# 14. Filtering by species and gear does not change CPUE
# 15. Filtering by multiple species does not change CPUE
# 16. Figures are generated successfully

# Query live FISHub data
#survey verified by JB
catch8914 <- withCallingHandlers(
  FISH_query(
    con,
    QueryType = "Catch",
    SurveyId = 8914
  ),
  warning = function(w) {
    if (grepl("potential presence/absence data", conditionMessage(w))) {
      invokeRestart("muffleWarning")
    }
  }
)

#survey verified by JB
#for testing that values don't change when querying single survey vs multiple
catchMultiple <- withCallingHandlers(
  FISH_query(
    con,
    QueryType = "Catch",
    SurveyId = c(8913, 8914)
  ),
  warning = function(w) {
    if (grepl("potential presence/absence data", conditionMessage(w))) {
      invokeRestart("muffleWarning")
    }
  }
)

#survey verified by AM
#has efforts with zero catch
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

#combine all examples
dat <- bind_rows(catchMultiple, catch149,catch424)

# ------------------------------------------------------------
# 1. All CPUE estimates are valid
# ------------------------------------------------------------

test_that("CPUE estimates have valid catch and effort values", {
  
  for (level in c("Survey", "Effort")) {
    
    result <- CPUE_byGear(
      dat,
      SummaryLevel = level,
      Format = "Long"
    )
    
    expect_gt(nrow(result), 0L)
    
    expect_true(all(is.finite(result$CPUE)))
    expect_true(all(result$CPUE >= 0))
    
    expect_true(all(is.finite(result$TotalEffort)))
    expect_true(all(result$TotalEffort > 0))
    
    expect_true(all(result$TotalNumberCaught >= 0))
    expect_true(all(result$N_efforts > 0))
    
    expect_false(anyNA(result$Unit))
    
    expect_equal(
      result$CPUE,
      round(
        result$TotalNumberCaught / result$TotalEffort,
        2
      )
    )
  }
})


# ------------------------------------------------------------
# 2. Effort-level output has unique rows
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
# 3. Wide and long formats are equivalent
# ------------------------------------------------------------

test_that("Wide and long CPUE outputs contain equivalent values", {
  
  for (level in c("Survey", "Effort")) {
    
    wide <- CPUE_byGear(
      catch8914,
      SummaryLevel = level,
      Format = "Wide"
    )
    
    long <- CPUE_byGear(
      catch8914,
      SummaryLevel = level,
      Format = "Long"
    )
    
    # Identify columns defining each row
    idCols <- c(
      "WaterBodyName",
      "SurveyId",
      "GearType",
      "Species"
    )
    
    if (level == "Effort") {
      idCols <- c(idCols, "SurveyEffortKey")
    }
    
    units <- sort(unique(long$Unit))
    
    unitNames <- make.names(
      gsub("[^[:alnum:]]+", "_", units),
      unique = TRUE
    )
    
    for (i in seq_along(units)) {
      
      unit <- units[i]
      suffix <- unitNames[i]
      
      expected <- long |>
        filter(Unit == unit)
      
      comparison <- expected |>
        left_join(
          wide,
          by = idCols,
          relationship = "many-to-one"
        )
      
      for (metric in c(
        "CPUE",
        "TotalNumberCaught",
        "TotalEffort",
        "N_efforts"
      )) {
        
        wideColumn <- paste0(metric, "_", suffix)
        
        expect_true(wideColumn %in% names(wide))
        
        expect_equal(
          comparison[[metric]],
          comparison[[wideColumn]]
        )
      }
    }
  }
})



# ------------------------------------------------------------
# 4. Survey and effort summaries are consistent
# ------------------------------------------------------------

test_that("Effort-level totals agree with survey-level totals", {

  survey <- CPUE_byGear(
    dat,
    SummaryLevel = "Survey",
    Format = "Long"
  )

  effort <- CPUE_byGear(
    dat,
    SummaryLevel = "Effort",
    Format = "Long"
  )

  expected <- effort |>
    group_by(
      WaterBodyName,
      SurveyId,
      GearType,
      Species,
      Unit
    ) |>
    summarize(
      ExpectedCatch = sum(TotalNumberCaught),
      ExpectedEffort = sum(TotalEffort),
      ExpectedN = n_distinct(SurveyEffortKey),
      .groups = "drop"
    )

  comparison <- survey |>
    left_join(
      expected,
      by = c(
        "WaterBodyName",
        "SurveyId",
        "GearType",
        "Species",
        "Unit"
      ),
      relationship = "one-to-one"
    )

  expect_equal(nrow(survey), nrow(expected))

  expect_false(anyNA(comparison$ExpectedEffort))

  expect_equal(
    comparison$TotalNumberCaught,
    comparison$ExpectedCatch
  )

  expect_equal(
    comparison$TotalEffort,
    comparison$ExpectedEffort
  )

  expect_equal(
    comparison$N_efforts,
    comparison$ExpectedN
  )

  expect_equal(
    comparison$CPUE,
    round(
      comparison$ExpectedCatch /
        comparison$ExpectedEffort,
      2
    )
  )
})


# ------------------------------------------------------------
# 5. Known CPUE value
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
# 6. Multiple effort units are handled independently
# ------------------------------------------------------------

test_that("CPUE handles multiple effort units independently", {
  
  result <- CPUE_byGear(
    catch424,
    Format = "Long"
  ) |>
    filter(
      Species=="Bluegill",
      GearType%in%c("BOOMSHK","LMFYKE")
    )
  
  # Confirm one record for each unit
  expect_equal(nrow(result), 4L)
  expect_setequal(result$Unit, c("Minutes", "Miles","Net Nights","Net Lifts"))
  
  # Confirm CPUE with manual calculation
  expect_equal(
    result$CPUE,
    round(result$TotalNumberCaught / result$TotalEffort, 2)
  )
  
  # Confirm all values - validated via email by AM
  expect_true(all(result|> filter(GearType=="BOOMSHK") |> select(N_efforts)==3))
  expect_true(all(result|> filter(GearType=="BOOMSHK") |> select(TotalNumberCaught)==14))
  expect_true(all(result|> filter(GearType=="BOOMSHK",Unit=="Minutes") |> select(TotalEffort)==30))
  expect_true(all(result|> filter(GearType=="BOOMSHK",Unit=="Miles") |> select(TotalEffort)==.94))
  expect_true(all(result|> filter(GearType=="BOOMSHK",Unit=="Minutes") |> select(CPUE)==.47))
  expect_true(all(result|> filter(GearType=="BOOMSHK",Unit=="Miles") |> select(CPUE)==14.89))
  expect_true(all(result|> filter(GearType=="LMFYKE",) |> select(TotalNumberCaught)==19))
  expect_true(all(result|> filter(GearType=="LMFYKE") |> select(CPUE)==2.11))
})

# ------------------------------------------------------------
# 7. Multiple surveys do not affect individual survey CPUE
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
# 8. Efforts with zero catch are explicitly represented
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
# 9. Zero-catch efforts contribute to survey-level CPUE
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
# 10. Missing measurements are not treated as zero catches
# ------------------------------------------------------------

test_that("Unavailable effort units are represented by NA", {
  
  combineDat <- bind_rows(catch8914, catch149)
  
  wide <- CPUE_byGear(combineDat, Format = "Wide")
  
  lmfyke <- wide |>
    filter(SurveyId == 8914, GearType == "LMFYKE")
  
  boom <- wide |>
    filter(SurveyId == 149, GearType == "BOOMSHK")
  
  # Confirm both gear types are retained
  expect_gt(nrow(lmfyke), 0L)
  expect_gt(nrow(boom), 0L)
  
  # Confirm valid CPUE measurements are retained
  expect_true(all(!is.na(lmfyke$CPUE_Net_Nights)))
  expect_true(all(!is.na(boom$CPUE_Minutes)))
  
  # Confirm unavailable units are represented by NA
  expect_true(all(is.na(lmfyke$CPUE_Minutes)))
  expect_true(all(is.na(boom$CPUE_Net_Nights)))
  
  # Confirm associated metrics are also NA
  expect_true(all(is.na(lmfyke$TotalEffort_Minutes)))
  expect_true(all(is.na(lmfyke$TotalNumberCaught_Minutes)))
  expect_true(all(is.na(lmfyke$N_efforts_Minutes)))
  
  expect_true(all(is.na(boom$TotalEffort_Net_Nights)))
  expect_true(all(is.na(boom$TotalNumberCaught_Net_Nights)))
  expect_true(all(is.na(boom$N_efforts_Net_Nights)))
})

# ------------------------------------------------------------
# 11. Filtering by effort unit
# ------------------------------------------------------------

test_that("Filtering by effort unit in CPUE function preserves CPUE estimates", {
  
  full <- CPUE_byGear(
    catch424,
    Format = "Long"
  ) |>
    filter(Species == "Bluegill",GearType=="BOOMSHK",Unit=="Minutes")
  

  filtered <- CPUE_byGear(
    catch424,
    Format = "Long",
    Unit = "Minutes"
  ) |>
    filter(Species == "Bluegill")
  
  expect_equal(full$CPUE, filtered$CPUE)
})


# ------------------------------------------------------------
# 12. Filtering by gear does not change CPUE
# ------------------------------------------------------------

test_that("Filtering catch data by gear preserves CPUE estimates", {
  
  full <- CPUE_byGear(
    catch8914,
    Format = "Long"
  )|>
    filter(GearType == "LMFYKE")
  
  filteredData <- FISH_query(con,QueryType = "Catch",SurveyId = 8914,GearType = "LMFYKE")
  
  filtered <- CPUE_byGear(
    filteredData,
    Format = "Long"
  )
  
  expect_gt(nrow(filtered), 0L)
  
  expect_true(all(filtered$GearType == "LMFYKE"))
  
  expect_equal(full, filtered)
})


# ------------------------------------------------------------
# 13. Filtering by species does not change CPUE
# ------------------------------------------------------------

test_that("Filtering by species does not change CPUE", {

  full <- CPUE_byGear(
    catch149,
    Format = "Long"
  )|>
    filter(Species == "Muskellunge",GearType=="BOOMSHK")

  # Retain effort records when filtering by species
  catch149_musFilter <- FISH_query(con,QueryType = "Catch",Species = "Muskellunge",SurveyId = 149)

  filtered <- CPUE_byGear(
    catch149_musFilter,
    Format = "Long"
  )|>
    filter(GearType=="BOOMSHK")

  expect_gt(nrow(filtered), 0L)

  expect_true(all(filtered$Species == "Muskellunge"))

  expect_equal(full, filtered)
})


# ------------------------------------------------------------
# 14. Filtering by species and gear does not change CPUE
# ------------------------------------------------------------

test_that("Filtering by species and gear does not change CPUE", {
  
  full <- CPUE_byGear(
    catch149,
    Format = "Long"
  )|>
    filter(Species == "Muskellunge",GearType=="BOOMSHK")
  
  # Retain effort records when filtering by species
  catch149_musBoomFilter <- FISH_query(con,QueryType = "Catch",Species = "Muskellunge",GearType="BOOMSHK",SurveyId = 149)
  
  filtered <- CPUE_byGear(
    catch149_musBoomFilter,
    Format = "Long"
  )
  
  expect_gt(nrow(filtered), 0L)
  
  expect_true(all(filtered$Species == "Muskellunge"))
  expect_true(all(filtered$GearType == "BOOMSHK"))
  
  expect_equal(full, filtered)
})

# ------------------------------------------------------------
# 15. Filtering by multiple species does not change CPUE
# ------------------------------------------------------------

test_that("Filtering by multiple species does not change CPUE", {
  
  full <- CPUE_byGear(
    catch8914,
    Format = "Long"
  )|>
    filter(Species%in%c("Bluegill","Yellow Perch"))
  
  # Retain effort records when filtering by species
  catch8914_filter <- FISH_query(con,QueryType = "Catch",Species = c("Bluegill","Yellow Perch"),SurveyId = 8914)
  
  filtered <- CPUE_byGear(
    catch8914_filter,
    Format = "Long"
  )
  
  expect_gt(nrow(filtered), 0L)
  
  expect_true(all(filtered$Species %in%c("Bluegill","Yellow Perch")))
  
  expect_equal(full, filtered)
})

# ------------------------------------------------------------
# 16. Figures are generated successfully
# ------------------------------------------------------------

test_that("Survey and effort figures are generated successfully", {

  surveyPlot <- CPUE_byGear(
    catch8914,
    OutputType = "Figure",
    SummaryLevel = "Survey"
  )

  effortPlot <- CPUE_byGear(
    catch8914,
    OutputType = "Figure",
    SummaryLevel = "Effort"
  )

  expect_s3_class(surveyPlot, "ggplot")
  expect_s3_class(effortPlot, "ggplot")

  expect_no_error(
    ggplot2::ggplot_build(surveyPlot)
  )

  expect_no_error(
    ggplot2::ggplot_build(effortPlot)
  )
})


# ------------------------------------------------------------
# Close database connection
# ------------------------------------------------------------

DBI::dbDisconnect(con)
