# Live FISHub integration tests for catchSummary().

# TEST INDEX
# 01. live queries return the requested surveys and catch data
# 02. Lake Sixteen catch and species totals match reference values
# 03. Lake Sixteen Northern Pike match reference values
# 04. Lake Sixteen Largemouth Bass match reference values
# 05. Lake Orion catch and species totals match reference values
# 06. catchSummary returns one row per survey and species
# 07. catchSummary preserves catch totals and survey-species keys
# 08. catchSummary summarizes multiple surveys independently
# 09. catchSummary keeps shared species separate across surveys
# 10. catchSummary reports multiple gears using a message
# 11. catchSummary does not report multiple gears for a single gear
# 12. catchSummary excludes records with missing catch totals
# 13. catchSummary correctly handles zeros (potential P/A data)
# 14. catchSummary correctly handles zeros (potential P/A data) with multiple surveys
# 15. catchSummary handles an empty subset of live catch data
# 16. catchSummary rejects input without TotalNumberCaught


# Query once per survey; close the connection even if a query fails.
get_live_catch <- function() {
  con <- FISHub_connect()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  
  lakeSixteen <- FISH_query(con, QueryType = "Catch", SurveyId = 805)
  lakeOrion <- FISH_query(con, QueryType = "Catch", SurveyId = 1162)
  expect_warning(buckCreek <- FISH_query(con, QueryType = "Catch", SurveyId = 142),"zeros")
  
  #create a list so they can be called by name
  list(
    lakeSixteen = lakeSixteen,
    lakeOrion = lakeOrion,
    buckCreek = buckCreek
  )
}

liveCatch <- get_live_catch()
catch805 <- liveCatch$lakeSixteen
catch1162 <- liveCatch$lakeOrion
catch142 <- liveCatch$buckCreek

# catchSummary emits a message (not a warning) for multiple gears.
# Leave actual warnings visible for diagnosis.
sum805 <- suppressMessages(catchSummary(catch805))
sum1162 <- suppressMessages(catchSummary(catch1162))
#this one has zeros
sum142 <- withCallingHandlers(
  catchSummary(catch142),
  warning = function(w) {
    if (grepl(
      "presence",
      conditionMessage(w)
    )) {
      invokeRestart("muffleWarning")
    }
  }
)


sort_summary <- function(x) {
  dplyr::arrange(x, SurveyId, Species)
}

test_that("01. live queries return the requested surveys and catch data", {
  expect_gt(nrow(catch805), 0)
  expect_gt(nrow(catch1162), 0)
  expect_equal(unique(catch805$SurveyId), 805)
  expect_equal(unique(catch1162$SurveyId), 1162)
  expect_true(any(!is.na(catch805$TotalNumberCaught)))
  expect_true(any(!is.na(catch1162$TotalNumberCaught)))
})

# Historical reference values retained from the original tests.
# LakeSixteen_805_FY2024_DataSum.xlsx
test_that("02. Lake Sixteen catch and species totals match reference values", {
  expect_equal(sum(sum805$TotalNumberCaught), 1078)
  expect_equal(dplyr::n_distinct(sum805$Species), 22)
})

test_that("03. Lake Sixteen Northern Pike match reference values", {
  nop <- dplyr::filter(sum805, Species == "Northern Pike")
  expect_equal(nrow(nop), 1L)
  expect_equal(nop$TotalNumberCaught, 5)
  expect_equal(nop$LengthMinimum, 18.5)
  expect_equal(nop$LengthMaximum, 28.5)
})

test_that("04. Lake Sixteen Largemouth Bass match reference values", {
  lmb <- dplyr::filter(sum805, Species == "Largemouth Bass")
  expect_equal(nrow(lmb), 1L)
  expect_equal(lmb$LengthAverage, 7.02)
  expect_equal(lmb$PctLegal, 4)
})

# LakeOrion_1162_draft
test_that("05. Lake Orion catch and species totals match reference values", {
  expect_equal(sum(sum1162$TotalNumberCaught), 1005)
  expect_equal(dplyr::n_distinct(sum1162$Species), 1)
})

test_that("06. catchSummary returns one row per survey and species", {
  expectedNames <- c("SurveyId", "Species", "TotalNumberCaught",
                     "LengthAverage", "LengthMinimum", "LengthMaximum",
                     "N_legal", "PctLegal")
  for (out in list(sum805, sum1162)) {
    expect_s3_class(out, "data.frame")
    expect_named(out, expectedNames)
    expect_equal(anyDuplicated(out[c("SurveyId", "Species")]), 0L)
    expect_true(is.character(out$Species))
    expect_true(all(vapply(out[setdiff(expectedNames, "Species")],
                           is.numeric, logical(1))))
    expect_false(dplyr::is_grouped_df(out))
  }
})

test_that("07. catchSummary preserves catch totals and survey-species keys", {
  #don't use 142 for this, since it outputs NAs
  for (i in 1:2) {
    raw <- liveCatch[[i]]
    out <- list(sum805, sum1162)[[i]]
    valid <- raw[!is.na(raw$TotalNumberCaught), , drop = FALSE]
    expect_equal(sum(out$TotalNumberCaught), sum(valid$TotalNumberCaught))
    keys <- dplyr::distinct(valid, SurveyId, Species)
    expect_equal(sort_summary(out[c("SurveyId", "Species")]),
                 sort_summary(keys), ignore_attr = TRUE)
  }
})

test_that("08. catchSummary summarizes multiple surveys independently", {
  combined <- dplyr::bind_rows(catch805, catch1162)
  out <- suppressMessages(catchSummary(combined))
  expected <- dplyr::bind_rows(sum805, sum1162)
  expect_equal(sort_summary(out), sort_summary(expected))
  expect_setequal(unique(out$SurveyId), c(805, 1162))
  expect_equal(sum(out$TotalNumberCaught), 1078 + 1005)
})

test_that("09. catchSummary keeps shared species separate across surveys", {
  shared <- intersect(stats::na.omit(sum805$Species),
                      stats::na.omit(sum1162$Species))
  skip_if(length(shared) == 0, "Live surveys have no shared species")
  raw <- dplyr::bind_rows(catch805, catch1162)
  raw <- dplyr::filter(raw, Species %in% shared)
  out <- suppressMessages(catchSummary(raw))
  expect_equal(nrow(out), 2L * length(shared))
  expect_equal(sort_summary(out), sort_summary(dplyr::filter(
    dplyr::bind_rows(sum805, sum1162), Species %in% shared)))
})

test_that("10. catchSummary reports multiple gears using a message", {
  nGear <- length(unique(catch805$GearType))
  expect_gt(nGear, 1)
  expect_message(catchSummary(catch805),
                 paste0("Warning: ", nGear,
                        " different gears included in catch summary data"))
})

test_that("11. catchSummary does not report multiple gears for a single gear", {
  valid <- dplyr::filter(catch805, !is.na(GearType), !is.na(TotalNumberCaught))
  expect_gt(nrow(valid), 0)
  oneGear <- dplyr::filter(valid, GearType == valid$GearType[1])
  expect_message(catchSummary(oneGear), NA)
})

test_that("12. catchSummary excludes records with missing catch totals", {
  raw <- dplyr::bind_rows(catch805, catch1162, catch142)
  
  skip_if(!anyNA(raw$TotalNumberCaught),
          "Selected live surveys contain no missing catch totals")
  
  valid <- dplyr::filter(raw, !is.na(TotalNumberCaught))
  missing <- dplyr::filter(raw, is.na(TotalNumberCaught))
  
  withCallingHandlers({
    
    expect_equal(
      sort_summary(suppressMessages(catchSummary(raw))),
      sort_summary(suppressMessages(catchSummary(valid)))
    )
    
    expect_equal(
      nrow(suppressMessages(catchSummary(missing))),
      0L
    )
    
  }, warning = function(w) {
    if (grepl("presence-only", conditionMessage(w), ignore.case = TRUE)) {
      invokeRestart("muffleWarning")
    }
  })
})

test_that("13. catchSummary correctly handles zeros (potential P/A data)", {
  expect_true(all(is.na(sum142$TotalNumberCaught)))
  expect_true(all(is.na(sum142$LengthAverage)))
  expect_true(all(is.na(sum142$LengthMinimum)))
  expect_true(all(is.na(sum142$LengthMaximum)))
  expect_true(all(is.na(sum142$N_legal)))
  expect_true(all(is.na(sum142$PctLegal)))
  
})

test_that("14. catchSummary correctly handles zeros (potential P/A data) with multiple surveys", {
  raw <- dplyr::bind_rows(catch805, catch142)
  expect_warning(
    expect_warning(
      expect_message(
        out <- catchSummary(raw),
        "gears"
      ),
      "zero"
    ),
    "zero"
  )
  
  # Identify species shared between the two surveys
  shared <- intersect(
    stats::na.omit(catch805$Species),
    stats::na.omit(catch142$Species)
  )
  
  # Subset summary output to shared species
  out805 <- dplyr::filter(out, SurveyId == 805, Species %in% shared)
  out142 <- dplyr::filter(out, SurveyId == 142, Species %in% shared)
  
  # Verify all shared species are retained in both surveys
  expect_setequal(out805$Species, shared)
  expect_setequal(out142$Species, shared)
  expect_equal(nrow(out805), length(shared))
  expect_equal(nrow(out142), length(shared))
  
  # Identify quantitative summary columns
  metrics <- c(
    "TotalNumberCaught",
    "LengthAverage",
    "LengthMinimum",
    "LengthMaximum"
  )
  
  # Survey 805 should have valid summary statistics
  expect_false(anyNA(out805[metrics]))
  expect_true(all(out805$TotalNumberCaught > 0))
  
  # Survey 142 should have exclusively NA summary statistics
  expect_true(all(is.na(out142[metrics])))
  
})

test_that("15. catchSummary handles an empty subset of live catch data", {
  empty <- catch805[0, , drop = FALSE]
  out <- catchSummary(empty)
  expect_equal(nrow(out), 0L)
  expect_named(out, names(sum805))
})

test_that("16. catchSummary rejects input without TotalNumberCaught", {
  # Use real survey metadata rather than a fabricated data frame.
  metadata <- dplyr::select(catch805, SurveyId, Species, GearType)
  expect_error(catchSummary(metadata),
               "No catch data included. Need to provide catch data from FISH_query",
               fixed = TRUE)
})


