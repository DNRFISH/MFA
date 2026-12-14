#summarize surveys with zeros and NAs in catch data
#was just curious to look at this- didn't do anything with it yet

library(MFA)
library(dplyr)
library(ggplot2)

con <- FISHub_connect()

# Get effort data
effortData <- FISH_query(con, QueryType = "Efforts")

# Link modules to survey information
ModuleDataJoin <- tbl(con, "ModuleData") |>
  select(ModuleId, ModuleDataId) |>
  collect() |> 
  inner_join(
    effortData |>
      select(ModuleId, SurveyId, Year, FMU) |>
      distinct(),
    by = "ModuleId"
  ) |>
  distinct()

# Catch by species
catchSpecies <- tbl(con, "ModuleDataCatchBySpecies") |>
  select(ModuleDataId, SpeciesStrainId,
         Value = TotalNumberCaught) |>
  collect() |>
  inner_join(ModuleDataJoin, by = "ModuleDataId") |>
  mutate(
    CatchTable = "Species",
    Field = "TotalNumberCaught"
  )

# Catch by inch group
catchInch <- tbl(con, "ModuleDataCatchSampleByInchGroup") |>
  mutate(
    TotalCatch = case_when(
      is.na(NumberCaughtMarked) & 
        is.na(NumberCaughtUnmarked) ~ NA_real_,
      TRUE ~ coalesce(NumberCaughtMarked, 0) +
        coalesce(NumberCaughtUnmarked, 0)
    )
  ) |>
  select(ModuleDataId, SpeciesStrainId, Value = TotalCatch) |>
  collect() |>
  inner_join(ModuleDataJoin, by = "ModuleDataId") |>
  mutate(
    CatchTable = "InchGroup",
    Field = "TotalCatch"
  )

# Individual fish records
scaleEnvelope <- tbl(con, "ModuleDataScaleEnvelope") |>
  select(ModuleDataId, SpeciesStrainId,
         Value = TotalLengthEntered) |>
  collect() |>
  inner_join(ModuleDataJoin, by = "ModuleDataId") |>
  mutate(
    CatchTable = "ScaleEnvelope",
    Field = "TotalLengthEntered"
  )


# Combine tables
allCatch <- bind_rows(
  catchSpecies,
  catchInch,
  scaleEnvelope
) |>
  mutate(
    HasSpecies = !is.na(SpeciesStrainId),
    FlagZero = HasSpecies & !is.na(Value) & Value == 0,
    FlagNA = HasSpecies & is.na(Value)
  )

#look for zeros and NAs
surveyIssues <- allCatch |>
  group_by(Year, FMU, CatchTable, Field, SurveyId) |>
  summarise(
    N_Records = n(),
    N_Records_WithSpecies = sum(HasSpecies),
    N_Zero = sum(FlagZero),
    N_NA = sum(FlagNA),
    HasZero = any(FlagZero),
    HasNA = any(FlagNA),
    .groups = "drop"
  )

catchIssuesSummary <- surveyIssues |>
  group_by(Year, FMU, CatchTable, Field) |>
  summarise(
    N_Surveys = n(),
    N_Surveys_Zero = sum(HasZero),
    N_Surveys_NA = sum(HasNA),
    N_Surveys_Both = sum(HasZero & HasNA),
    N_Surveys_Either = sum(HasZero | HasNA),
    Pct_Surveys_Zero = round(
      100 * N_Surveys_Zero / N_Surveys, 1
    ),
    Pct_Surveys_NA = round(
      100 * N_Surveys_NA / N_Surveys, 1
    ),
    Pct_Surveys_Either = round(
      100 * N_Surveys_Either / N_Surveys, 1
    ),
    .groups = "drop"
  ) |>
  arrange(Year, FMU, CatchTable)





ggplot(
  catchIssuesSummary,
  aes(
    x = Year,
    y = Pct_Surveys_Either,
    color = FMU,
    group = FMU
  )
) +
  geom_line() +
  geom_point() +
  facet_wrap(~CatchTable)+
  theme_classic() +
  scale_color_viridis_d() +
  labs(
    x = "Year",
    y = "Surveys containing zeros or NAs (%)",
    color = "FMU"
  )

ggplot(
  catchIssuesSummary,
  aes(
    x = Year,
    y = N_Surveys_Either,
    fill = FMU,
    group = FMU
  )
) +
  geom_bar(stat="Identity") +
  facet_wrap(~CatchTable)+
  theme_classic() +
  scale_color_viridis_d() +
  labs(
    x = "Year",
    y = "# Surveys containing zeros or NAs",
    color = "FMU"
  )

problemSurveys <- surveyIssues |>
  filter(HasZero | HasNA) |>
  arrange(desc(Year), FMU, CatchTable, SurveyId)


test<-FISH_query(con,QueryType = "Catch",SurveyId = 17115)
test<-FISH_query(con,QueryType = "Catch",SurveyId = 1070)
