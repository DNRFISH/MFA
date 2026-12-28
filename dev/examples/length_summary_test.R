library(MFA)
library(dplyr)

# from AM (via email 12/16/26)
#survey 604
#Yellow Perch scale envelopes: 3.2, 8.6, and 8.8. Length minimum set at 3.5 and length maximum at 8.5
#Northern Pike scale envelopes: 21.3 and 39.6. Length minimum set at 2.5 and length maximum at 39.5. 

#Northern Pike average length = 31.28 inches. All 11 fish individually measured and entered as scale envelopes. Average length in MFA = 31.5 inches. 
#Black Crappie average length = 9.54 inches. All 16 fish individually measured and entered as scale envelopes. Average length in MFA = 9.81 inches.
#30 YEP caught, but only 26 entered as scale envelopes

#summary
#MFA currently only pulls ModuleDataScaleEnvelope by EFFORT moduleIds
#older data (pre-2026) have ModuleDataScaleEnvelope by SURVEY moduleIds
#those older data also have catches entered by inch group
#QUESTIONs: 
##for the older surveys that have scale envelope data by survey, how do they also show up as inch group? aren't those by effort?
##how do we pull in scale envelope data for length summaries without double counting fish across tables?

###########################################################################################################################################
#pull data from MFA
con<-FISHub_connect()
surveyDat<-FISH_query(con,QueryType = "Survey",SurveyId = 604)
catchDat<-FISH_query(con,QueryType = "Catch",SurveyId = 604)
catchSum<-catchSummary(catchDat)
catchSumSubset<-catchSum%>%filter(Species%in%c("Yellow Perch","Northern Pike","Black Crappie")) #confirmed values AM was seeing in MFA

#extract raw data from tables
ModuleDataSubset <- tbl(con, "ModuleData") %>%
  select(ModuleId, ModuleDataId) %>%
  collect()%>%
  inner_join(
    catchDat %>%
      select(ModuleId) %>%
      distinct(),
    by = "ModuleId"
  ) %>%
  select(ModuleId, ModuleDataId)

SpeciesStrain<-tbl(con, "SpeciesStrain") %>%
  select(SpeciesStrainId,Species,Strain)%>%
  collect()

#none in here
# catchSpecies <- tbl(con, "ModuleDataCatchBySpecies") %>%
#   select(ModuleDataId,SpeciesStrainId,TotalNumberCaught,LengthAverage,LengthMaximum,LengthMinimum) %>%
#   collect()%>%
#   inner_join(ModuleDataSubset,by = "ModuleDataId")

catchInch <- tbl(con, "ModuleDataCatchSampleByInchGroup") %>%
  select(ModuleDataId,SpeciesStrainId,InchGroup,NumberCaughtUnmarked,NumberCaughtMarked) %>%
  collect()%>%
  inner_join(ModuleDataSubset,by = "ModuleDataId")%>%
  left_join(SpeciesStrain,by = "SpeciesStrainId")%>%
  select(ModuleDataId,ModuleDataId,Species,InchGroup,NumberCaughtMarked,NumberCaughtUnmarked)

catchInchSub<-catchInch%>%
  filter(Species%in%c("Yellow Perch","Northern Pike","Black Crappie")) |> 
  mutate(
    count = NumberCaughtUnmarked,#only use unmarked here to avoid double counting fish
    lengthEst=InchGroup+0.5) %>%
  group_by(Species) %>%
  summarize(
    TotalNumberCaught = sum(count, na.rm = TRUE),
    LengthAverage = round(weighted.mean(
      lengthEst,
      w = count,
      na.rm = TRUE
    ),2),
    LengthMinimum = min(lengthEst, na.rm = TRUE),
    LengthMaximum = max(lengthEst, na.rm = TRUE))

#these match AM numbers, minus the min length for YEP and NOP
catchInchSub

#not finding any -- maybe because they are older and in here by survey moduleID? (as opposed to effort)
scaleEnvelope <- tbl(con, "ModuleDataScaleEnvelope") %>%
  select(ModuleDataId,EnvelopeSerialNumber,SpeciesStrainId,TotalLengthEntered) %>%
  collect()%>%
  inner_join(ModuleDataSubset,by = "ModuleDataId")

#retrieve survey moduleID (442)
Survey<-tbl(con, "Survey")|> 
  filter(SurveyId==604) |> 
  collect()

ModuleDataSubsetSurvey <- tbl(con, "ModuleData") %>%
  select(ModuleId, ModuleDataId) %>%
  filter(ModuleId==442) |> 
  collect()

scaleEnvelopeSurvey <- tbl(con, "ModuleDataScaleEnvelope") |> 
  select(ModuleDataId,EnvelopeSerialNumber,SpeciesStrainId,TotalLengthEntered) |> 
  collect() |> 
  filter(ModuleDataId%in%ModuleDataSubsetSurvey$ModuleDataId) |> 
  left_join(SpeciesStrain,by = "SpeciesStrainId") |> 
  select(ModuleDataId,ModuleDataId,Species,TotalLengthEntered) |> 
  filter(Species%in%c("Yellow Perch","Northern Pike","Black Crappie"))

#confirmed- they are in here linked to survey moduleIds
table(scaleEnvelopeSurvey$Species)


#second test with a different survey (2026); need to find one with multiple catch data types

