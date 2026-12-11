con<-FISHub_connect()

effortData805 <- FISH_query(con,QueryType = "Efforts",SurveyId = 805)
ageDatRaw805<-ageLengthSummary(con,effortData805,OutputType = "RawData")

LMBageDat805<-ageDatRaw805%>%filter(Species=="Largemouth Bass")

test_that("Number of Largemouth Bass aged", {
  expect_equal(nrow(LMBageDat805),39) #from dev/examples/LakeSixteen_805_FY2024_DataSum.xlsx
})

ageDatTab805<-ageLengthSummary(con,effortData805,OutputType = "Table")
YEPageDat805<-ageDatTab805%>%filter(Species=="Yellow Perch",Age==5)

test_that("Avg length of age 5 Yellow Perch", {
  expect_equal(YEPageDat805$Mean_Length,8) #from dev/examples/LakeSixteen_805_FY2024_DataSum.xlsx
})

##survey ID 17017
effortData17017 <- FISH_query(con,QueryType = "Efforts",SurveyId = 17017)

test_that("Returns length data across two different columns", {
  #survey 805- entered in both TotalLengthEntered and TotalLengthInInches columns
  expect_true(nrow(ageDatRaw805)>0)
  
  #survey 17017- entered in only TotalLengthEntered (FISHub entry)
  ageDatRaw17017<-ageLengthSummary(con,effortData17017,OutputType = "RawData")
  expect_true(nrow(ageDatRaw17017)>0)
})

test_that("Number of musky aged", {
  MUSageDat17017<-ageDatRaw17017%>%filter(Species=="Muskellunge")
  expect_equal(nrow(MUSageDat17017),16) #from MG - only 16 unmarked fish, 19 marked
})

test_that("Mean weighted lengths of musky", {
  ageDatTab11017<-ageLengthSummary(con,effortData17017,OutputType = "Table")
  expect_equal(ageDatTab11017$Mean_Length[which(ageDatTab11017$Age==3)],32.5) #MG
  expect_equal(ageDatTab11017$Mean_Length[which(ageDatTab11017$Age==8)],41.6) #MG
  expect_equal(ageDatTab11017$Mean_Length[which(ageDatTab11017$Age==9)],45.8) #MG
})

##survey ID 10
effortData10 <- FISH_query(con,QueryType = "Efforts",SurveyId = 10)
ageDatRaw10<-ageLengthSummary(con,effortData10,OutputType = "RawData")
ageDatTab10<-ageLengthSummary(con,effortData10,OutputType = "Table")

test_that("Number of WAE aged", {
  expect_equal(nrow(ageDatRaw10),221) #MG
})

#need to finish this once I verify with MG
# test_that("Mean weighted lengths of WAE", {
#   expect_equal(ageDatTab10$Mean_Length[which(ageDatTab10$Age==#)],#) #MG
#   expect_equal(ageDatTab10$Mean_Length[which(ageDatTab10$Age==#)],#) #MG
#   expect_equal(ageDatTab10$Mean_Length[which(ageDatTab10$Age==#)],#) #MG
# })
