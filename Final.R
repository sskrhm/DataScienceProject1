##Author (GitHub Username): sskrhm
##R Version: R version 4.5.1

##clearing working directory
rm(list=ls())

##loading libraries
library(readxl)
library(dplyr)
library(tidyverse)
library(maps)
library(caret)
library(rpart)
library(rpart.plot)
library(forecast)

##loading datasets
dfAS4GM <- read_excel("Data/AllStates4thGradeMath.xlsx")
head(dfAS4GM)

dfW4GS <- read_excel("Data/Wisconsin4thGradeScores.xlsx")
head(dfW4GS)

dfW8GS <- read_excel("Data/Wisconsin8thGradeScores.xlsx")
head(dfW8GS)

dfWECPP <- read_excel("Data/WisconsinEducationalCostsPerPupil.xlsx")
head(dfWECPP)

dfWMHI <- read_excel("Data/WisconsinMedianHouseholdIncome.xlsx", sheet = 2)
head(dfWMHI)

dfWPRE <- read_excel("Data/WisconsinPovRateEst.xlsx")
head(dfWPRE)

dfWUR <- read_excel("Data/WisconsinUnemploymentRate.xlsx", sheet = 2)
head(dfWUR)

dfUSAGC <- read_excel("Data/USAGovControl.xlsx")
head(dfUSAGC)

dfWCR <- read_excel("Data/WisconsinCrimeRate.xlsx")
head(dfWCR)

##preparing a data set from a several exel files

df22 <- read_excel("Data/SpendingData/2022-2023_Annual_Report_Data.xlsx")

fd22a <- df22 %>%
  filter(str_starts(ChartOfAccountIdentifier, "10E0003601"))
spending22a <- sum(df22$TotalAmount, na.rm = TRUE)
spending22a
fd22b <- df22 %>%
  filter(str_starts(ChartOfAccountIdentifier, "10E0003221"))
spending22b <- sum(df22$TotalAmount, na.rm = TRUE)
spending22b
spending22 <- (spending22a + spending22b)
spending22

df19ac <- read.csv("Data/SpendingData/2019-2020-02-Annual-Data-AtoC.csv")
df19dg <- read.csv("Data/SpendingData/2019-2020-03-Annual-Data-DtoG.csv")
df19hl <- read.csv("Data/SpendingData/2019-2020-04-Annual-Data-HtoL.csv")
df19mn <- read.csv("Data/SpendingData/2019-2020-05-Annual-Data-MtoN.csv")
df19or <- read.csv("Data/SpendingData/2019-2020-06-Annual-Data-OtoR.csv")
df19sv <- read.csv("Data/SpendingData/2019-2020-07-Annual-Data-StoV.csv")
df19wz <- read.csv("Data/SpendingData/2019-2020-08-Annual-Data-WtoZ.csv")

df19 <- bind_rows(df19ac, df19dg, df19hl, df19mn, df19or, df19sv, df19wz)
fd19a <- df19 %>%
  filter(str_ends(coa_act, "582"))
spending19a <- sum(fd19a$AMOUNT, na.rm = TRUE)
spending19a
fd19b <- df19 %>%
  filter(str_ends(coa_act, "430"))
spending19b <- sum(fd19b$AMOUNT, na.rm = TRUE)
spending19b
spending19 <- (spending19a + spending19b)
spending19

df17ac <- read.csv("Data/SpendingData/2017-2018-02-Annual-Data-AtoC.csv")
df17dg <- read.csv("Data/SpendingData/2017-2018-03-Annual-Data-DtoG.csv")
df17hl <- read.csv("Data/SpendingData/2017-2018-04-Annual-Data-HtoL.csv")
df17mn <- read.csv("Data/SpendingData/2017-2018-05-Annual-Data-MtoN.csv")
df17or <- read.csv("Data/SpendingData/2017-2018-06-Annual-Data-OtoR.csv")
df17sv <- read.csv("Data/SpendingData/2017-2018-07-Annual-Data-StoV.csv")
df17wz <- read.csv("Data/SpendingData/2017-2018-08-Annual-Data-WtoZ.csv")

df17 <- bind_rows(df17ac, df17dg, df17hl, df17mn, df17or, df17sv, df17wz)
fd17 <- df17 %>%
  filter(str_ends(coa_act, "430"))
spending17 <- sum(fd17$AMOUNT, na.rm = TRUE)
spending17

df15ac <- read.csv("Data/SpendingData/2015-2016-02-Annual-Data-AtoC.csv")
df15dg <- read.csv("Data/SpendingData/2015-2016-03-Annual-Data-DtoG.csv")
df15hl <- read.csv("Data/SpendingData/2015-2016-04-Annual-Data-HtoL.csv")
df15mn <- read.csv("Data/SpendingData/2015-2016-05-Annual-Data-MtoN.csv")
df15or <- read.csv("Data/SpendingData/2015-2016-06-Annual-Data-OtoR.csv")
df15sv <- read.csv("Data/SpendingData/2015-2016-07-Annual-Data-StoV.csv")
df15wz <- read.csv("Data/SpendingData/2015-2016-08-Annual-Data-WtoZ.csv")

df15 <- bind_rows(df15ac, df15dg, df15hl, df15mn, df15or, df15sv, df15wz)
fd15 <- df15 %>%
  filter(str_ends(coa_act, "430"))
spending15 <- sum(fd15$AMOUNT, na.rm = TRUE)
spending15

df13ac <- read.csv("Data/SpendingData/2013-2014-02-Annual-Data-AtoC.csv")
df13dg <- read.csv("Data/SpendingData/2013-2014-03-Annual-Data-DtoG.csv")
df13hl <- read.csv("Data/SpendingData/2013-2014-04-Annual-Data-HtoL.csv")
df13mn <- read.csv("Data/SpendingData/2013-2014-05-Annual-Data-MtoN.csv")
df13or <- read.csv("Data/SpendingData/2013-2014-06-Annual-Data-OtoR.csv")
df13sv <- read.csv("Data/SpendingData/2013-2014-07-Annual-Data-StoV.csv")
df13wz <- read.csv("Data/SpendingData/2013-2014-08-Annual-Data-WtoZ.csv")

df13 <- bind_rows(df13ac, df13dg, df13hl, df13mn, df13or, df13sv, df13wz)
fd13 <- df13 %>%
  filter(str_ends(coa_act, "430"))
spending13 <- sum(fd13$AMOUNT, na.rm = TRUE)
spending13

df11ac <- read.csv("Data/SpendingData/2011-2012-02-Annual-Data-AtoC.csv")
df11dg <- read.csv("Data/SpendingData/2011-2012-03-Annual-Data-DtoG.csv")
df11hl <- read.csv("Data/SpendingData/2011-2012-04-Annual-Data-HtoL.csv")
df11mn <- read.csv("Data/SpendingData/2011-2012-05-Annual-Data-MtoN.csv")
df11or <- read.csv("Data/SpendingData/2011-2012-06-Annual-Data-OtoR.csv")
df11sv <- read.csv("Data/SpendingData/2011-2012-07-Annual-Data-StoV.csv")
df11wz <- read.csv("Data/SpendingData/2011-2012-08-Annual-Data-WtoZ.csv")

df11 <- bind_rows(df11ac, df11dg, df11hl, df11mn, df11or, df11sv, df11wz)
fd11 <- df11 %>%
  filter(str_ends(coa_act, "430"))
spending11 <- sum(fd11$AMOUNT, na.rm = TRUE)
spending11

df09ac <- read.csv("Data/SpendingData/2009-2010-02-Annual-Data-AtoC.csv")
df09dg <- read.csv("Data/SpendingData/2009-2010-03-Annual-Data-DtoG.csv")
df09hl <- read.csv("Data/SpendingData/2009-2010-04-Annual-Data-HtoL.csv")
df09mn <- read.csv("Data/SpendingData/2009-2010-05-Annual-Data-MtoN.csv")
df09or <- read.csv("Data/SpendingData/2009-2010-06-Annual-Data-OtoR.csv")
df09sv <- read.csv("Data/SpendingData/2009-2010-07-Annual-Data-StoV.csv")
df09wz <- read.csv("Data/SpendingData/2009-2010-08-Annual-Data-WtoZ.csv")

df09 <- bind_rows(df09ac, df09dg, df09hl, df09mn, df09or, df09sv, df09wz)
fd09 <- df09 %>%
  filter(str_ends(coa_act, "430"))
spending09 <- sum(fd09$AMOUNT, na.rm = TRUE)
spending09

df07ac <- read.csv("Data/SpendingData/2007-2008-02-Annual-Data-AtoC.csv")
df07dg <- read.csv("Data/SpendingData/2007-2008-03-Annual-Data-DtoG.csv")
df07hl <- read.csv("Data/SpendingData/2007-2008-04-Annual-Data-HtoL.csv")
df07mn <- read.csv("Data/SpendingData/2007-2008-05-Annual-Data-MtoN.csv")
df07or <- read.csv("Data/SpendingData/2007-2008-06-Annual-Data-OtoR.csv")
df07sv <- read.csv("Data/SpendingData/2007-2008-07-Annual-Data-StoV.csv")
df07wz <- read.csv("Data/SpendingData/2007-2008-08-Annual-Data-WtoZ.csv")

df07 <- bind_rows(df07ac, df07dg, df07hl, df07mn, df07or, df07sv, df07wz)
fd07 <- df07 %>%
  filter(str_ends(coa_act, "430"))
spending07 <- sum(fd07$AMOUNT, na.rm = TRUE)
spending07

dfWTS <- data.frame(
  Year = c(2007, 2009, 2011, 2013, 2015, 2017, 2019),
  TechSpending = c(spending07, spending09, spending11, spending13, spending15, spending17, spending19)
)
head(dfWTS)

##visualizing the variables extracted
names(dfAS4GM)
names(dfW4GS)
names(dfW8GS)
names(dfWECPP)
names(dfWMHI)
names(dfWPRE)
names(dfWUR)
names(dfUSAGC)
names(dfWCR)
names(dfWTS)

##inspecting values
summary(dfAS4GM)
summary(dfW4GS)
summary(dfW8GS)
summary(dfWECPP)
summary(dfWMHI)
summary(dfWPRE)
summary(dfWUR)
summary(dfUSAGC)
summary(dfWCR)
summary(dfWTS)

##reformating columns in data frames (change types and names)
dfAS4GM$Year <- as.Date(as.character(dfAS4GM$Year), format = "%Y") #reformat date

dfW4GS$Year <- as.Date(as.character(dfW4GS$Year), format = "%Y") #reformat date

dfW8GS$Year <- as.Date(as.character(dfW8GS$Year), format = "%Y") #reformat date

dfWPRE$Year <- as.Date(as.character(dfWPRE$Year), format = "%Y") #reformat date

dfWECPP$Year <- substr(dfWECPP$Year, 1, nchar(dfWECPP$Year) - 6) #removes year range
dfWECPP$Year <- as.Date(dfWECPP$Year, format = "%Y") #reformat date
dfWECPP$TotalStudents <- as.numeric(gsub("[^0-9.-]", "", dfWECPP$TotalStudents))
dfWECPP$`EducationCostPerPupil(nominal)` <- 
  as.numeric(gsub("[^0-9.-]", "", dfWECPP$`EducationCostPerPupil(nominal)`)) #reformat column
dfWECPP$`EducationCostPerPupil($2022)` <- 
  as.numeric(gsub("[^0-9.-]", "", dfWECPP$`EducationCostPerPupil($2022)`)) #reformat column

dfWMHI$observation_date <- as.Date(format(dfWMHI$observation_date, "%Y-1-15"))
dfWMHI <- dfWMHI %>%
  rename(Year = observation_date)
dfWMHI <- dfWMHI %>%
  rename(MedHIncome = MEHOINUSWIA646N)

dfWUR$observation_date <- as.Date(format(dfWUR$observation_date, "%Y-1-15"))
dfWUR <- dfWUR %>%
  rename(Year = observation_date)
dfWUR <- dfWUR %>%
  rename(UnemploymentRate = LAUST550000000000003A)

dfUSAGC$Year <- as.Date(as.character(dfUSAGC$Year), format = "%Y") #reformat date

dfWCR$Year <- as.Date(as.character(dfWCR$Year), format = "%Y") #reformat date

dfWTS$Year <- as.Date(as.character(dfWTS$Year), format = "%Y") #reformat date

##checking resulting data frames 
head(dfAS4GM)
head(dfW4GS)
head(dfW8GS)
head(dfWECPP)
head(dfWMHI)
head(dfWPRE)
head(dfWUR)
head(dfUSAGC)
head(dfWCR)
head(dfWTS)

##merging data frames 
m1 <- merge(dfWUR, dfWPRE, by = "Year")
head(m1)
m2 <- merge(m1, dfWMHI, by = "Year")
head(m2)
m3 <- merge(m2, dfWECPP, by = "Year")
head(m3)
m4 <- merge(m3, dfW8GS, by = "Year")
head(m4)
m5 <- merge(m4, dfUSAGC, by = "Year")
head(m5)
m6 <- merge(m5, dfWCR, by = "Year")
head(m6)
df <- m6

#this is being merged separately as it will only be used for one thing. 
m7 <- merge(m6, dfWTS, by = "Year")
head(m7)


##creating visualizations based on dataframes 

#Note: plot 1
d1 <- dfAS4GM
d1re <- na.omit(d1)
d1re$AvgScore <- rowMeans(d1re[, -1])
head(d1re)

plot1 <- ggplot(d1re, aes(x = Year)) +
  geom_line(aes(y = Wisconsin, colour = "Wisconsin")) +
  geom_point(aes(y = Wisconsin, colour = "Wisconsin")) +
  geom_line(aes(y = AvgScore, colour = "Country Average")) +
  geom_point(aes(y = AvgScore, colour = "Country Average")) +
  labs(title = "MAP Test Score Comparison (2002 - 2024)", colour = "Legend", 
       y = "Score")
plot1

#Note: plot 2
plot2 <- ggplot(d1re, aes(x = Year)) +
  geom_point(aes(y = Alabama)) +
  geom_point(aes(y = Alaska)) +
  geom_point(aes(y = Arizona)) +
  geom_point(aes(y = Arkansas)) +
  geom_point(aes(y = California)) +
  geom_point(aes(y = Colorado)) +
  geom_point(aes(y = Connecticut)) +
  geom_point(aes(y = Delaware)) +
  geom_point(aes(y = Florida)) +
  geom_point(aes(y = Georgia)) +
  geom_point(aes(y = Hawaii)) +
  geom_point(aes(y = Idaho)) +
  geom_point(aes(y = Illinois)) +
  geom_point(aes(y = Indiana)) +
  geom_point(aes(y = Iowa)) +
  geom_point(aes(y = Kansas)) +
  geom_point(aes(y = Kentucky)) +
  geom_point(aes(y = Louisiana)) +
  geom_point(aes(y = Maine)) +
  geom_point(aes(y = Maryland)) +
  geom_point(aes(y = Massachusetts)) +
  geom_point(aes(y = Michigan)) +
  geom_point(aes(y = Minnesota)) +
  geom_point(aes(y = Mississippi)) +
  geom_point(aes(y = Missouri)) +
  geom_point(aes(y = Montana)) +
  geom_point(aes(y = Nebraska)) +
  geom_point(aes(y = Nevada)) +
  geom_point(aes(y = Oklahoma)) +
  geom_point(aes(y = Ohio)) +
  geom_point(aes(y = Oregon)) +
  geom_point(aes(y = Pennsylvania)) +
  geom_point(aes(y = Tennessee)) +
  geom_point(aes(y = Utah)) +
  geom_point(aes(y = Vermont)) +
  geom_point(aes(y = Virginia)) +
  geom_point(aes(y = Washington)) +
  geom_point(aes(y = Wisconsin)) +
  geom_point(aes(y = Wyoming)) +
  geom_line(aes(y = AvgScore, colour = "Average Score")) +
  labs(title = "MAP Test Score Distribution of 4th Graders", y = "Score",colour = "Legend")
plot2

##checking data frame
head(df)
names(df)

##constructing simple linear regression models and inspecting regression output 
smodel1 <- lm(Math~ MedHIncome, data=df)
summary(smodel1) 
smodel2 <- lm(Math~ PovertyRateWI, data=df)
summary(smodel2) #highest adjusted r-squared: 0.3139
smodel3 <- lm(Math~ `EducationCostPerPupil(nominal)`, data=df)
summary(smodel3)
smodel4 <- lm(Math~ TechSpending, data=m7)
summary(smodel4)

##constructing multiple linear regression models and inspecting regression output
model1<-lm(Math~ PovertyRateWI + `EducationCostPerPupil(nominal)`, data=df)
summary(model1)
model2<-lm(Math~ PovertyRateWI + Senate, data=df)
summary(model2)
model3<-lm(Math~ PovertyRateWI + ViolentCrime, data=df) 
summary(model3)
model4 <- lm(Math~ PovertyRateWI + `EducationCostPerPupil(nominal)` + Senate, data=df) #highest adjusted r-squared: 0.5862
summary(model4)
modelX <- lm(Math~ PovertyRateWI + TechSpending, data=m7)
summary(modelX)


##checking data frame
head(df)
names(df)

##creating a binary outcome (did the score increase?)
df$New <- ifelse(df$Math > lag(df$Math, n = 1, default = 0), 0, 1)
head(df)

##constructing multiple logistic regression models and inspecting regression output
Logistic_Model1 <- glm(New~ PovertyRateWI + `EducationCostPerPupil(nominal)`, family = binomial(link = logit), data=df)
summary(Logistic_Model1)
Logistic_Model2 <- glm(New~ PovertyRateWI + Senate, family = binomial(link = logit), data=df)
summary(Logistic_Model2)
Logistic_Model3 <- glm(New~ PovertyRateWI + ViolentCrime, family = binomial(link = logit), data=df) 
summary(Logistic_Model3)
Logistic_Model4 <- glm(New~ PovertyRateWI + `EducationCostPerPupil(nominal)` + Senate, family = binomial(link = logit), data=df)
summary(Logistic_Model4)

##predict computes the probabilities for given sample values
Pred1 <- predict(Logistic_Model1, type = "response")
Pred2 <- predict(Logistic_Model2, type = "response")
Pred3 <- predict(Logistic_Model3, type = "response")
Pred4 <- predict(Logistic_Model4, type = "response")

##'round' allows us to derive the binary predicted values
Binary1 <- round(Pred1)
Binary2 <- round(Pred2)
Binary3 <- round(Pred3)
Binary4 <- round(Pred4)

100*mean(df$New == Binary1)
100*mean(df$New == Binary2)
100*mean(df$New == Binary3)
100*mean(df$New == Binary4)


##creating a regression tree 
#removing unncessary columns and checking dataframe 
rdf <- df
rdf$Year <- NULL 
rdf$Reading <- NULL
rdf$New <- NULL
head(rdf)

#partitioning the data set
set.seed(1)
myIndex <- sample(1:nrow(rdf), size = round(0.7 * nrow(rdf)))
trainSet <- rdf[myIndex,]
validationSet <- rdf[-myIndex,]

nrow(trainSet)
nrow(validationSet)  # must be > 0

#constructing a full tree
set.seed(1)
full_tree <- rpart(Math ~ ., data = trainSet, method = "anova", cp = 0, minsplit = 2, minbucket = 1)
prp(full_tree, type = 1, extra = 1, under = TRUE)

#identifying the value of 'cp'
printcp(full_tree)

#pruning the tree
#Note: really no necessary due to small size of the tree
pruned_tree <- prune(full_tree, cp = 0.055) #around 3 splits
prp(pruned_tree, type = 1, extra = 1, under = TRUE)
print(pruned_tree)

#predicting the average balances of the observations in the validation set
predicted_value <- predict(pruned_tree, validationSet)

#evaluating performance
accuracy(predicted_value, validationSet$Math)
#Note: Due to the small sample size, the tree over fitted. 

##########END##########

##DATA SOURCES:
# Wisconsin4thGradeScores
# - https://www.nationsreportcard.gov/profiles/stateprofile/overview/wi?cti=pgtab_ot&sub=mat&chort=1&year=2024r3&st=mn&sfj=np&sj=wi
# Wisconsin8thGradeScores 
# - https://www.nationsreportcard.gov/profiles/stateprofile/overview/wi?cti=pgtab_ot&sub=mat&chort=2&year=2024r3&st=mn&sfj=np&sj=wi
# WisconsinMedianHouseholdIncome
# - https://fred.stlouisfed.org/series/MEHOINUSWIA646N?utm_source=chatgpt.com
# WisconsinPovRateEst
# - https://fred.stlouisfed.org/series/PPAAWI55000A156NCEN
# WisconsinUnemploymentRate
# - https://fred.stlouisfed.org/series/LAUST550000000000003A
# WisconsinEducationalCostsPerPupil
# - https://www.badgerinstitute.org/numbers/per-pupil-spending-on-public-education-in-wisconsin/
# WisconsinCrimeRate
# - https://www.disastercenter.com/crime/wicrime.htm
# - https://en.wikipedia.org/wiki/List_of_U.S._states_and_territories_by_violent_crime_rate
# USGovContol
# - https://en.wikipedia.org/wiki/Divided_government_in_the_United_States
# [Wisconsin Schools Spending Reports]
# - https://dpi.wi.gov/sfs/reporting/safr/annual/data-download
##