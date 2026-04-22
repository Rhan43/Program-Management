library(dplyr)
library(stringr)
library(lubridate)

# DATA IMPORT AND CLEANING
# NOTE: there were a few changes to the data made before importing the data
## - cleaned names of data (i.e., changed capitalization so it was all consistent as R recognizes capitals and lower cases differently)
## - a few time entries were only 1 sec, changed all entries to a minimum of 3:00 minutes


## Importing Data
time2021 <- read.csv("TogglTrack_Report_Detailed_report__from_01_01_2021_to_12_31_2021_.csv")
time2022 <- read.csv("TogglTrack_Report_Detailed_report__from_01_01_2022_to_12_31_2022_.csv")
time2023 <- read.csv("TogglTrack_Report_Detailed_report__from_01_01_2023_to_12_31_2023_.csv")
time2024 <- read.csv("TogglTrack_Report_Detailed_report__from_01_01_2024_to_12_31_2024_.csv")
time2025 <- read.csv("TogglTrack_Report_Detailed_report_from_01_01_2025_to_12_31_2025_.csv")
time2026p <- read.csv("TogglTrack_Report_Detailed_report__from_01_01_2026_to_04_20_2026_.csv")


##Combining Data Sets
total <- rbind(time2021, time2022, time2023, time2024, time2025, time2026p) 

 ##Fixing columns to dates
total$Start.date <- as_date(total$Start.date)
total$Stop.date <- as_date(total$Stop.date)

##Fixing time to seconds
total$Duration <- hms(total$Duration)
total$Duration_sec <- period_to_seconds(total$Duration)


#understanding unique project types
str(total)
unique(total$Project)
sort(unique(total$Description))
sort(unique(total$Category1))
sort(unique(total$Category2))




# CALCULATING, TIME AND DURATION PER TASK

#Time per task (converting seconds to minutes to hours)
timeper <- total %>%
  group_by(Project, Description) %>%
  summarise(hours = seconds_to_period(sum(Duration_sec)), 
            Category1 = first(Category1), 
            Category2 = first(Category2))

#Dates, find the first and last date per task
timeStart <- total %>%
  group_by(Project, Description) %>%
  summarise(StartDate = min(Start.date, na.rm = TRUE))

timeEnd <- total %>%
  group_by(Project, Description) %>% 
  summarise(EndDate = max(Stop.date, na.rm = TRUE))

#Restructuring data for merges
timeper$ProjDescr <- paste(timeper$Project, timeper$Description)
timeStart$ProjDescr <- paste(timeStart$Project, timeStart$Description)
timeEnd$ProjDescr <- paste(timeEnd$Project, timeEnd$Description)

#Merge Data
totalTime_a <- timeper %>% 
  full_join(timeStart, join_by("ProjDescr")) 

totalTime_b <- totalTime_a %>%
  full_join(timeEnd, join_by("ProjDescr"))


#Clean merged data, and complete final calculation (time btwn first and last date per task)
totalTime <- totalTime_b %>%
  select(Project, Description, Category1, Category2, hours, StartDate, EndDate) %>%
  mutate(span = difftime(EndDate, StartDate, units = "days"))




# SUMMARIZING TIME PER TASK
#Stratifying the time per specific task
#Thinking about the work I've previously done, that is applicable to RESPECT:
#Qualitative Work - RESPECT and EOL-Rx-Qual, interviews, coding
#Grant Writing
#Paper writing 
#Data Work
#Model files
#Posters and Presentations
#IMP LTC work


# Grant Applications and Reporting
grants <- totalTime %>%
  filter(grepl("Funding", Category1))

grantsMetrics <- grants %>%
  group_by(Category2) %>%
  summarise(mediantime = seconds_to_period(median(period_to_seconds(hours))),
            percentile25 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.25)),
            percentile75 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.75)),
            meantime = seconds_to_period(mean(period_to_seconds(hours))),
            mintime = seconds_to_period(min(period_to_seconds(hours))),
            maxtime = seconds_to_period(max(period_to_seconds(hours))))

# # REB applications
REB <- totalTime %>%
  filter(grepl("REB", Category1))

REBMetrics <- REB %>%
  group_by(Description)




# Model Files
modelFiles <- totalTime %>%
  filter(grepl("Model", Category1))

modelFilesMetrics <- modelFiles %>%
  summarise(mediantime = seconds_to_period(median(period_to_seconds(hours))), 
            percentile25 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.25)),
            percentile75 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.75)),
            meantime = seconds_to_period(mean(period_to_seconds(hours))),
            mintime = seconds_to_period(min(period_to_seconds(hours))),
            maxtime = seconds_to_period(max(period_to_seconds(hours))))
  
# Data Collection
dataCollection <- totalTime %>%
  filter(grepl("Data Collection", Category1))


# Analyses, Quantitative
analyses <- totalTime %>%
filter(grepl("Analyses", Category1))


# Analyses, Qualitative
coding <- totalTime %>%
  filter(grepl("Analyses", Category1)) %>%
  filter(grepl("Cod", Category2))

transcription <- totalTime %>%
  filter(grepl("Transcript", Description))

ICES <- totalTime %>%
  filter(grepl("ICES Paperwork", Description))
ICES2 <- totalTime %>%
  filter(grepl("ICES paperwork", Description))

ICES <-rbind(ICES, ICES2)





#Writing, is a mix of some paper entries capturing all stages of the writing process, others capturing distinct phases
writing <- totalTime %>%
  filter(grepl("Writing", Category1))

writing <- writing %>%
  # Note all enteries are accurate (some I didn't continue on), so removing entries that aren't reflective of actual work
  filter(Description != "CAN-Paper-Alcohol") %>%
  filter(Description != "CAN-Paper-Opioids") %>%
  filter(Description != "CAN-Paper") %>%
  filter(Description != "CAN-Paper-Substances") 

writingExhibits <- writing %>%
  filter(Category2 == "Exhibits")

writingReview <- writing %>%
  filter(Category2 == "Review")

writingReviewMetrics <- writingReview %>%
  filter(Description != "Paper-COVID") %>%
  summarise(mediantime = seconds_to_period(median(period_to_seconds(hours))), 
            percentile25 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.25)),
            percentile75 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.75)),
            meantime = seconds_to_period(mean(period_to_seconds(hours))),
            mintime = seconds_to_period(min(period_to_seconds(hours))),
            maxtime = seconds_to_period(max(period_to_seconds(hours))))

writingDraft <- writing %>%
  filter(Category2 == "Draft") %>%
  #Removed feasibility report because it was a combination of research, data collection, analyses and writing
  filter(Description != "Feasibility Report") %>%
  #didn't write a paper for LTC EOL-Rx
  filter(Description != "LTC paper") %>%
  #data cleaning issue with capital
  filter(Description != "Paper-lab data") %>%
  #didn't complete the draft before leaving
  filter(Description != "paper-lab data, RESPECT")
  
#for writing, I went with the median value for all the below - average is higher
writingDraftMetric <- writingDraft %>%
  summarise(mediantime = seconds_to_period(median(period_to_seconds(hours))), 
            percentile25 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.25)),
            percentile75 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.75)),
            meantime = seconds_to_period(mean(period_to_seconds(hours))),
            mintime = seconds_to_period(min(period_to_seconds(hours))),
            maxtime = seconds_to_period(max(period_to_seconds(hours))))


writingFeedback <- writing %>%
  filter(Category2 == "Incorporating Feedback")

writingFeedbackMetric <- writingFeedback %>%
  summarise(mediantime = seconds_to_period(median(period_to_seconds(hours))), 
            percentile25 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.25)),
            percentile75 = seconds_to_period(quantile(period_to_seconds(hours), probs = 0.75)),
            meantime = seconds_to_period(mean(period_to_seconds(hours))),
            mintime = seconds_to_period(min(period_to_seconds(hours))),
            maxtime = seconds_to_period(max(period_to_seconds(hours))))

writingReviewerResp <- writing %>%
  filter(Category2 == "Response to Reviewers")



