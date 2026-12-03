
# Recode 2014 CCES Responses

# reset global environment ----
rm(list = ls())

# import packages ----
library(haven)
library(purrr)
library(dplyr)
library(haven)
library(labelled)

# source helper functions ----
list.files(path = "./Functions", full.names = TRUE) |> purrr::walk(.f = source)

# assign import and export destinations ----
dataPath <- "./Data/"
cces2014Filename <- "CCES/Original/CCES14.dta"
cces2014CodedFilename <- "CCES/Coded/CCES14Coded.rds"

# import 2014 cces file ----
cces2014 <- haven::read_dta(file = file.path(dataPath, cces2014Filename))

## initialize coded cces data frame ----
cces2014Coded <- cces2014

## recode questionnaire variables ----
cces2014Coded <- cces2014Coded |>
  dplyr::mutate(Weight = weight, `End Time` = as.POSIXct(endtime))

## recode demographic variables ----
cces2014Coded <- cces2014Coded |>
  dplyr::mutate(Age = 2014 - birthyr) |>
  recodeBinary(
    columnName = "race",
    newColumnName = "White",
    qualifyingValues = 1,
    disqualifyingValues = 2:8
  ) |>
  recodeBinary(
    columnName = "race",
    newColumnName = "Black",
    qualifyingValues = 2,
    disqualifyingValues = c(1, 3:8)
  ) |>
  recodeBinary(
    columnName = "race",
    newColumnName = "Hispanic",
    qualifyingValues = 3,
    disqualifyingValues = c(1:2, 4:8)
  ) |>
  recodeBinary(
    columnName = "gender",
    newColumnName = "Male",
    qualifyingValues = 1,
    disqualifyingValues = 2
  ) |>
  recodeScale(
    columnName = "educ",
    newColumnName = "Education",
    scaleMax = 6,
    scaleMin = 1
  ) |>
  dplyr::mutate(
    faminc = dplyr::case_when(
      faminc == 31 ~ 17,
      faminc == 32 ~ 18,
      .default = faminc
    )
  ) |>
  recodeScale(
    columnName = "faminc",
    newColumnName = "Income",
    scaleMax = 18,
    scaleMin = 1
  ) |>
  recodeBinary(
    columnName = "immstat",
    newColumnName = "Immigrant",
    qualifyingValues = 1:2,
    disqualifyingValues = 3:5
  )

## recode geographic variables ----
cces2014Coded <- cces2014Coded |>
  dplyr::mutate(State = haven::as_factor(inputstate)) |>
  dplyr::mutate(County = countyfips)

## recode political identity variables ----
cces2014Coded <- cces2014Coded |>
  recodeBinary(
    columnName = "pid7",
    newColumnName = "Democrat",
    qualifyingValues = 1:3,
    disqualifyingValues = 4:8
  ) |>
  recodeBinary(
    columnName = "ideo5",
    newColumnName = "Liberal",
    qualifyingValues = 1:2,
    disqualifyingValues = 3:6
  ) |>
  recodeBinary(
    columnName = "pid7",
    newColumnName = "Republican",
    qualifyingValues = 5:7,
    disqualifyingValues = c(1:4, 8)
  ) |>
  recodeBinary(
    columnName = "ideo5",
    newColumnName = "Conservative",
    qualifyingValues = 4:5,
    disqualifyingValues = c(1:3, 6)
  )

## recode political participation variables ----
cces2014Coded <- cces2014Coded |>
  recodeBinary(
    columnName = "votereg",
    newColumnName = "Registered Voter",
    qualifyingValues = 1,
    disqualifyingValues = 2:3
  ) |>
  recodeScale(
    columnName = "CC14_308a",
    newColumnName = "Presidential Approval",
    scaleMax = 4,
    scaleMin = 1,
    reverse = TRUE
  ) |>
  recodeBinary(
    columnName = "CC14_317",
    newColumnName = "Republican President Vote",
    qualifyingValues = 2,
    disqualifyingValues = c(1, 3:5)
  ) |>
  recodeBinary(
    columnName = "CC14_317",
    newColumnName = "Democrat President Vote",
    qualifyingValues = 1,
    disqualifyingValues = 2:5
  ) |>
  recodeBinary(
    columnName = "CC417a_1",
    newColumnName = "Attended Meetings",
    qualifyingValues = 1,
    disqualifyingValues = 2
  ) |>
  recodeBinary(
    columnName = "CC417a_2",
    newColumnName = "Put Up Sign",
    qualifyingValues = 1,
    disqualifyingValues = 2
  ) |>
  recodeBinary(
    columnName = "CC417a_3",
    newColumnName = "Worked for Candidate",
    qualifyingValues = 1,
    disqualifyingValues = 2
  ) |>
  recodeBinary(
    columnName = "CC417a_4",
    newColumnName = "Donated Money",
    qualifyingValues = 1,
    disqualifyingValues = 2
  )

## recode immigration variables ----
cces2014Coded <- cces2014Coded |>
  recodeBinary(
    columnName = "CC14_322_1",
    newColumnName = "Legal Status Amnesty",
    qualifyingValues = 1,
    disqualifyingValues = 2
  ) |>
  recodeBinary(
    columnName = "CC14_322_2",
    newColumnName = "Increase Patrols",
    qualifyingValues = 1,
    disqualifyingValues = 2
  ) |>
  recodeBinary(
    columnName = "CC14_322_3",
    newColumnName = "Police Questioning",
    qualifyingValues = 1,
    disqualifyingValues = 2
  ) |>
  recodeBinary(
    columnName = "CC14_322_4",
    newColumnName = "Fine Businesses",
    qualifyingValues = 1,
    disqualifyingValues = 2
  ) |>
  recodeBinary(
    columnName = "CC14_322_5",
    newColumnName = "Identify and Deport",
    qualifyingValues = 1,
    disqualifyingValues = 2
  )

## check new names of relevant variables for 2014 ----
relevantVariables2014 <- c(
  "Weight" = "weight",
  "End Time" = "endtime",
  "Age" = "birthyr",
  "White" = "race",
  "Black" = "race",
  "Hispanic" = "race",
  "Male" = "gender",
  "Education" = "educ",
  "Income" = "faminc",
  "Immigrant" = "immstat",
  "State" = "inputstate",
  "County" = "countyfips",
  "Democrat" = "pid7",
  "Liberal" = "ideo5",
  "Republican" = "pid7",
  "Conservative" = "ideo5",
  "Registered Voter" = "votereg",
  "Presidential Approval" = "CC14_308a",
  "Republican President Vote" = "CC14_317",
  "Democrat President Vote" = "CC14_317",
  "Attended Meetings" = "CC417a_1",
  "Put Up Sign" = "CC417a_2",
  "Worked for Candidate" = "CC417a_3",
  "Donated Money" = "CC417a_4",
  "Legal Status Amnesty" = "CC14_322_1",
  "Increase Patrols" = "CC14_322_2",
  "Police Questioning" = "CC14_322_3",
  "Fine Businesses" = "CC14_322_4",
  "Identify and Deport" = "CC14_322_5"
)

## select recoded variables ----
cces2014Coded <- cces2014Coded |>
  dplyr::select(dplyr::all_of(names(relevantVariables2014))) |>
  dplyr::mutate(Year = "2014", .before = 1)

## save coded cces ----
cces2014Coded |> saveRDS(file = file.path(dataPath, cces2014CodedFilename))
