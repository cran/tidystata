## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----survey, message=FALSE----------------------------------------------------
library(dplyr)
library(tibble)
library(tidystata)

survey <- tribble(
  ~id, ~centre,     ~satisfied, ~income_text, ~score1, ~score2,
    1, "Riverside", "Yes",     "1,200",           2,       4,
    2, "Riverside", "Yes",     "1,500",           4,      NA,
    3, "Riverside", "No",      "",               NA,      NA,
    4, "Riverside", NA,        "-99",             6,       8,
    5, "Riverside", "Yes",     "2,200",           8,      10,
    6, "Riverside", "Yes",     "1,800",           4,       6,
    7, "Hilltop",   "No",      "1,400",           3,       5,
    8, "Hilltop",   "Yes",     "2,100",           5,       7,
    9, "Hilltop",   "No",      "2,600",           7,       9,
   10, "Hilltop",   "Yes",     NA,                9,      NA,
   11, "Hilltop",   "Yes",     "2,300",          NA,       8,
   12, "Hilltop",   NA,        "1,700",           6,       8
)

survey |> codebook()

## ----prepare------------------------------------------------------------------
prepared <- survey |>
  mutate(
    income = destring(income_text) |> mvdecode(-99),
    score = row_mean(pick(score1, score2)),
    answered = row_non_miss(pick(score1, score2))
  )

prepared |> select(id, income, score, answered)

## ----count--------------------------------------------------------------------
prepared |> tab(satisfied)

## ----reuse-counts-------------------------------------------------------------
prepared |>
  tab(satisfied, .by = centre) |>
  filter(satisfied == "Yes") |>
  select(centre, n, valid)

## ----summarise----------------------------------------------------------------
prepared |>
  summ(score, .by = centre, .stat = c("n", "mean", "sd"))

