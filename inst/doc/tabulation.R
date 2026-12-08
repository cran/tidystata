## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----survey, message=FALSE----------------------------------------------------
library(dplyr)
library(tibble)
library(tidystata)

survey <- tribble(
  ~id, ~centre,     ~satisfied,
    1, "Riverside", "Yes",
    2, "Riverside", "Yes",
    3, "Riverside", "No",
    4, "Riverside", NA,
    5, "Riverside", "Yes",
    6, "Riverside", "Yes",
    7, "Hilltop",   "No",
    8, "Hilltop",   "Yes",
    9, "Hilltop",   "No",
   10, "Hilltop",   "Yes",
   11, "Hilltop",   "Yes",
   12, "Hilltop",   NA
)

survey |> tab(satisfied)

## ----joint--------------------------------------------------------------------
survey |> tab(centre, satisfied)

## ----separate-----------------------------------------------------------------
survey |> tab1(centre, satisfied, .type = "tibble")

## ----cross--------------------------------------------------------------------
survey |> tab2(centre, satisfied)

## ----within-centres-----------------------------------------------------------
survey |> tab(satisfied, .by = centre)

## ----inherited-groups---------------------------------------------------------
survey |>
  group_by(centre) |>
  tab(satisfied) |>
  filter(satisfied == "Yes") |>
  select(centre, n, percent, valid)

## ----labelled-totals----------------------------------------------------------
labelled <- survey |> mutate(answer_code = encode(satisfied))

labelled |> fre(answer_code)

## ----cross-totals-------------------------------------------------------------
survey |> fre2(centre, satisfied)

## ----frequency-order----------------------------------------------------------
survey |> tab(satisfied, .desc = TRUE)

## ----reuse--------------------------------------------------------------------
survey |>
  tab(satisfied, .by = centre) |>
  filter(!is.na(satisfied)) |>
  arrange(centre, desc(n)) |>
  select(centre, satisfied, n, valid)

## ----weights------------------------------------------------------------------
register <- tribble(
  ~satisfied, ~people,
  "Yes",           7,
  "No",            3,
  NA,              2
)

register |> tab(satisfied, .wt = people)

## ----association--------------------------------------------------------------
association <- survey |>
  filter(!is.na(satisfied)) |>
  tab2(centre, satisfied, .chi2 = TRUE)

## ----association-results------------------------------------------------------
attr(association, "chi2")

## ----long-table---------------------------------------------------------------
survey |>
  mutate(score = c(2, 4, NA, 6, 8, 4, 3, 5, 7, 9, NA, 6)) |>
  tab(score) |>
  print_interval(n = 6)

