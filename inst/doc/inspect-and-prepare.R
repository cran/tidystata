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
) |>
  mutate(score1 = haven::labelled(score1, label = "First assessment item"))

survey |> variables()

## ----search-------------------------------------------------------------------
survey |> variables_search("assessment")

## ----select-------------------------------------------------------------------
survey |>
  select_or_transmute(id, starts_with("score"), income = destring(income_text))

## ----clean--------------------------------------------------------------------
clean <- survey |>
  mutate(income = destring(income_text) |> mvdecode(-99))

clean |> misstable(income, starts_with("score"))

## ----categories---------------------------------------------------------------
clean |>
  mutate(
    centre_code = encode(centre),
    centre_label = decode(centre_code),
    code_text = tostring(centre_code)
  ) |>
  distinct(centre, centre_code, centre_label, code_text)

## ----scores-------------------------------------------------------------------
prepared <- clean |>
  mutate(
    score = row_mean(pick(score1, score2)),
    answered = row_non_miss(pick(score1, score2)),
    score_z = std(score)
  )

prepared |> select(id, starts_with("score"), answered)

## ----bands--------------------------------------------------------------------
prepared |>
  mutate(band = stata_recode(score, Lower = min:5 ~ 1, Higher = 5:max ~ 2)) |>
  fre(band)

## ----checks-------------------------------------------------------------------
prepared |>
  isid(id) |>
  assert(is.na(score) | (score >= 0 & score <= 10)) |>
  select(id, score) |>
  print_headtail(n = 4)

## ----merge--------------------------------------------------------------------
centres <- tribble(
  ~centre,     ~sessions,
  "Riverside",         8,
  "Hilltop",          10
)

prepared |>
  stata_merge(centres, "m:1", by = "centre", assert = "match") |>
  select(id, centre, sessions, .merge) |>
  print_headtail(n = 4)

## ----panel--------------------------------------------------------------------
followup <- tribble(
  ~id, ~wave, ~score,
    1,     1,      3,
    1,     3,      7,
    2,     1,      4,
    2,     2,      6
)

followup |>
  isid(id, wave) |>
  mutate(
    previous = stata_lag(score, time = wave),
    change = stata_diff(score, time = wave),
    .by = id
  )

