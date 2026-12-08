## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----survey, message=FALSE----------------------------------------------------
library(dplyr)
library(tibble)
library(tidystata)

survey <- tribble(
  ~id, ~centre,     ~income, ~score1, ~score2,
    1, "Riverside",    1200,       2,       4,
    2, "Riverside",    1500,       4,      NA,
    3, "Riverside",      NA,      NA,      NA,
    4, "Riverside",      NA,       6,       8,
    5, "Riverside",    2200,       8,      10,
    6, "Riverside",    1800,       4,       6,
    7, "Hilltop",      1400,       3,       5,
    8, "Hilltop",      2100,       5,       7,
    9, "Hilltop",      2600,       7,       9,
   10, "Hilltop",        NA,       9,      NA,
   11, "Hilltop",      2300,      NA,       8,
   12, "Hilltop",      1700,       6,       8
)

survey |> summ(income, starts_with("score"))

## ----means--------------------------------------------------------------------
survey |> tabstat(starts_with("score"), .by = centre)

## ----selected-statistics------------------------------------------------------
survey |>
  summ(income, .by = centre, .stat = c("n", "mean", "median", "sd"))

## ----completeness-------------------------------------------------------------
survey |>
  summ(starts_with("score"), .stat = c("n", "miss_n", "valid_pct", "mean"))

## ----computed-----------------------------------------------------------------
survey |> summ(income_thousands = income / 1000, .by = centre)

## ----reusable-score-----------------------------------------------------------
scored <- survey |>
  mutate(score = row_mean(pick(score1, score2)))

scored |>
  summ(score, .by = centre, .stat = c("n", "mean", "sd")) |>
  arrange(desc(mean))

## ----missing-centre-----------------------------------------------------------
unknown_centre <- scored |>
  mutate(centre = if_else(id == 12, NA_character_, centre))

unknown_centre |> summ(score, .by = centre, .stat = c("n", "mean"))

## ----exclude-missing-centre---------------------------------------------------
unknown_centre |>
  summ(score, .by = centre, .missing = FALSE, .stat = c("n", "mean"))

## ----percentiles--------------------------------------------------------------
survey |> summ(income, .stat = c("n", "p10", "q1", "median", "q3", "p90"))

## ----percentile-rule----------------------------------------------------------
tibble(score = 1:4) |> summ(score, .stat = c("p25", "p50", "p75"))

## ----frequency-weights--------------------------------------------------------
register <- tribble(
  ~score, ~people,
       2,       3,
       6,       1,
      10,       1
)

register |>
  summ(score, .wt = people, .stat = c("n", "mean", "sd", "p50"))

## ----analytic-weights---------------------------------------------------------
register |>
  summ(
    score, .wt = people, .wt_type = "analytic",
    .stat = c("n", "mean", "sd")
  )

## ----calendar-----------------------------------------------------------------
visits <- tibble(
  score = c(4, 8),
  day = readr::parse_date(c("2026-09-01", "2026-09-03"))
)

visits |> summ(.type = "tibble", .stat = c("n", "min", "mean", "max"))

## ----correlation--------------------------------------------------------------
survey |> corr(income, score1, score2)

## ----pairwise-correlation-----------------------------------------------------
survey |> pwcorr(income, score1, score2)

