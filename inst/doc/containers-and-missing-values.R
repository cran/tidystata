## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----survey, message=FALSE----------------------------------------------------
library(dplyr)
library(tibble)
library(tidystata)

survey <- tibble(
  centre = c("Riverside", "Riverside", "Hilltop", NA),
  satisfied = c("Yes", NA, "No", "Yes"),
  score = c(2, NA, 6, 8)
)

survey |> tab(satisfied)

## ----list-result--------------------------------------------------------------
tables <- survey |> tab1(centre, satisfied)

tables[["satisfied"]]

## ----combined-result----------------------------------------------------------
survey |> tab1(centre, satisfied, .type = "tibble")

## ----groups-------------------------------------------------------------------
survey |> tab(satisfied, .by = centre)

## ----empty--------------------------------------------------------------------
survey |>
  slice_head(n = 0) |>
  summ(score, .stat = c("n", "sum", "mean"))

## ----missing-row--------------------------------------------------------------
tibble(item1 = c(NA_real_, 4), item2 = c(NA_real_, 6)) |>
  mutate(
    total = row_sum(pick(starts_with("item"))),
    average = row_mean(pick(starts_with("item")))
  )

## ----labels-------------------------------------------------------------------
imported <- tibble(
  answer = haven::labelled_spss(
    c(1, 2, 99, NA),
    labels = c(Yes = 1, No = 2, Refused = 99),
    na_values = 99,
    label = "Course satisfaction"
  )
)

imported |> fre(answer)

## ----calendar-----------------------------------------------------------------
visits <- tibble(
  score = c(4, 8),
  day = readr::parse_date(c("2026-09-01", "2026-09-03"))
)
separate <- visits |> summ(.stat = c("n", "mean", "sd"))

separate[["date"]]

## ----preview------------------------------------------------------------------
register <- tibble(id = 1:12, points = (1:12)^2)
view <- register |> preview_headtail(n = 4)

view

## ----complete-data------------------------------------------------------------
view |> summarise(participants = n(), total_points = sum(points))

## ----interval-----------------------------------------------------------------
register |> preview_interval(n = 4)

