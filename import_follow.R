#  ------------------------------------------------------------------------
#
# Title : Import Follow Data
#    By : PhM
#  Date : 2026-11-26
#
#  ------------------------------------------------------------------------
rm(list = ls())

library(baseph)
library(janitor)
library(readODS)
library(lubridate)
library(tidyverse)
library(labelled)


nn <- c("", " ", "NA", "K", "D", "Unknown", "unknown", "not performed")


tt <- read_ods("datas/FOLLOW.ods", sheet = 1, na = nn) |>
  clean_names() |>
  mutate(across(is.character, as.factor)) |>
  mutate(across(starts_with("date"), mdy)) |>
  mutate(date_naiss = dmy(paste0("15/", month_birth, "/", year_birth))) |>
  mutate(age = round(as.numeric(date_inclusion - date_naiss) / 365.25, 0)) |>
  relocate(age, .after = "sex") |>
  dplyr::filter(age > 79) |>
  mutate(agec = cut(age, c(00, 84, 89, 100),
    labels = c("80-84", "85-89", "> 89")
  )) |>
  mutate(across(where(is.factor), fct_drop)) |>
  dplyr::select(-c(month_birth, year_birth, date_naiss)) |>
  mutate(ecog = as.factor(ecog)) |>
  mutate(igvh_status = fct_relevel(
    igvh_status,
    "unmutated", "mutated"
  )) |>
  mutate(tp53_status = fct_relevel(
    tp53_status,
    "unmutated", "mutated"
  )) |>
  mutate(ecog = fct_recode(ecog,
    "0, 1" = "0",
    "0, 1" = "1",
    "2, 3, 4" = "2",
    "2, 3, 4" = "3"
  )) |>
  mutate(
    prem_ligne =
      ifelse(patient_receive_a_treatment == "yes", "Relapse",
        "First line"
      )
  )
# bn <- read_ods("datas/FOLLOW.ods", sheet = 2)
# bn <- c(bn$nom, "Age", "First line treatment")
# var_label(tt) <- bn


cardio <- tt |>
  dplyr::select(ischemic_heart_disease:valvulopathy) |>
  mutate(across(everything(), ~ ifelse(.x == "yes", 1, 0))) |>
  mutate(cardio = rowSums(across(everything()))) |>
  mutate(cardio = as.factor(ifelse(cardio > 0, "yes", "no")))

tt <- tt |>
  mutate(cardio = cardio$cardio) |>
  relocate(cardio, .after = "valvulopathy") |>
  #
  mutate(type_treatment_1 = case_when(
    type_treatment_1 == "Other" ~ if_other_explain,
    .default = type_treatment_1
  )) |>
  mutate(type_treatment_1 = tolower(type_treatment_1)) |>
  mutate(tt1 = case_when(
    str_detect(type_treatment_1, "venetocl") ~ "venetoclax",
    str_detect(type_treatment_1, "inib") ~ "BTKi",
    type_treatment_1 == "Other" ~ "Other",
    TRUE ~ "Other treatment"
  )) |>
  mutate(tt1 = fct_relevel(tt1, "BTKi", "venetoclax", "Other treatment")) |>
  dplyr::select(!if_other_explain) |>
  mutate(tt1 = as.factor(tt1)) |>
  mutate(cirsc = ifelse(score_cirs> 6, "High", "Low")) |>
  mutate(clear = case_when (
    is.na(clearance_ckd_epi) ~ clearance_mdrd,
    .default = clearance_ckd_epi
  )) |>
  mutate(clear = case_when (
    is.na(clear) ~ clearance_cockroft,
    .default = clear)) |>
  mutate(clearc = ifelse(clear<70, "anormal", "normal")) |>
  mutate(fit = case_when(
    cirsc == "High" | clearc == "anormal" ~ "unfit",
    cirsc == "Low" & clearc == "normal" ~ "fit",
    .default = NA))

var_label(tt$tt1) <- "Initial treatment"


#
save(tt, file = "datas/follow.RData")
rm(list = ls())
load("datas/follow.RData")
