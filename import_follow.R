# -------------------------------------------------------------------
#
# Title : Import Follow Data
#    By : PhM
#  Date : 2026-12-28
#
#  ------------------------------------------------------------------------
rm(list = ls())

library(baseph)
library(janitor)
library(readODS)
library(survival)
library(lubridate)
library(tidyverse)
library(labelled)


nn <- c("", " ", "NA", "K", "D", "Unknown", "unknown", "not performed")


tt <- read_ods("datas/FOLLOW.ods", sheet = 1, na = nn) |>
  clean_names() |>
  mutate(across(is.character, as.factor)) |>
  mutate(across(starts_with("date"), mdy)) |>
  mutate(date_naiss = dmy(paste0("15/", month_birth, "/", year_birth))) |>
  mutate(age = round(as.numeric(date_inclusion - date_naiss) / 365.25),0) |>
  relocate(age, .after = "sex") |>
  rename(id = patient) |>
  mutate(id = as.factor(id)) |>
  dplyr::filter(age > 79) |>
  mutate(agec = cut(age, c(00, 84, 89, 100),
                    labels = c("80-84", "85-89", "90 et plus")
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
      as.factor(ifelse(patient_receive_a_treatment == "yes", "Relapse",
                       "First line"
      ))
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
  mutate(type_treatment_1 = as.factor(type_treatment_1)) |>
  mutate(tt1 = case_when(
    is.na(type_treatment_1)                    ~ NA_character_,
    str_detect(type_treatment_1, "venetoclax") ~ "venetoclax",
    str_detect(type_treatment_1, "inib")       ~ "BTKi",
    .default = "Other treatment"
  )) |>
  mutate(tt1 = fct_relevel(tt1, "BTKi", "venetoclax", "Other treatment")) |>
  dplyr::select(!if_other_explain) |>
  mutate(tt1 = as.factor(tt1)) |>
  drop_na(tt1) |>
  mutate(cirsc = ifelse(score_cirs > 6, "High", "Low")) |>
  mutate(clear = case_when(
    is.na(clearance_ckd_epi) ~ clearance_mdrd,
    .default = clearance_ckd_epi
  )) |>
  mutate(clear = case_when(
    is.na(clear) ~ clearance_cockroft,
    .default = clear
  )) |>
  mutate(clearc = ifelse(clear < 70, "anormal", "normal")) |>
  mutate(fit = case_when(
    cirsc == "High" | clearc == "anormal" ~ "unfit",
    cirsc == "Low" & clearc == "normal" ~ "fit",
    .default = NA
  )) |>
  mutate(clear3 = cut(clear,
                      include.lowest = TRUE,
                      right = FALSE,
                      dig.lab = 4,
                      breaks = c(0, 50, 70, 10000)
  )) |>
  mutate(across(is.character, as.factor))

var_label(tt$tt1) <- "Initial treatment"
var_label(tt$ecog) <- "ECOG performance status"
var_label(tt$igvh_status) <- "IGHV status"
var_label(tt$tp53_status) <- "TP53 status"
var_label(tt$prem_ligne) <- "First line treatment"
var_label(tt$agec) <- "Age"
var_label(tt$cardiac_arrythmia) <- "Cardiac arrythmia"
var_label(tt$clear3) <- "Creatinine clearance"
var_label(tt$cirsc) <- "CIRS score"
var_label(tt$ischemic_heart_disease) <- "Ischemic heart disease"
var_label(tt$renal_failure) <- "Renal failure"
#
#------------------------------------------------------
#   QdV
#-------------------------------------------------------
qdv <- read_ods("datas/qdv.ods", sheet = 1) |>
  clean_names() |>
  mutate(across(is.character, as.factor)) |>
  mutate(id = as.factor(id)) |>
  mutate(across(starts_with("date"), mdy))
#
zz <- tt |>
  dplyr::select(id, tt1, date_inclusion, prem_ligne, agec)

qdv <- qdv |>
  left_join(zz, by = "id") |>
  drop_na(date_inclusion) |>
  mutate(id = fct_drop(id)) |>
  mutate(mm = floor(as.numeric(date_quest - date_inclusion) / 30.5)) |>
  mutate(mois = case_when(
    mm <= 0 ~ "Inclusion",
    mm >= 3 & mm <= 8 ~ "6 mois",
    mm > 8 & mm <= 15 ~ "12 mois",
    mm > 15 & mm <= 21 ~ "18 mois",
    mm > 21 & mm <= 27 ~ "24 mois",
    mm > 27 & mm <= 33 ~ "30 mois",
    mm > 33 & mm <= 39 ~ "36 mois",
    mm > 39 & mm <= 45 ~ "42 mois",
    .default = NULL
  )) |>
  mutate(mois = as_factor(mois)) |>
  #  mutate(n = 1:675) |>
  ## Réordonnancement de qdv$mois
  mutate(mois = fct_relevel(
    mois,
    "Inclusion", "6 mois", "12 mois", "18 mois", "24 mois", "30 mois",
    "36 mois", "42 mois"
  )) |>
  ## Réordonnancement de qdv$mobilite
  mutate(mobilite = fct_relevel(
    mobilite,
    "Je n'ai aucun problème pour me déplacer à pied", "J'ai des problèmes légers pour me déplacer à pied",
    "J'ai des problèmes modérés pour me déplacer à pied", "J'ai des problèmes sévères pour me déplacer à pied",
    "Je suis incapable de me déplacer à pied"
  )) |>
  ## Réordonnancement de qdv$autonomie
  mutate(autonomie = fct_relevel(
    autonomie,
    "Je n'ai aucun problème pour me laver ou m'habiller tout(e) seul(e)",
    "J'ai des problèmes légers pour me laver ou m'habiller tout(e) seul(e)",
    "J'ai des problèmes modérés pour me laver ou m'habiller tout(e) seul(e)",
    "J'ai des problèmes sévères pour me laver ou m'habiller tout(e) seul(e)",
    "Je suis incapable de me laver ou m'habiller tout(e) seul(e)"
  )) |>
  ## Réordonnancement de qdv$activites
  mutate(activites = fct_relevel(
    activites,
    "Je n'ai aucun problème pour accomplir mes activités courantes",
    "J'ai des problèmes légers pour accomplir mes activités courantes",
    "J'ai des problèmes modérés pour accomplir mes activités courantes",
    "J'ai des problèmes sévères pour accomplir mes activités courantes",
    "Je suis incapable d'accomplir mes activités courantes"
  )) |>
  ## Réordonnancement de qdv$douleurs
  mutate(douleurs = fct_relevel(
    douleurs,
    "Je n'ai ni douleur ni gêne", "J'ai des douleurs ou une gêne légère(s)",
    "J'ai des douleurs ou une gêne modérée(s)", "J'ai des douleurs ou une gêne sévère(s)",
    "J'ai des douleurs ou une gêne extrême(s)"
  )) |>
  ## Réordonnancement de qdv$anxiete
  mutate(anxiete = fct_relevel(
    anxiete,
    "Je ne suis ni anxieux(se) ni déprimé(e)", "Je suis légèrement anxieux(se) ou déprimé(e)",
    "Je suis modérément anxieux(se) ou déprimé(e)", "Je suis sévêrement anxieux(se) ou déprimé(e)",
    "Je suis extrêmement anxieux(se) ou déprimé(e)"
  ))

qdv <- qdv |>
  mutate(qdv = as.factor(if_else(en < 70, "Poor", "Good"))) |>
  mutate (anxc= as.numeric(anxiete))
aa <- qdv |>
  dplyr::filter(mois == "Inclusion") |>
  dplyr::select(id, en, qdv,anxiete,anxc)
tt <- tt |>
  left_join(aa, by = "id")

var_label(qdv$qdv) <- "Quality of life"
var_label(tt$qdv) <- "Quality of life"
var_label(tt$anxiete) <- "Anxiety"
var_label(tt$anxc) <- "Anxiety"

#--------------------------------------------------------
#Survies
#---------------------------------------------------------
#OS
dd <- tt |>
  dplyr::select(date_inclusion,starts_with("date_fo"),date_death) |>
  rowwise() |>
  mutate(ddate = max(c_across(everything()), na.rm = TRUE)) |>
  ungroup() |>
  mutate(suivi = as.numeric(ddate -date_inclusion)/30.46) |>
  mutate(dcd = ifelse(is.na(date_death), 0,1))
ttsurvos <- Surv(dd$suivi, dd$dcd)

# PFS

rl <- tt |>
  dplyr::select(starts_with("if_progressive_disease"),
                date_death) |>
  rowwise() |>
  mutate(ddate = min(c_across(everything()), na.rm = TRUE)) |>
  ungroup() |>
  mutate(dsuivi = dd$ddate) |>
  mutate(ddate1 = case_when(
    ddate == Inf ~ dsuivi,
    .default = ddate)) |>
  mutate(dcdr = ifelse(ddate == Inf, 0,1)) |>
  mutate(suivir = as.numeric(ddate1 -tt$date_inclusion)/30.46)

ttsurvpfs <- Surv(rl$suivir, rl$dcdr)

# First line
#OS
tti <- tt |>
  dplyr::filter(prem_ligne == "First line")

dd <- tti |>
  dplyr::select(date_inclusion,starts_with("date_fo"),date_death) |>
  rowwise() |>
  mutate(ddate = max(c_across(everything()), na.rm = TRUE)) |>
  ungroup() |>
  mutate(suivi = as.numeric(ddate -date_inclusion)/30.46) |>
  mutate(dcd = ifelse(is.na(date_death), 0,1))

ttisurvos <- Surv(dd$suivi, dd$dcd)

# PFS

rl <- dd |>
  dplyr::select(starts_with("if_progressive_disease"),
                date_death) |>
  rowwise() |>
  mutate(ddate = min(c_across(everything()), na.rm = TRUE)) |>
  ungroup() |>
  mutate(dsuivi = dd$ddate) |>
  mutate(ddate1 = case_when(
    ddate == Inf ~ dsuivi,
    .default = ddate)) |>
  mutate(dcdr = ifelse(ddate == Inf, 0,1)) |>
  mutate(suivir = as.numeric(ddate1 -dd$date_inclusion)/30.46)


ttisurvpfs <- Surv(rl$suivir, rl$dcdr)
#
#------------------------------------------------------
#   Save
#-------------------------------------------------------
#
save(tt, qdv, ttsurvos, ttsurvpfs, ttisurvos,ttisurvpfs,
     file = "datas/follow.RData")
rm(list = ls())
