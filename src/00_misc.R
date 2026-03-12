# load relevant packages for processing the data
library(tidyverse)
library(vroom)
library(openxlsx)
library(devtools)
library(ranger) # for ranger() to fit a random forest
library(glmnet) # for glmnet()
library(DescTools)
library(mrgsolve) # for PK-models (a ODE solver)
library(tidymodels) # 
library(future) # for tuning of parsnip-models and recipes
library(ggh4x) # for smart additional functions for ggplots
library(RColorBrewer) # for pleasant and colorblind-friendly color scales
library(tables) # for nice latex tables
library(kableExtra) # for easy translation to latex tables
library(tikzDevice) # for nice latex tikz plots
library(shapviz) # for plotting of shapley values
library(ggrepel) # for nice labelling in ggplots


calc_dose <- function(dat, begin, end) {
  dat_dose <- dat %>%
    # ensure, that the is an overlap between the aggregation time window and the
    # the time window in which the drug was administered via perfusor
    filter(end > BEGIN & begin < END) %>%
    rowwise() %>%
    mutate(
      dur = as.numeric(difftime(
        min(END, end),
        max(BEGIN, begin),
        units = "hours"
      ))
    ) %>%
    ungroup()

  dat_dose %>%
    group_by(TREATMENTNAME) %>%
    # mutate(intdose = ifelse(dur * SubstRate < Dose, dur * SubstRate, Dose)) %>%
    mutate(intdose = SubstRate * dur) %>%
    summarise(dose = sum(intdose))
}

# function: clcr() is a function that calculates the estimated creatinine
#           clearance using the Cockcroft-Gault formula utilized by Goti et. al.
#           (2018), which is one basic model from TDMx
# input: scr - serum creatinine [mg/dl]
#        age - age [years]
#        wt  - body weight [kg]
#        sex - sex [0 = male, 1 = female]
# output: numeric value for the creatinine clearance
clcr <- function(scr, age, wt, sex) {
  # use binary indicator for female or not
  female <- sex
  # 0.85^(female) * ((140 - age) / scr) * (wt / 72)
  0.85^(female) * ((140 - age) * wt) / (scr * 72)
}

clcr_levey <- function(scr, age, sex) {
  female <- sex
  a <- ifelse(female == 1, -0.241, -0.302)
  k <- ifelse(female == 1, 0.7, 0.9)
  142 *
    (min(scr / k, 1)^a) *
    (max(scr / k, 1)^(-1.200)) *
    (0.9938^age) *
    (1.012^female)
}

# function: clcr_bsa() is a function that calculates the estimated creatinine
#           clearance using the Cockcroft-Gault formula utilized by Adane et. al.
# input: scr - serum creatinine [mg/dl]
#        age - age [years]
#        wt  - body weight [kg]
#        ht  - body height [cm]
#        sex - sex [0 = male, 1 = female]
# output: numeric value for the creatinine clearance
clcr_bsa <- function(scr, age, wt, ht, sex) {
  # Duboius-formula for body surface area
  bsa_factor <- 0.007184 * ((wt^0.425) * (ht^0.725))
  (1.73 * clcr(scr = scr, age = age, wt = wt, sex = sex)) / bsa_factor
}


auc <- function(time, conc) {
  n <- length(time)
  sum((time[-1] - time[-n]) * (conc[-1] + conc[-n]) / 2)
}


af_dialyse <- function(pdat, vm2, vm1) {
  res <- pdat %>%
    filter(
      CATEGORYNAME == "Dialyse",
      BEGIN < vm2,
      TREATMENTNAME == "Dialyseverfahren"
    )

  if (nrow(res) != 0) {
    return(tibble(dialyse_bin = TRUE))
  } else {
    return(tibble(dialyse_bin = FALSE))
  }
}


af_ecmo <- function(pdat, vm2) {
  res <- pdat %>%
    filter(CATEGORYNAME == "ECMO", BEGIN < vm2, TREATMENTNAME == "Verfahren")

  if (nrow(res) != 0) {
    return(tibble(ecmo_bin = TRUE))
  } else {
    return(tibble(ecmo_bin = FALSE))
  }
}
