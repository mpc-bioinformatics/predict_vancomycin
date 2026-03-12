source("src/03_prepdata.R")

preproc_dat <- function(generate_new = FALSE) {
  dat <- create_data(generate_new = generate_new)

  dat <- dat %>%
    drop_na(conc_num)

  # ensure, that the class-response is a factor (for ordinal models)
  dat <- dat %>%
    mutate(conc_class = factor(conc_class, levels = c("low", "target", "high")))

  # select necessary information about
  sel_var_ess <- c(
    # patient identifier
    "PT_ID",

    # measured vancomycin concentration
    "conc_num",
    # categorized vancomycin concentration
    "conc_class",

    # predictions from PopPK-models
    "pk_adane",
    "pk_goti",
    "pk_mangin",
    "pk_okada",
    "pk_revilla",
    "pk_roberts",
    "pk_thomson"
  )

  sel_var_expert <- c(
    ## Patients' characteristics
    "SEX",
    "AGE",
    "HEIGHT_CM",
    "WEIGHT_KG",
    "BMI",
    "timesinceadmission_h", # !!!

    "meds_VancomycinPerfusoriv_024",
    "meds_Vancomyciniv_024",
    "t2firstdose",

    # "GFRMDRDFormel_024", # i should calculate other GFR-estimates myself?
    "CLcr", # use a simple Cockcroft-Gault-formula from PK-modelling

    "SOFA",
    "Kreatinin_024",
    "HarnstoffN_024",
    "Bilirubingesamt_024",
    # "Albumin_024", # too many missings
    "Eiweißgesamt_024",
    "Quick_024",
    "Hb_024",
    "CRP_024",
    "Thrombozyten_024",
    "beatmung_bin",
    "dialyse_bin",
    # "ecmo_bin",  # there are no patients with ECMOs
    "meds_NoradrenalinPerfusoriv_024",
    "EinfuhrFlüssigkeit_024",
    "IBPmmmHg_024",
    "HorovitzpO2FiO2_024",
    "Urinkumulativ_024",
    "COMORB_CKD",
    "COMORB_DIABETES",
    "Normoblasten_024",
    "RDW_024",
    "GOT_024",
    "Procalcitonin_024"
  )

  select_these <- c(sel_var_ess, sel_var_expert)

  dat <- dat %>% select(all_of(select_these))

  # combine all cumulative Vancomycin-doses of different administration patterns
  dat <- dat %>%
    mutate(
      Vancomycin_024 = meds_VancomycinPerfusoriv_024 + meds_Vancomyciniv_024
    ) %>%
    select(-c(meds_VancomycinPerfusoriv_024, meds_Vancomyciniv_024))

  # calculate mean prediction from all available PK-Population-models
  dat <- dat %>%
    mutate(mean_pkmodel = rowMeans(select(., starts_with("pk_")), na.rm = TRUE))

  # remove variables with only missings
  dat <- dat %>% select(where(~ !all(is.na(.x))))

  # convert logical columns to numeric columns
  dat <- dat %>% mutate_if(is.logical, as.numeric)

  # remove variables with zero variance
  dat <- dat %>% select(where(~ length(unique(.x)) != 1))

  # remove variables containing more than 70% missing values
  dat <- dat %>% select(where(~ mean(is.na(.)) <= 0.3))

  return(dat)
}