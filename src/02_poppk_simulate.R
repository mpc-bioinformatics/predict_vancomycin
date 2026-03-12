# function: af_allpkmodels() simulates from all defined pharmacokinetic models used in TDMx and adds additional ones
af_allpkmodels <- function(pdat, vm2, time_horizon = 1) {
  
  # Kreatinin is measured in mg/dl
  pdat2 <- pdat %>% 
    filter(str_detect(TREATMENTNAME, "Vancomycin Perfusor i.v.") |
             str_detect(TREATMENTNAME, "Vancomycin i.v.") |
             str_detect(TREATMENTNAME, "Kreatinin"),
           BEGIN < vm2)
  
  dat_treat <- pdat2 %>% 
    filter(str_detect(TREATMENTNAME, "Vancomycin Perfusor i.v.") |
             str_detect(TREATMENTNAME, "Vancomycin i.v."))
  
  ## calculate the SubstRate for Vancomycin for the pk-modelling
  dat_treat[dat_treat$TREATMENTNAME == "Vancomycin i.v.", "SubstRate"] <- dat_treat[dat_treat$TREATMENTNAME == "Vancomycin i.v.", "Dose"] / dat_treat[dat_treat$TREATMENTNAME == "Vancomycin i.v.", "DURATION"]
  
  dat_treat <- dat_treat  %>% filter(SubstRate != 0)
  
  if(nrow(dat_treat) == 0) return(tibble())
  
  dat_scr <- pdat2 %>% filter(str_detect(TREATMENTNAME, "Kreatinin")) %>% 
    arrange(ADMINDATE)
  dat_scr <- dat_scr[, c("AGE", "ADMINDATE", "NUMVALUE", "WEIGHT_KG", "HEIGHT_CM", "SEX", 
                         "COMORB_DIALYSIS", "COMORB_DIABETES", "SAPSLLDRG_ICU_ADMISSION")]
  dat_scr <- dat_scr %>% rename(SCR = NUMVALUE)
  
  if(dat_scr %>% filter(ADMINDATE < min(dat_treat$ADMINDATE)) %>% nrow == 0) {
    dat_scr <- dat_scr %>% filter(row_number() == n()) %>%
      mutate(SCR = ifelse(ADMINDATE < min(dat_treat$ADMINDATE), SCR, NA),
             ADMINDATE = as_datetime(ifelse(ADMINDATE < min(dat_treat$ADMINDATE), ADMINDATE, min(dat_treat$ADMINDATE) - hours(1))))
  }
  
  # I think TDMxeu does this for missing values
  dat_scr$AGE <- ifelse(is.na(dat_scr$AGE), 35, dat_scr$AGE)
  dat_scr$WEIGHT_KG <- ifelse(is.na(dat_scr$WEIGHT_KG), 70, dat_scr$WEIGHT_KG)
  dat_scr$HEIGHT_CM <- ifelse(is.na(dat_scr$HEIGHT_CM), 170, dat_scr$HEIGHT_CM)
  dat_scr$SEX <- ifelse(is.na(dat_scr$SEX), 0, dat_scr$SEX)
  dat_scr$COMORB_DIALYSIS <- ifelse(is.na(dat_scr$COMORB_DIALYSIS), 0, dat_scr$COMORB_DIALYSIS)
  dat_scr$COMORB_DIABETES <- ifelse(is.na(dat_scr$COMORB_DIABETES), 0, dat_scr$COMORB_DIABETES)
  dat_scr$SAPSLLDRG_ICU_ADMISSION <- ifelse(is.na(dat_scr$SAPSLLDRG_ICU_ADMISSION), 26, dat_scr$SAPSLLDRG_ICU_ADMISSION)
  dat_scr$SCR <- ifelse(is.na(dat_scr$SCR), 0.9, dat_scr$SCR)
  dat_scr$A <- as.numeric(dat_scr$SCR > 1)
  
  # rule of Goti et. al. 2018 vor serum creatinine
  dat_scr$SCR_goti <- ifelse(dat_scr$SCR < 1 & dat_scr$AGE > 65, 1, dat_scr$SCR)
  # Von Goti et. al. 2018 verwendete Formel für die Schätzung der Kreatininclearance nach Cockcroft-Gault
  dat_scr$CLcr_goti <- clcr(dat_scr$SCR_goti, dat_scr$AGE, wt = dat_scr$WEIGHT_KG, sex = dat_scr$SEX)
  # Regel von Goti et. al. 2018 für die Schätzung der Kreatininclearance
  dat_scr$CLcr_goti <- ifelse(dat_scr$CLcr_goti > 150, 150, dat_scr$CLcr_goti)
  
  dat_scr$CLcr <- clcr(dat_scr$SCR, age = dat_scr$AGE, wt = dat_scr$WEIGHT_KG, sex = dat_scr$SEX)
  dat_scr$CLcr_BSA <- clcr_bsa(dat_scr$SCR, age = dat_scr$AGE, wt = dat_scr$WEIGHT_KG, ht = dat_scr$HEIGHT_CM, sex = dat_scr$SEX)
  dat_scr$CLcr_levey <- clcr_levey(dat_scr$SCR, age = dat_scr$AGE, sex = dat_scr$SEX)
  
  dat_treat <- dat_treat[, c("PT_ID", "ADMINDATE", "BEGIN", "END", "DURATION",
                             "TREATMENTNAME", "Dose", "SubstRate", "SEX", "WEIGHT_KG", "COMORB_DIALYSIS")] 
  dat_treat <- dat_treat %>% arrange(ADMINDATE, TREATMENTNAME)
  dat_treat$begin_admin <- min(dat_treat$BEGIN)

  dat_treat$SubstRate <- dat_treat$SubstRate * 1000
  dat_treat$Dose <- dat_treat$DURATION * dat_treat$SubstRate

  dat_treat$time = as.numeric(difftime(dat_treat$BEGIN,
                                       dat_treat$begin_admin,
                                       unit = "hours"))
  
  datem <- as.numeric(difftime(vm2, unique(dat_treat$begin_admin), unit = "hours"))
  
  dat_scr <- dat_scr %>%
    filter(ADMINDATE < min(dat_treat$ADMINDATE)) %>%
    filter(row_number() == n())
  
  dat_ev <- dat_treat[,c("time", "Dose", "SubstRate", "SEX", "WEIGHT_KG", "COMORB_DIALYSIS")]
  dat_ev$ID <- 1 
  dat_ev <- dat_ev %>%
    rename("amt" = "Dose",
           "rate" = "SubstRate")
  dat_ev$cmt = 1
  dat_ev$evid = 1
  dat_ev$rate = ifelse(is.na(dat_ev$rate), 0, dat_ev$rate)

  par_goti <- tibble(
    Cli = 4.5 * (dat_scr$CLcr_goti/ 120)^0.8 * 0.7^dat_scr$COMORB_DIALYSIS,
    Vc = 58.4 * (dat_scr$WEIGHT_KG / 70) * 0.5^dat_scr$COMORB_DIALYSIS,
    Vp = 38.4,
    Q = 6.5
  )
  
  par_thomson <- tibble(
    Cli = 2.99 * (1 + 0.0154 * (dat_scr$CLcr - 66)) ,
    Vc = 0.675 * dat_scr$WEIGHT_KG,
    Vp = 0.732 * dat_scr$WEIGHT_KG,
    Q = 2.28
  )
  
  par_mangin <- tibble(
    # 88.4 * SCr for conversion of units from mg/dL to mumol/L
    Cli = 1.91 * (0.66^(dat_scr$SEX)) * ((dat_scr$WEIGHT_KG / 70)^0.75) * ((dat_scr$SAPSLLDRG_ICU_ADMISSION / 50)^(-0.5)) * (((88.4 * dat_scr$SCR) / 100)^(-0.9)),
    Vc = 21.9 * ((dat_scr$WEIGHT_KG / 70)^0.75), 
    Vp = 68 * (dat_scr$WEIGHT_KG / 70),
    Q = 5.71 * 0.3^dat_scr$COMORB_DIABETES * ((dat_scr$WEIGHT_KG / 70)^0.75)
  )
  
  par_okada <- tibble(
    Cli = 4.25 * (dat_scr$CLcr/113)^0.7 ,
    Vc = 39.2 * (dat_scr$WEIGHT_KG/59.4)^0.78,
    Vp = 56.1,
    Q = 1.95
  )
  
  par_revilla <- tibble(
    # CLcr * 0.06 for conversion of units from ml/(min * kg) to l/(h * kg), so 1/(1/60) hours and 1/1000 liters -> 60/1000 = 0.06
    Cli = (0.67 * dat_scr$CLcr_levey * 0.06 + dat_scr$AGE^(-0.24)),
    Vi = (0.82 * 2.49^dat_scr$A) * dat_scr$WEIGHT_KG
  )
  
  par_roberts <- tibble(
    Cli = 4.58 * (dat_scr$CLcr_BSA / 100),
    Vi = 1.53 * dat_scr$WEIGHT_KG
  )
  
  par_adane <- tibble(
    Cli = 6.54*(dat_scr$CLcr_BSA / 125),
    Vi = 0.51*dat_scr$WEIGHT_KG
  )
  
  sim_pk <- function(mod, par, name, time_horizon = 1) {
    mod %>% 
      ev(as.ev(dat_ev)) %>%
      idata_set(par %>% mutate(ID = 1)) %>%
      zero_re() %>%
      Req(Cc, Cli) %>% 
      mrgsim(end = datem+time_horizon) %>% 
      as.data.frame
 }
  
  pk_dat <- tibble(
    pkmod = list(goti2018, thomson2009, mangin2014, okada2018, revilla2010, roberts2011, adane2015),
    pkpar = list(par_goti, par_thomson, par_mangin, par_okada, par_revilla, par_roberts, par_adane),
    pkname = c("pk_goti","pk_thomson","pk_mangin", "pk_okada","pk_revilla","pk_roberts","pk_adane")
    # pkname = c("Goti et al. 2018", "Thomson et al. 2009", "Mangin et al. 2014", "Revilla et al. 2010", "Roberts et al. 2011", "Adane et al. 2015")
  )

  all_pk <- pk_dat %>% 
    rowwise() %>% 
    mutate(pksim = list(sim_pk(pkmod, pkpar, pkname))) %>% 
    ungroup
  
  # ggplot(all_pk %>% unnest(pksim),
  #        aes(x = time, y = Cc, col = as.factor(pkname))) +
  #   geom_line() + theme_bw()
  
  res <- all_pk %>% select(pkname, pksim) %>% 
    unnest(pksim) %>% 
    select(pkname, time, Cc) %>% 
    group_by(pkname) %>%
    filter(time <= datem) %>%
    filter(row_number() == n()) %>%
    select(-time) %>% 
    pivot_wider(names_from = pkname, values_from = Cc)
  
  # dat_treat %>%
  #   mutate(rel_dose = Dose / WEIGHT_KG) %>%
  #   select(TREATMENTNAME, rel_dose) %>%
  #   pivot_wider(names_from = TREATMENTNAME, values_from = rel_dose)
  
  res <- res %>% mutate(CLcr = dat_scr$CLcr)
  # res <- res %>% mutate(CLcr_goti = dat_scr$CLcr_goti)
  res <- res %>% mutate(CLcr_levey = dat_scr$CLcr_levey)
  res <- res %>% mutate(CLcr_BSA  = dat_scr$CLcr_BSA)
  

  
  return(res)
}

