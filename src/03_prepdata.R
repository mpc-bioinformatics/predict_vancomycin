source("src/01_pdmsread.R")

source("src/02_poppk_mrgmodels.R")
source("src/02_poppk_simulate.R")

source("src/02_treat_vancomycin.R")
source("src/02_treat_meds.R")
source("src/02_treat_vital.R")
source("src/02_treat_lab.R")
source("src/02_treat_fluids.R")
source("src/02_treat_ventilation.R")
source("src/02_treat_scores.R")

 
prep_feat <- function(pt_dat = read_pt_raw(ptid = "KKB-13"),
                      window_size_h = 24,
                      window_no = 1,
                      history_window_size_h = 24,
                      new_pt = FALSE) {
  
  pt_dat  <- pt_dat %>% mutate(SEX = SEX - 1)
  
  # Die Messdaten sollten in dem Zeitraum von 12 bis 24 Stunden vor dem Start 
  # der Antibiose (Vancomycin) verwendet werden.
  
  # drop all treatments that are not uniquely identified and have an NA
  pt_dat2 <- pt_dat %>% 
    select(-c(ORDERID, SPECID, TEXTVALUE, TREATMENTID, CONFIRMEDUNTIL,
              NUMADMINS, SUBSTANCEUNIT, GROUPNAME, ADMISSIONSOURCE,
              DISCHARGEDATE, TARGETWARD, STAYLENGTH)) %>% 
    drop_na(TREATMENTNAME) %>%
    # identify Vancomycin treatments to include/exclude patient and calculate
    # features
    mutate(vancoperf = str_detect(TREATMENTNAME, "Vancomycin Perfusor i.v."),
           vancobolus = str_detect(TREATMENTNAME, "Vancomycin i.v."), 
           vancomeas = str_detect(TREATMENTNAME, "Vancomycin-Spiegel"))
  
  # return an empty dataframe, if Vancomycin-concentration wasn't measured
  if(sum(pt_dat2$vancomeas) == 0) return(tibble()) 
  if(sum(pt_dat2$vancobolus) == 0) return(tibble())
  if(sum(pt_dat2$vancoperf) == 0) return(tibble()) 
  
  # determine date of first treatment of vancomycin i.v.
  first_vanco <- pt_dat2 %>% filter(vancobolus | vancoperf) %>%
    arrange(ADMINDATE) %>% .$ADMINDATE %>% min()
  
  ## process values for the measured Vancomycin concentration
  meas_dat <- pt_dat2 %>% filter(vancomeas) %>% drop_na(NUMVALUE)
  meas_dat <- meas_dat %>%
    filter(ADMINDATE > first_vanco)
  if(nrow(meas_dat) == 0) return(tibble())
  meas_dat <- meas_dat %>%
    arrange(ADMINDATE) %>%
    group_by(CASEID) %>%
    mutate(
      lagnum1 = lag(NUMVALUE, order_by = TREATMENTNAME, n = 1),
      lagtime1_h = as.numeric(difftime(ADMINDATE, lag(ADMINDATE, n = 1), units = "hours")),
      timesinceadmission_h = as.numeric(difftime(ADMINDATE, ADMISSIONDATE, units = "hours"))
    ) %>% 
    select(PT_ID, CASEID, NUMVALUE, lagnum1, lagtime1_h, timesinceadmission_h, 
           AGE, SEX, ADMINDATE,HEIGHT_CM, WEIGHT_KG,BMI,
           TREATMENTNAME, BEGIN, END, contains("comorb")) %>%
    mutate(no_measure = row_number())

  pt_dat2 <- pt_dat2 %>% 
    filter(!vancomeas,
           CASEID == min(as.numeric(as.character(meas_dat$CASEID))))
  
  esolus <- pt_dat2 %>% filter(vancobolus) %>%
    arrange(ADMINDATE) %>%
    # filter(row_number() == 1) %>%
    pull(ADMINDATE)
  
  eserf <- pt_dat2 %>% filter(vancoperf) %>%
    arrange(ADMINDATE) %>%
    # filter(row_number() == 1) %>%
    pull(ADMINDATE)
  
  pt_dat2 <- pt_dat2 %>% filter(
    ADMINDATE > min(esolus) - hours(history_window_size_h) | 
    ADMINDATE > min(eserf) - hours(history_window_size_h))
  
  # pt_dat2 %>% filter(ADMINDATE > min(esolus))

  dec_date <- min(pt_dat2 %>%
                     filter(ADMINDATE > min(esolus),  ADMINDATE > min(eserf)) %>%
                     pull(ADMINDATE))
  
  meas_dat <- meas_dat %>% 
    mutate(t2firstdose = as.numeric(difftime(ADMINDATE, min(esolus, eserf), unit = "hours")))

  # 120
  meas_dat <- meas_dat %>% filter(t2firstdose >= 12, t2firstdose <= 120)
  meas_dat <- meas_dat %>% slice(which.min(abs(t2firstdose - 24)))
  
  # meas_dat <- meas_dat[1,]
  
  if(nrow(meas_dat) == 0) return(tibble())
  
  rest <- vector("list", length = nrow(meas_dat))
  
  for(i in 1:nrow(meas_dat)) {
  
    temp_meas <- meas_dat[i,]
    
    vm2 <- temp_meas[["ADMINDATE"]]
    temp_dat <- pt_dat2[pt_dat2$CASEID == temp_meas[["CASEID"]],]
    
    print(unique(temp_dat$PT_ID))
    
    # add features with single functions by CATEGORYNAME
    med_vancomycin <- af_vancomycin(sub_dat = temp_dat, vm2, window_size_h, window_no)
    
    pk_modeled <- af_allpkmodels(pdat = temp_dat, vm2)
    
    med_feat <- af_med(sub_dat = temp_dat, dec_date, window_size_h, window_no)
    vital_feat <- af_vital(temp_dat, dec_date, window_size_h, window_no)
    beatmung_feat <- af_beatmung(temp_dat, dec_date, window_size_h, window_no)
    bilanz_feat <- af_bilanz(temp_dat, dec_date, window_size_h, window_no)
    lab_feat <- af_lab(temp_dat, dec_date, window_size_h, window_no)
    score_feat <- af_scores(temp_dat, dec_date)
    ecmo_feat <- af_ecmo(temp_dat, dec_date)
    dialyse_feat <- af_dialyse(temp_dat, dec_date)
    
    res_list <- list(
      temp_meas %>% ungroup(),
      pk_modeled,
      med_feat,
      med_vancomycin,
      vital_feat,
      beatmung_feat,
      bilanz_feat,
      lab_feat,
      score_feat,
      ecmo_feat,
      dialyse_feat
    )
    
    rest[[i]] <- bind_cols(res_list[sapply(res_list, nrow) > 0])
    
  }
  
  res2 <- bind_rows(rest)

  colnames(res2) <- str_replace_all(colnames(res2), " %/.,:^*²³°'+-", "")
  
  return(res2)
}

create_data <- function(generate_new = FALSE,
                        which_measure = 1,
                        temp_name = "sv_temp_analysis_data.csv",
                        csv_path_out = "data/temp") {
  
  temp_file_path <- paste0(csv_path_out, "/", temp_name)
  
  if (generate_new) {
    go_list <- vector("list", length = length(pt_id_list))
    for (i in 1:length(pt_id_list)) {
      go_list[[i]] <- prep_feat(read_pt_raw(pt_id_list[[i]]))
    }
    
    go <- bind_rows(go_list)
    
    go <- go %>%
      mutate_at(vars(contains("meds_")), function(x)
        ifelse(is.na(x), 0, x))
    colnames(go) <- str_replace_all(colnames(go), "[ /.,:^*²()\\[\\]³°'+-]", "")
    colnames(go) <- str_replace_all(colnames(go), "[%]", "per")
 
    benin <- go %>%
      group_by(PT_ID) %>%
      filter(row_number() %in% which_measure) %>%
      ungroup()

    benin <- benin %>%
      mutate(conc_class = factor(cut(
        NUMVALUE,
        breaks = c(-Inf, 15, 25, Inf),
        labels = c("low", "target", "high")
      )))
    
    benin <- benin %>% rename("conc_num" = "NUMVALUE")
    
    benin <- benin %>% select(-c(
      CASEID,
      ADMINDATE,
      TREATMENTNAME,
      BEGIN,
      END
    ))
    
    write_csv2(benin, file = temp_file_path)
  } else {
    benin <- read_csv2(file = temp_file_path)
  }
  
  return(benin)
}


# benin <- create_data(
#   generate_new = TRUE
# )
