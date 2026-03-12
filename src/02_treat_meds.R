af_med <- function(sub_dat, vm2, window_size_h, window_no) {
  # for these medications, a direct calculation of the exact dose in that relevant
  # window of time is possible
  exact_interval_dose <- c(
    # "Vancomycin Perfusor i.v.",
    "Noradrenalin Perfusor i.v.",
    "Propofol 2% Perfusor i.v.",
    "Sufentanil Perfusor i.v.",
    "Clonidin Perfusor i.v.",
    "Natriumphosphat Perfusor i.v.",
    "Milrinon Perfusor i.v.",
    "Insulin Perfusor i.v.",
    "Heparin Perfusor i.v.",
    "Kaliumchlorid 7,45% Perfusor i.v.",
    "Metoprolol Perfusor i.v.",
    "Terlipressin Perfusor i.v.",
    "Trometamol 36,34% Perfusor i.v.",
    "Midazolam Perfusor i.v.",
    "Magnesiumsulfat 50% i.v.",
    "Dobutamin Perfusor i.v.",
    "Furosemid Perfusor i.v.",
    "Glucose 20% i.v.",
    "Propofol 1% Perfusor i.v.",
    "Clonidin i.v.",
    "Dexmedetomidin Perfusor i.v.",
    "Argatroban Perfusor i.v.",
    "Neostigmin Perfusor i.v.",
    "Urapidil Perfusor i.v.",
    "Levothyroxin Perfusor i.v.",
    "Noradrenalin 50mg/50ml Perfusor i.v.",
    "Noradrenalin 10mg/50ml Perfusor i.v.",
    "Noradrenalin 5mg/50ml Perfusor i.v.",
    "Adrenalin 20mg/50ml Perfusor i.v.",
    "Noradrenalin 20mg/50ml Perfusor i.v.",
    "Cisartracurium Perfusor i.v.",
    "Noradrenalin 0.5mg/50ml Perfusor i.v.",
    "Hydrocortison 200mg/50ml Perfusor i.v.",
    "Furosemid 125mg/50ml Perfusor",
    "Natriumchlorid 10% Perfusor i.v.",
    "Tranexamsäure 1g/50ml Perfusor",
    "Reproterol Perfusor i.v.",
    "Ketamin Perfusor i.v.",
    "Hydrocortison 100mg/50ml Perfusor i.v.",
    "Adrenalin 5mg/50ml Perfusor i.v.",
    "Furosemid 250mg/50ml Perfusor",
    "Tranexamsäure 2g/50ml Perfusor"
  )

  end_point_dose <- c(
    # "Vancomycin i.v.",
    "Metoprolol i.v.",
    "Sufentanil i.v.",
    "Propofol 1% i.v.",
    "Rocuronium i.v.",
    "Natriumhydrogenkarbonat 8,4% i.v.",
    "Calciumgluconat 10% i.v.",
    "Hydrocortison i.v.",
    "Insulin i.v.",
    "Morphin i.v.",
    "Acetazolamid i.v.",
    "Amiodaron i.v.",
    "Amiodaron Perfusor i.v.",
    "Digoxin i.v.",
    "Tranexamsäure i.v.",
    "Midazolam i.v.",
    "Magnesiumsulfat i.v.",
    "Clonazepam i.v.",
    "Zopiclon p.o.",
    "Oxycodon/Naloxon Retard p.o.",
    "Dihydralazin i.v.",
    "Cafedrin/Theodrenalin i.v.",
    "Enalapril i.v.",
    "Ranitidin i.v.",
    "Dimetindenmaleat i.v.",
    "Alprostadil Perfusor i.v.",
    "Antithrombin III i.v.",
    "Atropin i.v.",
    "Promethazin i.v.",
    "Heparin i.v.",
    "Acetylsalicylsäure i.v.",
    "Isofluran via AnaConDa",
    "Haloperidol i.v.",
    "Granisetron i.v."
  )

  admindate_point_dose <- c(
    "Vancomycin p.o.",
    "Vancomycin Einlauf",
    "Piritramid i.v.",
    "Metamizol i.v.",
    "Atorvastatin p.o.",
    "Furosemid i.v.",
    "Piperacillin/Tazobactam i.v.",
    "Metoprolol p.o.",
    "Vitamin B1 i.v.",
    "Ciprofloxacin i.v.",
    "Phytomenadion Trpf p.o.",
    "Naloxegol p.o.",
    "Macrogol p.o.",
    "Natriumpicosulfat Trpf p.o.",
    "Cernevit i.v.",
    "Inzolen i.v.",
    "Bisacodyl supp.",
    "Rifampicin i.v.",
    "Meropenem i.v.",
    "Anidulafungin i.v.",
    "Pantoprazol i.v.",
    "Pantoprazol Perfusor i.v.",
    "Aciclovir i.v.",
    "Ampicillin i.v.",
    "Metronidazol i.v.",
    "Ceftriaxon i.v.",
    "Lactulose Saft p.o.",
    "Voriconazol i.v.",
    "Digitoxin i.v.",
    "Levothyroxin p.o.",
    "Spironolacton p.o.",
    "Amphotericin B liposomal i.v.",
    "Ciclosporin i.v.",
    "Pantoprazol p.o.",
    "Phytomenadion i.v.",
    "Bisoprolol p.o.",
    "Iloprost inhal.",
    "Moxifloxacin i.v.",
    "Linezolid i.v.",
    "Prednisolon i.v.",
    "Verapamil p.o.",
    "Sildenafil p.o.",
    "Lormetazepam Perfusor i.v.",
    "Natriumperchlorat Trpf p.o.",
    "Thiamazol p.o.",
    "Cotrimoxazol Prophylaxe i.v.",
    "Gentamicin i.v.",
    "Pulmicort",
    "Enoxaparin s.c.",
    "Melperon Saft p.o.",
    "Vitamin B1 p.o.",
    "Vitamin B6 p.o.",
    "Ampicillin/Sulbactam i.v.",
    "Paracetamol i.v.",
    "Levetiracetam i.v.",
    "Acetylsalicylsäure p.o.",
    "Kaliumnatriumhydrogencitrat p.o.",
    "Simvastatin p.o.",
    "Glycopyrronium i.v.",
    "Methylnaltrexoniumbromid s.c.",
    "Furosemid p.o.",
    "Ceftazidim i.v.",
    "Erythromycin prokinetisch i.v.",
    "Lorazepam i.v.",
    "Prucaloprid p.o.",
    "Melperon p.o.",
    "Kalium Brausetbl p.o.",
    "Quetiapin p.o.",
    "Metamizol p.o.",
    "Salbutamol inhal.",
    "Ramipril p.o.",
    "Clonidin p.o.",
    "Flucloxacillin i.v.",
    "Esomeprazol p.o.",
    "Dalteparin s.c.",
    "Gabapentin p.o.",
    "Folsäure p.o.",
    "Tamsulosin p.o.",
    "Simeticon Trpf p.o.",
    "Prednisolon p.o.",
    "Colecalciferol p.o.",
    "Hydromorphon Retard p.o.",
    "Levofloxacin i.v.",
    "Tranexamsäure Perfusor i.v.",
    "Caspofungin i.v.",
    "Hydrochlorothiazid p.o.",
    "Clindamycin i.v.",
    "Clopidogrel p.o.",
    "Urapidil i.v.",
    "Metamizol Trpf p.o.",
    "Fludrocortison p.o.",
    "Amlodipin p.o.",
    "Fosfomycin i.v.",
    "Metoclopramid i.v.",
    "Amantadin i.v.",
    "Lisinopril p.o.",
    "Cefazolin i.v.",
    "Benzylpenicillin i.v.",
    "Vitamin B6 i.v.",
    "Mannitol 15% i.v.",
    "Morphin Perfusor i.v.",
    "Clarithromycin i.v.",
    "Allopurinol p.o.",
    "Levodopa/Benserazid p.o.",
    "Enalapril p.o.",
    "Madopar LT (Levodopa/Carbidopa)",
    "Digitoxin p.o.",
    "Doxazosin p.o.",
    "Levetiracetam p.o.",
    "Levothyroxin i.v.",
    "Tigecyclin i.v.",
    "Pregabalin p.o.",
    "Sucralfat Susp p.o.",
    "Ursodeoxycholsäure p.o.",
    "Melatonin p.o.",
    "Ceftazidim/Avibactam i.v.",
    "Colistin i.v.",
    "Aztreonam i.v.",
    "Torasemid p.o.",
    "Amiodaron p.o.",
    "Magnesium p.o.",
    "Ropivacain 0,2% PCEA p.d.",
    "Amphotericin B Lutschtabl. p.o.",
    "Metoclopramid p.o.",
    "Fenoterol/Ipratropiumbromid inhal.",
    "Tolperison p.o.",
    "Duloxetin p.o.",
    "Vitamin B12 i.v.",
    "Ipratropiumbromid inhal.",
    "Natriumchlorid 0,9% i.v.",
    "Tobramycin i.v.",
    "NaCl 10% (inhal)",
    "Calciumcarbonat/Vitamin D3 p.o.",
    "Aciclovir p.o.",
    "Cotrimoxazol p.o.",
    "Dexamethason i.v.",
    "Codein",
    "Ropivacain 0,2%/Sufentanil 0,75µg/ml PCEA p.d.",
    "Cefotaxim i.v.",
    "Tiotropium inhal.",
    "Eisen-III-Komplex i.v.",
    "Dexamethason p.o.",
    "Isavuconazol i.v.",
    "Diltiazem p.o.",
    "Cotrimoxazol i.v.",
    "Colistin inhal.",
    "Ivabradin p.o.",
    "Dexpanthenol AugSal",
    "Daptomycin i.v.",
    "Imipenem/Cilastatin i.v.",
    "Cefuroxim i.v.",
    "Candesartan p.o.",
    "Nimodipin p.o.",
    "Amitriptylin p.o.",
    "Fluconazol i.v.",
    "Thiamin i.v.",
    "Risperidon p.o.",
    "Acetylcystein Brausetbl p.o.",
    "Ambroxol i.v.",
    "Natriumhydrogencarbonat p.o.",
    "Rifaximin p.o.",
    "Hydroxychloroquin 200mg p.o.",
    "Xylometazolin nasal",
    "Lorazepam p.o.",
    "Propranolol p.o.",
    "Voriconazol p.o.",
    "Calciumdiacetat p.o.",
    "Oseltamivir p.o.",
    "Fluvastatin p.o.",
    "Benzbromaron p.o."
  )

  noradrenalin_ind <-
    c(
      "Noradrenalin Perfusor i.v.",
      "Noradrenalin 50mg/50ml Perfusor i.v.",
      "Noradrenalin 10mg/50ml Perfusor i.v.",
      "Noradrenalin 5mg/50ml Perfusor i.v.",
      "Noradrenalin 20mg/50ml Perfusor i.v.",
      "Noradrenalin 0.5mg/50ml Perfusor i.v."
    )

  # select only drug treatments
  # sub_dat2 <- sub_dat %>% filter(CATEGORYNAME == "Medikamente")
  sub_dat2 <- sub_dat

  # combine noradrenaline treatments with different application details into
  # one treatment as the details will be incorporated into the cumulated dose
  sub_dat2$TREATMENTNAME[
    sub_dat2$TREATMENTNAME %in% noradrenalin_ind
  ] <- "Noradrenalin Perfusor i.v."

  # group the dataframe by the kind of drug treatment
  sub_dat2 <- sub_dat2 %>% group_by(TREATMENTNAME)

  # dataframe for calculation of cumulated dose in the exact interval mainly
  # for perfusor applications for some medications
  vp_data2 <- sub_dat2 %>% filter(TREATMENTNAME %in% exact_interval_dose)

  #
  dat_end <- sub_dat2 %>% filter(TREATMENTNAME %in% end_point_dose, END < vm2)

  #
  dat_admindate <- sub_dat2 %>%
    filter(TREATMENTNAME %in% admindate_point_dose, ADMINDATE < vm2)

  # construct a matrix containing limit of time windows
  window_matrix <- tibble(
    win_begin = c(1:(window_no)) * rep(window_size_h, window_no),
    win_end = window_size_h * (1:window_no - 1)
  )
  window_matrix$wint = paste0(
    "(",
    window_matrix$win_end,
    ",",
    window_matrix$win_begin,
    "]"
  )
  window_matrix$begin = vm2 - hours(window_matrix$win_begin)
  window_matrix$end = vm2 - hours(window_matrix$win_end)

  win_list <- list()
  for (i in 1:nrow(window_matrix)) {
    win_list[[i]] <- calc_dose(
      dat = vp_data2,
      begin = window_matrix[i, ]$begin,
      end = window_matrix[i, ]$end
    )
    win_list[[i]]$wint <- window_matrix[i, ]$wint
  }
  win_m <- bind_rows(win_list)

  win_dat_end <- dat_end %>%
    mutate(difftovm2 = as.numeric(difftime(vm2, END, unit = "hours")))
  win_dat_admindate <- dat_admindate %>%
    mutate(difftovm2 = as.numeric(difftime(vm2, ADMINDATE, unit = "hours")))

  dat_comb <- bind_rows(win_dat_end, win_dat_admindate) %>%
    mutate(
      wint = cut(
        difftovm2,
        breaks = c(window_size_h * (0:window_no)),
        include.lowest = FALSE
      )
    ) %>%
    drop_na(wint) %>%
    select(END, Dose, difftovm2, wint, TREATMENTNAME) %>%
    group_by(TREATMENTNAME, wint) %>%
    reframe(dose = sum(Dose, na.rm = TRUE))

  bind_rows(win_m, dat_comb) %>%
    pivot_wider(
      names_from = c(TREATMENTNAME, wint),
      values_from = -c(TREATMENTNAME, wint),
      names_glue = "meds_{.name}"
    )
}