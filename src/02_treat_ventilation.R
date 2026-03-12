af_beatmung <- function(pdat, vm2, window_size_h, window_no) {
  # benutze END und summiere über Intervall auf
  sum_end_names <- c(
    "pH",
    "pCO2",
    "HCO3-",
    "sO2",
    "Lactat",
    "BE",
    "FiO2",
    "pO2"
  )

  # benutze ADMINDATE und summiere über Intervall auf
  sum_admindate_names <- c(
    "FiO2 (%)",
    "P insp (mbar)",
    "PEEP (mbar)",
    "t insp (s)",
    "Freq. gesamt (1/min)",
    "Freq. spontan (1/min)",
    "V t (L/min)",
    "AMV total (L/min)",
    "AMV spontan (L/min)",
    "Compliance (l/bar)",
    "Resistance (mbar/l/s)",
    "ASB (mbar)",
    "etCO2 (mmHG)",
    "Freq. Respirator (1/min)",
    "V t (ml)"
  )

  other_feat <- c(
    "Probentyp", # Wert ub TEXTVALUE
    "Beatmung", # keine Werte in TEXTVALUE/NUMVALUE
    "Beatmungsmodus Gerät", # Wert ub TEXTVALUE
    "Gerätetyp", # Wert ub TEXTVALUE
    "I:E", # in TEXTVALUE
    "Wechsel Beatmungsfilter", # in TEXTVALUE
    "Wechsel Schlauchsystem", # in TEXTVALUE
    "Wechsel geschlossenes Absaugsystem", # in TEXTVALUE
    "Wechsel Beatmungskopf", # in TEXTVALUE
    "O2 Insufflation", # keine Werte in TEXTVALUE/NUMVALUE
    "feuchte Nase", # keine Werte in TEXTVALUE/NUMVALUE
    "CPAP" # keine Werte in TEXTVALUE/NUMVALUE
  )

  pdat2 <- pdat %>%
    filter(
      CATEGORYNAME %in% "Beatmung",
      # avoid using data from the future
      ADMINDATE < vm2
    ) %>%
    arrange(ADMINDATE) %>%
    group_by(TREATMENTNAME) %>%
    droplevels()

  dat_end <- pdat2 %>% filter(TREATMENTNAME %in% sum_end_names)
  horovitz <- left_join(
    dat_end %>%
      filter(TREATMENTNAME == "FiO2") %>%
      ungroup() %>%
      mutate(fio2 = NUMVALUE) %>%
      select(PT_ID, ADMINDATE, BEGIN, END, fio2),
    dat_end %>%
      filter(TREATMENTNAME == "pO2") %>%
      ungroup() %>%
      mutate(po2 = NUMVALUE) %>%
      select(PT_ID, ADMINDATE, BEGIN, END, po2)
  ) %>%
    mutate(
      NUMVALUE = po2 / (fio2 / 100),
      TREATMENTNAME = "Horovitz (pO2/FiO2)"
    ) %>%
    drop_na() %>%
    select(-fio2, -po2) %>%
    filter(is.finite(NUMVALUE))
  dat_end <- bind_rows(dat_end, horovitz)

  dat_admindate <- pdat2 %>% filter(TREATMENTNAME %in% sum_admindate_names)
  dat_wirdbeatmet <- pdat2 %>% filter(TREATMENTNAME == "Beatmung")

  if (nrow(dat_wirdbeatmet) != 0) {
    res_wb <- tibble(beatmung_bin = TRUE)
  } else {
    res_wb <- tibble(beatmung_bin = FALSE)
  }

  win_dat_end <- dat_end %>%
    filter(END < vm2) %>%
    mutate(
      difftovm2 = as.numeric(difftime(vm2, END, unit = "hours")),
      wint = cut(
        difftovm2,
        breaks = c(window_size_h * (0:window_no)),
        include.lowest = FALSE
      )
    ) %>%
    drop_na(wint) %>%
    select(PT_ID, ADMINDATE, NUMVALUE, difftovm2, wint, TREATMENTNAME) %>%
    group_by(TREATMENTNAME, wint) %>%
    reframe(mean = mean(NUMVALUE, na.rm = TRUE)) %>%
    group_by(TREATMENTNAME) %>%
    arrange(desc(wint)) %>%
    pivot_wider(
      names_from = c(TREATMENTNAME, wint),
      values_from = -c(TREATMENTNAME, wint)
    )

  win_dat_admindate <- dat_admindate %>%
    mutate(
      difftovm2 = as.numeric(difftime(vm2, ADMINDATE, unit = "hours")),
      wint = cut(
        difftovm2,
        breaks = c(window_size_h * (0:window_no)),
        include.lowest = FALSE
      )
    ) %>%
    drop_na(wint) %>%
    select(PT_ID, ADMINDATE, NUMVALUE, difftovm2, wint, TREATMENTNAME) %>%
    group_by(TREATMENTNAME, wint) %>%
    reframe(mean = mean(NUMVALUE, na.rm = TRUE)) %>%
    group_by(TREATMENTNAME) %>%
    arrange(desc(wint)) %>%
    pivot_wider(
      names_from = c(TREATMENTNAME, wint),
      values_from = -c(TREATMENTNAME, wint)
    )

  res_list <- list(
    win_dat_end,
    win_dat_admindate,
    res_wb
  )

  bind_cols(res_list[sapply(res_list, nrow) > 0]) %>%
    select_if(~ all(!is.na(.)))
}