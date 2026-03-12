af_bilanz <- function(pdat, vm2, window_size_h, window_no) {
  # define specific features regarding the Bilanz, which are represent treatment
  # or physiological parameters of the patient, that represent a SINGLE time interval
  # USE "END" TO DECIDE, IF IT SHOULD BE INCLUDED
  # these variables will be aggregated by summing up the values in the chosen
  # interval
  sum_end_names <- c(
    "Urin"
  )

  # define specific features regarding the Bilanz, which are represent treatment
  # or physiological parameters of the patient, that represent a CUMULATION of
  # multiple time interval
  # USE "ADMINDATE" TO DECIDE, IF IT SHOULD BE INCLUDED
  # these variables will be aggregated by taking the last (most recent) value
  # before the specified time point
  last_admindate_names <- c(
    "Urin kumulativ",
    "Einfuhr Flüssigkeit geplant",
    "Einfuhr Flüssigkeit",
    "Einfuhr Kolloide",
    "Einfuhr Blut",
    "Einfuhr gesamt",
    "Ausfuhr gesamt",
    "Zufuhr kcal geplant",
    "Zufuhr kcal",
    "Tagesbilanz gesamt",
    "Gesamtbilanz"
  )

  other_feat <- c(
    "Körpergewicht (kg)" # nicht vertrauenswürdige Werte
  )

  pdat <- pdat %>% filter(CATEGORYNAME == "Bilanz")

  dat_int <- pdat %>%
    filter(TREATMENTNAME %in% sum_end_names, END < vm2) %>%
    arrange(ADMINDATE) %>%
    group_by(TREATMENTNAME) %>%
    droplevels()

  dat_cumu <- pdat %>%
    filter(TREATMENTNAME %in% last_admindate_names, ADMINDATE < vm2) %>%
    arrange(ADMINDATE) %>%
    group_by(TREATMENTNAME) %>%
    droplevels()

  win_dat <- dat_int %>%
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
    reframe(
      mean = mean(NUMVALUE, na.rm = TRUE)
    ) %>%
    arrange(desc(wint))

  win_dat <- win_dat %>%
    pivot_wider(
      names_from = c(TREATMENTNAME, wint),
      values_from = -c(TREATMENTNAME, wint)
    )

  win_dat2 <- dat_cumu %>%
    mutate(
      difftovm2 = as.numeric(difftime(vm2, ADMINDATE, unit = "hours")),
      wint = cut(
        difftovm2,
        breaks = c(window_size_h * (0:window_no)),
        include.lowest = FALSE
      )
    ) %>%
    drop_na(wint) %>%
    select(NUMVALUE, wint, TREATMENTNAME) %>%
    group_by(TREATMENTNAME, wint) %>%
    filter(row_number() == n()) %>%
    pivot_wider(
      names_from = c(TREATMENTNAME, wint),
      values_from = -c(TREATMENTNAME, wint)
    )

  res_list <- list(
    win_dat,
    win_dat2
  )

  bind_cols(res_list[sapply(res_list, nrow) > 0]) %>%
    select_if(~ all(!is.na(.)))
}