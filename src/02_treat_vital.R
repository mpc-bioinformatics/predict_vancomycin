af_vital <- function(pdat, vm2, window_size_h, window_no) {
  pdat2 <- pdat %>%
    filter(
      CATEGORYNAME %in% "Vitaldaten",
      # avoid using data "from the future"
      ADMINDATE < vm2
    ) %>%
    arrange(ADMINDATE) %>%
    group_by(TREATMENTNAME) %>%
    droplevels()

  win_dat <- pdat2 %>%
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
    arrange(desc(wint)) %>%
    pivot_wider(
      names_from = c(TREATMENTNAME, wint),
      values_from = -c(TREATMENTNAME, wint)
    )

  win_dat
}