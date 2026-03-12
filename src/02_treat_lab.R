af_lab <- function(pdat, vm2, window_size_h, window_no) {
  pdat2 <- pdat %>%
    filter(
      CATEGORYNAME %in% "Labor",
      # remove Vancomycin concentration
      TREATMENTNAME != "Vancomycin-Spiegel",
      # avoid using data from the future
      END < vm2
    ) %>%
    arrange(ADMINDATE) %>%
    group_by(TREATMENTNAME) %>%
    droplevels()

  res <- pdat2 %>%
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

  res
}