af_scores <- function(pdat, vm2) {
  res <- pdat %>%
    filter(CATEGORYNAME == "Scores", ADMINDATE < vm2) %>%
    drop_na(TREATMENTNAME)

  res <- res %>%
    group_by(TREATMENTNAME) %>%
    arrange(ADMINDATE) %>%
    filter(row_number() == n())

  res <- res %>%
    pivot_wider(
      id_cols = PT_ID,
      names_from = TREATMENTNAME,
      values_from = NUMVALUE
    )

  res$PT_ID <- NULL

  res
}