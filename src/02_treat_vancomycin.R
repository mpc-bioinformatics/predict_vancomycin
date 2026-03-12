af_vancomycin <- function(sub_dat, vm2, window_size_h, window_no) {
  
  vp_data2 <-  sub_dat %>%
    filter(TREATMENTNAME == "Vancomycin Perfusor i.v.", BEGIN < vm2)
  dat_end <-  sub_dat %>%
    filter(TREATMENTNAME == "Vancomycin i.v.", END <= vm2)
  
  # construct a matrix containing limit of time windows
  window_matrix <- tibble(
    win_begin = c(1:(window_no)) * rep(window_size_h, window_no),
    win_end = window_size_h * (1:window_no - 1)
  )
  window_matrix$wint = paste0("(", window_matrix$win_end, ",", window_matrix$win_begin, "]")
  window_matrix$begin = vm2 - hours(window_matrix$win_begin)
  window_matrix$end = vm2 - hours(window_matrix$win_end)
  
  win_list <- list()
  for(i in 1:nrow(window_matrix)) {
    win_list[[i]] <- calc_dose(dat = vp_data2,  begin = window_matrix[i,]$begin, end = window_matrix[i,]$end)
    win_list[[i]]$wint <- window_matrix[i,]$wint
  }
  win_m <- bind_rows(win_list)
  
  win_dat_end <- dat_end %>% 
    mutate(difftovm2 = as.numeric(difftime(vm2, END, unit = "hours")),
           wint = cut(difftovm2, breaks = c(window_size_h*(0:window_no)),
                      include.lowest = FALSE)) %>%
    select(END, Dose, difftovm2, wint, TREATMENTNAME) %>% 
    group_by(TREATMENTNAME, wint) %>%
    reframe(dose = sum(Dose, na.rm = TRUE)) %>% 
    drop_na(wint)
  
  res <- bind_rows(win_m, win_dat_end)  %>% 
    pivot_wider(names_from = c(TREATMENTNAME, wint),
                values_from = -c(TREATMENTNAME, wint),
                names_glue = "meds_{.name}") 
  
  res
}

