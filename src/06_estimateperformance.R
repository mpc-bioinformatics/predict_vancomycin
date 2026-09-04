source("src/06_estimateperformance.R")

logfile <- paste0("mylog_inner_progress.log")

est_num_inner_performance <- function(dat = preproc_dat(),
                                        my_seed = 2024) {
  
  set.seed(my_seed)
  dat_outer <- nested_cv(
    data = dat,
    # use at least 10-fold 5-times repeated cross-validation for outer
    # resampling procedure because of very small sample size!
    outside = vfold_cv(v = 15, repeats = 5, strata = conc_class),
    # use sufficiently large number of resamples only for a correct ordering
    # of hyper parameter configurations (HPCs)!
    inside = vfold_cv(v = 15, repeats = 5, strata = conc_class)
  )
  
  info_wfs <- def_num_wfs(dat, use_rf = FALSE, use_xgb = FALSE)
  
  run_workflow <- function(x) {
    res <- workflow_map(
      info_wfs$modset,
      "tune_grid",
      resamples = x,
      metrics = info_wfs$mset,
      verbose = TRUE,
      control = control_grid(
        save_pred = TRUE,
        save_workflow = TRUE,
        parallel_over = "resamples"
      )
    )
    res
  }

  outer_n <- nrow(dat_outer)

  start_time_total <- Sys.time()
  cat("\n==== 1. Tuning for HPC in Nested CV run started at", format(start_time_total), "====\n",
      file = logfile, append = TRUE)

   inner_performance_est <- dat_outer %>%
    mutate(idx = row_number()) %>%
    rowwise() %>%
    mutate(inner_est = {
      start_time <- Sys.time()
      cat("[", format(start_time), "] Start of Resample ",
          idx, " of ", outer_n, "...\n",
          file = logfile, append = TRUE)
      
      res <- run_workflow(inner_resamples)

      end_time <- Sys.time()
      duration_min <- round(as.numeric(difftime(end_time, start_time, units = "mins")), 2)
      pct <- round(idx / outer_n * 100, 1)

      cat("[", format(end_time), "] End of resample ",
          idx, " of ", outer_n, " (", pct, "% ) - Duration: ",
          duration_min, " min\n",
          file = logfile, append = TRUE)
      
      list(res)
    }) %>%
    ungroup()

  end_time_total <- Sys.time()
  total_duration <- round(as.numeric(difftime(end_time_total, start_time_total, units = "mins")), 2)

  cat("\n==== All resamples finished at", format(end_time_total),
      "====\nTotal runtime: ", total_duration, " minutes\n",
      file = logfile, append = TRUE)

  return(inner_performance_est)
}


est_num_outer_performance <- function(inner_dat = est_num_inner_performance(),
                                        wmetric = "rmse") {
  
  
  outer_n <- nrow(inner_dat)

  start_time_total <- Sys.time()
  cat(
    "\n==== 2. Fitting models with best HPC in Resamples run started at",
    format(start_time_total),
    "====\n",
    file = logfile,
    append = TRUE
  )
  

  outer_performance_est <- inner_dat %>% 
    select(-inner_resamples) %>% 
    rowwise() %>%
    mutate(best_ranks = list(rank_results(inner_est, rank_metric = wmetric) %>% 
                               group_by(wflow_id) %>% 
                               filter(.metric == wmetric) %>%
                               filter(row_number() == 1))) %>% 
    unnest(best_ranks) %>% 
    rowwise() %>%
    mutate(best_params = list(extract_workflow_set_result(inner_est, wflow_id) %>%
                                select_best(metric = wmetric) %>%
                                select(-.config)),
           best_workflow = list(extract_workflow(inner_est, wflow_id)),
           win_wf = list(finalize_workflow(best_workflow, best_params)),
           final_est = {
             
             start_time <- Sys.time()
      cat(
        "[",
        format(start_time),
        "] Start of resample ",
        idx,
        " of ",
        outer_n,
        "...\n",
        file = logfile,
        append = TRUE
      )
      
      res <- last_fit(win_wf, splits, metrics = mset_num) %>% 
                              select(-id)

      end_time <- Sys.time()
      duration_min <- round(as.numeric(difftime(end_time, start_time, units = "mins")), 2)
      pct <- round(idx / outer_n * 100, 1)

      cat("[", format(end_time), "] End of resample ",
          idx, " of ", outer_n, " (", pct, "% ) - Duration: ",
          duration_min, " min\n",
          file = logfile, append = TRUE)
      
      list(res)
           }) %>% 
    ungroup() %>% 
    select(-c(splits, inner_est, .config, n, preprocessor, model, rank)) %>% 
    rename("inner_metric" = ".metric",
           "inner_mean" = "mean",
           "inner_std_err" = "std_err") %>% 
    unnest(final_est) %>% 
    unnest(.metrics)

  end_time_total <- Sys.time()
  total_duration <- round(as.numeric(difftime(end_time_total, start_time_total, units = "mins")), 2)

  cat("\n==== All resamples finished at", format(end_time_total),
      "====\nTotal runtime: ", total_duration, " minutes\n",
      file = logfile, append = TRUE)
  
  return(outer_performance_est)
}

if (FALSE) {
  ## read and preprocess in advance of nested cross-validation/tuning/final fitting
  my_dat <- preproc_dat()

  ## name all saved files with a tag for the today on which the code was started
  today_date <- str_replace_all(today(), "-", "")
  plan(multicore, workers = availableCores(constraints = "connections-16") - 4)

  ## run hyperparameter tuning on the inner resampling to
  ## determine "optimal" HPC for every ML-model
  inner_dat <- est_num_inner_performance(dat = my_dat, my_seed = today_date)
  saveRDS(
    inner_dat,
    file = paste0("data/temp/", today_date, "_sv_inner_dat.rds")
  )

  ## run performance evaluation on the outer resampling with
  ## previously determined "optimal" HPC for all ML-model
  outer_performance_est <- est_num_outer_performance(
    inner_dat = inner_dat,
    wmetric = "rmse"
  )
  saveRDS(
    outer_performance_est,
    file = paste0("data/temp/", today_date, "_sv_outer_performance_num.rds")
  )
}
