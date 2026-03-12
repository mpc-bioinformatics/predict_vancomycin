source("sv_05_define_num_wfs.r")

if (FALSE) {
  ## read and preprocess in advance of final fitting
  my_dat <- preproc_dat()

  today_date <- str_replace_all(today(), "-", "")
  # ## run hyperparameter tuning for the whole dataset for all ML-models to get a
  # ## final model
  plan(multicore, workers = availableCores(constraints = "connections-16") - 3)
  set.seed(today_date)
  than1 <- Sys.time()
  final_tune <- vfold_cv(my_dat, v = 15, repeats = 5, strata = conc_class)
  info_wfs <- def_num_wfs(use_rf = TRUE, use_xgb = TRUE)
  final_perf <- workflow_map(
    info_wfs$modset,
    "tune_grid",
    resamples = final_tune,
    metrics = info_wfs$mset,
    verbose = TRUE,
    control = control_grid(
      save_pred = TRUE,
      save_workflow = TRUE,
      parallel_over = "resamples"
    )
  )
  now1 <- Sys.time()
  now1 - than1
  saveRDS(final_perf, file = paste0(today_date, "_sv_final_perf.rds"))
}