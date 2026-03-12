source("src/04_preproc.R")

mset_num <- metric_set(
  rmse, # root mean squared error
  mae, # mean absolute error,
  rsq # r squared 
)

# define regression workflows
def_num_wfs <- function(dat = preproc_dat(), use_rf = FALSE, use_xgb = FALSE) {
  rec_base <- recipe(conc_num ~ ., data = dat) %>%
    update_role(PT_ID, new_role = "id variable") %>%
    step_rm(contains("pk_")) %>%
    step_rm(contains("mean_pkmodel")) %>%
    # remove information about the response variable!
    step_rm("conc_class") %>%
    step_zv(all_predictors()) %>%
    step_filter_missing(all_predictors(), threshold = 0.3) %>%
    step_impute_median(all_numeric_predictors())

  mod_en <- linear_reg(penalty = tune(), mixture = tune()) %>%
    set_engine("glmnet", family = "gaussian")

  preproc_list <- list(simple = rec_base)
  model_list <- list(en = mod_en)

  if (use_rf) {
    mod_rf <- rand_forest(
      mode = "regression",
      # choose number of trees sufficiently high, while maintaining realistic runtime
      trees = 1000,
      mtry = tune(),
      min_n = tune()
    ) %>%
      set_engine(
        engine = "ranger",
        sample.fraction = tune(),
        replace = tune(), #
        regularization.factor = tune() #
      )

    model_list <- c(model_list, list(rf = mod_rf))
  }

  if (use_xgb) {
    # for more information about the original parameters in xgboost:
    # https://xgboost.readthedocs.io/en/latest/parameter.html#
    mod_xgb <- boost_tree(
      mode = "regression",
      trees = tune(), #
      tree_depth = tune(), # max_depth in xgboost
      learn_rate = tune(), # eta in xgboost
      sample_size = tune(), # subsample in xgboost
      mtry = tune(), # colsample_bynode in xgboost
      min_n = tune(), # min_child_weight in xgboost
      loss_reduction = tune() # gamma/min_split_loss in xgboost
    ) %>%
      set_engine(
        engine = "xgboost",
        lambda = tune(), # L2 regularization parameter
        alpha = tune(), # L1 regularization parameter
        counts = FALSE
      )

    model_list <- c(model_list, list(xgb = mod_xgb))
  }

  modset <- workflow_set(
    preproc = preproc_list,
    models = model_list
  )

  # Elastic Net tuning can be done in form of a grid search, because of very
  # small number of hyperparameters
  grid_en <- modset %>%
    extract_parameter_set_dials(id = "simple_en") %>%
    update(penalty = penalty(range = c(-5, 2))) %>%
    grid_regular(levels = c("penalty" = 100, "mixture" = 20))
  modset <- modset %>% option_add(grid = grid_en, id = "simple_en")

  # construct new parameter specification to tune the sample
  # fraction of the random samples on which trees are grown
  sample_fraction <- new_quant_param(
    type = "double",
    range = c(0.5, 1.0),
    inclusive = c(TRUE, TRUE),
    trans = NULL,
    label = c(sample.fraction = "Sample Fraction"),
    finalize = NULL
  )

  # construct new parameter specification to tune over the
  # indicator, if the
  sample_replace <- new_qual_param(
    type = "logical",
    values = c(TRUE, FALSE),
    label = c(replace = "Should be Bagging approach?"),
    finalize = NULL
  )

  # should the Random Forest be included in the workflow?
  if (use_rf) {
    # Random Forest tuning can be done in form of a grid search, because of small
    # number of hyperparameters, which have a significant performance impact
    grid_rf <- modset %>%
      extract_parameter_set_dials(id = "simple_rf") %>%
      update(
        mtry = mtry_prop(range = c(0.1, 0.75)),
        min_n = min_n(range = c(3, 10)),
        sample.fraction = sample_fraction, # range = c(0.5, 1.0)
        regularization.factor = regularization_factor(),
        replace = sample_replace # values = c(TRUE, FALSE)
      ) %>%
      # grid_regular(levels = c(mtry = 10, min_n = 5, sample.fraction = 5, replace = 2, regularization.factor = 6))
      grid_random(size = 800)

    # remove hyperparameter combinations in which sample.fraction=1 and
    # replace=FALSE, which would lead to the avoidable situation, that
    # every tree would be grown on the entire dataset. This would
    grid_rf <- grid_rf %>% filter(sample.fraction != 1 & replace == TRUE)

    modset <- modset %>% option_add(grid = grid_rf, id = "simple_rf")
  }

  # should the XGBoost be included in the workflow?
  if (use_xgb) {
    # Use space-filling design for the grid search
    grid_xgb <- modset %>%
      extract_parameter_set_dials(id = "simple_xgb") %>%
      update(
        trees = trees(range = c(100, 1000)),
        sample_size = sample_prop(range = c(0.5, 1.0)),
        mtry = mtry_prop(range = c(0.1, 0.75)),
        tree_depth = tree_depth(range = c(2, 8)),
        learn_rate = learn_rate(range = c(-10, 0), trans = transform_log2()), # eta
        alpha = penalty_L1(range = c(-10, 10), trans = transform_log2()), # L1 penalty
        lambda = penalty_L2(range = c(-10, 10), trans = transform_log2()), # L2 penalty
        loss_reduction = loss_reduction(
          range = c(-10, 10),
          trans = transform_log2()
        ), # gamma
        min_n = min_n(range = c(3, 10)),
      ) %>%
      # grid_space_filling(size = 1200, type = "max_entropy")
      grid_random(size = 800)

    modset <- modset %>% option_add(grid = grid_xgb, id = "simple_xgb")
  }

  return(
    list(
      modset = modset,
      mset = mset_num
    )
  )
}
