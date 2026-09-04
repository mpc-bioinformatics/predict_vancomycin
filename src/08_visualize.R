source("src/05_modelwfs.R")

my_dat <- preproc_dat()

inner_dat <- readRDS("data/temp/20251125_sv_inner_dat.rds")
# inner_dat <- readRDS("data/temp/20260227_sv_inner_dat.rds")
outer_performance_est <- readRDS("data/temp/20251125_sv_outer_performance_num.rds")
# outer_performance_est <- readRDS("data/temp/20260227_sv_outer_performance_num.rds")
final_perf <- readRDS("data/temp/20251125_sv_final_perf.rds")

# full page figure width 174/170 mm for Critical Care / Intensive Care Medicine Experimental
tikzwidth_complete <- 170 * 0.039370078740157  # 170 in mm for Critical Care / Intensive Care Medicine Experimental

# half page figure width: 84/85 mm for Critical Care / Intensive Care Medicine Experimental
tikzwidth_half <- 85 * 0.039370078740157  # 85 mm for Critical Care / Intensive Care Medicine Experimental

# maximal figure heigth: 234/225 mm for  Critical Care / Intensive Care Medicine Experimental
tikzheight_max <- 225 * 0.039370078740157  # 225 in mm for Critical Care / Intensive Care Medicine Experimental

# for supplements
tikzwidth_supp <- 145 * 0.039370078740157
tikzheight_supp <- 230 * 0.039370078740157

color_ml <- "#8DD3C7"
color_pk <- "#BEBADA"

tableau10 <- grDevices::palette("Tableau 10")
color_low <- tableau10[2]
color_target <- tableau10[5]
color_high <- tableau10[3]
tableau10_color <-
  c("low" = color_low, "target" = color_target, "high" = color_high)

set2 <- RColorBrewer::brewer.pal(8, "Set2")
brewcolor_low <- set2[6]
brewcolor_target <- set2[1]
brewcolor_high <- set2[2]
set2_color <-
  c("low" = brewcolor_low, "target" = brewcolor_target, "high" = brewcolor_high)

BrBG <- RColorBrewer::brewer.pal(11, "BrBG")
relcolor_low <- BrBG[3]
relcolor_mid <- BrBG[6]
relcolor_high <- BrBG[9]
BrBG <- c("low" = relcolor_low, "mid" = relcolor_mid, "high" = relcolor_high)


# path for input/ouput-folders
vanco_fig_path <- "paper/figures"

feat_name_tibble <- tibble(
  ana_feat_name = c(
    "PT_ID", "conc_class", "conc_num", "pk_adane", "pk_goti", "pk_mangin", "pk_okada", "pk_revilla", 
    "pk_roberts", "pk_thomson", "SEX", "AGE", "HEIGHT_CM", "WEIGHT_KG", "BMI", "timesinceadmission_h",
    "Vancomycin_024", "t2firstdose", "CLcr", "SOFA", "Kreatinin_024", "HarnstoffN_024", "Bilirubingesamt_024",
    "Eiweißgesamt_024", "Quick_024", "Hb_024", "CRP_024", "Thrombozyten_024", "beatmung_bin", "dialyse_bin",
    "meds_NoradrenalinPerfusoriv_024", "EinfuhrFlüssigkeit_024", "IBPmmmHg_024", "HorovitzpO2FiO2_024",
    "Urinkumulativ_024", "COMORB_CKD", "COMORB_DIABETES", "Normoblasten_024", "RDW_024", "GOT_024",
    "Procalcitonin_024", "mean_pkmodel"
  ),
  old_feat_name = c(
    "Patient-ID", "Concentration Level", "Concentration", "Adane et al.", "Goti et al.", "Mangin et al.",
    "Okada et al.", "Revilla et al.", "Roberts et al.", "Thomson et al.", "Female (gender)", "Age", "Height", "Weight",
    "BMI", "Time since admission", "Administered vancomycin (cumulative)", "Time since first dose", "Creatinine clearance", "SOFA score","Serum creatinine",
    "Blood urea nitrogen", "Total bilirubin", "Total protein", "Prothrombin time (Quick)", "Hemoglobin", "C-reactive protein", "Platelet count",
    "Mechanical ventilation", "Dialysis", "Administered norepinephrine (cumulative)", "Total fluid intake", "Mean invasive blood pressure", "Horowitz quotient",
    "Urine output (24h)", "Chronic kidney disease", "Diabetes", "Nucleated red blood cells", "Red cell distribution width", "Glutamic oxaloacetic transaminase", "Procalcitonin",
    "Mean PopPK-prediction"
  ),
  new_feat_name = c(
  c("Patient-ID", "Concentration Level", "meas. VAN", "Adane et al.", "Goti et al.", "Mangin et al.",
    "Okada et al.", "Revilla et al.", "Roberts et al.", "Thomson et al.",
    "Fem. (sex)", "Age", "HT", "WT",
    "BMI", "ICU-stay", "admin. VAN (cumulative)", "TSD", "CrCl", "SOFA Score", "Cr", "BUN", "TBIL", "TP", "PT (Quick)", "Hb", "CRP",
    "PLT", "Vent", "HD", "admin. NE (cumulative)", "TFI", "mIBP", "PaO2/FiO2", "Urine24", "CKD", "DM", "NRBC", "RDW", "GOT", "PCT",
  "Mean PopPK-prediction")
  )
) %>% mutate(
  feat_unit = c(
    "", "(low,target,high)", "mg/L", "mg/L", "mg/L", "mg/L", "mg/L", "mg/L", "mg/L", "mg/L", 
    "yes/no: 1/0", "in years", "cm", "kg", "kg/$\\text{m}^2$", "h",
    "mg", "h", "L/h", "", "mg/dL", "mg/dL", "mg/dL", "g/dL", "\\%", "g/dL", "mg/dL", "$10^3$/µL",
    "yes/no: 1/0", "yes/no: 1/0", "mg", "mL", "mmHg", "mmHg", "mL",
    "yes/no: 1/0", "yes/no: 1/0", "$10^3$/µL", "\\%", "U/L", "ng/mL", "mg/L"
  ), 
  isbin = feat_unit %in% c("yes/no: 1/0"))

# write.csv(feat_name_tibble, file = "predictor_names_20251203.csv")


feat_for_order <- c(
  "PT_ID",
  # Baseline Characteristics
  "SEX", "AGE", "HEIGHT_CM", "WEIGHT_KG", "BMI",
  
  # Comorbidities
  "COMORB_CKD", "COMORB_DIABETES",

  # Vital parameters
  "SOFA",
  "IBPmmmHg_024",
  "HorovitzpO2FiO2_024",
  "beatmung_bin",
  "dialyse_bin",

  # Laboratory parameters
  "Kreatinin_024",
  "CLcr",
  "HarnstoffN_024",
  "Bilirubingesamt_024",
  "GOT_024",
  "Quick_024",
  "Hb_024",
  "Thrombozyten_024",
  "Normoblasten_024",
  "RDW_024",
  "Eiweißgesamt_024",
  "CRP_024",
  "Procalcitonin_024",

  # Treatment Course
  "timesinceadmission_h",
  "t2firstdose",
  "Vancomycin_024",
  "meds_NoradrenalinPerfusoriv_024",
  "EinfuhrFlüssigkeit_024",
  "Urinkumulativ_024",

  # not included in the model
  "conc_class", "conc_num",
  "pk_adane", "pk_goti", "pk_mangin", "pk_okada", "pk_revilla", "pk_roberts", "pk_thomson",
  "mean_pkmodel"
)



conc_class_names <- c(
  "low" = "subtherapeutic",
  "target" = "target",
  "high" = "supratherapeutic"
)

feature_names <- setNames(feat_name_tibble$old_feat_name, feat_name_tibble$ana_feat_name)
feature_unit <- setNames(feat_name_tibble$old_feat_name, feat_name_tibble$feat_unit)
feature_isbin  <- setNames(feat_name_tibble$old_feat_name, feat_name_tibble$isbin)

# for proper labelling in plots
model_names <- c(
  "simple_en" = "Elastic Net",
  "simple_rf" = "Random Forest",
  "simple_xgb" = "XGBoost",
  "pk_adane" = "Adane et al.",
  "pk_goti" = "Goti et al.",
  "pk_mangin" = "Mangin et al.",
  "pk_okada" = "Okada et al.",
  "pk_revilla" = "Revilla et al.",
  "pk_roberts" = "Roberts et al.",
  "pk_thomson" = "Thomson et al."
)
model_map <- setNames(names(model_names), model_names)


## Descriptive visuals
create_sum_tab <- function() {
  dat4tab <- preproc_dat()
  dat4tab <- dat4tab %>%
    select(-contains("pk_"), -c(PT_ID, mean_pkmodel, conc_class))
  dat4tab <- dat4tab %>%
    rename_with(~ feature_names[.x], .cols = any_of(names(feature_names)))

  sum_tab <- dat4tab %>%
    pivot_longer(cols = everything()) %>%
    group_by(name) %>%
    reframe(
      mean = round(mean(value, na.rm = TRUE), 2),
      sd = round(sd(value, na.rm = TRUE), 2),
      min = round(min(value, na.rm = TRUE), 2),
      max = round(max(value, na.rm = TRUE), 2),
      nmiss = sum(is.na(value))
    )

  sum_tab <- sum_tab %>%
    left_join(
      feat_name_tibble %>% select(old_feat_name, isbin),
      by = c("name" = "old_feat_name")
    )

  sum_tab <- sum_tab %>%
    mutate(
      mean = ifelse(!isbin, mean, paste0(100*mean, " \\%")),
      sd = ifelse(!isbin, sd, ""),
      range = ifelse(
        !isbin,
        paste0("[", min, "-", max, "]"),
        paste0("\\{", min, ",", max, "\\}")
      )
    ) %>%
    select(
      name,
      mean,
      sd,
      range,
      # min, max,
      nmiss
    ) %>%
    rename(
      "Feature" = "name",
      "Mean / \\% " = "mean",
      "Standard Deviation" = "sd",
      "Range" = "range",
      "No. missing" = "nmiss"
    )

  sum_tab <- left_join(
    sum_tab,
    feat_name_tibble,
    by = c("Feature" = "old_feat_name")
  )

  sum_tab <- sum_tab %>%
    arrange(factor(ana_feat_name, levels = feat_for_order))

  sum_tab <- sum_tab %>%
    mutate(Feature = ifelse(feat_unit != "", paste0(Feature, " (", feat_unit, ")"), paste0(Feature))) %>%
    select(-ana_feat_name, -feat_unit, -isbin)

  knitr::kable(
    sum_tab %>% select(-new_feat_name),
    "latex",
    align = c("l", rep("c", 4)), 
    booktabs = TRUE,
    linesep = "",
    escape = FALSE
  ) %>%
  group_rows("Baseline characteristic", 1, 5) %>%
  group_rows("Comorbidities", 6, 7) %>%
  group_rows("Vital parameters", 8, 12)%>%
  group_rows("Laboratory parameters", 13, 25) %>%
  group_rows("Treatment Course", 26, 32)
}
create_sum_tab()

plot_corrmatrix <- function() {
  dat4tab <- preproc_dat()

  dat4tab <- dat4tab %>% relocate(feat_for_order)

  dat4tab <- dat4tab %>%
    select(-contains("pk_"), -c(PT_ID, mean_pkmodel, conc_class, conc_num))

  dat4tab <- dat4tab %>%
    rename_with(~ feature_names[.x], .cols = any_of(names(feature_names)))

  cor_mat <- dat4tab %>%
    cor(method = "pearson", use = "pairwise.complete.obs")
  cor_mat[upper.tri(cor_mat)] <- NA

  melted_cormat <- reshape2::melt(cor_mat, na.rm = TRUE)
  melted_cormat <- melted_cormat %>%
    mutate(abs_value = abs(value)) %>%
    drop_na() %>%
    mutate(
      label = ifelse(
        abs(value) > 0.5 &
          abs(value) < 1,
        round(value, 2),
        NA
      )
    )

  tib_cormat <- as_tibble(melted_cormat)

  labelsx <- ifelse(
    !is.na(tib_cormat$label),
    paste0("<b>", levels(tib_cormat$Var2), "</b>"),
    levels(tib_cormat$Var2)
  )

  featcorrplot <- ggplot(data = tib_cormat, aes(Var2, Var1, fill = value)) +
    geom_tile() +
    scale_fill_gradient2(
      low = relcolor_low,
      high = relcolor_high,
      mid = relcolor_mid,
      midpoint = 0,
      limit = c(-1, 1),
      space = "Lab",
      name = "Pearson\n Correlation"
    ) +
    geom_text(aes(Var2, Var1, label = label), color = "black", size = 1.6) +
    theme_minimal() +
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1,
        vjust = 1,
        size = 8,
        lineheight = 0.86
      ),
      axis.text.y = element_text(
        # angle = 45,
        # hjust = 1,
        # vjust = 1,
        size = 8,
        # lineheight = 0.86
      )
    ) +
    coord_fixed() +
    #   scale_x_discrete(labels = function(x) str_wrap(x, width = 18)) +
    # scale_y_discrete(labels = function(x) str_wrap(x, width = 18)) +
    theme(
      axis.title.x = element_blank(),
      axis.title.y = element_blank(),
      panel.border = element_blank(),
      legend.justification = c(1, 0),
      legend.direction = "horizontal",
      legend.position = "inside",
      legend.position.inside = c(0.85, 0.15)
    ) +
    guides(
      fill = guide_colorbar(
        barwidth = 10,
        barheight = 1,
        title.position = "top",
        title.hjust = 0.5
      )
    )

  featcorrplot
}
corrmat_plot <- plot_corrmatrix()
# plot comparisons of metrics from the nested resampling (reduced form)
tikz(
  file = paste0("paper", "/", "corrmat_plot.tex"),
  width = tikzwidth_supp,
  height = 6.5,
  sanitize = TRUE
)
corrmat_plot
dev.off()

outer_splits <- outer_performance_est %>%
    select(contains("id"), splits, -wflow_id) %>%
  distinct

pk_comp <- outer_splits %>%
  rowwise() %>%
  mutate(
    pk_est = list(
      testing(splits) %>%
        select(conc_num, contains("pk_")) %>%
        pivot_longer(
          cols = c(starts_with("pk_")),
          names_to = "model",
          values_to = "prediction"
        ) %>%
        group_by(model) %>%
        reframe(mset_num(
          data = cur_data(),
          truth = conc_num,
          estimate = prediction
        )) %>%
        select(model, .metric, .estimate)
    )
  ) %>%
  select(-splits) %>%
  unnest(pk_est) %>%
  mutate(new = "pkmodels")

ml_comp <- outer_performance_est %>%
  select(id, id2, wflow_id, .metric, .estimate) %>%
  rename("model" = "wflow_id") %>%
  mutate(new = "mlmodels")
  
comp_all <- bind_rows(ml_comp, pk_comp)
comp_all <- comp_all %>%
  mutate(
    .metric = str_replace(.metric, "_", ""),
    model = as.factor(model),
    new = as.factor(new)
  )
comp_all <- comp_all %>%
  mutate(model = fct_recode(model, !!!model_map))
  levels(comp_all$new) <- c("ML-models", "PopPK-models")

min_or_max <- function(x, metric) {
  if(unique(metric) %in% c("mae", "rmse", "mape", "MAE", "RMSE", "MAPE")) {
    res <- min(x)
  } else {
    res <- max(x)
  }
  res
}

tabdat_met <- comp_all %>%
  group_by(new, model, .metric) %>%
  reframe(
    mean = mean(.estimate),
    sd = sd(.estimate),
    median = median(.estimate),
    mad = mad(.estimate)
  ) %>%
  mutate(
    m_s = paste0(round(mean, 2), " (", round(sd, 2), ")"),
    m_m = paste0(round(median, 2), " (", round(mad, 2), ")")
  ) %>%
  select(new, model, .metric, m_s, m_m, mean, median) %>%
  mutate(.metric = factor(.metric)) %>%
  group_by(.metric) %>%
  mutate(m_s = ifelse(min_or_max(mean, .metric) == mean, paste0("\\textbf{", m_s, "}"), m_s))


tab_met <- tabular(
  Heading() * model ~
    (Heading() *
      identity *
      Heading("Mean (Standard deviation)") *
      (m_s) *
      Heading() *
      .metric),
  data = tabdat_met %>%
        mutate(.metric = as.factor(.metric)) %>%
        mutate(
          .metric = fct_recode(
            .metric,
            "RMSE" = "rmse",
            "MAE" = "mae",
            "$R^2$" = "rsq"
          )
        )
)
toKable(tab_met) %>%
  group_rows("PopPK-models", 1, 7) %>%
  group_rows("ML-models", 8, 10)




comp_all <- comp_all %>% filter(.metric %in% c("rmse", "mae", "rsq"))

  mplot_intext <- ggplot(
    comp_all %>%
      mutate(.metric = as.factor(.metric)) %>%
      mutate(
        .metric = fct_recode(
          .metric,
          "RMSE" = "rmse",
          "MAE" = "mae",
          "$R^2$" = "rsq"
        )
      ),
    aes(y = .estimate, fill = new, x = model)
  ) +
    facet_grid(.metric ~ new, scales = "free", space = "free_x") +
    geom_boxplot(width = 0.5, outlier.shape = NA, fatten = NULL) +
    stat_summary(fun = median, geom = "crossbar", width = 0.5, fatten = 1) +
    geom_jitter(alpha = 0.2, width = 0.1, size = 0.7) +
    geom_hline(
      data = comp_all %>%
        filter(new == "ML-models") %>%
        group_by(.metric, model) %>%
        mutate(.metric = as.factor(.metric)) %>%
        mutate(
          .metric = fct_recode(
            .metric,
            "RMSE" = "rmse",
            "MAE" = "mae",
            "$R^2$" = "rsq"
          )
        ) %>%
        reframe(m_est = median(.estimate, na.rm = TRUE)) %>%
        group_by(.metric) %>%
        filter(min_or_max(m_est, .metric) == m_est),
      aes(yintercept = m_est),
      linetype = "dashed",
      color = "orange",
      linewidth = 1
    ) +
    scale_x_discrete(expand = c(0, 0.6)) +
    scale_fill_manual(values = c(color_ml, color_pk)) +
    xlab("") +
    ylab("Metric") +
    theme_bw() +
    theme(
      legend.position = "none",
      axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1)
    )
  mplot_intext

# plot comparisons of metrics from the nested resampling (reduced form)
tikz(
  paste0(vanco_fig_path, "/", "intext_metric_comp.tex"),
  width = tikzwidth_complete,
  height = tikzheight_max * 0.55,
  sanitize = FALSE
)
mplot_intext
dev.off()
  

pk_comp <- outer_performance_est %>% 
  select(contains("id"), splits, wflow_id) %>% 
  distinct

pk_comp <- pk_comp %>%
  rowwise() %>%
  mutate(
    pk_est = list(
      testing(splits) %>%
        select(conc_num, contains("pk_")) %>%
        pivot_longer(
          cols = starts_with("pk_"),
          names_to = "model",
          values_to = "prediction")))

pk_comp <- pk_comp %>% select(-splits) %>% unnest(pk_est)
pk_comp <- pk_comp %>% select(conc_num, model, prediction)
pk_comp <- pk_comp %>% distinct()

ml_comp <- outer_performance_est %>% 
  select(contains("id"), splits, wflow_id, .predictions) %>% 
  distinct %>% 
  unnest(.predictions) %>% select(.pred, conc_num, wflow_id) %>% 
  rename("prediction" = ".pred",
         "model" = "wflow_id")

pred_comb <- bind_rows(pk_comp, ml_comp)

pred_comb <- pred_comb %>% mutate(conc_class = cut(
  conc_num,
  breaks = c(-Inf, 15, 25, Inf),
  labels = c("low", "target", "high")
),
pred_class = cut(
  prediction,
  breaks = c(-Inf, 15, 25, Inf),
  labels = c("low", "target", "high")
))

pred_comb %>% group_by(conc_class) %>% reframe(n())


pred_comb <- pred_comb %>% mutate(resids = conc_num - prediction)

confused_all <- pred_comb %>% 
  group_by(conc_class, pred_class, model) %>%
  summarise(n = n()) %>% 
  group_by(model, conc_class) %>%
  mutate(proz = n / sum(n),
         pred_class = factor(pred_class, levels = c("high", "target", "low"))) %>%
  mutate(equal_pred = pred_class == conc_class)

confused3 <- expand_grid(
  pred_class = factor(c("low", "target", "high"), levels = c("high", "target", "low")),
  conc_class = factor(c("low", "target", "high"), levels = c("low", "target", "high")),
  model = unique(pred_comb$model)
) %>% 
  mutate(new = factor(ifelse(model != "simplerandomforest", "pkmodels", "ownmodel"), levels = c("pkmodels", "ownmodel"))) %>% 
  left_join(confused_all) %>% 
  mutate(n = replace_na(n, 0),
         proz = replace_na(proz, 0))

  confused3  <- confused3 %>% mutate(model = fct_recode(model, !!!model_map))
  levels(confused3$new) <- c("TDMx-models", "ML-models")
  confused3 <- confused3 %>% mutate(model = factor(model, levels = model_names))

plot_all_conf <- ggplot(confused3,
                        aes(y = conc_class, x = pred_class, fill = proz)) +
  geom_tile(linewidth = 0.6)+
    facet_wrap2(. ~ model, ncol = 5,
                strip = ggh4x::strip_themed(
      background_x = ggh4x::elem_list_rect(
        fill = c(rep(color_ml , 3),rep(color_pk, 7))
      ))) +
  scale_x_discrete(position = "top") +
  geom_text(aes(label = paste0(round(proz * 100, 0), "\\%")), color = "white", size = 3) +
  scale_fill_continuous() +
  xlab("Predicted concentration level") +
  ylab("Observed concentration level")+
  theme_bw() +
  theme(legend.position = "none") 
plot_all_conf

# plot resulting confusion matrix, if the numerical (continous) predictions are
# categorized into the concentration levels (low, target and high doses) 
tikz(
  paste0(vanco_fig_path, "/", "res_confmat.tex"),
  width = tikzwidth_complete,
  height = tikzheight_max / 3,
)
plot_all_conf
dev.off()



w_best <- final_perf %>% rank_results(rank_metric = "rmse") %>% group_by(wflow_id) %>%
  dplyr::slice(which.min(rank))

w_best <- w_best %>% 
  rowwise() %>% 
  mutate(best_par = list(extract_workflow_set_result(final_perf, id = wflow_id)%>%
  select_best(metric = "rmse") %>% select(-.config) ))

w_best <- w_best %>% mutate(final_wf = list(finalize_workflow(
  extract_workflow(final_perf, id = wflow_id),
  best_par
)))

final_fit <- w_best %>%
  rowwise() %>%
  mutate(final_fit = list(fit(final_wf, data = my_dat)))

final_workflow_en <- final_fit %>%
  filter(model == "linear_reg") %>%
  pull(final_wf) %>%
  .[[1]]

rec <- extract_preprocessor(final_workflow_en)
rec <- rec %>% step_normalize(all_numeric_predictors())

model_spec <- extract_spec_parsnip(final_workflow_en)
model_spec <-  model_spec %>%
   set_engine("glmnet", family = "gaussian", standardize = FALSE)

final_workflow_en <- final_workflow_en %>%
  update_recipe(rec) %>% 
  update_model(model_spec)

final_fit_en <- fit(final_workflow_en, data = my_dat)


final_fit <- final_fit %>%
  mutate(final_preproc = list(extract_recipe(final_fit)))

final_fit <- final_fit %>%
  mutate(
    final_prepped_dat = list(bake(
      final_preproc,
      new_data = my_dat,
      all_predictors()
    ))
  )

final_res <- final_fit %>% mutate(results = list(tibble(conc_num = predict(final_fit, new_data = my_dat)$.pred,
value = my_dat$conc_num)))

final_res <- final_res %>% select(wflow_id, results) %>% unnest(results) %>% rename("name" = "wflow_id")

fpred <- bind_rows(
  my_dat %>%
    select("conc_num", contains("pk_")) %>%
    pivot_longer(cols = contains("pk_")),
  final_res
)

fpred <- fpred %>% mutate(name = as.factor(name)) %>% mutate(name = fct_recode(name, !!!model_map))
fpred <- fpred %>% mutate(name = factor(name, levels = model_names))
fpred <- fpred %>% filter(!(name %in% c("Random Forest", "XGBoost")))

fpredplot <- ggplot(fpred, aes(x = conc_num, y = value)) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    color = "orange",
    linewidth = 1.5
  ) +
  geom_point(alpha = 0.6, size = 0.8) +
  facet_wrap2(
    . ~ name,
    ncol = 4,
    strip = ggh4x::strip_themed(
      background_x = ggh4x::elem_list_rect(
        fill = c(rep(color_ml, 1), rep(color_pk, 7))
      )
    )
  ) +
  xlab("Observed concentration") +
  ylab("Predicted concentration") +
  theme_bw()
fpredplot

tikz(
  paste0(vanco_fig_path, "/", "fpredplot.tex"),
  width = tikzwidth_complete,
  height = tikzheight_max * 0.35,
  sanitize = TRUE
)
fpredplot
  dev.off()

fpred %>%
  group_by(name) %>%
  reframe(
    mae = mae_vec(conc_num, value),
    rmse = rmse_vec(conc_num, value),
    rsq = rsq_vec(conc_num, value)
  )

w_best$best_par[[1]]
w_best$best_par[[2]]
w_best$best_par[[3]]


jh <- final_perf$result[[1]] %>% 
  unnest(.metrics) %>% group_by(penalty, mixture, .metric) %>%
  reframe(mean_est = mean(.estimate),
          se_est = sd(.estimate) / sqrt(n())) %>%
  mutate(best_hpc = ifelse(mixture == w_best$best_par[[1]]$mixture, "very", "not"),
         opt_hpc = ifelse(mixture == w_best$best_par[[1]]$mixture & penalty == w_best$best_par[[1]]$penalty, "very", "not")) %>% 
  filter(.metric == "rmse") %>%
  mutate(labo = paste0("$\\alpha=$", round(mixture, 2), ", ", "$\\lambda=$", round(penalty, 2)))

opt_en_plot <- ggplot(
  jh,
  aes(
    x = log(penalty),
    y = mean_est,
    color = as.factor(mixture),
    alpha = best_hpc,
    shape = best_hpc,
    size = opt_hpc,
    group = mixture
  )
) +
  geom_vline(
    xintercept = log(w_best$best_par[[1]]$penalty),
    linetype = "dotted",
    alpha = 0.8,
    linewidth = 0.8
  ) +
  scale_alpha_manual(values = c("very" = 1, "not" = 0.3)) +
  scale_shape_manual(values = c("very" = 16, "not" = 21)) +
  scale_size_manual(values = c("very" = 1.4, "not" = 0.6)) +
  geom_line(size = 0.4) +
  geom_point() +
  geom_label_repel(
    data = jh %>% filter(opt_hpc == "very"),
    aes(label = labo),
    size = 3,
    point.padding = 0.3,
    nudge_x = -3.5,
    arrow = arrow(length = unit(0.015, "npc")),
    show.legend = FALSE
  ) +
  xlab("$\\log_{10}(\\lambda)$") +
  ylab("RMSE") +
  guides(
    shape = "none",
    alpha = "none",
    size = "none",
    color = guide_legend(title = "$\\alpha$", position = "bottom", nrow = 2)
  ) +
  theme_bw() +
  scale_colour_discrete(
    labels = ~ formatC(as.numeric(.x), format = "f", digits = 2)
  )

opt_en_plot

tikz(
  paste0(vanco_fig_path, "/", "opt_en_plot.tex"),
  width = tikzwidth_supp,
  height = 5,
  sanitize = FALSE
)
opt_en_plot
dev.off()


best_par_en <- w_best %>% filter(wflow_id == "simple_en") %>% pull(best_par) %>% .[[1]]

final_path <- as_tibble(as.matrix(final_fit$final_fit[[1]]$fit$fit$fit$beta), rownames = "feature")
names(final_path)[-1] <- final_fit$final_fit[[1]]$fit$fit$fit$lambda

final_path <- final_path %>% 
  pivot_longer(cols = -feature, names_to = "lambda") %>% 
  mutate(lambda = as.numeric(lambda))

final_path_lambdas <- sort(unique(final_path$lambda))
pen_lo <- final_path_lambdas[max(which(final_path_lambdas < 10^(best_par_en$penalty)))]
pen_up <- final_path_lambdas[min(which(final_path_lambdas > 10^(best_par_en$penalty)))]

final_path <- left_join(
    final_path,
    feat_name_tibble,
    by = c("feature" = "ana_feat_name")
  ) %>% select(lambda, value, old_feat_name)

lab_path <- final_path %>% 
  filter(lambda == min(final_path_lambdas))

lambda_path <- ggplot(final_path, aes(x = log(lambda), y = value, group = old_feat_name, color = old_feat_name)) + 
  geom_point(size = 0.2) +
  geom_label_repel(data = lab_path,
                  aes(x = log(lambda), y = value, label = old_feat_name),
                  point.padding = 0.5,
                  # size = 1,
                  nudge_x = -1,
                  segment.linetype = "dashed",
                  arrow = arrow(length = unit(0.015, "npc"))) +
  geom_vline(xintercept = log10(pen_lo), alpha = 0.7, linetype = "dotted")+
  geom_vline(xintercept = log10(pen_up), alpha = 0.7, linetype = "dotted")+
  geom_vline(xintercept = best_par_en$penalty, alpha = 0.9, linetype = "dotted", color = "orange")+
  geom_line(alpha = 0.7) +
  theme_bw() +
  xlim(c(log(min(final_path_lambdas)) - 2, log(max(final_path_lambdas)))) +
  xlab("$\\log_{10}(\\lambda)$") +
  ylab("$\\widehat{\\beta}_{\\mathrm{unstd.}}$")+
  theme(legend.position = "none")
  # theme(legend.position = "bottom")
lambda_path

tikz(
  paste0(vanco_fig_path, "/", "lambda_path.tex"),
  width = tikzwidth_supp,
  height = 6.5,
  sanitize = FALSE
)
lambda_path
dev.off()



create_coeff_tab <- function() {

  reg_coeff_unstd <- final_fit$final_fit[[1]] %>%
    pull_workflow_fit() %>%
    tidy() %>%
    select(-penalty)

   reg_coeff_std <- final_fit_en %>%
    pull_workflow_fit() %>%
    tidy() %>%
    select(-penalty) %>%
     rename("estimate2" = "estimate")

  reg_coeff <- left_join(reg_coeff_unstd, reg_coeff_std)

  reg_coeff <- reg_coeff %>%
    left_join(
      feat_name_tibble %>% select(ana_feat_name, old_feat_name),
      by = c("term" = "ana_feat_name")
    ) %>%
    mutate(term = ifelse(!is.na(old_feat_name), old_feat_name, term)) %>%
    filter(estimate != 0) %>%
    mutate(
      term = factor(term),
      estimate = round(estimate, 3),
      estimate2 = round(estimate2, 3)
      # ,
      #       estimate = paste0(estimate, " (", estimate2, ")")
    )
  
  reg_coeff <- reg_coeff %>% left_join(
    feat_name_tibble,
    by = c("term" = "old_feat_name")
  )
  
  reg_coeff <- reg_coeff %>% pivot_longer(cols = c(estimate, estimate2))

  
  reg_coeff <- reg_coeff %>%
    # select(term, name, value) %>%
    mutate(term = as.factor(term), name = as.factor(name)) %>%
           mutate(
          name = fct_recode(
            name,
            "unstd." = "estimate",
            "std." = "estimate2"
          ))
  
  reg_coeff <- reg_coeff %>% arrange(factor(ana_feat_name, levels = feat_for_order))
  reg_coeff <- reg_coeff %>% arrange(term != "(Intercept)")
  reg_coeff <- reg_coeff %>% mutate(term = factor(term, levels = unique(reg_coeff$term)))
  reg_coeff <- reg_coeff %>% select(term, name, value)
  
reg_coeff_tab <- tabular(
  Heading() * term ~
    (Heading() *
      identity *
      Heading("$\\widehat{\\beta}_{k}$") *
      (value) *
      Heading() *
      name),
  data = reg_coeff
)
  
  
  toKable(reg_coeff_tab) %>%
  group_rows("Baseline characteristic", 2, 5) %>%
  group_rows("Comorbidities", 6, 6) %>%
  group_rows("Vital parameters", 7, 9)%>%
  group_rows("Laboratory parameters", 10, 15) %>%
  group_rows("Treatment Course", 16, 19)

}
create_coeff_tab()


