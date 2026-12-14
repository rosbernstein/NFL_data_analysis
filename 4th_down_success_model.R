

# Libraries ---------------------------------------------------------------
library(tidyverse)
library(tidymodels)
library(nflverse)
<<<<<<< HEAD

=======
library(rpart.plot)
>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39


# data prep ---------------------------------------------------------------


data_prep_success = function(data){
  data |>
    filter(
      season_type == "REG",
      down == 4,
      play_type %in% c("pass", "run")
    ) |>
    mutate(
      successful = factor(
        ifelse(fourth_down_converted == 1, "success", "failure"),
        levels = c("success", "failure")
      ),
      posteam = factor(posteam),
      qtr = factor(qtr),
      goal_to_go = factor(goal_to_go),
      posteam_timeouts_remaining = as.integer(posteam_timeouts_remaining),
      defteam_timeouts_remaining = as.integer(defteam_timeouts_remaining)
<<<<<<< HEAD
    ) 
=======
    )
>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39
}
        
     
success_pbp = data_prep_success(pbp_2020_2025)
success_pbp_2026_test = data_prep_success(pbp_2026)




# model setup -------------------------------------------------------------

set.seed(123)
<<<<<<< HEAD
success_split = group_initial_split(success_pbp,group=game_id,prop = 0.80)
  
success_train_data = training(success_split)
success_test_data = testing(success_split)



success_game_folds = group_vfold_cv(
  success_train_data,
=======
game_split = group_initial_split(success_pbp,group=game_id,prop = 0.80)
success_train_data = training(game_split)
success_test_data = testing(game_split)


success_game_folds = group_vfold_cv(
  success_test_data,
>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39
  group = game_id,
  v = 5
)

<<<<<<< HEAD

success_model_recipe = recipe(
  successful ~ yardline_100 + ydstogo + goal_to_go +
    qtr + score_differential + game_seconds_remaining +
=======
success_model_recipe = recipe(
  successful ~ yardline_100 + ydstogo + goal_to_go +
    qtr +
    score_differential + game_seconds_remaining +
>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39
    posteam_timeouts_remaining + defteam_timeouts_remaining,
  data = success_train_data
) |>
  step_novel(all_nominal_predictors()) |>
  step_dummy(all_nominal_predictors()) |>
  step_ns(ydstogo, deg_free = 4) |>
  step_ns(yardline_100, deg_free = 4) |>
<<<<<<< HEAD
  step_ns(score_differential, deg_free = 4)  |>
=======
  step_ns(score_differential, deg_free = 4) |>
>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39
  step_interact(terms = ~ starts_with("yardline_100_ns"):starts_with("ydstogo_ns")) |>
  step_interact(terms = ~ game_seconds_remaining:starts_with("score_differential_ns")) |>
  step_zv(all_predictors()) |>
  step_normalize(all_numeric_predictors())



# log model ---------------------------------------------------------------

log_model = logistic_reg() |>
  set_engine("glm")


success_log_workflow = workflow() |>
  add_recipe(success_model_recipe) |>
  add_model(log_model)


cv_samples = fit_resamples(
  success_log_workflow,
  resamples = success_game_folds,
  metrics = metric_set(accuracy,recall,precision,f_meas),
  control = control_resamples(save_pred = TRUE)
)
collect_metrics(cv_samples)



# log results -------------------------------------------------------------
log_success_final_model = fit(
  success_log_workflow,
  data = success_train_data
)

<<<<<<< HEAD


success_predictions = bind_cols(
  predict(
    log_success_final_model,
    success_test_data,
    type = "prob"
  ),
  predict(
    log_success_final_model,
    success_test_data,
    type = "class"
  ),
  success_test_data
)
=======
success_predictions = predict(
  log_success_final_model,
  success_test_data
) |>
  bind_cols(success_test_data) |>
  mutate(
    #this is used to see how the model performs in differnt situations
    game_situation = case_when(
      score_differential > 0 ~ "Winning",
      score_differential < 0 ~ "Losing",
      score_differential == 0 ~ "Tied"
    )
  )


>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39

metrics = metric_set(accuracy,recall,precision,f_meas)

success_predictions |>
  metrics(truth = successful,estimate = .pred_class)
success_predictions |>
  conf_mat(
    truth = successful,
    estimate = .pred_class
  )


<<<<<<< HEAD
# 2026 predictions -------------------------------------------------------

success_2026_predictions = bind_cols(
  predict(
    log_success_final_model,
    success_pbp_2026_test,
    type = "prob"
  ),
  predict(
    log_success_final_model,
    success_pbp_2026_test,
    type = "class"
  ),
  success_pbp_2026_test
)


##model comparison with 2026 data -------------------------------------------------------

success_results_comparison = bind_rows(
  metrics(
    success_predictions,
    truth = successful,
    estimate = .pred_class
  ) |>
    mutate(dataset = "2020-2025 Test Set"),
  
  metrics(
    success_2026_predictions,
    truth = successful,
    estimate = .pred_class
  ) |>
    mutate(dataset = "2026 Test Set")
)

## display 2026 results --------------------------------------------------------

success_results_comparison |>
  select(dataset, .metric, .estimate) |>
  pivot_wider(
    names_from = .metric,
    values_from = .estimate
  )
=======






>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39

# decision tree model -----------------------------------------------------

## tree model set up -------------------------------------------------------

success_tree_recipe = recipe(
  successful ~ yardline_100 + ydstogo + goal_to_go +
    qtr + score_differential + game_seconds_remaining +
    posteam_timeouts_remaining + defteam_timeouts_remaining,
  data = success_train_data
) |>
  step_novel(all_nominal_predictors()) |>
  step_dummy(all_nominal_predictors()) |>
  step_zv(all_predictors())




## tree model --------------------------------------------------------------


tree_model = decision_tree(
  cost_complexity = tune(),
  tree_depth = tune(),
<<<<<<< HEAD
  min_n = tune(),
=======
  min_n = tune()
>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39
) |>
  set_engine("rpart") |>
  set_mode("classification")

success_tree_workflow = workflow() |>
  add_recipe(success_tree_recipe) |>
  add_model(tree_model)

tree_grid = grid_regular(
  cost_complexity(),
  tree_depth(),
  min_n(),
  levels = 4
)

tree_results = tune_grid(
  success_tree_workflow,
  resamples = success_game_folds,
  grid = tree_grid,
  metrics = metric_set(roc_auc, accuracy, recall,f_meas)
)
collect_metrics(tree_results)

best_tree = select_best(
  tree_results,
  metric = "roc_auc"
)
best_tree

final_tree = finalize_workflow(
  success_tree_workflow,
  best_tree
)
tree_fit = fit(
  final_tree,
  data = success_train_data
)


## tree results ------------------------------------------------------------

success_tree_predictions = predict(
  tree_fit,
  success_test_data,
  type = "prob"
) |>
  bind_cols(
    predict(tree_fit, success_test_data, type = "class")
  ) |>
  bind_cols(success_test_data)

metrics = metric_set(accuracy,recall,precision,f_meas)

success_tree_predictions |>
  metrics(truth = successful,estimate = .pred_class)
success_tree_predictions |>
  conf_mat(
    truth = successful,
    estimate = .pred_class
  )





<<<<<<< HEAD
=======
# random forest model -----------------------------------------------------

r_forest_model = rand_forest(
  mtry = tune(),
  trees = 1000,
  min_n = tune()
) |>
  set_engine("ranger") |>
  set_mode("classification")

success_rf_workflow = workflow() |>
  add_recipe(success_tree_recipe) |>
  add_model(r_forest_model)

r_forest_grid = grid_regular(
  mtry(range = c(2, 8)),
  min_n(range = c(2, 30)),
  levels = 5
)

r_forest_results = tune_grid(
  success_rf_workflow,
  resamples = success_game_folds,
  grid = r_forest_grid,
  metrics = metric_set(roc_auc,accuracy, recall,precision, f_meas)
)

collect_metrics(r_forest_results)


## random forest model fit -------------------------------------------------

best_r_forest = select_best(
  rf_results,
  metric = "roc_auc"
)

best_r_forest



>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39


