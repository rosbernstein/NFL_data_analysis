
# Libraries ---------------------------------------------------------------
library(tidyverse)
library(tidymodels)
library(nflverse)



# raw data ----------------------------------------------------------------
pbp_raw = load_pbp(2020:2026)

# data prep ---------------------------------------------------------------
 
pbp_2020_2025 = pbp_raw |>
  filter(season %in% 2020:2025)

pbp_2026 = pbp_raw |>
  filter(season == 2026)
<<<<<<< HEAD


data_prep = function(data){
  data |>
    filter(
      season_type == "REG",
      down == 4,
      play_type %in% c("pass", "run", "field_goal", "punt")
    ) |>
    mutate(
      went_for_it = factor(
        ifelse(play_type %in% c("pass", "run"), "go", "no_go"),
        levels = c("go", "no_go")
      ),
      posteam = factor(posteam),
      qtr = factor(qtr),
      goal_to_go = factor(goal_to_go),
      posteam_timeouts_remaining = as.integer(posteam_timeouts_remaining),
      defteam_timeouts_remaining = as.integer(defteam_timeouts_remaining)
    )
}

pbp = data_prep(pbp_2020_2025)
pbp_2026_test  = data_prep(pbp_2026)

# model setup -------------------------------------------------------------

set.seed(123)
game_split = group_initial_split(pbp,group=game_id,prop = 0.80)
train_data = training(game_split)
test_data = testing(game_split)


game_folds = group_vfold_cv(train_data,group = game_id,v=5)

model_recipe = recipe(
  went_for_it ~ yardline_100 + ydstogo + goal_to_go + 
     qtr +
    score_differential + game_seconds_remaining +
    posteam_timeouts_remaining + defteam_timeouts_remaining,
  data = train_data) |>
  step_novel(all_nominal_predictors()) |>
  step_dummy(all_nominal_predictors()) |>
  step_ns(ydstogo, deg_free = 4) |> 
  step_ns(yardline_100, deg_free = 4) |> 
  step_ns(score_differential, deg_free = 4) |> 
  step_interact(terms = ~ starts_with("yardline_100_ns"):starts_with("ydstogo_ns")) |> 
  step_interact(terms = ~ game_seconds_remaining:starts_with("score_differential_ns"))|>
  step_zv(all_predictors()) |>
  step_normalize(all_numeric_predictors())

# log model ---------------------------------------------------------------


log_model = logistic_reg() |>
  set_engine("glm")


log_workflow = workflow() |>
  add_recipe(model_recipe) |>
  add_model(log_model)

metrics = metric_set(accuracy,recall,precision,f_meas)
cv_samples = fit_resamples(
  log_workflow,
  resamples = game_folds,
  metrics = metrics,
  control = control_resamples(save_pred = TRUE)
)
collect_metrics(cv_samples)




# log results -------------------------------------------------------------

log_final_model = fit(
  log_workflow,
  data=train_data
  )

test_preds = bind_cols(
  predict(log_final_model, test_data, type = "prob"),
  predict(log_final_model, test_data, type = "class"),
  test_data
) |>
  mutate(
    game_situation = case_when(
      score_differential > 0 ~ "Winning",
      score_differential < 0 ~ "Losing",
      score_differential == 0 ~ "Tied"
    )
  )

test_preds |>
 metrics(truth = went_for_it,estimate = .pred_class)


test_preds |>
  conf_mat(
    truth = went_for_it,
    estimate = .pred_class
  )

## 2026 predictions --------------------------------------------------------

predictions_2026 = predict(
  log_final_model,
  pbp_2026_test
) |>
  bind_cols(pbp_2026_test)

metrics(
  predictions_2026,
  truth = went_for_it,
  estimate = .pred_class
)
predictions_2026 |>
  conf_mat(
    truth = went_for_it,
    estimate = .pred_class
  )


## results comparison----
#create display showing model metrics for original and 2026 test sets
results_comparison = bind_rows(
  metrics(
    test_preds,
    truth = went_for_it,
    estimate = .pred_class
  ) |>
    mutate(dataset = "2020-2025 Test Set"),
  
  metrics(
    predictions_2026,
    truth = went_for_it,
    estimate = .pred_class
  ) |>
    mutate(dataset = "2026 Test Set")
)

results_comparison |>
  select(dataset, .metric, .estimate) |>
  pivot_wider(
    names_from = .metric,
    values_from = .estimate
  )

=======
>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39


data_prep = function(data){
  data |>
    filter(
      season_type == "REG",
      down == 4,
      play_type %in% c("pass", "run", "field_goal", "punt")
    ) |>
    mutate(
      went_for_it = factor(
        ifelse(play_type %in% c("pass", "run"), "go", "no_go"),
        levels = c("go", "no_go")
      ),
      posteam = factor(posteam),
      qtr = factor(qtr),
      goal_to_go = factor(goal_to_go),
      posteam_timeouts_remaining = as.integer(posteam_timeouts_remaining),
      defteam_timeouts_remaining = as.integer(defteam_timeouts_remaining)
    )
}

pbp = data_prep(pbp_2020_2025)
pbp_2026_test  = data_prep(pbp_2026)

<<<<<<< HEAD
## game situation and team performance ----
=======
# model setup -------------------------------------------------------------

set.seed(123)
game_split = group_initial_split(pbp,group=game_id,prop = 0.80)
train_data = training(game_split)
test_data = testing(game_split)


game_folds = group_vfold_cv(train_data,group = game_id,v=5)

model_recipe = recipe(
  went_for_it ~ yardline_100 + ydstogo + goal_to_go + 
     qtr +
    score_differential + game_seconds_remaining +
    posteam_timeouts_remaining + defteam_timeouts_remaining,
  data = train_data) |>
  step_novel(all_nominal_predictors()) |>
  step_dummy(all_nominal_predictors()) |>
  step_ns(ydstogo, deg_free = 4) |> 
  step_ns(yardline_100, deg_free = 4) |> 
  step_ns(score_differential, deg_free = 4) |> 
  step_interact(terms = ~ starts_with("yardline_100_ns"):starts_with("ydstogo_ns")) |> 
  step_interact(terms = ~ game_seconds_remaining:starts_with("score_differential_ns"))|>
  step_zv(all_predictors()) |>
  step_normalize(all_numeric_predictors())

# log model ---------------------------------------------------------------

log_model = logistic_reg() |>
  set_engine("glm")


log_workflow = workflow() |>
  add_recipe(model_recipe) |>
  add_model(log_model)


cv_samples = fit_resamples(
  log_workflow,
  resamples = game_folds,
  metrics = metric_set(accuracy,recall,precision,f_meas),
  control = control_resamples(save_pred = TRUE)
)
collect_metrics(cv_samples)



## log results -------------------------------------------------------------

log_final_model = fit(
  log_workflow,
  data=train_data
  )

test_preds = predict(
  log_final_model,
  test_data
  ) |>
  bind_cols(test_data) |>
  mutate(
    #this is used to see how the model performs in differnt situations
    game_situation = case_when(
      score_differential > 0 ~ "Winning",
      score_differential < 0 ~ "Losing",
      score_differential == 0 ~ "Tied"
    )
  )



metrics = metric_set(accuracy,recall,precision,f_meas)

test_preds |>
 metrics(truth = went_for_it,estimate = .pred_class)
test_preds |>
  conf_mat(
    truth = went_for_it,
    estimate = .pred_class
  )


### 2026 predictions --------------------------------------------------------

predictions_2026 = predict(
  log_final_model,
  pbp_2026_test
) |>
  bind_cols(pbp_2026_test)

metric_set(accuracy, recall, precision, f_meas)(
  predictions_2026,
  truth = went_for_it,
  estimate = .pred_class
)
predictions_2026 |>
  conf_mat(
    truth = went_for_it,
    estimate = .pred_class
  )


### results comparison----

results_comparison = bind_rows(
  
  metric_set(accuracy, recall, precision, f_meas)(
    test_preds,
    truth = went_for_it,
    estimate = .pred_class
  ) |>
    mutate(dataset = "2020-2025 Test Set"),
  
  metric_set(accuracy, recall, precision, f_meas)(
    predictions_2026,
    truth = went_for_it,
    estimate = .pred_class
  ) |>
    mutate(dataset = "2026 Test Set")
)

results_comparison |>
  select(dataset, .metric, .estimate) |>
  pivot_wider(
    names_from = .metric,
    values_from = .estimate
  )
>>>>>>> 87c37267bb691e590bb9822304fb13b32fbcba39

#shows how model preforms in different game situations
situation_results = test_preds |>
  group_by(game_situation) |>
  summarise(
    accuracy = accuracy_vec(went_for_it, .pred_class),
    recall = recall_vec(went_for_it, .pred_class),
    precision = precision_vec(went_for_it, .pred_class),
    f_meas = f_meas_vec(went_for_it, .pred_class)
  )

situation_results


#shows how the model preformed for different teams
# TEAMS WAS NOT USED TO TRAIN THE MODEL
team_performance = test_preds |>
  group_by(posteam) |>
  summarise(
    accuracy = accuracy_vec(went_for_it, .pred_class),
    recall = recall_vec(went_for_it, .pred_class),
    precision = precision_vec(went_for_it, .pred_class),
    f1 = f_meas_vec(went_for_it, .pred_class),
    n = n(),
    .groups = "drop"
  ) |>
  arrange(desc(accuracy))

team_performance


### game situation and team performance ----
situation_results = test_preds |>
  group_by(game_situation) |>
  summarise(
    accuracy = accuracy_vec(went_for_it, .pred_class),
    recall = recall_vec(went_for_it, .pred_class),
    precision = precision_vec(went_for_it, .pred_class),
    f_meas = f_meas_vec(went_for_it, .pred_class)
  )

situation_results


team_performance = test_preds |>
  group_by(posteam) |>
  summarise(
    accuracy = accuracy_vec(went_for_it, .pred_class),
    recall = recall_vec(went_for_it, .pred_class),
    precision = precision_vec(went_for_it, .pred_class),
    f1 = f_meas_vec(went_for_it, .pred_class),
    n = n(),
    .groups = "drop"
  ) |>
  arrange(desc(accuracy))

team_performance




