

# Libraries ---------------------------------------------------------------
library(tidyverse)
library(tidymodels)
library(nflverse)



# raw data ----------------------------------------------------------------
pbp_raw = load_pbp(2020:2025)

# data prep ---------------------------------------------------------------

pbp = pbp_raw |>
  #filter regular season games and 4th down plays
  filter(season_type == "REG",
         down == 4,
         play_type %in% c("pass","rush",
                          "field_goal","no_play")) |>
  mutate(
  went_for_it = ifelse(play_type %in% c("punt", "field_goal"), 
      0L,
      ifelse(play_type %in% c("pass", "run", "no_play"), 1L, NA_integer_)
  ),
  went_for_it = factor(went_for_it, levels = c(1, 0), 
                         labels = c("go", "no_go")
                         ),
  posteam = factor(posteam),
  qtr = as.factor(qtr),
  goal_to_go = as.integer(goal_to_go),
  posteam_timeouts_remaining = as.integer(posteam_timeouts_remaining),
  defteam_timeouts_remaining = as.integer(defteam_timeouts_remaining)
  
  )





# model setup -------------------------------------------------------------
set.seed(123)
game_split = group_initial_split(pbp,group=game_id,prop = 0.80)
train_data = training()

game_folds = group_vfold_cv(pbp,group = game_id,v=5)

model_recipe = recipe(
  went_for_it ~posteam + yardline_100 + ydstogo + goal_to_go + 
     qtr +
    score_differential + game_seconds_remaining +
    posteam_timeouts_remaining + defteam_timeouts_remaining,
  data = pbp
) |>
  step_novel(posteam) |>
  step_dummy(all_nominal_predictors()) |>
  step_ns(ydstogo, deg_free = 4) |> 
  step_ns(yardline_100, deg_free = 4) |> 
  step_ns(score_differential, deg_free = 2) |> 
  step_interact(terms = ~ starts_with("yardline_100_ns"):starts_with("ydstogo_ns")) |> 
  step_interact(terms = ~ game_seconds_remaining:starts_with("score_differential_ns"))|>
  step_zv(all_predictors())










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








