## ----setup, include=FALSE------------------------------
options(width = 80)
knitr::opts_chunk$set(message = FALSE, warning = FALSE,
                      cache = TRUE, cache.lazy = FALSE, autodep = TRUE)


## ----libaries, warning=FALSE, cache=TRUE, cache.lazy=FALSE, message=FALSE, warning=FALSE----
if (!require(tidyverse))  install.packages("tidyverse",  repos = "http://cran.us.r-project.org")
if (!require(hoopR))      install.packages("hoopR",      repos = "http://cran.us.r-project.org")
if (!require(data.table)) install.packages("data.table", repos = "http://cran.us.r-project.org")
if (!require(caret)) install.packages("caret", repos = "http://cran.us.r-project.org")
if (!require(formatR)) install.packages("formatR", repos = "http://cran.us.r-project.org")

library(tidyverse)
library(hoopR)
library(data.table)
library(caret)

## Create RMSE function
RMSE <- function(true_ratings, predicted_ratings){
  sqrt(mean((true_ratings - predicted_ratings)^2))
}


## ----load-seasons, warning=FALSE, cache=TRUE, cache.lazy=FALSE, message=FALSE----
# Each season is large. Adjust timeout time to allow slow connections 
options(timeout = 1200)

SEASONS <- 2002:2026

# Drop columns that we will not need
DROP_COLS <- c(
  "home_team_name_alt", "away_team_name_alt",
  "home_team_mascot",   "away_team_mascot",
  "wallclock",
  "lag_qtr", "lead_qtr", "lag_half", "lead_half",
  "lag_game_half", "lead_game_half",
  "period_display_value", "short_description"
)

# Pull one season at a time 
pull_season <- function(season, tries = 3) {
  for (i in seq_len(tries)) {
    out <- tryCatch(hoopR::load_nba_pbp(seasons = season), error = function(e) NULL)
    if (!is.null(out) && nrow(out) > 0) {
      out <- as.data.table(out)
      out[, intersect(DROP_COLS, names(out)) := NULL]
      message(sprintf("Season %d: %s plays", season, format(nrow(out), big.mark = ",")))
      return(out)
    }
    message(sprintf("Season %d: attempt %d failed, retrying...", season, i))
    Sys.sleep(5)
  }
  stop(sprintf("Season %d failed after %d attempts. Check your internet connection and re-run.", season, tries))
}

pbp_list <- lapply(SEASONS, pull_season)

# Use rbindlist because columns differ slightly over time
nba_pbp <- rbindlist(pbp_list, use.names = TRUE, fill = TRUE)
rm(pbp_list); invisible(gc())


## ----quick-look, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
##### Quick look #####
dim(nba_pbp)
glimpse(nba_pbp)

# Plays, games and field goal attempts (shots, excluding free throws) per season
nba_pbp %>%
  group_by(season) %>%
  summarise(
    n_plays = n(),
    n_games = n_distinct(game_id),
    n_fga   = sum(shooting_play & !grepl("Free Throw", type_text), na.rm = TRUE)
  ) %>%
  knitr::kable(
    col.names   = c("Season", "Plays", "Games", "Field goal attempts"),
    format.args = list(big.mark = ","),
    caption     = "Plays, games and field goal attempts by season"
  )


## ----data-calculations, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## Calculate shot distance from the coordinates
nba_pbp <- nba_pbp %>%
  mutate(
    shot_distance = round(sqrt((abs(coordinate_x) - 41.75)^2 + coordinate_y^2), 0) ## Round within nearest foot
  )

## Many player_ids are listed
  ## athlete_id_1 is the shooter, which is what we desire
  ## athlete_id_2 & athlete_id_3 are other players valuable for context, but not for this analysis (assisters, foulers)
nba_pbp <- nba_pbp %>%
  mutate(
    shooter_id = athlete_id_1, 
    shooter_name = athlete_name_1
  )

## Make an identifier for whether the shooter is playing at home stadium or away
nba_pbp <- nba_pbp %>%
  mutate(
    shooter_is_home = ifelse(team_id == home_team_id, 1, 0)
  ) %>%
  filter(
    !is.na(shooter_is_home)
  )


## ----data-filtering, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## Remove Free Throws and data issues
shots <- nba_pbp %>%
  filter(
    shooting_play == TRUE, ## Keep only shot attempts
    !grepl("Free Throw", type_text), ## Remove free throws, we want to predict shots in the flow of the game, not at dead balls
    !(type_text %in% c("Not Available", "No Shot (Default Shot)", "Double Personal Foul")), ## Remove other undesired shot types / data errors
  )
  
sort(unique(shots$type_text))
## We have 55 unique types of shots. These will be handled similarly to genres

## Remove NA values from time remaining in game
shots <- shots %>%
  filter(
    !is.na(end_game_seconds_remaining)
  )


## ----data-quality1, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## There are some shots that are not possible (or highly unlikely) at certain coordinates
  ## For example, 3 point attempts can not have a shot_distance of less than 22 ft and shots right next to the rim can not be Jump Shots

## The hoop is at coordinates (x = +/- 41.75 and y = 0)
shots <- shots %>%
  mutate(
    at_hoop_spot = abs(coordinate_x) == 41.75 & coordinate_y == 0,
    is_jumper = grepl("Jump Shot", type_text)
  )

shots %>%
  group_by(season) %>%
  summarise(pct_at_hoop_spot = mean(at_hoop_spot),
            jumpers_at_hoop  = sum(at_hoop_spot & is_jumper)) %>%
  ggplot(aes(season, pct_at_hoop_spot)) +
  geom_col() +
  geom_vline(xintercept = 2010.5, linetype = "dashed") +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Shots logged at the exact center of the hoop",
       subtitle = "Before 2011, about 1 in 4 shots was given this default location",
       x = "Season", y = "% of field goal attempts") +
  theme_minimal()


## ----data-quality2, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
shots <- shots %>%
  filter(season >= 2011)


## ----data-quality3, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
shots <- shots %>%
  filter(
    !(at_hoop_spot & is_jumper)
  )


## ----data-quality4, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
shots <- shots %>%
  mutate(
    is_corner = abs(coordinate_y) >= 22 & abs(coordinate_x) >= 33,
    is_three_geo = if_else(is_corner, TRUE, shot_distance >= 23.75),
    is_three = is_three_geo |
      grepl("three point", text, ignore.case = TRUE) |
      score_value == 3
  )

tibble_3_calculations <- shots %>%
  filter(
    season >= 2021, 
    !is.na(points_attempted),
    points_attempted != 0
  ) %>%
  mutate(
    is_three_guess = ifelse(is_three, 'guessed_3', 'guessed_not_3')
  ) %>%
  group_by(points_attempted, is_three_guess) %>%
  reframe(
    count = n()
  ) %>%
  pivot_wider(
    names_from = is_three_guess, 
    values_from = count
  )
tibble_3_calculations


## ----data-quality5, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## Calculate accuracy, sensitivity, specificity to see if we can have confidence in this as a solid 3-point identifier calculation
TP <- tibble_3_calculations$guessed_3[tibble_3_calculations$points_attempted == 3]
FN <- tibble_3_calculations$guessed_not_3[tibble_3_calculations$points_attempted == 3]
FP <- tibble_3_calculations$guessed_3[tibble_3_calculations$points_attempted == 2]
TN <- tibble_3_calculations$guessed_not_3[tibble_3_calculations$points_attempted == 2]

(TP + TN) / (TP + TN + FP + FN) 
# Accuracy = 0.9984
TP / (TP + FN)                   
# Sensitivity = 0.9979
TN / (TN + FP)
# Specificity = 0.9988


## ----data-quality6, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## Remove shots that are < 22 feet and marked as threes
shots <- shots %>%
  filter(
    !(is_three & shot_distance < 22)
  )

shot_attempts_by_player <- shots %>% 
  group_by(shooter_id) %>%
  reframe(
    shots_attempted = n()
  ) 

shot_attempts_by_player %>% 
  ggplot(aes(shots_attempted)) +
  geom_histogram(bins = 100) +
  scale_x_log10() +
  labs(
    title = "Number of Shot Attempts by Player",
    x = "Number of Shots"
  ) +
  theme_minimal()

shot_attempts_by_player <- shot_attempts_by_player %>%
  filter(
    shots_attempted >= 100
  )

shots <- shots %>%
  filter(
    shooter_id %in% shot_attempts_by_player$shooter_id
  )


## ----data-correlations1, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 1) Show Relationship between Player and if they scored on a shot
oneway.test(scoring_play ~ shooter_id, data = shots, var.equal = TRUE)


## ----data-correlations2, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 2) Show Relationship between time remaining in the game and if they scored on a shot
shots %>%
  group_by(end_game_seconds_remaining) %>% 
  reframe(
    shot_percentage = sum(scoring_play) / n()
  ) %>%
  ggplot(aes(x=end_game_seconds_remaining, y=shot_percentage)) +
  geom_smooth() +
  scale_y_continuous(labels = scales::label_percent()) +
  scale_x_reverse() + # Reverse the x axis so the start of the game is on the left
  labs(
    title = "Average Shot Made Percentage by Time Remaining in Game",
    y = "Shot Made Percentage",
    x = "Time Remaining in Game"
  ) +
  theme_minimal() +
  geom_vline(xintercept = c(720, 720*2, 720*3)) +
  annotate("text",
         x = c(2520, 1800, 1080, 360),
         y = Inf, vjust = 1.5,
         label = c("Q1", "Q2", "Q3", "Q4"),
         fontface = "bold", color = "grey30")


## ----data-correlations3, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 3) Show Relationship between home player v. away player and if they scored on a shot
oneway.test(scoring_play ~ shooter_is_home, data = shots, var.equal = TRUE)


## ----data-correlations4, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 4) Show Relationship between shot distance and if they scored on a shot
shots %>%
  group_by(shot_distance) %>% 
  reframe(
    shot_percentage = sum(scoring_play) / n()
  ) %>%
  ggplot(aes(x=shot_distance, y=shot_percentage)) +
  geom_smooth() +
  scale_y_continuous(labels = scales::label_percent()) +
  labs(
    title = "Average Shot Made Percentage by Distance from Hoop",
    y = "Shot Made Percentage",
    x = "Distance from Hoop (feet)"
  ) +
  theme_minimal() +
  geom_vline(xintercept = c(22, 23.75)) +
  annotate("text",
         x = c(22, 23.75), y = Inf,
         label = c("Corner 3 (22 ft)", "Arc 3 (23.75 ft)"),
         angle = 90, hjust = 1.1, vjust = c(-0.5, 1.5),
         size = 3, color = "grey30")


## ----data-correlations5, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 5) Show Relationship between type of shot (Jump Shot, Layup, Floater, etc.) and if they scored on a shot
oneway.test(scoring_play ~ type_text, data = shots, var.equal = TRUE)


## ----data-correlations6, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 6) Show Relationship between 3 pointer or not and if they scored on a shot
oneway.test(scoring_play ~ is_three, data = shots, var.equal = TRUE)


## ----data-correlations7, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 7) Show Relationship between time (season) and if they scored on a shot
shots %>%
  group_by(season) %>% 
  reframe(
    shot_percentage = sum(scoring_play) / n()
  ) %>%
  ggplot(aes(x=season, y=shot_percentage)) +
  geom_smooth() +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0.4, 0.5)) +
  labs(
    title = "Average Shot Made Percentage by Season",
    y = "Shot Made Percentage",
    x = "Season (Year)"
  ) +
  theme_minimal() 


## ----data-split, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
# Create edx and final_holdout_test sets like movielens

# Keep only the columns the models need. The full pbp table is huge, and
# carrying ~60 unused columns through every split wastes a lot of memory.
shots_model <- shots %>%
  as_tibble() %>%
  mutate(
    made = as.integer(scoring_play)
  ) %>%
  select(
    id,
    game_id,
    season,
    shooter_id,
    type_text,
    shooter_name,
    shot_distance,
    is_three,
    shooter_is_home,
    end_game_seconds_remaining,
    made
  )

rm(nba_pbp, shots); invisible(gc())    # free memory once the model table exists

# Final hold-out test set will be 10% of the shot data
set.seed(1, sample.kind = "Rounding")
test_index <- createDataPartition(y = factor(shots_model$made), times = 1, p = 0.1, list = FALSE)
edx  <- shots_model[-test_index, ]
temp <- shots_model[test_index, ]

# Make sure shooter_id and type_text in final hold-out test set are also in edx set
final_holdout_test <- temp %>%
  semi_join(edx, by = "shooter_id") %>%
  semi_join(edx, by = "type_text")

# Add rows removed from final hold-out test set back into edx set
removed <- anti_join(temp, final_holdout_test, by = "id")
edx <- bind_rows(edx, removed)

rm(test_index, temp, removed, shots_model)

##########################################################
# Split edx into train_set and test_set for model building

set.seed(1, sample.kind = "Rounding")
test_index <- createDataPartition(y = factor(edx$made), times = 1, p = 0.1, list = FALSE)
train_set <- edx[-test_index, ]
temp      <- edx[test_index, ]

test_set <- temp %>%
  semi_join(train_set, by = "shooter_id") %>%
  semi_join(train_set, by = "type_text")

removed   <- anti_join(temp, test_set, by = "id")
train_set <- bind_rows(train_set, removed)

rm(test_index, temp, removed)



## ----models-basic, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
mu <- mean(train_set$made)

naive_predicted_rankings <- test_set %>%
  mutate(pred = mu)
RMSE(naive_predicted_rankings$pred, naive_predicted_rankings$made)


## ----models-basic1, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 1) Get effect of home vs away
diff_by_home <- train_set %>%
  group_by(shooter_is_home) %>%
  reframe(
    b_home = mean(made - mu)
  )

h_predicted_rankings <- test_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  mutate(pred = mu + b_home)

RMSE(h_predicted_rankings$pred, h_predicted_rankings$made) 


## ----models-basic2, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 2) Get effect of shot type
diff_by_home_type <- train_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  group_by(type_text) %>%
  reframe(
    b_type = mean(made - mu - b_home)
  )

 ht_predicted_rankings <- test_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  mutate(pred = mu + b_home + b_type)

RMSE(ht_predicted_rankings$pred, ht_predicted_rankings$made) 


## ----models-basic3, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 3) Get effect of three or two point shot
diff_by_home_type_three <- train_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  group_by(is_three) %>%
  reframe(
    b_three = mean(made - mu - b_home - b_type)
  )

htt_predicted_rankings <- test_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  left_join(diff_by_home_type_three, by = 'is_three') %>%
  mutate(pred = mu + b_home + b_type + b_three) 

RMSE(htt_predicted_rankings$pred, htt_predicted_rankings$made) 


## ----models-basic4, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 4) Get effect of time remaining in game
time_data <- train_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  left_join(diff_by_home_type_three, by = 'is_three') %>%
  group_by(end_game_seconds_remaining) %>%
  reframe(
    residual_time = mean(made - mu - b_home - b_type - b_three)
  ) 

time_loess <- caret::train(
  residual_time ~ end_game_seconds_remaining,
  data = time_data, 
  method = 'gamLoess'
)

time_loess$bestTune

time_loess_final <- loess(residual_time ~ end_game_seconds_remaining,
                          data = time_data, 
                          span = time_loess$bestTune$span, 
                          degree = time_loess$bestTune$degree)


diff_by_home_type_three_time <- train_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  left_join(diff_by_home_type_three, by = 'is_three') %>%
  mutate(
    b_time = predict(time_loess_final, newdata = end_game_seconds_remaining),
    pred = mu + b_home + b_type + b_three + b_time
  )

httt_predicted_rankings <- test_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  left_join(diff_by_home_type_three, by = 'is_three') %>%
  mutate(
    b_time = predict(time_loess_final, newdata = end_game_seconds_remaining),
    pred = mu + b_home + b_type + b_three + b_time
  )

RMSE(httt_predicted_rankings$pred, httt_predicted_rankings$made) 


## ----models-basic5, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 5) Get effect of shot distance (rounded to the foot, treated like a category)
diff_by_home_type_three_time_distance <- train_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  left_join(diff_by_home_type_three, by = 'is_three') %>%
  mutate(b_time = predict(time_loess_final, newdata = end_game_seconds_remaining)) %>%
  group_by(shot_distance) %>%
  summarise(b_distance = mean(made - mu - b_home - b_type - b_three - b_time))


htttd_predicted_rankings <- test_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  left_join(diff_by_home_type_three, by = 'is_three') %>%
  left_join(diff_by_home_type_three_time_distance, by = 'shot_distance') %>%
  mutate(
    b_time = predict(time_loess_final, newdata = end_game_seconds_remaining),
    pred = mu + b_home + b_type + b_three + b_time + b_distance
  )

RMSE(htttd_predicted_rankings$pred, htttd_predicted_rankings$made) 


## ----models-basic6, warning=FALSE, cache=TRUE, cache.lazy=FALSE----
## 6) Get effect of shooter/player (desired)
diff_by_home_type_three_time_distance_shooter <- train_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  left_join(diff_by_home_type_three, by = 'is_three') %>%
  left_join(diff_by_home_type_three_time_distance, by = 'shot_distance') %>%
  mutate(
    b_time = predict(time_loess_final, newdata = end_game_seconds_remaining),
  ) %>%
  group_by(shooter_id) %>%
  reframe(
    b_shooter = mean(made - mu - b_home - b_type - b_three - b_time - b_distance),
  ) 

htttds_predicted_rankings <- test_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  left_join(diff_by_home_type_three, by = 'is_three') %>%
  left_join(diff_by_home_type_three_time_distance, by = 'shot_distance') %>%
  left_join(diff_by_home_type_three_time_distance_shooter, by = 'shooter_id') %>%
  mutate(
    b_time = predict(time_loess_final, newdata = end_game_seconds_remaining),
    pred = mu + b_home + b_type + b_three + b_time + b_distance + b_shooter
  )

RMSE(htttds_predicted_rankings$pred, htttds_predicted_rankings$made)


## ----rmse-floor, cache=TRUE, cache.lazy=FALSE----------
best_preds <- htttds_predicted_rankings   # swap in your final model's predictions

naive_rmse <- RMSE(rep(mu, nrow(test_set)), test_set$made)
naive_floor <- sqrt(mu * (1 - mu))

p <- pmin(pmax(best_preds$pred, 1e-15), 1 - 1e-15)
model_rmse  <- RMSE(p, best_preds$made)
model_floor <- sqrt(mean(p * (1 - p)))

# Share of the possible improvement (naive -> floor) the model captured
pct_captured <- (naive_rmse - model_rmse) / (naive_rmse - model_floor)

tibble(
  Quantity = c("Naive RMSE", "Naive floor: sqrt(mu(1-mu))",
               "Model RMSE", "Model floor: sqrt(mean(p(1-p)))",
               "Share of possible improvement captured"),
  Value = c(naive_rmse, naive_floor, model_rmse, model_floor, pct_captured)
) %>%
  knitr::kable(digits = 4)


## ----floor-plot, fig.height = 4, cache=TRUE, cache.lazy=FALSE----
tibble(pred = p) %>%
  ggplot(aes(pred)) +
  geom_histogram(aes(y = after_stat(density)), bins = 50,
                 fill = "grey80", color = "white") +
  stat_function(fun = function(x) x * (1 - x) * 4,
                color = "steelblue", linewidth = 1) +
  scale_x_continuous(labels = scales::percent) +
  scale_y_continuous(sec.axis = sec_axis(~ . / 4, name = "Per-shot error floor p(1 - p)")) +
  labs(title = "Most shots are close to coin flips",
       subtitle = "Bars: distribution of predicted make probabilities. Line: irreducible error at each probability",
       x = "Predicted make probability", y = "Density") +
  theme_minimal()


## ----best-shooters, fig.height = 4, cache=TRUE, cache.lazy=FALSE----
player_names <- edx %>% distinct(shooter_id, shooter_name)

diff_by_home_type_three_time_distance_shooter %>%
  inner_join(player_names, by = "shooter_id") %>%
  arrange(desc(b_shooter)) %>%
  head(10) %>%
  select(shooter_name, b_shooter) %>%
  knitr::kable(digits = 3, col.names = c("Player", "b_shooter"),
               caption = "Top 10 shooters, unregularized")


## ----best-shooters2, fig.height = 4, cache=TRUE, cache.lazy=FALSE----
## Let's regularize shooter by number of shots
alphas <- c(0, 10, 25, 50, 100, 200, 300, 500, 1000)

shooter_residuals <- train_set %>%
  left_join(diff_by_home, by = 'shooter_is_home') %>%
  left_join(diff_by_home_type, by = 'type_text') %>%
  left_join(diff_by_home_type_three, by = 'is_three') %>%
  left_join(diff_by_home_type_three_time_distance, by = 'shot_distance') %>%
  mutate(
    b_time = predict(time_loess_final, newdata = end_game_seconds_remaining),
  ) %>%
  mutate(resid = made - mu - b_home - b_type - b_three - b_time - b_distance) %>%
  group_by(shooter_id) %>%
  summarise(s = sum(resid), n = n())

alphas_results <- sapply(alphas, function(a) {
  b <- shooter_residuals %>% mutate(b_shooter = s / (n + a))
  p <- test_set %>% left_join(diff_by_home, by = 'shooter_is_home') %>%
    left_join(diff_by_home_type, by = 'type_text') %>%
    left_join(diff_by_home_type_three, by = 'is_three') %>%   
    left_join(diff_by_home_type_three_time_distance, by = 'shot_distance') %>%
    mutate(
      b_time = predict(time_loess_final, newdata = end_game_seconds_remaining)
    ) %>%         
    left_join(b, by = "shooter_id") %>%
    mutate(pred = mu + b_home + b_type + b_three + b_time + b_distance + b_shooter)
  RMSE(p$pred, p$made)
})
alphas[which.min(alphas_results)]


## ----best-shooters3, fig.height = 4, cache=TRUE, cache.lazy=FALSE----
a <- alphas[which.min(alphas_results)]

shooter_rankings_final <- shooter_residuals %>%
  mutate(b_shooter = s / (n + a))

shooter_rankings_final %>%
  inner_join(player_names, by = "shooter_id") %>%
  arrange(desc(b_shooter)) %>%
  head(15) %>%
  select(shooter_name, n, b_shooter) %>%
  knitr::kable(
    digits      = 3,
    col.names   = c("Player", "Shots (train)", "b_shooter"),
    format.args = list(big.mark = ","),
    caption     = paste0("Top 15 shooters since 2011, regularized (alpha = ", a, ")")
  )

