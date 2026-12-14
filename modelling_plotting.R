library(tidyverse)
library(rsample)
library(neuralnet)
library(mgcv)
library(knitr)
library(sportyR)

set.seed(351)

fg_data <- read_csv("created_csvs/cleaned_fg_data.csv")

model_data <- fg_data |>
  select(!c(year, kicker)) 

split <- initial_split(model_data, prop = 0.8)

train_data <- training(split)
test_data <- testing(split)

fg_logi <- glm(kick_result ~ ., data = train_data, family = binomial)
fg_gam <- gam(kick_result ~ s(kick_distance) + clutch + hashC + hashR + pff_grade + rain + wind, data = train_data, family = binomial)

fg_nn <- neuralnet(kick_result ~ kick_distance + clutch + hashC + hashR + pff_grade + rain + wind, data = train_data, hidden = 7, linear.output = FALSE, lifesign = 'full', stepmax = 1e6, threshold = 0.01)

glm_pred <- predict(fg_logi, newdata = test_data, type = "response")
glm_quad_pred <- predict(fg_logi_quad, newdata = test_data, type = "response")
gam_pred <- predict(fg_gam, newdata = test_data, type = "response")
nn_pred <- predict(fg_nn, newdata = test_data)

brier_score <- function(actual, predicted) {
  return(mean((predicted - actual)^2))
}

score_table <- tibble(
  model = c("Baseline", "Logistic Regression", "Logistic w/ Quadratic" , "GAM", "Neural Network"),
  brier_score = c(
    brier_score(test_data$kick_result, rep(mean(train_data$kick_result), nrow(test_data))),
    brier_score(test_data$kick_result, glm_pred),
    brier_score(test_data$kick_result, glm_quad_pred),
    brier_score(test_data$kick_result, gam_pred),
    brier_score(test_data$kick_result, nn_pred)
  )
)

# Select the logistic regression model
full_logi_model <- glm(kick_result ~ ., data = model_data, family = binomial)

summary(full_logi_model)$coefficients |>
  as.data.frame() |>
  select(Estimate, `Std. Error`, ) |>
  kable(caption = "Logistic Regression Coefficients", digits = 3)

#Table of change in log odds and predicted probability for a 1 unit change in kick distance and pff grade
table_change <- tibble(
  variable = c("kick_distance", "pff_grade"),
  change_in_log_odds = c(
    full_logi_model$coefficients["kick_distance"],
    full_logi_model$coefficients["pff_grade"]
  ),
  change_in_predicted_prob = c(
    plogis(full_logi_model$coefficients["kick_distance"]) - plogis(0),
    plogis(full_logi_model$coefficients["pff_grade"]) - plogis(0)
  )
)

get_plot_data <- function(newdata) {
  fg_distance_seq <- seq(20, 70)
  expanded_newdata <- expand.grid(
    kick_distance = fg_distance_seq,
    clutch = newdata$clutch[1],
    hashR = newdata$hashR[1],
    hashC = newdata$hashC[1],
    pff_grade = newdata$pff_grade[1],
    rain = newdata$rain[1],
    wind = newdata$wind[1]
  )
  fg_prob <- predict(full_logi_model, newdata = expanded_newdata, type = "response")
  
  return(tibble(kick_distance = fg_distance_seq, predicted_prob = fg_prob))
}

plot_fg_prob <- function(newdata) {
  plot_data <- get_plot_data(newdata)
  
  ggplot(plot_data, aes(x = kick_distance, y = predicted_prob)) +
    geom_line(color = "blue") +
    #vertical lines for 0.25, 0.5, 0.75 probability
    geom_vline(xintercept = plot_data$kick_distance[which.min(abs(plot_data$predicted_prob - 0.5))], linetype = "dashed", color = "red") +
    geom_vline(xintercept = plot_data$kick_distance[which.min(abs(plot_data$predicted_prob - 0.75))], linetype = "dashed", color = "yellow3") +
    geom_vline(xintercept = plot_data$kick_distance[which.min(abs(plot_data$predicted_prob - 0.9))], linetype = "dashed", color = "green3") +
    #labels for the vertical lines
    annotate("text", x = plot_data$kick_distance[which.min(abs(plot_data$predicted_prob - 0.5))], y = 0.05, label = "0.5", color = "red", angle = 90, vjust = -0.5) +
    annotate("text", x = plot_data$kick_distance[which.min(abs(plot_data$predicted_prob - 0.75))], y = 0.05, label = "0.75", color = "yellow3", angle = 90, vjust = -0.5) +
    annotate("text", x = plot_data$kick_distance[which.min(abs(plot_data$predicted_prob - 0.9))], y = 0.05, label = "0.9", color = "green3", angle = 90, vjust = -0.5) +
    #fix y axis to be between 0 and 1
    scale_y_continuous(limits = c(0, 1)) +
    #x axis labels to be every 10 yards
    scale_x_continuous(breaks = seq(20, 70, by = 10)) +
    labs(title = "Predicted Probability of made Field Goal",
         x = "Kick Distance (yards)",
         y = "Predicted Probability",
         caption = "Data via PFF") +
    theme_minimal()
}

median_kicker_c_hash <- tibble(
  clutch = 0,
  hashR = 0,
  hashC = 1,
  pff_grade = 0,
  rain = 0,
  wind = 0
)

plot_fg_prob(median_kicker_c_hash)

good_kicker_c_hash <- tibble(
  clutch = 0,
  hashR = 0,
  hashC = 1,
  pff_grade = 10,
  rain = 0,
  wind = 0
)

plot_fg_prob(good_kicker_c_hash)

##CSU's kicker has a cumulative pff grade of 2, (off a small sample)
CSU_kicker_c_hash <- tibble(
  clutch = 0,
  hashR = 0,
  hashC = 1,
  pff_grade = 2,
  rain = 0,
  wind = 0
)

plot_fg_prob(CSU_kicker_c_hash)

bad_kicker_c_hash <- tibble(
  clutch = 0,
  hashR = 0,
  hashC = 1,
  pff_grade = -5,
  rain = 0,
  wind = 0
)

plot_fg_prob(bad_kicker_c_hash)

write_csv(model_data, "created_csvs/model_data_logistic.csv")
