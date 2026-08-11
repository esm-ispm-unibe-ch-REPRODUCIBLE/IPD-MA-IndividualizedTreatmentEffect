covariate_names <- paste0("x_", 1:8)

params_meta_learner <- expand.grid(
  max_depth = 4:6,
  eta = c(0.1, 0.01, 0.001),
  nrounds = c(100, 500, 1000)
)

# X-learner
# propensity score has to be given as input: 
# for RCTs can be the randomization probability, but for non randomized studies propensity score has to be provided
library(matrixStats)
library(xgboost)

xgb_r_learner.fit <- xgb_x_learner_train(data = sample_train.df,
										 										 covariate_names = covariate_names, 
										                     outcome = "y",
										                     treatment = "treatment",
										                     params_df = params_meta_learner)

r_learner_prediction_bootstrap <- predict.xgb_r_learner(newX = sample_test.df[, covariate_names], 
																							obj.first.stage = xgb_r_learner.fit, second_stage = "BS")

r_learner_rediction_ols_iv <- predict.xgb_r_learner(newX = sample_test.df[, covariate_names], 
																							obj.first.stage = xgb_r_learner.fit, second_stage = "OLS+IV")


# R-learner
# propensity score has to be given as input: 
# for RCTs can be the randomization probability, but for non randomized studies propensity score has to be provided
library(matrixStats)
library(xgboost)

xgb_x_learner.fit <- xgb_r_learner_train(data = sample_train.df,
										                     covariate_names = covariate_names, 
										                     outcome = "y",
										                     treatment = "treatment",
										                     params_df = params_meta_learner)

x_learner_prediction_bootstrap <- predict.xgb_x_learner(newX = sample_test.df[, covariate_names], 
																												obj.first.stage = xgb_x_learner.fit, 
																												second_stage = "BS")

x_learner_prediction_ols_iv <- predict.xgb_x_learner(newX = sample_test.df[, covariate_names], 
																										 obj.first.stage = xgb_r_learner.fit, 
																										 second_stage = "OLS+IV")


 


