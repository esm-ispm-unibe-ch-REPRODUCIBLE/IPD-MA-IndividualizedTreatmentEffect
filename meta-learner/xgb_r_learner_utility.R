params_df_r_learner <- expand.grid(
  max_depth = 4:6,
  eta = c(0.1, 0.01, 0.001),
  nrounds = c(100, 500, 1000)
)

xgb_cross_validation <- function(xgb.data, parameters){
  performances <- numeric(length = nrow(parameters))
  cv.nrounds <- numeric(length = nrow(parameters))
  
  # devo aggiugnere un check sui parametri
  for(i in 1:nrow(parameters)){
    params <- xgb.params(objective = "reg:squarederror", 
                         eval_metric = "rmse",
                         max_depth = parameters$max_depth[i], 
                         eta = parameters$eta[i],
                         colsample_bytree = 1, 
                         min_child_weight = 1, 
                         subsample = 1)
    
    cv <- xgb.cv(params = params, data = xgb.data, 
                 nrounds = parameters$nrounds[i], nfold = 10,
                 early_stopping_rounds = 20, verbose = 0
    )
    performances[i] <- min(cv$evaluation_log$test_rmse_mean)
    cv.nrounds[i] <- which.min(cv$evaluation_log$test_rmse_mean)
  }
  
  best_row <- parameters[which.min(performances), ]
  
  to_return <- list(best_nrounds = cv.nrounds[which.min(performances)],
                    best_params = xgb.params(objective = "reg:squarederror",
                                             eval_metric = "rmse", max_depth = best_row$max_depth,
                                             eta = best_row$eta, colsample_bytree = 1,
                                             min_child_weight = 1, subsample = 1))
  
  return(to_return)
}

xgb_r_learner <- function(data, prop_score){
  x <- as.matrix(data %>% select(starts_with("x")))
  y <- data$y
  d <- xgb.DMatrix(data = x,
                   label = y)
  m <- numeric(length = length(y))
  
  xgb.parameters <- xgb_cross_validation(xgb.data = d, 
                                         parameters = params_df_r_learner)
  set.seed(length(y)+1)
  index.cross_fitting <- sample(1:nrow(data), nrow(data) / 2, replace = F)
  
  d1 <- xgb.DMatrix(data = x[index.cross_fitting, ],
                    label = y[index.cross_fitting])
  xgb.mod1 <- xgb.train(data = d1, 
                       params = xgb.parameters$best_params,
                       nrounds = xgb.parameters$best_nrounds)
  
  d2 <- xgb.DMatrix(data = x[-index.cross_fitting, ],
                    label = y[-index.cross_fitting])
  xgb.mod2 <- xgb.train(data = d2, 
                        params = xgb.parameters$best_params,
                        nrounds = xgb.parameters$best_nrounds)
  
  
  m[index.cross_fitting] <- predict(xgb.mod2, newdata = d1)
  m[-index.cross_fitting] <- predict(xgb.mod1, newdata = d2)
  
  y_tilde <- y - m
  trt_tilde <- data$treatment - prop_score
  
  pseudo_outcome <- y_tilde / trt_tilde
  weights <- trt_tilde ^ 2
  
  d.weights <- xgb.DMatrix(data = x, label = pseudo_outcome, weight = weights)
  
  tau_fit.cv <- xgb_cross_validation(xgb.data = d.weights, 
                                     parameters = params_df_r_learner)
  
  tau_fit <- xgb.train(data = d.weights,
                       params = tau_fit.cv$best_params,
                       nrounds = tau_fit.cv$best_nrounds)
  
  to_return <- list(params.y = xgb.parameters,
                    tau_fit = tau_fit,
                    params.tau = tau_fit.cv)
  return(to_return)
}


xgb_r_learner_bootstrap <- function(data, prop_score,
                                    obj){
  x <- as.matrix(data %>% select(starts_with("x")))
  y <- data$y
  m <- numeric(length = length(y))

  set.seed(length(y)+1)
  index.cross_fitting <- sample(1:nrow(data), nrow(data) / 2, replace = F)
  
  d1 <- xgb.DMatrix(data = x[index.cross_fitting, ],
                    label = y[index.cross_fitting])
  xgb.mod1 <- xgb.train(data = d1, 
                        params = obj$params.y$best_params,
                        nrounds = obj$params.y$best_nrounds)
  
  d2 <- xgb.DMatrix(data = x[-index.cross_fitting, ],
                    label = y[-index.cross_fitting])
  xgb.mod2 <- xgb.train(data = d2, 
                        params = obj$params.y$best_params,
                        nrounds = obj$params.y$best_nrounds)
  
  
  m[index.cross_fitting] <- predict(xgb.mod2, newdata = d1)
  m[-index.cross_fitting] <- predict(xgb.mod1, newdata = d2)
  
  y_tilde <- y - m
  trt_tilde <- data$treatment - prop_score
  
  pseudo_outcome <- y_tilde / trt_tilde
  weights <- trt_tilde ^ 2
  
  d.weights <- xgb.DMatrix(data = x, label = pseudo_outcome, weight = weights)
  
  tau_fit <- xgb.train(data = d.weights,
                       params = obj$params.tau$best_params,
                       nrounds = obj$params.tau$best_nrounds)
  
  to_return <- list(tau_fit = tau_fit)
  return(to_return)
}


predict_xgb_r_learner <- function(obj, newx){
  test_data <- xgb.DMatrix(data = newx)
  tau <- predict(obj$tau_fit, newdata = test_data)
  
  return(tau)
}
