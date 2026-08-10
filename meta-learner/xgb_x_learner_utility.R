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

xgb_x_learner <- function(data){
  # treated
  index.trt <- which(data$treatment == 1)
  x1 <- as.matrix(data[index.trt, ] %>% select(starts_with("x")))
  y1 <- data[index.trt, ]$y
  d1 <- xgb.DMatrix(data  = x1, label = y1)
  xgb.parameters_1 <- xgb_cross_validation(xgb.data = d1, 
                                           parameters = params_df_r_learner)
  xgb.1 <- xgb.train(data = d1, 
                     params = xgb.parameters_1$best_params,
                     nrounds = xgb.parameters_1$best_nrounds)
  
  # control
  x0 <- as.matrix(data[-index.trt, ]%>% select(starts_with("x")))
  y0 <- data[-index.trt, ]$y
  d0 <- xgb.DMatrix(data  = x0, label = y0)
  xgb.parameters_0 <- xgb_cross_validation(xgb.data = d0, 
                                           parameters = params_df_r_learner)
  xgb.0 <- xgb.train(data = d0, 
                     params = xgb.parameters_0$best_params,
                     nrounds = xgb.parameters_0$best_nrounds)
  
  # predictions per ITE
  m1 <- predict(xgb.1, newdata = d0)
  m0 <- predict(xgb.0, newdata = d1)
  
  # Observed ITE	
  data.D1 <- cbind(data[index.trt, ], m0) %>%
    mutate(tau = y - m0)
  D1.data <- xgb.DMatrix(data  = x1, label = data.D1$tau)
  data.D0 <- cbind(data[-index.trt, ], m1) %>%
    mutate(tau = m1 - y)
  D0.data <- xgb.DMatrix(data  = x0, label = data.D0$tau)		
  
  
  D1.cv <- xgb_cross_validation(xgb.data = D1.data, 
                                parameters = params_df_r_learner)
  D1 <- xgb.train(data = D1.data, 
                  params = D1.cv$best_params,
                  nrounds = D1.cv$best_nrounds)
  
  D0.cv <- xgb_cross_validation(xgb.data = D0.data, 
                                parameters = params_df_r_learner)
  D0 <- xgb.train(data = D0.data, 
                  params = D0.cv$best_params,
                  nrounds = D0.cv$best_nrounds)
  
  to_return <- list(D1.mod = D1, 
                    D0.mod = D0,
                    best.params.y1 = xgb.parameters_1,
                    best.params.y0 = xgb.parameters_0,
                    best.params.D1 = D1.cv,
                    best.params.D0 = D0.cv)
  
  return(to_return)		
}

xgb_x_learner_bootstrap <- function(data, obj){
  # treated
  index.trt <- which(data$treatment == 1)
  x1 <- as.matrix(data[index.trt, ] %>% select(starts_with("x")))
  y1 <- data[index.trt, ]$y
  d1 <- xgb.DMatrix(data  = x1, label = y1)
  xgb.1 <- xgb.train(data = d1, 
                     params = obj$best.params.y1$best_params,
                     nrounds = obj$best.params.y1$best_nrounds)
  
  # control
  x0 <- as.matrix(data[-index.trt, ]%>% select(starts_with("x")))
  y0 <- data[-index.trt, ]$y
  d0 <- xgb.DMatrix(data  = x0, label = y0)
  
  xgb.0 <- xgb.train(data = d0, 
                     params = obj$best.params.y0$best_params,
                     nrounds = obj$best.params.y0$best_nrounds)
  
  # predictions per ITE
  m1 <- predict(xgb.1, newdata = d0)
  m0 <- predict(xgb.0, newdata = d1)
  
  # Observed ITE	
  data.D1 <- cbind(data[index.trt, ], m0) %>%
    mutate(tau = y - m0)
  D1.data <- xgb.DMatrix(data  = x1, label = data.D1$tau)
  data.D0 <- cbind(data[-index.trt, ], m1) %>%
    mutate(tau = m1 - y)
  D0.data <- xgb.DMatrix(data  = x0, label = data.D0$tau)		
  
  D1 <- xgb.train(data = D1.data, 
                  params = obj$best.params.D1$best_params,
                  nrounds = obj$best.params.D1$best_nrounds)
  
  D0 <- xgb.train(data = D0.data, 
                  params = obj$best.params.D0$best_params,
                  nrounds = obj$best.params.D0$best_nrounds)
  
  to_return <- list(D1.mod = D1, 
                    D0.mod = D0)
  
  return(to_return)		
}


predict_xgb_x_learner <- function(obj, newx, prop_score){
  test_data <- xgb.DMatrix(data = newx)
  tau1 <- predict(obj$D1.mod, newdata = test_data)
  tau0 <- predict(obj$D0.mod, newdata = test_data)
  
  return(prop_score * tau0 + (1-prop_score) * tau1) 
}

