# Basic function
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

xgb_x_learner <- function(data, 
                          covariate_names, 
                          outcome, 
                          treatment, 
                          parameters_data_frame){
  # treated
  index.trt <- which(data[[treatment]] == 1)
  x1 <- as.matrix(data[index.trt, covariate_names])
  y1 <- data[index.trt, ][[y]]
  d1 <- xgb.DMatrix(data  = x1, label = y1)
  xgb.parameters_1 <- xgb_cross_validation(xgb.data = d1, 
                                           parameters = parameters_data_frame)
  xgb.1 <- xgb.train(data = d1, 
                     params = xgb.parameters_1$best_params,
                     nrounds = xgb.parameters_1$best_nrounds)
  
  # control
  x0 <- as.matrix(data[-index.trt, covariate_names])
  y0 <- data[-index.trt, ][[outcome]]
  d0 <- xgb.DMatrix(data  = x0, 
                    label = y0)
  xgb.parameters_0 <- xgb_cross_validation(xgb.data = d0, 
                                           parameters = parameters_data_frame)
  xgb.0 <- xgb.train(data = d0, 
                     params = xgb.parameters_0$best_params,
                     nrounds = xgb.parameters_0$best_nrounds)
  
  # predictions per ITE
  m1 <- predict(xgb.1, 
                newdata = d0)
  m0 <- predict(xgb.0, 
                newdata = d1)
  
  # Observed ITE	
  data.D1 <- cbind(data[index.trt, ], m0) %>%
               mutate(tau = y - m0)
  D1.data <- xgb.DMatrix(data  = x1, 
                         label = data.D1$tau)

  data.D0 <- cbind(data[-index.trt, ], m1) %>%
                mutate(tau = m1 - y)
  D0.data <- xgb.DMatrix(data  = x0, 
                         label = data.D0$tau)		
  
  
  D1.cv <- xgb_cross_validation(xgb.data = D1.data, 
                                parameters = parameters_data_frame)
  D1 <- xgb.train(data = D1.data, 
                  params = D1.cv$best_params,
                  nrounds = D1.cv$best_nrounds)
  
  D0.cv <- xgb_cross_validation(xgb.data = D0.data, 
                                parameters = parameters_data_frame)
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

xgb_x_learner_bootstrap <- function(data, 
                                    obj,
                                    treatment,
                                    outcome,
                                    covariate_names){
  # treated
  index.trt <- which(data[[treatment]] == 1)
  x1 <- as.matrix(data[index.trt, covariate_names])
  y1 <- data[index.trt, ][[outcome]]
  d1 <- xgb.DMatrix(data  = x1, 
                    label = y1)
  xgb.1 <- xgb.train(data = d1, 
                     params = obj$best.params.y1$best_params,
                     nrounds = obj$best.params.y1$best_nrounds)
  
  # control
  x0 <- as.matrix(data[-index.trt, covariate_names])
  y0 <- data[-index.trt, ][[outcome]]
  d0 <- xgb.DMatrix(data  = x0, 
                    label = y0)
  
  xgb.0 <- xgb.train(data = d0, 
                     params = obj$best.params.y0$best_params,
                     nrounds = obj$best.params.y0$best_nrounds)
  
  # predictions per ITE
  m1 <- predict(xgb.1, 
                newdata = d0)
  m0 <- predict(xgb.0, 
                newdata = d1)
  
  # Observed ITE	
  data.D1 <- cbind(data[index.trt, ], m0) %>%
              mutate(tau = y - m0)
  D1.data <- xgb.DMatrix(data  = x1, 
                         label = data.D1$tau)

  data.D0 <- cbind(data[-index.trt, ], m1) %>%
              mutate(tau = m1 - y)
  D0.data <- xgb.DMatrix(data  = x0, 
                         label = data.D0$tau)		
  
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

# Functions for IPD-MA

xgb_x_learner_train <- function(data, 
                                covariate_names, 
                                outcome, 
                                treatment,
                                params_df){
  nstudies <- length(data)
  xgb_x_learner_models <- vector("list", length = nstudies)
  for(l in 1:nstudies){
    data_train <- data[[l]]
    xgb_x_learner_models[[l]] <- xgb_x_learner(data = data_train, 
                                               covariate_names = covariate_names, 
                                               outcome = outcome, 
                                               treatment = treatment,
                                               parameters_data_frame = params_df)
  }

  to_return <- list(data = data,
                    nstudies = nstudies,
                    models = xgb_x_learner_models,
                    covariate_names = covariate_names,
                    outcome = outcome,
                    treatment = treatment)
  return(to_return)
}

xgb_x_learner_bootstrap_variance <- function(data, # Training data
                                             model,
                                             treatment,
                                             outcome,
                                             covariate_names,
                                             newX, # New covariates
                                             prop_score_new,
                                             N_boot # Numbers of bootstrap iteration){
      bootstrap_preds <- matrix(nrow = nrow(newX),
                                ncol = N_boot)

      for(m in 1:N_boot){
        index.bs <- get_bootstrap_sample(data)

        mod.bs <- xgb_x_learner_bootstrap(data = bs_data, 
                                          obj = model,
                                          treatment = treatment,
                                          outcome = outcome,
                                          covariate_names = covariate_names)
        
        bootstrap_preds[, m] <- predict_xgb_x_learner(obj = mod.bs, 
                                                      newx = newX,
                                                      prop_score = prop_score_new)
      }

     return(rowVars(bootstrap_preds))
}


predict.xgb_x_learner <- function(obj.first.stage, 
                                  newX,
                                  new_propensity_score,
                                  second_stage = "BS",
                                  N_boot = 100){  

    predictions <- matrix(nrow = nrow(newX), ncol = obj.first.stage$nstudies)
    variance <- matrix(nrow = nrow(newX), ncol = obj.first.stage$nstudies) 
  
  for(l in seq_len(obj.first.stage$nstudies)){
    predictions[, l] <- predict_xgb_x_learner(model = obj.first.stage$models[[l]], 
                                              newX = newX)
    model_formula <- paste0(obj.first.stage$outcome, " ~ ", obj.first.stage$treatment, " * (",
                              paste(obj.first.stage$covariates_names, collapse = "+"), ")")

    if(second_stage == "OLS+IV"){
      variance[, l] <- get_linear_model_variance(
            data_train = obj.first.stage$data[[l]],
            newX = newX,
            model_formula = model_formula
          )
    } else if(second_stage == "BS"){
        variance[, l] <- xgb_x_learner_bootstrap_variance(
            data = obj.first.stage$data[[l]],
            model = obj.first.stage$models[[l]],
            treatment = obj.first.stage$treatment,
            outcome = obj.first.stage$outcome,
            covariate_names = obj.first.stage$covariates_names,
            newX = newX,
            prop_score_new = new_propensity_score, 
            N_boot = N_boot
            
          )        
      } else {
        stop("second_stage must be either 'OLS+IV' or 'BS'")
      }
  }

  weights <- 1 / variance
  pooled_predictions <- rowSums(predictions * weights) / rowSums(weights)

  return(pooled_predictions)
}