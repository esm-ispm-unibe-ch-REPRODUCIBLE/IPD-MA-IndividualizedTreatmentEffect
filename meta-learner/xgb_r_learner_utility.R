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

xgb_r_learner <- function(data, 
                          prop_score, 
                          covariate_names, 
                          outcome, 
                          treatment, 
                          parameters_data_frame){
  x <- as.matrix(data[, covariate_names])
  y <- data[[outcome]]
  d <- xgb.DMatrix(data = x,
                   label = y)
  m <- numeric(length = length(y))
  
  xgb.parameters <- xgb_cross_validation(xgb.data = d, 
                                         parameters = parameters_data_frame)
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
                                     parameters = parameters_data_frame)
  
  tau_fit <- xgb.train(data = d.weights,
                       params = tau_fit.cv$best_params,
                       nrounds = tau_fit.cv$best_nrounds)
  
  to_return <- list(params.y = xgb.parameters,
                    tau_fit = tau_fit,
                    params.tau = tau_fit.cv)
  return(to_return)
}


xgb_r_learner_bootstrap <- function(data, 
                                    prop_score,
                                    obj,
                                    treatment,
                                    outcome,
                                    covariate_names){
  x <- as.matrix(data[, covariate_names])
  y <- data[[outcome]]
  m <- numeric(length = length(y))

  set.seed(length(y)+1)
  index.cross_fitting <- sample(1:nrow(data), 
                                nrow(data) / 2, 
                                replace = F)
  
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
  trt_tilde <- data[[treatment]] - prop_score
  
  pseudo_outcome <- y_tilde / trt_tilde
  weights <- trt_tilde ^ 2
  
  d.weights <- xgb.DMatrix(data = x, 
                           label = pseudo_outcome, 
                           weight = weights)
  
  tau_fit <- xgb.train(data = d.weights,
                       params = obj$params.tau$best_params,
                       nrounds = obj$params.tau$best_nrounds)
  
  to_return <- list(tau_fit = tau_fit)
  return(to_return)
}


predict_xgb_r_learner <- function(obj, 
                                  newx){
  test_data <- xgb.DMatrix(data = newx)
  tau <- predict(obj$tau_fit, 
                 newdata = test_data)
  
  return(tau)
}

# Functions on IPD-MA

xgb_r_learner_train <- function(data, 
                                covariate_names, 
                                outcome, 
                                treatment,
                                params_df,
                                prop_score){
  nstudies <- length(data)
  xgb_r_learner_models <- vector("list", length = nstudies)
  for(l in 1:nstudies){
    xgb_r_learner_models[[l]] <- xgb_r_learner(data = data[[l]], 
                                               prop_score = prop_score[[l]], 
                                               covariate_names = covariate_names, 
                                               outcome = outcome, 
                                               treatment = treatment,
                                               parameters_data_frame = params_df)
  }

  to_return <- list(data = data,
                    prop_score = prop_score, 
                    nstudies = nstudies,
                    models = xgb_r_learner_models,
                    covariate_names = covariate_names,
                    outcome = outcome,
                    treatment = treatment)
  return(to_return)
}



xgb_r_learner_bootstrap_variance <- function(data, # Training data
                                             prop_score, # propensity score in training data
                                             model,
                                             treatment,
                                             outcome,
                                             covariate_names,                                              
                                             newX, # New covariates
                                             N_boot # Numbers of bootstrap iteration){
  bootstrap_preds <- matrix(nrow = nrow(newX),
                            ncol = N_boot)
      for(m in 1:N_boot){
        index.bs <- sample(1:nrow(data), 
                           nrow(data), 
                           replace = T)
        bs_data <- data[index.bs, ]
        bs_prop_score <- prop_score[index.bs]

        mod.bs <- xgb_r_learner_bootstrap(data = bs_data, 
                                          prop_score = bs_prop_score,
                                          obj = model,
                                          treatment = treatment,
                                          outcome = outcome,
                                          covariate_names = covariate_names)
        
        bootstrap_preds[, m] <- predict_xgb_r_learner(obj = mod.bs, 
                                                      newx = newX)
      }

     return(rowVars(bootstrap_preds))
}


predict.xgb_r_learner <- function(obj.first.stage, 
                                  newX,
                                  second_stage = "BS",
                                  N_boot = 100){  

  predictions <- matrix(nrow = nrow(newX), 
                        ncol = obj.first.stage$nstudies)
  variance <- matrix(nrow = nrow(newX), 
                     ncol = obj.first.stage$nstudies) 
  
  for(l in seq_len(obj.first.stage$nstudies)){
    predictions[, l] <- predict_xgb_r_learner(model = obj.first.stage$models[[l]], 
                                              newX = newX)

    model_formula <- paste0(obj.first.stage$outcome, " ~ ", obj.first.stage$treatment, " * (",
                              paste(obj.first.stage$covariates_names, collapse = "+"), ")")

    if(second_stage == "OLS+IV"){
      variance[, l] <- get_linear_model_variance(data_train = obj.first.stage$data[[l]],
                                                 newX = newX,
                                                 model_formula = model_formula
          )
    } else if(second_stage == "BS"){
        variance[, l] <- xgb_r_learner_bootstrap_variance(data = obj.first.stage$data[[l]],
                                                          prop_score = obj.first.stage$prop_score[[l]],
                                                          model = obj.first.stage$models[[l]],
                                                          treatment = obj.first.stage$treatment,
                                                          outcome = obj.first.stage$outcome,
                                                          covariate_names = obj.first.stage$covariates_names,
                                                          newX = newX,
                                                          N_boot = N_boot)        
      } else {
        stop("second_stage must be either 'OLS+IV' or 'BS'")
      }
  }

  weights <- 1 / variance
  pooled_predictions <- rowSums(predictions * weights) / rowSums(weights)

  return(pooled_predictions)
}




