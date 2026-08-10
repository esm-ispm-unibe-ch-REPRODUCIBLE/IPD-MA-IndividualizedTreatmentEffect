covariate_names <- paste0("x_", 1:8)

params_df_r_learner <- expand.grid(
  max_depth = 4:6,
  eta = c(0.1, 0.01, 0.001),
  nrounds = c(100, 500, 1000)
)

# R-learner

xgb_r_learner.fit <- xgb_r_learner_train(data = sample_train.df,
										 covariate_names = covariate_names, 
										 outcome = "y",
										 treatment = "treatment",
										 params_df = params_df_r_learner,
										 prop_score = prop_score)

predict.xgb_r_learner(newX, obj.first.stage = xgb_r_learner.fit, second_stage)


xgb_r_learner_train <- function(data, covariate_names, 
								outcome, 
								treatment,
								params_df,
								prop_score){
	nstudies <- length(data)
	xgb_r_learner_models <- vector("list", length = nstudies)
	for(i in 1:nstudies){
		data_train <- data[[l]]
		xgb_r_learner_models[[l]] <- xgb_r_learner(data = data_train, prop_score = prop_score[[l]], 
							 covariate_names = covariate_names, outcome = outcome, 
							 treatment = treatment)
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

predict.xgb_r_learner <- function(obj.first.stage, 
					              newX,
                                  second_stage = "BS",
                                  N_boot = 100){  

    predictions <- matrix(nrow = nrow(newX), ncol = obj.first.stage$nstudies)
  	variance <- matrix(nrow = nrow(newX), ncol = obj.first.stage$nstudies) 
  
  for(l in seq_len(obj.first.stage$nstudies)){
    predictions[, l] <- predict_xgb_r_learner(model = obj.first.stage$models[[l]], 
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
        variance[, l] <- xgb_r_learner_bootstrap_variance(
            obj.lth_study = obj.first.stage[[l]],
            N_boot = N_boot,
            newX = newX
          )        
      } else {
        stop("second_stage must be either 'OLS+IV' or 'BS'")
      }
  }

  weights <- 1 / variance
  pooled_predictions <- rowSums(predictions * weights) / rowSums(weights)

  return(pooled_predictions)
} 



xgb_r_learner_bootstrap_variance <- function(obj.lth_study, # Original training data
			                                 newX, # New covariates
			                                 N_boot, # Numbers of bootstrap iteration){
	bootstrap_preds <- matrix(nrow = nrow(newX),
	 						  ncol = N_boot)
      for(m in 1:N_boot){
        bs_data <- get_bootstrap_sample(X = obj.lth_study$data[[l]])

        mod.bs <- xgb_r_learner_bootstrap(data = bs_data, 
                                          prop_score = prop_score,
                                          obj = mod)
        
        bootstrap_preds[, m] <- predict_xgb_r_learner(obj = mod.bs, 
                                                      newx = newX)
      }

     return(rowVars(bootstrap_preds))
}

