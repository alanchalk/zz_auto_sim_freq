
dirRoot <- getwd()
dirRData <- file.path(dirRoot, 'RData') 
library(data.table)
library(MASS)
library(glmnet)
library(ggplot2)
devtools::load_all('/Users/axc/Dropbox/R/RPackages/mlslib')


n <- 1000000
dt_all <- data.table(unique_id = 1:n)

intercept_freq <- 0.01
dt_all[, gt_intercept_freq := intercept_freq]
rm(intercept_freq)

set.seed(2023)  
p <- 20

# covariance matrix
# each feature has a standard deviation of 1 and 
# is NOT correlated other features
sigma <- matrix(0, nrow = p, ncol = p)
diag(sigma) <- 1  # Set the diagonal to 1 (variance of each feature)
mat_features <- mvrnorm(n, mu = rep(0, p), Sigma = sigma)

# Convert to a data frame
dt_features <- as.data.table(mat_features)
rm(mat_features)

colnames(dt_features) <- paste0('noncor_', 1:p)

# create ground truth - which is that the first 5 cor_ variables have a coefficient
dt_features_gt <- copy(dt_features)
colnames(dt_features_gt) <- paste0('gt_noncor_', 1:p)
dt_features_gt[, 5:p] <- 1
dt_features_gt[, paste0('gt_noncor_', 1:5) := lapply(.SD, function(x) exp(x * 0.3)), 
               .SDcols = paste0("gt_noncor_", 1:5)]

dt_all <- cbind(dt_all, dt_features, dt_features_gt)
rm(dt_features, dt_features_gt)

gt_cols_freq <- grep('gt_', colnames(dt_all), value = TRUE)
dt_all[, gt_freq := Reduce('*', .SD), .SDcols = gt_cols_freq]
rm(gt_cols_freq)

set.seed(2026)
dt_all[, nu_cl := rpois(n, gt_freq)]

fmla_ <- as.formula(paste("nu_cl ~", paste0("noncor_", 1:20, collapse = " + ")))

X_all <- model.matrix(fmla_,
                      data = dt_all)

idx_train <- 1:100000
dt_all[, fold := 99]
set.seed(2025)
dt_all[idx_train, fold := sample(1:10, 100000, replace = TRUE)]
table(dt_all$fold)

glmnet_1 <- cv.glmnet(x = X_all[idx_train,],
                      y = dt_all[idx_train, nu_cl],
                      foldid = dt_all[idx_train, fold],
                      alpha = 0.99)

plot(glmnet_1)

lambda_seq <- glmnet_1$lambda
lambda_1se <- glmnet_1$lambda.1se
lambda_min <- glmnet_1$lambda.min
lambda_use <- lambda_min

fit_preval_ac <- matrix(NA, 
                        nrow = length(idx_train), 
                        ncol= length(lambda_seq))


lst_results <- list()

for (fold_this in 1:10){ # fold_this = 1
  
  print(paste0('fold: ', fold_this))
  
  folds_train <- setdiff(1:10, fold_this)
  idx_train_this <- which((dt_all$fold %in% folds_train))
  idx_val_this <- which(dt_all$fold == fold_this)
  
  glmnet_ <- glmnet(X_all[idx_train_this, ],
                    dt_all[idx_train_this, nu_cl],
                    family = quasipoisson(link=log),
                    lambda = lambda_seq, 
                    alpha = 0.99)
  
  vec_pr2_train <- c()
  
  vec_pr2_val <- c()
  vec_dev_model_val <- c()
  vec_dev_null_val <- c()
  
  vec_pr2_val_rb <- c()
  vec_dev_model_val_rb <- c()
  vec_dev_null_val_rb <- c()
  
  dt_results <- data.table(lambda = lambda_seq)
  
  for (idx_lambda in 1:length(lambda_seq)){ # idx_lambda = 47
    print(idx_lambda)
    glmnet_preds <- predict(glmnet_, 
                            newx = X_all,
                            type = 'response',
                            exact = FALSE,
                            s = lambda_seq[idx_lambda])
    
    fit_preval_ac[idx_val_this, idx_lambda] <- glmnet_preds[idx_val_this]
    
    glmnet_preds_rb <- glmnet_preds
    rb_train <- sum(dt_all[idx_train_this, nu_cl]) / sum(glmnet_preds[idx_train_this])
    glmnet_preds_rb[idx_train_this] = rb_train * glmnet_preds_rb[idx_train_this]
    rb_val <- sum(dt_all[idx_val_this, nu_cl]) / sum(glmnet_preds[idx_val_this])
    glmnet_preds_rb[idx_val_this] = rb_val * glmnet_preds_rb[idx_val_this]
    
    ll_pr2_train <- fn_deviance(dt_all[idx_train_this, nu_cl],
                                glmnet_preds[idx_train_this],
                                wt = 1,
                                'poisson')
    pr2_train <- ll_pr2_train$proportion_explained
    vec_pr2_train <- c(vec_pr2_train, pr2_train)
    
    ll_pr2_val <- fn_deviance(dt_all[idx_val_this, nu_cl],
                              glmnet_preds[idx_val_this],
                              wt = 1,
                              'poisson')
    pr2_val       <- ll_pr2_val$proportion_explained
    dev_model_val <- ll_pr2_val$deviance_model
    dev_null_val  <- ll_pr2_val$deviance_null
    
    vec_pr2_val       <- c(vec_pr2_val, pr2_val)
    vec_dev_model_val <- c(vec_dev_model_val, dev_model_val)
    vec_dev_null_val  <- c(vec_dev_null_val, dev_null_val)
    
    ll_pr2_val_rb <- fn_deviance(dt_all[idx_val_this, nu_cl],
                                 glmnet_preds_rb[idx_val_this],
                                 wt = 1,
                                 'poisson')
    pr2_val_rb       <- ll_pr2_val_rb$proportion_explained
    dev_model_val_rb <- ll_pr2_val_rb$deviance_model
    dev_null_val_rb  <- ll_pr2_val_rb$deviance_null
    
    vec_pr2_val_rb       <- c(vec_pr2_val_rb, pr2_val_rb)
    vec_dev_model_val_rb <- c(vec_dev_model_val_rb, dev_model_val_rb)
    vec_dev_null_val_rb  <- c(vec_dev_null_val_rb, dev_null_val_rb)
    
  }
  dt_results[, pr2_train := vec_pr2_train]
  
  dt_results[, pr2_val       := vec_pr2_val]
  dt_results[, dev_model_val := vec_dev_model_val]
  dt_results[, dev_null_val  := vec_dev_null_val]
  
  dt_results[, pr2_val_rb       := vec_pr2_val_rb]
  dt_results[, dev_model_val_rb := vec_dev_model_val_rb]
  dt_results[, dev_null_val_rb  := vec_dev_null_val_rb]
  
  dt_results[, fold := fold_this]
  lst_results[[fold_this]] <- dt_results
  
}

dt_results <- do.call(rbind, lst_results)
dt_n_val <- dt_all[idx_train, list(n_val = .N), by = fold]
dt_results <- merge(dt_results,
                    dt_n_val,
                    by.x = 'fold',
                    by.y = 'fold',
                    sort = TRUE)
dt_results[, dev_model_val := dev_model_val / n_val, by = lambda]
dt_results[, dev_null_val := dev_null_val / n_val, by = lambda]
dt_results[, dev_val_rb := dev_model_val_rb / n_val, by = lambda]

dt_results[, list(pr2_val, 1 - dev_model_val / dev_null_val)]

dt_results_avg <- dt_results[, list(pr2_train = mean(pr2_train),
                                    pr2_val = mean(pr2_val),
                                    sd_val = sd(pr2_val),
                                    se_val = sd(pr2_val) / sqrt(7),
                                    cvm_ac = mean(dev_model_val),
                                    cvsd_ac = sd(dev_model_val) / sqrt(7),
                                    dev_null_val = mean(dev_null_val)
),
by = lambda]

dt_results_avg

idx_min_ac <- which.min(dt_results_avg$cvm_ac)
which.max(dt_results_avg$pr2_val)

min(which(dt_results_avg$cvm_ac < dt_results_avg[idx_min_ac, cvm_ac + cvsd_ac ]))
min(which(dt_results_avg$pr2_val > dt_results_avg[idx_min_ac, pr2_val - se_val ]))

idx_max_ac <- which.max(dt_results_avg$pr2_val)
idx_max_ac # excluding niu_n_number 45; with full design48
idx_1se_ac <- min(which(dt_results_avg$pr2_val > dt_results_avg[idx_max_ac, pr2_val - sd_val ]))
idx_1se_ac # excluding niu_n_number 26; with full design 27

# pr2 = 1 - d_model / d_null
# sd(pr2) = sd(1 - d_model / d_null) 
#         = sqrt E[((1 - d_model / d_null) - E(1 - d_model / d_null))^2]
#         = sqrt E[ (- d_model / d_null + E[d_model] / d_null) ^ 2]
#         = sqrt E[(E[d_model] - d_model)  / d_null)^2]
#         = sd(d_model) / d_null
idx_cv_folds <- which(dt_results$lambda == dt_results$lambda[idx_min_ac])
cor(dt_results[idx_cv_folds, list(dev_model_val, dev_null_val)])

glmnet_1_pr2 <- copy(glmnet_1)
glmnet_1_pr2$lambda.min <- glmnet_1_pr2$lambda[idx_max_ac]
glmnet_1_pr2$lambda.1se <- glmnet_1_pr2$lambda[idx_1se_ac]

#glmnet_1_pr2$nzero <- c(glmnet_1$nzero, max(glmnet_1$nzero))
glmnet_1_pr2$nzero <- glmnet_1$nzero
glmnet_1_pr2$lambda <- lambda_seq
glmnet_1_pr2$cvm <- dt_results_avg$pr2_val
glmnet_1_pr2$cvup <- dt_results_avg$pr2_val - dt_results_avg$sd_val  
glmnet_1_pr2$cvlo <- dt_results_avg$pr2_val + dt_results_avg$sd_val
glmnet_1_pr2$name <- "pseudo-R^2"
lst_tmp.df_plot0 <- fn_ggplotcvglmnet(glmnet_1_pr2)
df_plot <- lst_tmp.df_plot0[[1]]
plot0 <- lst_tmp.df_plot0[[2]]
plot1 <- lst_tmp.df_plot0[[3]]
closest.lambda.to.breaks <- lst_tmp.df_plot0[[4]]
closest.lambda.to.breaks.labels <- lst_tmp.df_plot0[[5]]
pr2_1sd <- dt_results_avg[idx_max_ac, pr2_val - sd_val ]
plot0
plot1
