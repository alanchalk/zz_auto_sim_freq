# scripts to simulate data for CAS case study

library(ggplot2)
library(data.table)
library(openxlsx)

dirRoot <- getwd()
dirRawData          <- file.path(dirRoot, 'data-raw')
dirRCode            <- file.path(dirRoot, 'RCode')
dirRFunctions       <- file.path(dirRoot, 'RFunctions')
dirROutput          <- file.path(dirRoot, 'ROutput') 
dirRData            <- file.path(dirRoot, 'data')
dirSASData          <- 'D:/Data/SAS Data' 

n <- 1000000
test_pct <- 0.30
folds <- 10

intercept_freq <- 0.05
intercept_sev <- 500

dt_age <- openxlsx::read.xlsx(file.path(dirRawData, 'sim_profiles.xlsx'), 
                              sheet = 'age')
setDT(dt_age)
dt_age[, n_obs := round(ex * n, 0)]
balance <- n - sum(dt_age$n_obs)
dt_age[age == 99, ex := ex + balance]
rm(balance)

dt_sims <- data.table(unique_id = 1:n)


#-------------------------------------------------------------------------------
# add features

set.seed(2023)

# simulate age and add to dt_sims
age_sim <- unlist(lapply(1:nrow(dt_age), function(i) rep(dt_age$age[i], dt_age$n_obs[i])))
age_sim <- sample(age_sim, n) 
dt_sims[, age := age_sim]
rm(age_sim)

# generate gender so that it is correlated with some other 
# numeric features
gender_corr_1 <- round(runif(n, -0.5, 0.5), 2)
gender_corr_2 <- round(rnorm(n, 0, 3), 2)
eta <- 5 * gender_corr_1 + 0.5 * gender_corr_2
pr_female <- exp(eta) / (1 + exp(eta))
hist(pr_female)
gender_01 <- 1 + 1 * sapply(pr_female, function(x) runif(1) < x )
gender <- c('M', 'F')[gender_01]
table(gender_01)
cor(gender_corr_1, gender_01,  method = 'pearson')
cor(gender_corr_2, gender_01,  method = 'pearson')
#dt_sims[, gender := sample(c('M', 'F'), size = n, replace = TRUE)]
dt_sims[, gender_corr_1 := gender_corr_1]
dt_sims[, gender_corr_2 := gender_corr_2]
dt_sims[, gender := gender]
rm(gender, gender_corr_1, gender_corr_2, eta)


#-------------------------------------------------------------------------------
# add ground truth coefficients

dt_sims[, gt_intercept_freq := intercept_freq]
dt_sims[, gt_intercept_sev := intercept_sev]

dt_sims <- merge(dt_sims,
                 dt_age[, list(age, gt_male, gt_female)],
                 all.x = TRUE,
                 all.y = FALSE,
                 by = 'age',
                 sort = FALSE)

dt_sims[, gt_age := ifelse(gender == 'M', gt_male, gt_female)]
dt_sims[, (c('gt_male', 'gt_female')) := NULL]


#-------------------------------------------------------------------------------
# generate non correlated features of which one is ground truth predictive

set.seed(2023)  

library(MASS)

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

# create ground truth - which is that just the first cor_ variable has a coefficient
dt_features_gt <- copy(dt_features)
colnames(dt_features_gt) <- paste0('gt_noncor_', 1:p)
dt_features_gt[, 2:p] <- 1
dt_features_gt[, gt_noncor_1 := exp(gt_noncor_1 * 0.3)]
summary(dt_features_gt$gt_noncor_1)

dt_sims <- cbind(dt_sims, dt_features, dt_features_gt)

#-------------------------------------------------------------------------------
# generate 20 highly correlated features of which one is ground truth predictive

set.seed(2024)  

library(MASS)

p <- 20

# covariance matrix
# each feature has a standard deviation of 1 and 
# 0.8 correlation with every other feature
sigma <- matrix(0.8, nrow = p, ncol = p)
diag(sigma) <- 1  # Set the diagonal to 1 (variance of each feature)
mat_features <- mvrnorm(n, mu = rep(0, p), Sigma = sigma)

# Convert to a data frame
dt_features <- as.data.table(mat_features)
rm(mat_features)

colnames(dt_features) <- paste0('cor_', 1:p)

# create ground truth - which is that just the first cor_ variable has a coefficient
dt_features_gt <- copy(dt_features)
colnames(dt_features_gt) <- paste0('gt_cor_', 1:p)
dt_features_gt[, 2:p] <- 1
dt_features_gt[, gt_cor_1 := exp(gt_cor_1 * 0.3)]
summary(dt_features_gt$gt_cor_1)

dt_sims <- cbind(dt_sims, dt_features, dt_features_gt)


#-------------------------------------------------------------------------------
# calculate ground truth frequency

gt_cols_freq <- grep('gt_', colnames(dt_sims), value = TRUE)
gt_cols_freq <- setdiff(gt_cols_freq, 'gt_intercept_sev')
dt_sims[, gt_freq := Reduce('*', .SD), .SDcols = gt_cols_freq]
rm(gt_cols_freq)

gt_cols_sev <- c('gt_intercept_sev', 'gt_noncor_1')
dt_sims[, gt_sev := Reduce('*', .SD), .SDcols = gt_cols_sev]
rm(gt_cols_sev)

#-------------------------------------------------------------------------------
# simulate exposure - say 50% of the time it is 1 and the rest - uniform
# minimum is 0.03

set.seed(2025)
dt_sims[, ex := runif(n, 0, 1)]
dt_sims[ex > 0.50, ex := 1]
dt_sims[ex <= 0.50, ex := 0.03 + ex * 0.97 / 0.50]


#-------------------------------------------------------------------------------
# simulate number of claims from poisson

set.seed(2026)
dt_sims[, nu_cl := rpois(n, ex * gt_freq)]


#-------------------------------------------------------------------------------
# simulate the amount of claims from gamma

set.seed(2026)

dt_sims[, incurred := mapply(function(nu_cl, gt_sev) {
  sum(rgamma(nu_cl, shape = 1, scale = gt_sev))
}, nu_cl, gt_sev)]

# sum(dt_sims$incurred) # 36973960
#cor(dt_sims$incurred, dt_sims$noncor_1) # 0.1017042
#cor(dt_sims$incurred, dt_sims$noncor_2) # -0.0004728101


#-------------------------------------------------------------------------------
# save the data

# Original file for CAS monograph
#save(dt_sims, file=file.path(dirRData, 'dt_sims.RData'))
#load(file=file.path(dirRData, 'dt_sims.rda'))
#sum(dt_sims$incurred) # 36978268 - not the same
#cor(dt_sims$incurred, dt_sims$noncor_1) # 0.1025651 not the same
#cor(dt_sims$incurred, dt_sims$noncor_2) # -9.659408e-05 not the same

# Updated save for S3 bucket
save(dt_sims, file=file.path(dirRData, 'dt_sims_1m.rda'))

set.seed(2024)
dt_sims <- dt_sims[sample(dim(dt_sims)[1], 10000, replace = FALSE),]
save(dt_sims, file=file.path(dirRData, 'dt_sims_10k.rda'))




#-------------------------------------------------------------------------------
# create 100k subset exactly the same used in CAS monograph 

dt_sims <- load(file=file.path(dirRData, 'dt_sims.RData'))
set.seed(2024)
dt_sims100k <- dt_all[sample(dim(dt_all)[1], 10000, replace = FALSE),]
save(dt_sims100k, file=file.path(dirRData, 'dt_sims100k.RData'))



#-------------------------------------------------------------------------------
# graph

dt_results <- dt_sims[, 
                      list(ex = sum(ex), 
                           nu_cl = sum(nu_cl),
                           freq = sum(nu_cl) / sum(ex),
                           gt_freq = mean(gt_freq)),
                      by = c('age', 'gender')]


pdf(file.path(dirROutput, paste0('sim_fn_sims_01.pdf')),
    width = 6, height = 4.5)

ggplot(dt_results) + 
  geom_point(aes(x = age, y = freq, color = gender)) +
  ylab('frequency') + 
  geom_line(aes(x = age, y = gt_freq, color = gender)) +
  theme(
    axis.title = element_text(size = 14),   # Increase axis titles size
    axis.text = element_text(size = 12),     # Increase axis labels/text size
    legend.position = "top",
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14) 
  )  #+
  #labs(colour = NULL)
dev.off()

dt_results <- dt_sims[, 
                      list(ex = sum(ex), 
                           nu_cl = sum(nu_cl),
                           freq = sum(nu_cl) / sum(ex),
                           gt_freq = mean(gt_freq)),
                      by = c('age', 'gender')]



