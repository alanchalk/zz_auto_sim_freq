# How does the incorrect intercept affect deviance in the presence of 
# a perfect model

#-------------------------------------------------------------------------------
# packages

library(ggplot2)
library(data.table)


#-------------------------------------------------------------------------------
# deviance functions 

fn_deviance_poisson <- function(y, mu, wt) {
  r <- mu * wt
  p <- which(y > 0)
  r[p] <- (wt * (y * log(y/mu) - (y - mu)))[p]
  2 * r
}

fn_deviance <- function(y, mu, wt = NULL, family = NULL){
  
  # modData = data.frame(actual=actual,
  #                      pred = pred,
  #                      exposure = exposure)
  #
  # glm_fit = glm(actual ~ offset(log(pred)),
  #               data = modData,
  #               family = poisson)
  #
  # null_fit = glm(actual ~ offset(log(exposure)),
  #                data = modData,
  #                family = poisson)
  #
  # glm_deviance = summary(glm_fit)$null.deviance
  # null_deviance = summary(null_fit)$null.deviance
  
  if (!(length(mu) %in% c(1, length(y)))) stop("mu must be length 1 or same length as y")
  
  if (!is.null(wt) & !(length(wt) %in% c(1, length(y)))) stop("wt must be length 1 or same length as y")
  
  if(is.null(family)) stop("You need to input the family (one of: gaussian, poisson, binomial)")
  if(!(family %in% c("gaussian", "poisson", "binomial")) ) stop("Family must be one of: gaussian, poisson, binomial)")
  
  if (is.null(wt)) wt <- rep(1, length(y))
  wtdmu <- rep(sum(wt * y)/sum(wt), length(y))
  
  if(family == "gaussian") {
    fn_deviance_family <- fn_deviance_gaussian
  } else if (family == "poisson"){
    fn_deviance_family <- fn_deviance_poisson
  } else if (family == "binomial"){
    fn_deviance_family <- fn_deviance_binomial
  } else if (family == "gamma"){
    fn_deviance_family <- fn_deviance_gamma
  }
  
  glm_deviance <- sum(fn_deviance_family(y, mu, wt))
  null_deviance <- sum(fn_deviance_family(y, wtdmu, wt))
  
  D2 <- 1 - glm_deviance / null_deviance
  
  return_object = list(deviance_model = glm_deviance,
                       deviance_null = null_deviance,
                       proportion_explained = D2)
  
  return(return_object)
}


#-------------------------------------------------------------------------------
# simulate some poisson distributed data

set.seed(2024)

n = 100000
intercept <- 0.005

# gt = ground truth
dt_all <- data.table(unique_id = 1:n,
                     gt_intercept = intercept,
                     gt_beta = exp(runif(n, -1, 1))
                     )


# find the overall ground truth across all gt_ features
# freq_true is the ground truth frequency 
gt_cols <- grep('gt_', colnames(dt_all), value = TRUE)
dt_all[, freq_true := Reduce('*', .SD), .SDcols = gt_cols]

# simulate number of claims from poisson
set.seed(2024)

nu_cl_sim <- rpois(n, dt_all$freq_true)
sum(nu_cl_sim[dt_all$freq_true < 0.1])
dt_all[, nu_cl := nu_cl_sim]


#-------------------------------------------------------------------------------
# check that simulated data looks correct

dt_all[, freq_true_rounded := round(freq_true, 2)]
dt_temp <- dt_all[, 
                  list(ex = .N,
                       nu_cl = sum(nu_cl),
                       freq_true = sum(freq_true) / .N,
                       freq_actual = sum(nu_cl) / .N),
                  by = freq_true_rounded]
setorder(dt_temp, freq_true_rounded)

ggplot(data = dt_temp) + 
  geom_line(aes(x = freq_true_rounded, y = freq_true, col = 'freq_true')) + 
  geom_point(aes(x = freq_true_rounded, y = freq_actual, col = 'freq_actual'))

# looks OK to me

  
#-------------------------------------------------------------------------------
# best deviance is to use ground truth
# first try impact on incorrect mean on naive model

dev_naive <- fn_deviance(y = dt_all$nu_cl,
                         mu = mean(dt_all$freq_true), 
                         wt = dt_all$ex,
                         family = 'poisson')


dev_naive9 <- fn_deviance(y = dt_all$nu_cl,
                         mu = 0.9 * mean(dt_all$freq_true), 
                         wt = dt_all$ex,
                         family = 'poisson')

(6077.718 - 6070.546) / 6070.546

dev_best <- fn_deviance(y = dt_all$nu_cl,
                        mu = dt_all$freq_true, 
                        wt = dt_all$ex,
                        family = 'poisson')

dev_best_int95 <- fn_deviance(y = dt_all$nu_cl,
                             mu = 0.95*dt_all$freq_true, 
                             wt = dt_all$ex,
                             family = 'poisson')
dev_best_int9 <- fn_deviance(y = dt_all$nu_cl,
                             mu = 0.9*dt_all$freq_true, 
                             wt = dt_all$ex,
                             family = 'poisson')

dev_best_int8 <- fn_deviance(y = dt_all$nu_cl,
                             mu = 0.8*dt_all$freq_true, 
                             wt = dt_all$ex,
                             family = 'poisson')

# if the intercept is out by 5% the pseudo R2 falls by:
dev_best_int95$proportion_explained / dev_best$proportion_explained


# if the intercept is out by 20% the pseudo R2 falls by:
dev_best_int8$proportion_explained / dev_best$proportion_explained
