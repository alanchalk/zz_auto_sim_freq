#https://gist.githubusercontent.com/gunthergl/bc1202b93b672e384c77da9b3769b91d/raw/e0fb12c6f5b2794f293b374faf083567b523be49/ggplot.cv.glmnet.R

# cvobj <- glm_a99
# cvobj <- glm_a99_pr2
fn_ggplotcvglmnet <- function(cvobj, sign.lambda=1, n.coefbreaks=15){
  # check if all needed elements for plotting are inside cvobj:
  needed.names <- c("lambda", "nzero", "cvm", "cvlo", "cvup", "lambda.min", "lambda.1se", "name")
  if(any(! needed.names %in% names(cvobj)))
    stop(paste0(needed.names, " are all needed! One/some are missing in the supplied cvobj."))
  
  # get nzero.coefs for some lambda values
  # tmp.lambdavals <- sign.lambda*log(cvobj$lambda)
  # tmp.nzero.breaks <- labeling::extended(range(tmp.lambdavals)[1]
  #                                        , range(tmp.lambdavals)[2], m = n.coefbreaks)
  # which.closest.lambda.to.breaks <- unlist(lapply(tmp.nzero.breaks, 
  #                                                 function(x)which.min(abs(tmp.lambdavals - x))))
  # closest.lambda.to.breaks <- tmp.lambdavals[which.closest.lambda.to.breaks]
  # closest.lambda.to.breaks.labels <- cvobj$nzero[which.closest.lambda.to.breaks]
  # unique_indices <- !duplicated(closest.lambda.to.breaks.labels)
  # closest.lambda.to.breaks <- closest.lambda.to.breaks[unique_indices]
  # closest.lambda.to.breaks.labels <- closest.lambda.to.breaks.labels[unique_indices]
  # until here "get nzero.coefs..."
  
  # idx_change <- which(c(TRUE, diff(cvobj$nzero) != 0))
  # idx_change_1 <- 1
  # for (i in 2:length(idx_change)){ # i = 2
  #   if (idx_change[i] >= tail(idx_change_1, 1) + 5){
  #     idx_change_1 <- c(idx_change_1, idx_change[i])
  #   }
  # }
  # lambda_at_change <- cvobj$lambda[idx_change_1]
  # nzero_at_change <- cvobj$nzero[idx_change_1]
  # closest.lambda.to.breaks <- sign.lambda * log(lambda_at_change)
  # closest.lambda.to.breaks.labels <- nzero_at_change
  
  idx_change_1 <- 1 + 6 * round(1:length(cvobj$nzero) / 6, 0)
  lambda_at_change <- cvobj$lambda[idx_change_1]
  nzero_at_change <- cvobj$nzero[idx_change_1]
  closest.lambda.to.breaks <- sign.lambda * log(lambda_at_change)
  closest.lambda.to.breaks.labels <- nzero_at_change
  
  
  tmp.df <- data.table(cvm = cvobj$cvm,
                       cvup = cvobj$cvup,
                       cvlo = cvobj$cvlo,
                       nzero = cvobj$nzero,
                       lambda = cvobj$lambda)
  
  
  if(sign.lambda > 0){
    plot0 <- ggplot(tmp.df, aes(x=log(lambda), y=cvm))
  }else{
    plot0 <- ggplot(tmp.df, aes(x=-log(lambda), y=cvm))
  } 
  
  plot0 <- plot0 + 
    geom_point(col="red") +
    geom_vline(xintercept = sign.lambda * log(cvobj$lambda.min), linetype="dashed") +
    annotate("text", 
             label = "max", 
             x = sign.lambda * log(cvobj$lambda.min), 
             y = -Inf, 
             vjust=-0.5,
             hjust=1.1,
             size=5) +
    ylab(cvobj$name)+
    scale_x_continuous(sec.axis = sec_axis(~., breaks = closest.lambda.to.breaks
                                           , labels=closest.lambda.to.breaks.labels)) +
    theme(
      axis.title = element_text(size = 14),
      axis.text = element_text(size = 14),
      #legend.position = "top",
      #legend.position = "none",
      legend.text = element_text(size = 14),
      legend.title = element_text(size = 14) 
    ) +
    scale_x_continuous(sec.axis = sec_axis(~., breaks = closest.lambda.to.breaks
                                           , labels=closest.lambda.to.breaks.labels))
  
  plot1 <- plot0 + 
    geom_errorbar(aes(ymin = cvlo, ymax = cvup), col="gray60")+ 
    geom_vline(xintercept = sign.lambda * log(cvobj$lambda.min), linetype="dashed") +
    geom_vline(xintercept = sign.lambda * log(cvobj$lambda.1se), linetype="dashed")+
    annotate("text", 
             label = "1 s.e.",
             x = sign.lambda * log(cvobj$lambda.1se), 
             y = -Inf, 
             vjust = -0.55,
             hjust=1,
             size=5)
  return(list(tmp.df, plot0, plot1, closest.lambda.to.breaks, closest.lambda.to.breaks.labels))
}
