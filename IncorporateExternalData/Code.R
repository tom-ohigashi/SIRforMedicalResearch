
library(cmdstanr)
library(extraDistr)

com_stan <- cmdstan_model('Commensurate.stan')
# saveRDS(com_stan,'com_stan.RDS')
# com_stan <- readRDS('com_stan.RDS')

mcmc_sum <- function(mcmcobj, Rhat = NA){
  q025 <- quantile(mcmcobj, probs = c(0.025), names = F, na.rm = T)
  q975 <- quantile(mcmcobj, probs = c(0.975), names = F, na.rm = T)
  rev <- c(
    mean(mcmcobj, na.rm = T),
    sd(mcmcobj, na.rm = T),
    q025,
    quantile(mcmcobj, probs = c(0.5), names = F, na.rm = T),
    q975,
    ifelse(q025 > 1 | q975 < 1, 1, 0)
  )
  return(rev)
}

dat <- read.csv("dat.csv")

dat_c <- subset(dat, study == 1)
dat_h <- subset(dat, study == 0)

dat_E_c <- subset(dat_c, cen == 1)
dat_C_c <- subset(dat_c, cen == 0)
dat_E_h <- subset(dat_h, cen == 1)
dat_C_h <- subset(dat_h, cen == 0)

scale_candi <- seq(0.1, 1, by = 0.01)
res <- matrix(NA, nrow = length(scale_candi), ncol = 7)
res_sir <- matrix(NA, nrow = length(scale_candi), ncol = 8)

## ----MCMC refit--------------------------------------------------------------------------------------------------------
set.seed(20233)

time.start = Sys.time()
for(i in 1:length(scale_candi)){
  ANA <- list(
    n_E = nrow(dat_E_c),
    trt_E = dat_E_c$trt,
    time_E = dat_E_c$time,
    n_C = nrow(dat_C_c),
    trt_C = dat_C_c$trt,
    time_C = dat_C_c$time,
    n_E_h = nrow(dat_E_h),
    trt_E_h = dat_E_h$trt,
    time_E_h = dat_E_h$time,
    n_C_h = nrow(dat_C_h),
    trt_C_h = dat_C_h$trt,
    time_C_h = dat_C_h$time,
    scale = scale_candi[i]
  )
  fit <- com_stan$sample(data=ANA, seed = 123, chains = 4,
                         parallel_chains = 4, iter_warmup = 5000,
                         iter_sampling = 100000, thin = 5, adapt_delta = 0.9999, refresh = 0)
  post_beta_t <- -as.vector(fit$draws("beta_t"))

  res[i, ] <- c(scale_candi[i], mcmc_sum(exp(post_beta_t)))
}
res <- data.frame(res)
colnames(res) <- c("Scale", "Mean", "SD", "q025", "Median", "q975", "Reject")
time.end = Sys.time()
difference = difftime(time.end, time.start, units='mins')
difference


## ----SIR--------------------------------------------------------------------------------------------------------
set.seed(20233)

time.start = Sys.time()
ANA <- list(
  n_E = nrow(dat_E_c),
  trt_E = dat_E_c$trt,
  time_E = dat_E_c$time,
  n_C = nrow(dat_C_c),
  trt_C = dat_C_c$trt,
  time_C = dat_C_c$time,
  n_E_h = nrow(dat_E_h),
  trt_E_h = dat_E_h$trt,
  time_E_h = dat_E_h$time,
  n_C_h = nrow(dat_C_h),
  trt_C_h = dat_C_h$trt,
  time_C_h = dat_C_h$time,
  scale = 1.0
)
fit <- com_stan$sample(data=ANA, seed = 333, chains = 4,
                       parallel_chains = 4, iter_warmup = 5000,
                       iter_sampling = 100000, thin = 5, adapt_delta = 0.9999, refresh = 0)
post_beta_t <- as.vector(fit$draws("beta_t"))
post_tau <- as.vector(fit$draws("tau"))

base <- dhnorm(post_tau, sigma = 1.0, log = FALSE)
nsample <- length(post_tau)*0.8
for(i in 1:length(scale_candi)){
  alt <- dhnorm(post_tau, sigma = scale_candi[i], log = FALSE)
  w <- alt / base
  w <- w / sum(w)
  post_beta_t_alt <- sample(post_beta_t, nsample, replace = T, prob = w)
  
  res_sir[i, ] <- c(scale_candi[i], mcmc_sum(exp(-post_beta_t_alt)), (sum(w))^2/sum(w^2))
}
res_sir <- data.frame(res_sir)
colnames(res_sir) <- c("Scale", "Mean", "SD", "q025", "Median", "q975", "Reject", "ess")
time.end = Sys.time()
difference.sir = difftime(time.end, time.start, units='mins')
difference.sir

res_time <- data.frame(
  refit = as.numeric(difference),
  sir = as.numeric(difference.sir)
)

# write.csv(res_sir, "sir.csv")
# write.csv(res, "mcmc_refit.csv")
# write.csv(res_time, "res_time.csv")
