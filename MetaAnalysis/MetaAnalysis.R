
# Packages
library(tidyverse)
library(gridExtra)
library(mcmcplots)
library(grid)
library(R2jags)
library(GGally)
library(jarbes)
library(extraDistr)
library(LearnBayes)
options(digits = 3)

mcmc.sum <- function(x){
  c(mean(x), sd(x), as.numeric(quantile(x, probs=c(0.025, 0.5, 0.975))))
}

## -------------------------------------------------------------------------------------------------------------------------
data("covid19")
hyper.severity = covid19 %>% 
  filter(
    risk.factor=="hypertension"&
      endpoint=="severity") %>% 
  select(author, design,TE,seTE,N) %>% arrange(design)
dim(hyper.severity)
table(hyper.severity$design)

## -------------------------------------------------------------------------------------------------------------------------
# Probability to be biased
# Number of studies = 18
# most of the studies are biased ...

# median 15/18
# 90th percentile 17/18

quantile1=list(p = 0.5, x = 15/18) 
quantile2=list(p = 0.9, x = 17/18) 

#beta.select function from Learbayes:
beta.par = beta.select(quantile1, quantile2)
alpha.bias = beta.par[1]
beta.bias = beta.par[2]

a.0 = alpha.bias
a.1 = beta.bias

## -------------------------------------------------------------------------------------------------------------------------

N = 18 #dim(hyper.severity)[1]
alpha.max = 1/5 * ( (N-1)*a.0 - a.1)/(a.0 + a.1)
alpha.max

# K.max

K.max = 1 + 5*alpha.max
K.max = round(K.max)
K.max


## -------------------------------------------------------------------------------------------------------------------------

candi.a0 <- seq(0.5, 9, by=0.5)
candi.a1 <- seq(1, 2, by=0.5)

res_refit <- matrix(NA, nrow=length(candi.a0)*length(candi.a1), ncol = 2+5)
res_sir <- matrix(NA, nrow=length(candi.a0)*length(candi.a1), ncol = 2+5+1)

## ----MCMC refit--------------------------------------------------------------------------------------------------------
set.seed(20233)

time.start = Sys.time()

for(i in 1:length(candi.a1)){
  for(j in 1:length(candi.a0)){
    bcmix.1.covid = bcmixmeta(hyper.severity, 
                              mean.mu.0=0, sd.mu.0=10^6, 
                              B.lower = 0,                  # Positive direction of bias 
                              B.upper = 15,                 # 
                              alpha.0 = 0.5,                # Very important
                              alpha.1 = alpha.max,          # Important
                              a.0 = candi.a0[j],
                              a.1 = candi.a1[i],
                              K = K.max,                     
                              df.scale.between = 1,
                              scale.sigma.between = 0.5,
                              scale.sigma.beta = 1,
                              df.scale.beta = 0.5,
                              nr.chains = 4,
                              nr.iterations = 220000,
                              nr.adapt = 1000,
                              nr.burnin = 20000,
                              nr.thin = 5
    )
    
    attach.jags(bcmix.1.covid, overwrite = TRUE)
    mu.bcmix = exp(as.vector(mu.0))
  
    res_refit[(i-1)*length(candi.a0)+j, ] <- c(candi.a0[j], candi.a1[i], mcmc.sum(mu.bcmix))
  }
}

time.end = Sys.time()
difference = difftime(time.end, time.start, units='mins')
difference


## ----SIR--------------------------------------------------------------------------------------------------------
set.seed(20233)

time.start = Sys.time()

base_a0 <- 1; base_a1 <- 1
base.bcmix.covid = bcmixmeta(hyper.severity, 
                          mean.mu.0=0, sd.mu.0=10^6, 
                          B.lower = 0,                  # Positive direction of bias 
                          B.upper = 15,                 # 
                          alpha.0 = 0.5,                # Very important
                          alpha.1 = alpha.max,          # Important
                          a.0 = base_a0,
                          a.1 = base_a1,
                          K = K.max,                     
                          df.scale.between = 1,
                          scale.sigma.between = 0.5,
                          scale.sigma.beta = 1,
                          df.scale.beta = 0.5,
                          nr.chains = 4,
                          nr.iterations = 320000,
                          nr.adapt = 1000,
                          nr.burnin = 20000,
                          nr.thin = 5
)
attach.jags(base.bcmix.covid, overwrite = TRUE)
post.mu.bcmix = as.vector(mu.0)
post.p.bias = as.vector(p.bias[,2])

post.1 <- mu.new
post.2 <- mu.k

base <- dbeta(as.numeric(post.p.bias), base_a0, base_a1, log = F)
nsample <- length(post.mu.bcmix)*0.8

for(i in 1:length(candi.a1)){
  for(j in 1:length(candi.a0)){
    alt <- dbeta(as.numeric(post.p.bias), candi.a0[j], candi.a1[i], log = F)
    w <- alt / base
    w <- w / sum(w)
    post.mu.bcmix.alt <- sample(post.mu.bcmix, nsample, replace = T, prob = w)
    
    res_sir[(i-1)*length(candi.a0)+j, ] <- c(candi.a0[j], candi.a1[i], 
                                             mcmc.sum(exp(post.mu.bcmix.alt)), 
                                             (sum(w))^2/sum(w^2))
  }
}

time.end = Sys.time()
difference.sir = difftime(time.end, time.start, units='mins')
difference.sir


res_refit <- as.data.frame(res_refit)
colnames(res_refit) <- c("a0", "a1", "mean", "SD", "q025", "median", "q975")
res_sir <- as.data.frame(res_sir)
colnames(res_sir) <- c("a0", "a1", "mean", "SD", "q025", "median", "q975", "ESS")

res_time <- data.frame(
  refit = as.numeric(difference),
  sir = as.numeric(difference.sir)
)

# write.csv(res_refit, "res_refit.csv")
# write.csv(res_sir, "res_sir.csv")
# write.csv(res_time, "res_time.csv")


res_refit_ <- res_refit
colnames(res_refit_) <- c("a0", "a1", "mean_refit", "SD_refit", "q025_refit", "median_refit", "q975_refit")
res_sir_ <- res_sir
colnames(res_sir_) <- c("a0", "a1", "mean_sir", "SD_sir", "q025_sir", "median_sir", "q975_sir", "ESS_sir")
res_all <- cbind(res_refit_, res_sir_[, c("mean_sir", "SD_sir", "q025_sir", "median_sir", "q975_sir", "ESS_sir")])
# write.csv(res_all, "res_all.csv")
