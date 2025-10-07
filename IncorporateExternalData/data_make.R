set.seed(1234567)

nh <- 100
nc <- 140
nt <- 280
n <- nh + nc + nt

trt <- c(rep(0, nh), rep(0, nc), rep(1, nt))
s <- c(rep(0, nh), rep(1, nc), rep(1, nt))

beta_HC <- -log(0.9)
beta_CC <- -1
beta_CT <- -log(0.9)

r <- 2
mu <- exp((beta_CC + beta_HC*s + beta_CT*trt))
t <- rweibull(n, r, mu)
c <- rweibull(n, r, mu)*4
time <- ifelse(t <= c, t, c)
cen <- ifelse(t <= c, 1, 0)

dat <- data.frame(
  study = s,
  trt = trt,
  time = t,
  cen = cen
)

write.csv(dat, "dat.csv")


library(dplyr)
library(survival)
library(survminer)
library(ggplot2)

km_plot <- function(dat, centime = NA){
  if(is.na(centime)){centime <- quantile(c(dat$time), probs = 0.9)}
  AA <- data.frame(
    y = dat$time,
    event = dat$cen,
    S_TRT = dat$study + dat$trt
  ) %>% mutate(y2 = if_else(y > centime, centime, y) , event2 = if_else(y > centime, 0, event))
  
  # Study, TRT
  sf <- survfit(Surv(y2,event2)~S_TRT,data = AA)
  
  fortify.survfit <- function(survfit.data) {
    data.frame(time = survfit.data$time,
               n.risk = survfit.data$n.risk,
               n.event = survfit.data$n.event,
               n.censor = survfit.data$n.censor,
               surv = survfit.data$surv,
               std.err = survfit.data$std.err,
               upper = survfit.data$upper,
               lower = survfit.data$lower,
               strata = rep(names(survfit.data$strata), survfit.data$strata))
  }
  survdiff(Surv(y,event)~S_TRT,data=AA)
  p2 <- ggsurvplot(fit = sf, data = AA, censor=T, 
                   size = 1.2,
                   censor.shape = c(124),
                   censor.size = c(4),
                   title = "Probability of OS",
                   ylab = "Probability of OS",
                   xlab = "Time", 
                   legend.title = "Group", 
                   legend.labs = c("External control", "Current control", "Current treatment"),
                   # linetype = c("strata"),
                   palette = c( "#F95454","#0118D8", "#60B5FF"),
                   font.legend = c(18 ,colour =  "black"),
                   font.x = c(18 ,colour =  "black"),
                   font.y = c(18 ,colour =  "black"),
                   font.tickslab = c(18 ,colour =  "black"),
                   legend = c(0.7, 0.7)
  )
  p2$plot <- p2$plot + 
    scale_linetype_manual(values = c(1,2,3,4,5,6,7)) +
    theme(
      plot.title = element_text(colour = "black", size = 24),
      axis.text.x = element_text(colour = "black", size = 20),
      axis.text.y = element_text(colour = "black", size = 20),
      axis.ticks.x = element_line(colour = "black", size = 1.5),
      axis.ticks.y = element_line(colour = "black", size = 1.5),
      axis.title.x = element_text(colour = "black", size = 24),
      axis.title.y = element_blank(),
      axis.line.x = element_line(colour = "#000000", size = 1, 
                                 linetype = "solid", lineend = "round"),
      axis.line.y = element_line(colour = "#000000", size = 1, 
                                 linetype = "solid", lineend = "round"),
      panel.background = element_rect(fill = "transparent", colour = NA),
      panel.border = element_blank(),
      panel.grid = element_blank(),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.minor.x = element_blank(),
      panel.grid.minor.y = element_blank(),
      # legend.position = "bottom",
      legend.text = element_text(colour = "black", size = 20),
      legend.title = element_blank(),
      legend.key.width = unit(1.5, 'cm')
    )
  return(p2)
}
fig <- km_plot(dat, 3)
fig
ggsave("km_e.pdf", fig$plot, width = 5.5, height = 5 ,bg = "transparent")
