
library(ggplot2)
library(ggpubr)

res_time <- read.csv("res_time.csv")
refit <- read.csv("mcmc_refit.csv")
sir <- read.csv("sir.csv")
refit$ess <- NA
refit$Method <- paste0("MCMC re-fit: ", sprintf("%.1f", res_time[2]), "min")
sir$Method <- paste0("SIR: ", sprintf("%.1f", res_time[3]), "min")
all <- rbind(refit, sir)

plot <- ggplot(all, aes(x = Scale, y = Mean)) +
  geom_hline(yintercept = 1, colour = "gray") +
  geom_point() +
  geom_linerange(aes(ymin = q025, ymax = q975)) +
  labs(x = "s", y = "Hazard Ratio", title = "Tipping-point analysis by MCMC re-fit") +
  theme(
    plot.title = element_blank(),
    axis.text.x = element_text(colour = "black", size = 10),
    axis.text.y = element_text(colour = "black", size = 10),
    axis.ticks.x = element_line(colour = "black", size = 1),
    axis.ticks.y = element_line(colour = "black", size = 1),
    axis.title.x = element_text(colour = "black", size = 16),
    axis.title.y = element_text(colour = "black", size = 16),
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
    panel.grid.minor.y = element_blank()
  ) +
  facet_grid( ~ Method, scales = "fixed", space = "free", 
               switch = "y") +
  theme(
    strip.placement.y = "outside",
    strip.background = element_blank(),
    strip.text.x = element_text(colour = "black", size = 16),
    panel.spacing.y = unit(1.5, "lines")
  )
plot


plot <- ggplot(all, aes(x = Scale, y = Mean)) +
  geom_hline(yintercept = 1, colour = "gray", size = 1.5, linetype = "dashed") +
  geom_point(size = 2, color = "blue") +
  geom_linerange(aes(ymin = q025, ymax = q975), size = 1, color = "blue") +
  labs(x = "s", y = "Hazard Ratio", title = expression(beta)) +
  theme(
    plot.title = element_blank(),
    axis.text.x = element_text(colour = "black", size = 20),
    axis.text.y = element_text(colour = "black", size = 20),
    axis.ticks.x = element_line(colour = "black", size = 1),
    axis.ticks.y = element_line(colour = "black", size = 1),
    axis.title.x = element_text(colour = "black", size = 24),
    axis.title.y = element_text(colour = "black", size = 24),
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
    panel.grid.minor.y = element_blank()
  ) +
  facet_grid( ~ Method, scales = "fixed", space = "free", 
              switch = "y") +
  theme(
    strip.placement.y = "outside",
    strip.background = element_blank(),
    strip.text.x = element_text(colour = "black", size = 24),
    panel.spacing.y = unit(1.5, "lines")
  )
plot



fig_ess <- ggplot(sir, aes(x=Scale, y=ess)) +
  geom_hline(yintercept = 80000, colour = "gray", size = 1.5, linetype = "dashed") +
  geom_line(lwd = 2) +
  labs(x = expression(s), y = "Density", title = "ESS") +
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
    legend.position = "bottom",
    legend.text = element_text(colour = "black", size = 24),
    legend.title = element_blank(),
    panel.background = element_rect(fill = "transparent", colour = NA),
    panel.border = element_blank(),
    panel.grid = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.minor.x = element_blank(),
    panel.grid.minor.y = element_blank()
  )
fig_ess

# ggsave("plot.pdf", plot, width = 6, height = 4 ,bg = "white")
# ggsave("tipping_case1.pdf", plot, width = 10, height = 6 ,bg = "transparent")
# ggsave("ess_case1.pdf", fig_ess, width = 5.5, height = 5 ,bg = "transparent")
