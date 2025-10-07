
library(ggplot2)
library(dplyr)
library(readr)
library(ggpubr)

res_refit <- read.csv("res_refit.csv")
res_sir <- read.csv("res_sir.csv")

res_refit$method <- "MCMC re-fit"
res_sir$method <- "SIR"

res_all <- rbind(res_refit, res_sir[,-9])

res_all1 <- res_all %>%
  filter(a1 == 1) %>%
  mutate(
    label = paste0("a0 = ", a0, ", ", method),
    label = factor(label, levels = unique(label[order(a0, method)])),
    ylabel = if_else(method=="SIR", a0+0.1, a0-0.1)
  )

plot10 <- ggplot(res_all1, aes(y = mean, x = ylabel, color = method)) +
  geom_hline(yintercept = 1, colour = "gray", linetype = "dashed", size = 1.5) +
  geom_point(size = 4) +
  geom_linerange(aes(ymin = q025, ymax = q975), size = 1.5) +
  scale_y_continuous(limits = c(0.3, 3.5)) +
  scale_x_continuous(breaks = c(seq(0.5, 9, by = 0.5))) +
  scale_color_manual(values = c("MCMC re-fit" = "blue", "SIR" = "#FF0099"),
                     breaks = c("MCMC re-fit", "SIR")) +
  labs(
    title = bquote(a[1] == 1.0),
    x = expression(a[0])
  ) +
  theme_minimal() +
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
    legend.position = "bottom",
    legend.text = element_text(colour = "black", size = 24),
    legend.title = element_blank()
  ) 
plot10
# ggsave("plot10.png", plot10, width = 10, height = 5 ,bg = "transparent")



res_all15 <- res_all %>%
  filter(a1 == 1.5) %>%
  mutate(
    label = paste0("a0 = ", a0, ", ", method),
    label = factor(label, levels = unique(label[order(a0, method)])),
    ylabel = if_else(method=="SIR", a0+0.1, a0-0.1)
  )

plot15 <- ggplot(res_all15, aes(y = mean, x = ylabel, color = method)) +
  geom_hline(yintercept = 1, colour = "gray", linetype = "dashed", size = 1.5) +
  geom_point(size = 4) +
  geom_linerange(aes(ymin = q025, ymax = q975), size = 1.5) +
  scale_y_continuous(limits = c(0.3, 3.5)) +
  scale_x_continuous(breaks = c(seq(0.5, 9, by = 0.5))) +
  scale_color_manual(values = c("MCMC re-fit" = "blue", "SIR" = "#FF0099"),
                     breaks = c("MCMC re-fit", "SIR")) +
  labs(
    title = bquote(a[1] == 1.5),
    x = expression(a[0])
  ) +
  theme_minimal() +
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
    legend.position = "bottom",
    legend.text = element_text(colour = "black", size = 24),
    legend.title = element_blank()
  ) 
plot15
# ggsave("plot15.png", plot15, width = 10, height = 5 ,bg = "transparent")



res_all2 <- res_all %>%
  filter(a1 == 2) %>%
  mutate(
    label = paste0("a0 = ", a0, ", ", method),
    label = factor(label, levels = unique(label[order(a0, method)])),
    ylabel = if_else(method=="SIR", a0+0.1, a0-0.1)
  )

plot20 <- ggplot(res_all2, aes(y = mean, x = ylabel, color = method)) +
  geom_hline(yintercept = 1, colour = "gray", linetype = "dashed", size = 1.5) +
  geom_point(size = 4) +
  geom_linerange(aes(ymin = q025, ymax = q975), size = 1.5) +
  scale_y_continuous(limits = c(0.3, 3.5)) +
  scale_x_continuous(breaks = c(seq(0.5, 9, by = 0.5))) +
  scale_color_manual(values = c("MCMC re-fit" = "blue", "SIR" = "#FF0099"),
                     breaks = c("MCMC re-fit", "SIR")) +
  labs(
    title = bquote(a[1] == 2.0),
    x = expression(a[0])
  ) +
  theme_minimal() +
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
    legend.position = "bottom",
    legend.text = element_text(colour = "black", size = 24),
    legend.title = element_blank()
  ) 
plot20
# ggsave("plot20.png", plot20, width = 10, height = 5 ,bg = "transparent")

plot_OR_all <- ggarrange(plot10, plot15, plot20, ncol = 1, nrow = 3, common.legend = T, legend = "bottom") %>%
  annotate_figure(top = text_grob("OR (95% CI)", size = 24, hjust = 0, x = 0))


fig_ess10 <- ggplot(res_sir %>% filter(a1 == 1), aes(x=a0, y=ESS, color = method)) +
  geom_hline(yintercept = 240000, colour = "gray", size = 1.5, linetype = "dashed") +
  geom_line(lwd = 2) +
  labs(x = expression(a[0]), y = "Density", title = " ") +
  scale_x_continuous(breaks = c(seq(0.5, 9, by = 1.5))) +
  scale_y_continuous(limits = c(20000, 260000),breaks = c(seq(50000, 250000, by = 50000))) +
  scale_color_manual(values = c("SIR" = "#FF0099"),
                     breaks = c("SIR")) +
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
fig_ess10
# ggsave("ess10.png", fig_ess10, width = 4, height = 6 ,bg = "transparent")


fig_ess15 <- ggplot(res_sir %>% filter(a1 == 1.5), aes(x=a0, y=ESS, color = method)) +
  geom_hline(yintercept = 240000, colour = "gray", size = 1.5, linetype = "dashed") +
  geom_line(lwd = 2) +
  labs(x = expression(a[0]), y = "Density", title = " ") +
  scale_y_continuous(limits = c(20000, 260000),breaks = c(seq(50000, 250000, by = 50000))) +
  scale_x_continuous(breaks = c(seq(0.5, 9, by = 1.5))) +
  scale_color_manual(values = c("SIR" = "#FF0099"),
                     breaks = c("SIR")) +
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
fig_ess15
# ggsave("ess15.png", fig_ess15, width = 4, height = 6 ,bg = "transparent")


fig_ess20 <- ggplot(res_sir %>% filter(a1 == 2), aes(x=a0, y=ESS, color = method)) +
  geom_hline(yintercept = 240000, colour = "gray", size = 1.5, linetype = "dashed") +
  geom_line(lwd = 2) +
  labs(x = expression(a[0]), y = "Density", title = " ") +
  scale_x_continuous(breaks = c(seq(0.5, 9, by = 1.5))) +
  scale_y_continuous(limits = c(20000, 260000),breaks = c(seq(50000, 250000, by = 50000))) +
  scale_color_manual(values = c("SIR" = "#FF0099"),
                     breaks = c("SIR")) +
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
fig_ess20
# ggsave("ess20.png", fig_ess20, width = 4, height = 6 ,bg = "transparent")

plot_ESS_all <- ggarrange(fig_ess10, fig_ess15, fig_ess20, ncol = 1, nrow = 3, common.legend = T, legend = "bottom") %>%
  annotate_figure(top = text_grob("ESS", size = 24, hjust = 0, x = 0))

plot_manu_all <- ggarrange(plot_OR_all, plot_ESS_all,
                           ncol = 2, nrow = 1, widths = c(0.65, 0.35))
plot_manu_all
# ggsave("BNP_all.pdf", plot_manu_all, width = 14, height = 12 ,bg = "transparent")

