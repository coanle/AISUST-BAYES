library(ggplot2)

boxes <- data.frame(
  x = c(1.5, 7, 0.5, 8, 4.25),
  y = c(3, 3, 0, 0, -2.6),
  w = c(1.9, 2.4, 1.3, 1.6, 1.7),
  h = c(0.6, 0.6, 0.46, 0.46, 0.5),
  lt = c("solid", "solid", "solid", "solid", "dashed"),
  label = c("Pre-treatment covariates (X)\nfirm age, sector, region,\nsize class, turnover",
            "Other digital technologies (ODT)\ncloud, robotics, smart devices,\nhigh-speed infrastructure, blockchain",
            "AI adoption (Z)\nAI or big data analytics",
            "Sustainability practices (Y)",
            "Unobserved factors (U)\ne.g. strategic orientation")
)

arrows <- data.frame(
  x    = c(1.8, 3.4, 1.0, 2.6, 5.6, 8.0, 6.4, 2.9, 5.6),
  y    = c(0.12, 3, 2.4, 2.4, 2.4, 2.4, -0.12, -2.1, -2.1),
  xend = c(6.4, 4.6, 0.6, 7.2, 1.2, 8.2, 1.8, 0.8, 7.6),
  yend = c(0.12, 3, 0.46, 0.46, 0.46, 0.46, -0.12, -0.46, -0.46),
  lt   = c("solid", "solid", "solid", "solid", "solid", "solid", "dashed", "dashed", "dashed"),
  lw   = c(1.4, 0.6, 0.6, 0.6, 0.6, 0.6, 0.6, 0.6, 0.6)
)

p <- ggplot() +
  geom_segment(data = arrows,
               aes(x = x, y = y, xend = xend, yend = yend, linetype = lt, linewidth = lw),
               arrow = arrow(length = unit(0.25, "cm"), type = "closed")) +
  geom_rect(data = boxes,
            aes(xmin = x - w, xmax = x + w, ymin = y - h, ymax = y + h, linetype = lt),
            fill = "white", colour = "black") +
  geom_text(data = boxes, aes(x = x, y = y, label = label), size = 4.3, lineheight = 0.95) +
  annotate("text", x = 4.1, y = -0.45, label = "reverse causality", fontface = "italic", size = 4) +
  scale_linetype_identity() +
  scale_linewidth_identity() +
  coord_cartesian(xlim = c(-1, 9.8), ylim = c(-3.3, 3.8)) +
  theme_void()

ggsave("results/dag.png", p, width = 8.5, height = 5.5, dpi = 300, bg = "white")
ggsave("results/dag.pdf", p, width = 8.5, height = 5.5)
