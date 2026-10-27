library(ggplot2)
library(showtext)

font_add_google("Fira Sans", "firasans")
showtext_auto()
showtext_opts(dpi = 300)

hex_angles <- seq(30, 390, by = 60) * pi / 180
hex <- data.frame(x = cos(hex_angles), y = sin(hex_angles))

words <- data.frame(
  initial = c("V", "R", "M"),
  rest    = c("isualization", "egression", "odeling"),
  y       = c(0.40, 0.02, -0.34)
)
x_split <- -0.42

p <- ggplot() +
  geom_polygon(aes(x, y), hex, fill = "#3E9BD4", color = "#0B2E59", linewidth = 3) +
  geom_text(aes(x_split - 0.135, y, label = initial), words,
            size = 15, fontface = "bold", color = "white",
            family = "firasans", hjust = 0.5, vjust = 0.5) +
  geom_text(aes(x_split + 0.01, y - 0.028, label = rest), words,
            size = 9, color = "white",
            family = "firasans", hjust = 0, vjust = 0.5) +
  annotate("text", x = x_split + 0.02, y = 0.205, label = "and",
           size = 5, fontface = "italic", color = "white",
           family = "firasans", hjust = 0, vjust = 0.5) +
  coord_fixed(xlim = c(-0.9, 0.9), ylim = c(-1.02, 1.02), expand = FALSE) +
  theme_void() +
  theme(plot.background = element_rect(fill = "transparent", color = NA),
        panel.background = element_rect(fill = "transparent", color = NA),
        plot.margin = margin(0, 0, 0, 0))

ggsave("man/figures/vrm_hex.png", p, width = 3, height = 3 * 2.04 / 1.8,
       dpi = 300, bg = "transparent")

cat("Sticker saved to man/figures/vrm_hex.png\n")
