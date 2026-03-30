# Install and load everything automatically
if (!require("ggplot2")) install.packages("ggplot2")
if (!require("scales"))  install.packages("scales")

library(ggplot2)
library(scales)

# ── Data ──────────────────────────────────────
set.seed(42)
dates     <- seq(as.Date("2008-01-01"), as.Date("2024-12-01"), by = "month")
n         <- length(dates)
x         <- seq(0, 1, length.out = n)
trend     <- 180000 * exp(-((x - 0.35)^2) / 0.05) + 60000
questions <- pmax(trend + rnorm(n, 0, 5000), 0)

records <- data.frame(date = dates, questions = questions)

# Rolling average (base R, no extra packages)
rolling_avg <- rep(NA, n)
for (i in 1:n) {
  rolling_avg[i] <- mean(questions[max(1, i-6):min(n, i+6)])
}
records$rolling_avg <- rolling_avg

# ── Milestones ────────────────────────────────
milestones <- data.frame(
  date  = as.Date(c("2017-06-01","2022-11-01","2023-03-01",
                    "2023-08-01","2025-02-01","2025-03-01")),
  label = c("Transformer","ChatGPT","GPT-4",
            "Cursor/AI IDEs","Claude Code","GitHub Copilot Agent"),
  color = c("#4C72B0","#DD8452","#55A868","#C44E52","#8172B2","#937860"),
  stringsAsFactors = FALSE
)

# ── Plot ──────────────────────────────────────
ggplot(records, aes(x = date)) +
  geom_bar(aes(y = questions), stat = "identity", fill = "#a8c8e8", alpha = 0.7) +
  geom_line(aes(y = rolling_avg, color = "12-month rolling avg"), linewidth = 1.2, na.rm = TRUE) +
  scale_color_manual(name = NULL, values = c("12-month rolling avg" = "#1f4e79")) +
  geom_vline(data = milestones, aes(xintercept = date),
             linetype = "dashed", linewidth = 0.8, color = milestones$color) +
  geom_text(data = milestones,
            aes(x = date, y = max(records$questions) * 0.95, label = label),
            angle = 90, hjust = 1, vjust = -0.3,
            size = 2.8, color = milestones$color, fontface = "bold") +
  scale_y_continuous(labels = comma) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  labs(title = "Stack Overflow Monthly Questions (2008-2024)",
       subtitle = "with AI Milestone Markers",
       x = "Date", y = "Questions per Month") +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 11, color = "gray40"),
        legend.position = "top",
        panel.grid.minor = element_blank())
