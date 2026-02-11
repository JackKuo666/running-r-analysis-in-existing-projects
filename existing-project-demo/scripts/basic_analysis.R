# Basic Statistical Analysis
# Author: Research Team
# Date: 2024-01-15

library(tidyverse)
library(here)

# Load data
df <- read_csv(here("data", "sample_data.csv"))

# Basic summary statistics
summary_stats <- df %>%
  group_by(group) %>%
  summarise(
    n = n(),
    mean_value1 = mean(value1),
    sd_value1 = sd(value1),
    mean_value2 = mean(value2),
    sd_value2 = sd(value2)
  )

print(summary_stats)

# T-test for value1
t_test_result <- t.test(value1 ~ group, data = df)
print(t_test_result)

# Simple boxplot
p <- ggplot(df, aes(x = group, y = value1, fill = group)) +
  geom_boxplot() +
  theme_minimal() +
  labs(title = "Value1 by Group", y = "Value1", x = "Group")

ggsave(here("results", "boxplot_value1.png"), p, width = 6, height = 4)
