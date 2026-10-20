
library(readxl)
library(dplyr)
library(ggplot2)
library(gridExtra)
library(scales)

# Read metadata
data <- read_excel("~/Documents/vih_billal/Metadata.xlsx")

data <- data %>%
  rename(
    Marital_status = `Marital status`,
    Education = `Educational level`,
    Risk_factor = `Risk factor`
  ) %>%
  mutate(
    Year = as.factor(Year)
  )

# Function to plot stacked percentages with counts
plot_with_counts <- function(data, variable, panel) {
  
  plot_data <- data %>%
    filter(
      !is.na(Year),
      !is.na(.data[[variable]])
    ) %>%
    count(Year, Category = .data[[variable]], name = "N") %>%
    group_by(Year) %>%
    mutate(
      Percentage = N / sum(N)
    ) %>%
    ungroup()
  
  ggplot(
    plot_data,
    aes(x = Year, y = Percentage, fill = Category)
  ) +
    geom_col(
      color = "black",
      linewidth = 0.25
    ) +
    geom_text(
      aes(label = N),
      position = position_stack(vjust = 0.5),
      size = 3.5,
      color = "black"
    ) +
    scale_y_continuous(
      labels = percent_format(),
      expand = expansion(mult = c(0, 0.02))
    ) +
    scale_fill_brewer(palette = "Set2") +
    labs(
      title = panel,
      x = "Year",
      y = "Percentage",
      fill = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(size = 15),
      axis.title = element_text(size = 13),
      axis.text = element_text(size = 11),
      legend.position = "bottom"
    )
}

# Generate panels
plot_subtypes <- plot_with_counts(data, "Subtypes", "A)")
plot_marital_status <- plot_with_counts(data, "Marital_status", "B)")
plot_education <- plot_with_counts(data, "Education", "C)")
plot_risk_factor <- plot_with_counts(data, "Risk_factor", "D)")
plot_gender <- plot_with_counts(data, "Sex", "E)")

# Combine Figure 1
figure1 <- arrangeGrob(
  plot_subtypes,
  plot_marital_status,
  plot_education,
  plot_risk_factor,
  plot_gender,
  nrow = 3,
  ncol = 2
)

grid::grid.newpage()
grid::grid.draw(figure1)

# Export
ggsave(
  "Figure_1_revised.pdf",
  figure1,
  width = 12,
  height = 14
)

ggsave(
  "Figure_1_revised.png",
  figure1,
  width = 12,
  height = 14,
  dpi = 300
)
