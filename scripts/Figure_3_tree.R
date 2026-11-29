library(ggtree)
library(treeio)
library(ggplot2)
library(dplyr)
library(grid)

setwd("/Users/hugo/Documents/virus_vih/")

# ============================================================
# 1. Load BEAST tree
# ============================================================

beast <- read.beast("virus_vih.tree")

# ============================================================
# 2. Define country colors
# ============================================================

location_colors <- c(
  "AO" = "red",
  "BE" = "blue",
  "CI" = "green",
  "CM" = "purple",
  "DE" = "orange",
  "ES" = "pink",
  "FR" = "cyan",
  "GB" = "magenta",
  "GH" = "#00853F",
  "GW" = "brown",
  "KR" = "darkorange",
  "NG" = "#66C2A5",
  "PK" = "darkgray",
  "RU" = "black",
  "SE" = "darkblue",
  "SN" = "lightgreen",
  "US" = "lightblue",
  "KP" = "yellow",
  "RK" = "lightcoral"
)

# ============================================================
# 3. Verify ancestral geographic states
# ============================================================

tree_data <- as_tibble(beast)

print(colnames(tree_data))

if (!"location" %in% colnames(tree_data)) {
  stop("The BEAST tree does not contain a location annotation.")
}

print(table(tree_data$location, useNA = "ifany"))

cat("\nNigeria nodes:\n")

print(
  tree_data %>%
    filter(location == "NG") %>%
    select(node, label, location)
)

# Check for missing colors

missing <- setdiff(
  unique(na.omit(tree_data$location)),
  names(location_colors)
)

if (length(missing) > 0) {
  stop(
    paste("Missing colors:", paste(missing, collapse = ", "))
  )
}

# ============================================================
# 4. Reconstruct time-scaled phylogeographic tree
# ============================================================

metadata <- read.csv("virus_vih.csv")

most_recent_date <- max(
  as.numeric(metadata$collection_dates),
  na.rm = TRUE
)

p <- ggtree(
  beast,
  layout = "rectangular",
  mrsd = paste0(most_recent_date, "-12-31"),
  color = "gray60",
  size = 0.4
) +
  geom_point(
    aes(fill = location),
    shape = 21,
    color = "black",
    size = 2.4,
    stroke = 0.35
  ) +
  scale_fill_manual(
    name = "Locations",
    values = location_colors,
    breaks = sort(unique(na.omit(tree_data$location))),
    na.value = "gray80",
    na.translate = FALSE
  ) +
  theme_tree2() +
  labs(x = "Year") +
  theme(
    legend.position = "right",
    legend.title = element_text(
      size = 12,
      face = "bold"
    ),
    legend.text = element_text(size = 10),
    legend.key.size = unit(0.45, "cm"),
    legend.background = element_rect(
      fill = "white",
      color = "black",
      linewidth = 0.3
    ),
    axis.text.x = element_text(
      size = 10,
      color = "black"
    ),
    axis.title.x = element_text(size = 11),
    plot.background = element_rect(
      fill = "white",
      color = NA
    )
  ) +
  guides(
    fill = guide_legend(
      override.aes = list(size = 3.5)
    )
  )

print(p)

# ============================================================
# 5. Export corrected figure
# ============================================================

ggsave(
  "Figure_3C_corrected.pdf",
  plot = p,
  width = 14,
  height = 9
)

ggsave(
  "Figure_3C_corrected.svg",
  plot = p,
  width = 14,
  height = 9
)

ggsave(
  "Figure_3C_corrected.png",
  plot = p,
  width = 14,
  height = 9,
  dpi = 600
)
