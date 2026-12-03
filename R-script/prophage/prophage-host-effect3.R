setwd("D:/科研/01文章/垃圾填埋场-病毒/病毒-ARGs/投稿/01Nat_Com/验证实验数据分析/数据作图/host/prophage")

library(readxl)
library(tidyverse)

# =====================================================
# 1. Read data
# =====================================================

df <- readxl::read_excel("prophage-host-effect3.xlsx")

# Preserve original Excel order
df <- df %>%
  mutate(
    Genus = factor(Genus, levels = unique(Genus))
  )

# =====================================================
# 2. Bacterial phylum colors
# =====================================================

group_colors <- c(
  "Bacillota"          = "#8DD3C8",
  "Bacteroidota"       = "#FFFFB4",
  "Bacteroidota_A"     = "#BEBADB",
  "Desulfobacterota"   = "#FB8071",
  "Desulfobacterota_I" = "#82B3D4",
  "Pseudomonadota"     = "#FDB563",
  "Spirochaetota"      = "#B3DE68",
  "Verrucomicrobiota"  = "#FDCDE5"
)

df <- df %>%
  mutate(
    Phylum = factor(
      Phylum,
      levels = names(group_colors)
    )
  )

# =====================================================
# 3. Bar plot
# =====================================================

p <- ggplot(
  df,
  aes(
    x = Genus,
    y = Number,
    fill = Phylum
  )
) +
  
  geom_col(
    width = 0.7,
    color = "black",
    linewidth = 0.3
  ) +
  
  geom_text(
    aes(label = Number),
    vjust = -0.5,
    size = 3.5
  ) +
  
  scale_fill_manual(
    values = group_colors
  ) +
  
  scale_y_continuous(
    breaks = seq(0, max(df$Number) + 1, by = 2),
    expand = expansion(mult = c(0, 0.12))
  ) +
  
  labs(
    x = NULL,
    y = "Number",
    fill = "Bacterial phylum"
  ) +
  
  theme_classic(base_size = 12) +
  
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 10,
      color = "black",
      face = "italic"
    ),
    
    axis.text.y = element_text(
      size = 11,
      color = "black"
    ),
    
    axis.title.y = element_text(size = 12),
    
    legend.position = "bottom",
    legend.text = element_text(size = 10),
    legend.title = element_text(size = 11),
    
    plot.margin = margin(10, 15, 10, 10)
  ) +
  
  guides(
    fill = guide_legend(
      nrow = 2,
      byrow = TRUE
    )
  )

print(p)

# =====================================================
# 4. Save figures
# =====================================================

ggsave(
  "prophage-host-effect3.pdf",
  plot = p,
  width = 8,
  height = 5
)

ggsave(
  "prophage-host-effect3.png",
  plot = p,
  width = 8,
  height = 5,
  dpi = 600
)


