setwd("D:/科研/01文章/垃圾填埋场-病毒/病毒-ARGs/投稿/01Nat_Com/验证实验数据分析/数据作图/host/prophage")

library(readxl)
library(tidyverse)

# =====================================================
# 1. Read data
# =====================================================

df <- readxl::read_excel("prophage-host-effect2.xlsx")

# 第5列到最后一列
variables <- names(df)[5:ncol(df)]

# 仅保留包含完整分类信息的MAG
# 排除最后4个重复的MAG列
variables <- variables[str_count(variables, "/") == 2]

# =====================================================
# 2. Select samples
# =====================================================

# 使用全部样本
# df_sub <- df

# 如果需要单独分析某种处理，可使用以下代码
# df_sub <- df %>% filter(Treat == "NH4Cl")
 df_sub <- df %>% filter(Treat == "Erythromycin")
# df_sub <- df %>% filter(Treat == "Erythromycin")

# Check selected samples
print(df_sub[, c("Sample", "Group", "Treat")])

# =====================================================
# 3. Convert to long format
# =====================================================

df_long <- df_sub %>%
  pivot_longer(
    cols = all_of(variables),
    names_to = "Variable",
    values_to = "lnRR"
  ) %>%
  mutate(lnRR = as.numeric(lnRR)) %>%
  filter(is.finite(lnRR))

# =====================================================
# 4. Calculate arithmetic means and 95% CI
# =====================================================

results <- df_long %>%
  group_by(Variable) %>%
  summarise(
    n = n(),
    Mean = mean(lnRR),
    SD = sd(lnRR),
    SE = SD / sqrt(n),
    
    Lower_CI = if (n() >= 2)
      mean(lnRR) - qt(0.975, n() - 1) * SE
    else NA_real_,
    
    Upper_CI = if (n() >= 2)
      mean(lnRR) + qt(0.975, n() - 1) * SE
    else NA_real_,
    
    P_value = if (n() >= 2 && sd(lnRR) > 0)
      t.test(lnRR, mu = 0)$p.value
    else NA_real_,
    
    .groups = "drop"
  ) %>%
  mutate(
    P_adjusted = p.adjust(P_value, method = "BH"),
    
    Significance = case_when(
      is.na(P_value) ~ "NA",
      P_value < 0.001 ~ "***",
      P_value < 0.01 ~ "**",
      P_value < 0.05 ~ "*",
      TRUE ~ "ns"
    )
  )

# Verify arithmetic means against the original data
check_means <- sapply(
  df_sub[variables],
  function(x) mean(as.numeric(x), na.rm = TRUE)
)

print(check_means, digits = 8)

# =====================================================
# 5. Bacterial phylum classification
# =====================================================

# 从列名中提取MAG、Phylum和Genus
results <- results %>%
  mutate(
    MAG = str_split_fixed(Variable, "/", 3)[, 1],
    Phylum = str_split_fixed(Variable, "/", 3)[, 2],
    Genus = str_split_fixed(Variable, "/", 3)[, 3]
  )

# Preserve original Excel order
results <- results %>%
  mutate(
    Variable = factor(
      Variable,
      levels = rev(variables)
    )
  ) %>%
  arrange(match(as.character(Variable), variables))

# 森林图纵坐标显示MAG名称和属名
variable_labels <- setNames(
  paste0(results$MAG, " / ", results$Genus),
  as.character(results$Variable)
)

# Check phylum classification
print(table(results$Phylum))

# =====================================================
# 6. Bacterial phylum colors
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

results <- results %>%
  mutate(
    Phylum = factor(
      Phylum,
      levels = names(group_colors)
    )
  )

# =====================================================
# 7. Forest plot
# =====================================================

xmin <- min(results$Lower_CI, 0, na.rm = TRUE)
xmax <- max(results$Upper_CI, 0, na.rm = TRUE)

xrange <- xmax - xmin
text_position <- xmax + xrange * 0.08

p <- ggplot(
  results,
  aes(
    x = Mean,
    y = Variable,
    color = Phylum
  )
) +
  
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey50",
    linewidth = 0.5
  ) +
  
  geom_errorbar(
    aes(
      xmin = Lower_CI,
      xmax = Upper_CI
    ),
    orientation = "y",
    width = 0.2,
    linewidth = 0.8
  ) +
  
  geom_point(size = 3) +
  
  geom_text(
    aes(
      x = text_position,
      label = Significance
    ),
    color = "black",
    size = 3
  ) +
  
  scale_color_manual(
    values = group_colors
  ) +
  
  scale_y_discrete(
    labels = variable_labels
  ) +
  
  scale_x_continuous(
    expand = expansion(mult = c(0.05, 0.15))
  ) +
  
  labs(
    title = "Erythromycin",
    x = "Effect size (lnRR)",
    y = NULL,
    color = "Bacterial phylum"
  ) +
  
  theme_classic(base_size = 11) +
  
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    ),
    
    axis.text = element_text(color = "black"),
    axis.text.y = element_text(size = 9),
    
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank(),
    
    legend.position = "bottom",
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 10),
    
    plot.margin = margin(10, 15, 10, 10)
  ) +
  
  guides(
    color = guide_legend(
      nrow = 2,
      byrow = TRUE
    )
  )

print(p)

# =====================================================
# 8. Save figures and statistics
# =====================================================

ggsave(
  "Prophage_host_effect_Erythromycin.pdf",
  plot = p,
  width = 8,
  height = 10
)

ggsave(
  "Prophage_host_effect_Erythromycin.png",
  plot = p,
  width = 8,
  height = 10,
  dpi = 600
)

write.csv(
  results,
  "Prophage_host_effect_Erythromycin_statistics.csv",
  row.names = FALSE
)

print(results, n = Inf)


