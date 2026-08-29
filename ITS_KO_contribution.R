setwd('/data/TalenWang/Codes/02_myDepression_ITS/plots')
.libPaths(c("/data/TalenWang/Envs/miniconda3/envs/r452/lib/R/library", "/data/TalenWang/Envs/miniconda3/envs/py39/lib/R/library"))

rm(list=ls())
source('../src/00_constant_params.R')
source('../src/myUtils.R')
select = dplyr::select


### ITS genus contribution
genus_contrib = readData('../results/THSBC/17_ITS_KO_Met/THSBC_ko04979_ITS_genus_contrib.xlsx')
top10_ITS_KO = head(genus_contrib, 10)

top10_ITS_KO = top10_ITS_KO  %>%  
    mutate(genus = sub('^g__', '', genus))  %>% 
    mutate(genus = factor(genus, levels = rev(genus)))

# 绘制
p1 <- ggplot(top10_ITS_KO, aes(x = genus, y = contrib)) +
    # 双向条形图
  geom_bar(stat = "identity", width = 0.7, show.legend = FALSE, fill = "#d24b3c") +
  # 坐标轴
  scale_y_continuous(breaks=seq(0, 0.5, by=0.1)) +

  # geom_text(
  #   aes(label = genus, y=-0.01),
  #   hjust = 1, 
  #   size = 4,
  #   color = "black"
  # ) +
  # 主题调整
  coord_flip() +  # 横向显示，name在y轴
  labs(x = NULL, y = "Contribution") +
  theme_minimal() +
  theme(
    axis.title.x = element_text(size = 12),      # 标签大小
    axis.text.x = element_text(size = 10, angle=0, hjust=0.5),
    axis.text.y = element_text(size = 10, angle=0, hjust=1),
    axis.line.x = element_line(linewidth = 0.75),
    axis.ticks.x = element_line(linewidth = 0.5),
    panel.grid.major = element_blank(),        # 去除网格线
    panel.grid.minor = element_blank(),
    # 图例设置
    legend.position = "none",           # 图例位置
  )

ggsave('./FunctionAnalysis/ITS_genus_KO_contribution_bar_plot.pdf', p1, w=2.5, h=3)


