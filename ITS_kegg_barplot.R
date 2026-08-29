setwd('/data/TalenWang/Codes/02_myDepression_ITS/plots')
.libPaths(c("/data/TalenWang/Envs/miniconda3/envs/r452/lib/R/library", "/data/TalenWang/Envs/miniconda3/envs/py39/lib/R/library"))

rm(list=ls())
library(ggraph)
library(tidygraph)
library(tidyverse)
library(igraph)
library(shadowtext)
source('../src/00_constant_params.R')
source('../src/myUtils.R')
select = dplyr::select


KO_info = readData('../data/THSBC/ITS_ko_codebook_THSBC.xlsx')

##### ITS_KEGG
res_ITS_KO = readData('../results/THSBC/17_ITS_KO_Met/THSBC_ITS_GLMM_allKOs.xlsx')

top10_KO = res_ITS_KO %>% top_n(10, abs_beta)
top10_ITS_KO = top10_KO %>% inner_join(KO_info, by=c('outcome'='ID'))  %>%  rename(kegg_name=name)
top10_ITS_KO$micro_name = 'Saccharomyces'

top10_ITS_KO = top10_ITS_KO %>% arrange(beta)
top10_ITS_KO$kegg_name = factor(top10_ITS_KO$kegg_name, levels=top10_ITS_KO$kegg_name)

##### GDCA_KEGG
res_GDCA_KO = readData('../results/THSBC/17_ITS_KO_Met/THSBC_Met_GLMM_allKOs.xlsx')  %>%  filter(outcome=='MEDN1904')

top10_GDCA_KO = res_GDCA_KO %>% top_n(10, abs_beta)
top10_GDCA_KO = top10_GDCA_KO %>% inner_join(KO_info, by=c('expo'='ID'))  %>%  rename(kegg_name=name)
top10_GDCA_KO$met_name = 'GDCA'

top10_GDCA_KO = top10_GDCA_KO %>% arrange(beta)
top10_GDCA_KO$kegg_name = factor(top10_GDCA_KO$kegg_name, levels=top10_GDCA_KO$kegg_name)



# 绘制
p1 <- ggplot(top10_ITS_KO, aes(x = kegg_name, y = beta)) +
    # 双向条形图
  geom_bar(aes(fill=beta>=0), stat = "identity", width = 0.7, show.legend = FALSE) +
  # 颜色映射：正值红色，负值蓝色
  scale_fill_manual(values = c("TRUE" = "#e5796d", "FALSE" = "#6aabd6")) +
  # 0基线
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.5) +

  # 坐标轴
  scale_y_continuous(breaks=seq(-0.8, 0.8, by=0.2)) +


  geom_text(
    aes(label = kegg_name, y=ifelse(beta>0, beta-0.01, beta+0.01)),
    hjust = ifelse(top10_ITS_KO$beta >= 0, 1, 0), 
    size = 4.5,
    color = "black"
  ) +
  # 主题调整
  coord_flip() +  # 横向显示，name在y轴
  labs(x = NULL, y = "Coefficient with Saccharomyces") +
  theme_minimal() +
  theme(
    axis.title.x = element_text(size = 14),      # 标签大小
    axis.text.x = element_text(size = 12, angle=0, hjust=0),
    axis.text.y = element_blank(),
    axis.line.x = element_line(linewidth = 0.75),
    axis.ticks.x = element_line(linewidth = 0.5),
    panel.grid.major = element_blank(),        # 去除网格线
    panel.grid.minor = element_blank(),
    # 图例设置
    legend.position = "none",           # 图例位置
  )

ggsave('./FunctionAnalysis/ITS_kegg_bar_plot.pdf', p1, w=6, h=4)


p <- ggplot(top10_GDCA_KO, aes(x = kegg_name, y = beta)) +
    # 双向条形图
  geom_bar(aes(fill=beta>=0), stat = "identity", width = 0.7, show.legend = FALSE) +
  # 颜色映射：正值红色，负值蓝色
  scale_fill_manual(values = c("TRUE" = "#e5796d", "FALSE" = "#6aabd6")) +
  # 0基线
  geom_hline(yintercept = 0, color = "gray30", linewidth = 0.5) +

  # 坐标轴
  scale_y_continuous(breaks=seq(-0.08, 0.08, by=0.02)) +

  geom_text(
    aes(label = kegg_name, y=ifelse(beta>0, beta-0.001, beta+0.001)),
    hjust = ifelse(top10_GDCA_KO$beta >= 0, 1, 0), 
    size = 4.5,
    color = "black"
  ) +
  # 主题调整
  coord_flip() +  # 横向显示，name在y轴
  labs(x = NULL, y = "Coefficient with GDCA") +
  theme_minimal() +
  theme(
    axis.title.x = element_text(size = 14),      # 标签大小
    axis.text.x = element_text(size = 12, angle=0, hjust=0),
    axis.text.y = element_blank(),
    axis.line.x = element_line(linewidth = 0.75),
    axis.ticks.x = element_line(linewidth = 0.5),
    panel.grid.major = element_blank(),        # 去除网格线
    panel.grid.minor = element_blank(),
    # 图例设置
    legend.position = "none",           # 图例位置
  )

ggsave('./FunctionAnalysis/GDCA_kegg_bar_plot.pdf', p, w=6, h=4)
