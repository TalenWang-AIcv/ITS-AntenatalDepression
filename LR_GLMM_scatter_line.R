setwd('/data/TalenWang/Codes/02_myDepression_ITS/plots')
.libPaths(c("/data/TalenWang/Envs/miniconda3/envs/r452/lib/R/library","/data/TalenWang/Envs/miniconda3/envs/py39/lib/R/library"))

rm(list=ls())
source('../src/00_constant_params.R')
source('../src/myUtils.R')

library(dplyr)
library(openxlsx)
library(ggplot2)
library(ggrepel)
library(ggpubr)
library(tidyverse)
library(grid)

### Genus ###
THSBC_ITS_genus_GB  = read.xlsx('./LR_GLMM/THSBC_ITS_EPDS_sig4post.xlsx', sheet=1)
HBC_ITS_genus_GB  = read.xlsx('./LR_GLMM/HBC_ITS_genus_asinz_EPDS_samename.xlsx', sheet=1)
THSBC_ITS_genus_GB = THSBC_ITS_genus_GB %>%  select('name', 'THSBC_beta'='beta', 'THSBC_pv'='pv', 'THSBC_FDR'='pv_adj_FDR') 
HBC_ITS_genus_GB = HBC_ITS_genus_GB %>%  select('name', 'HBC_beta'='beta', 'HBC_pv'='pv', 'HBC_FDR'='pv_adj_FDR')

THSBC_HBC_genus = intersect(THSBC_ITS_genus_GB$name, HBC_ITS_genus_GB$name)
THSBC_genus = THSBC_ITS_genus_GB  %>%  filter(name %in% THSBC_HBC_genus)
HBC_genus = HBC_ITS_genus_GB  %>%  filter(name %in% THSBC_HBC_genus)

### 相关性测试 ###
cor.test(THSBC_genus$THSBC_beta, HBC_genus$HBC_beta, method='pearson')    # p-value = 0.9391  (19)


### Family ###
THSBC_ITS_family_GB = read.xlsx('./LR_GLMM/THSBC_ITS_family_EPDS_sig4post.xlsx', sheet=1)
HBC_ITS_family_GB = read.xlsx('./LR_GLMM/HBC_ITS_family_asinz_EPDS_samename.xlsx', sheet=1)
THSBC_ITS_family_GB = THSBC_ITS_family_GB %>%  select('name', 'THSBC_beta'='beta', 'THSBC_pv'='pv', 'THSBC_FDR'='pv_adj_FDR') 
HBC_ITS_family_GB = HBC_ITS_family_GB %>%  select('name', 'HBC_beta'='beta', 'HBC_pv'='pv', 'HBC_FDR'='pv_adj_FDR')

THSBC_HBC_family = intersect(THSBC_ITS_family_GB$name, HBC_ITS_family_GB$name)
THSBC_family = THSBC_ITS_family_GB  %>%  filter(name %in% THSBC_HBC_family)
HBC_family = HBC_ITS_family_GB  %>%  filter(name %in% THSBC_HBC_family)

### 相关性测试 ###
cor.test(THSBC_family$THSBC_beta, HBC_family$HBC_beta, method='pearson')    # p-value = 0.04461  (14)


### Order ###
THSBC_ITS_order_GB = read.xlsx('./LR_GLMM/THSBC_ITS_order_EPDS_sig4post.xlsx', sheet=1)
HBC_ITS_order_GB = read.xlsx('./LR_GLMM/HBC_ITS_order_asinz_EPDS_samename.xlsx', sheet=1)
THSBC_ITS_order_GB = THSBC_ITS_order_GB %>%  select('name', 'THSBC_beta'='beta', 'THSBC_pv'='pv', 'THSBC_FDR'='pv_adj_FDR') 
HBC_ITS_order_GB = HBC_ITS_order_GB %>%  select('name', 'HBC_beta'='beta', 'HBC_pv'='pv', 'HBC_FDR'='pv_adj_FDR')

THSBC_HBC_order = intersect(THSBC_ITS_order_GB$name, HBC_ITS_order_GB$name)
THSBC_order = THSBC_ITS_order_GB  %>%  filter(name %in% THSBC_HBC_order)
HBC_order = HBC_ITS_order_GB  %>%  filter(name %in% THSBC_HBC_order)

### 相关性测试 ###
cor.test(THSBC_order$THSBC_beta, HBC_order$HBC_beta, method='pearson')    # p-value = 0.9684  (15)


THSBC_df = rbind(THSBC_genus, THSBC_family, THSBC_order)
HBC_df = rbind(HBC_genus, HBC_family, HBC_order)
cor.test(THSBC_df$THSBC_beta, HBC_df$HBC_beta, method='pearson')    # p-value = 0.2455  (48)

pdata = THSBC_df  %>%  inner_join(HBC_df, by=c('name'))


#############################################################
# 1. 先算象限
pdata_cls <- pdata %>%
  mutate(quadrant = case_when(
            THSBC_beta >= 0 & HBC_beta >= 0 ~ "I",
            THSBC_beta >= 0 & HBC_beta <  0 ~ "IV",
            THSBC_beta <  0 & HBC_beta >= 0 ~ "II",
            TRUE                            ~ "III"),
         colors=case_when(quadrant=='I'  ~ 'Pos',
                         quadrant=='III' ~ 'Neg',
                         TRUE ~ 'non'),
         name=sub('__','_',name),
         type=substr(name, 1, 1),
         type=case_when(type=='g' ~ 'Genus',
                        type=='f' ~ 'Family',
                        type=='o' ~ 'Order')
  )

# 2. 画图
p1 <- ggplot(pdata_cls, aes(x=THSBC_beta, y=HBC_beta)) +
  # 2.1 十字线
  geom_vline(xintercept = 0, colour = "gray", linetype = "dashed", linewidth = 0.4) +
  geom_hline(yintercept = 0, colour = "gray", linetype = "dashed", linewidth = 0.4) +

  # 2.2 按象限上色（第二、四象限灰色）
  geom_point(aes(color = colors, shape = type), alpha = 1, size = 4) +
  scale_color_manual(values = c("Pos" = "#ca4233",
                                "Neg" = "#486ad8",
                                "non" = "#7F7F7F")) + 
  scale_shape_manual(values = c("Genus" = 16,
                                "Family" = 17,
                                "Order" = 18)) + 
  ylim(-1.5, 1.2) +
  xlim(-1.2, 1.5) +

  # 2.3 相关性文字（可选，原位置不动）
  # stat_cor(data=pdata_cls, method = "pearson", r.accuracy = 0.01, p.accuracy = 0.001,
  #          label.x.npc = 0.05, label.y.npc = 1.0,
  #          show.legend = FALSE, color = "#a54c4c", size = 8) +
  # stat_cor(data=pdata_cls  %>%  filter(Class.I == 'AAM'), 
  #          method = "pearson", r.accuracy = 0.01, p.accuracy = 0.01,
  #          label.x.npc = 0.05, label.y.npc = 0.92, 
  #          show.legend = FALSE, color = '#ca4233', size = 8) +

  labs(x = 'Beta Coefficients in THSBC',
       y = 'Beta Coefficients in HBC') +

  theme_classic() +
  theme(panel.grid = element_blank(),
        axis.title = element_text(size = rel(2)),
        axis.text = element_text(size = rel(1.5)),
        legend.position = "top") +   
  geom_text_repel(
    data = pdata_cls %>% filter(quadrant %in% c('I','III')),  # 只选 HBC_pv<0.05 的数据
    aes(label = name),           # 标签内容可改
    size = 3.5,
    segment.color = "grey50",
    segment.size = 0.3,
    box.padding = unit(0.25, "lines"),
    point.padding = unit(0.3, "lines"),
    force = 5,
    show.legend = FALSE
  )

ggsave('./LR_GLMM/THSBC_HBC_GLMM_beta_scatter.pdf', p1, height=6, width=6)


##########################################
# colors_fresh <- c(
#   AAM    = "#F5B8B6",   # 鲜雾玫瑰
#   OAD    = "#B8E4DB",   # 鲜薄荷
#   NTM    = "#D8E8B8",   # 鲜鼠尾草
#   BSD    = "#DDD6E8",   # 鲜丁香
#   HetC   = "#F0C8B0",   # 鲜雾橙
#   AA     = "#B0D4E8",   # 鲜雾蓝
#   CHM    = "#F8D8B0",   # 鲜奶黄
#   HHC    = "#F8D0E0",   # 鲜雾桃
#   Others = "#E8E8E8"    # 亮中性灰
# )


# pdata_cls = pdata_VIP  %>%  filter(method=='GLMM_Binary')
# pdata_cls <- pdata_cls %>%
#   mutate(quadrant = case_when(
#     THSBC_beta >= 0 & HBC_beta >= 0 ~ "I",
#     THSBC_beta >= 0 & HBC_beta <  0 ~ "IV",
#     THSBC_beta <  0 & HBC_beta >= 0 ~ "II",
#     TRUE                            ~ "III"))
# pdata_cls_samedirect = pdata_cls  %>%  filter(quadrant %in% c('I', 'III'))



# pdata_cls_samedirect |>
#   count(Class.I, sort = TRUE) %>%          # 自动按 n 降序
#   mutate(pct = n / sum(n)) %>%             # 计算百分比
#   ggplot(aes(x = "", y = pct, fill = reorder(Class.I, pct))) +
#   geom_col(width = 2, color = "white") +   # 白色边框更清爽
#   coord_polar(theta = "y") +
#   geom_label_repel(
#     aes(label = scales::percent(pct, accuracy = 0.1),
#         x = 1.0),                       # 半径外推
#     position  = position_stack(vjust = 0.5),
#     size      = 10,
#     box.padding    = unit(0.25, "lines"),
#     point.padding  = unit(0.3, "lines"),
#     segment.size   = 1,                # 引导线粗细
#     segment.curvature = -0.2,
#     force          = 3,                  # 避让力度
#     show.legend    = FALSE
#   ) +
#   labs(x = NULL, y = NULL, fill = "Class.I") +
#   scale_fill_manual(values = colors_fresh) +
#   theme_void() +
#   theme(
#     legend.position  = "right",
#     legend.title     = element_text(size = 26),
#     legend.text      = element_text(size = 20),
#     legend.key.size  = unit(2, "lines")
#   )

# ggsave('../results/VIP/03_THSBC_VIP_HBC_samedirect_static.pdf')


# pdata_statics = sort(table(pdata_cls$Class.I), decreasing = T)[1:3]  %>%  as.data.frame()
# pdata_samedirect_statics = sort(table(pdata_cls_samedirect$Class.I), decreasing = T)[1:3]  %>%  as.data.frame()
# pdata_samedirect_statics = pdata_samedirect_statics  %>%  left_join(pdata_statics, by='Var1')

# pdata_samedirect_statics$pct = pdata_samedirect_statics$Freq.x / pdata_samedirect_statics$Freq.y

# library(tidyverse)

# plot_df <- pdata_samedirect_statics %>%
#   transmute(Var1,
#             col_segment = pct,
#             gray_segment = 1 - pct) %>%
#   pivot_longer(-Var1, names_to = "segment", values_to = "value") %>%
#   # 彩色段再按 Var1 细分，灰色段统一叫 "gray"
#   mutate(fill_group = if_else(segment == "col_segment", Var1, "gray")) %>%
#   mutate(fill_group = factor(fill_group,
#                              levels = c("gray", "AAM", "OAD", "NTM")))  # 顺序：灰→彩

# # 指定颜色
# col_map <- c("AAM" = "#F5B8B6",
#              "OAD" = "#B8E4DB",
#              "NTM" = "#D8E8B8",
#              "gray" = "gray80")

# p_bar <- ggplot(plot_df, aes(x = Var1, y = value, fill = fill_group)) +
#   geom_col(width = 0.5, color = "white") +
#   scale_fill_manual(values = col_map) +
#   scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
#   labs(x = NULL, y = "Proportion") +
#   theme_minimal(base_size = 20) +
#   theme(legend.position = "none",
#         axis.text = element_text(color='black'))

# print(p_bar)
# ggsave('../results/VIP/03_THSBC_VIP_HBC_samedirect_static_ClassI.pdf', p_bar, width = 3, height = 3, bg = "transparent")


# ############### Plot THSBC - HBC Correlation  ###############
# colorset_fill = c("positive"="#FB8072", "negative"="#80B1D3","null"="#a9a9a9")
# colorset_meth = c("GLMM_Binary"= "#B7C4B2", 'Logistic_V1'="#E5B9B3", 'Logistic_V2'='#A8B6BF', 'Logistic_V3'='#fbd297') 

# met_cls = 'NTM'
# pdata_cls = pdata_VIP  %>%  filter(Class.I == met_cls) 
# # pdata_cls = pdata_VIP  %>%  filter(Class.I %in% c('AAM', 'OAD', 'NTM'))
# p1 <- ggplot(pdata_cls, aes(x = THSBC_beta, y = HBC_beta, color = method)) +
#   geom_point(alpha = 1, size = 3) +
#   # 添加回归线
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls  %>%  filter(method == 'GLMM_Binary'),
#               method = 'lm', alpha = 0.15, color = '#74a95f', 
#               fill = '#daeed2', se = TRUE) +
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls  %>%  filter(method == 'Logistic_V1'),
#               method = 'lm', alpha = 0.15, color = '#dc7668', 
#               fill = '#f1ccc7', se = TRUE) +
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls  %>%  filter(method == 'Logistic_V2'),
#               method = 'lm', alpha = 0.15, color = '#6ca2c4', 
#               fill = '#abc0ce', se = TRUE) +
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls  %>%  filter(method == 'Logistic_V3'),
#               method = 'lm', alpha = 0.15, color = '#f5b55a', 
#               fill = '#f7d6a7', se = TRUE) +
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls,
#               method = 'lm', alpha = 0.15, color = '#d33524', 
#               fill = '#FEB29B', se = TRUE) +
#   scale_color_manual(values = colorset_meth, name = "Method") +
#   # 添加相关性统计
#   stat_cor(data=pdata_cls, 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.001,
#            label.x.npc = 0.05, label.y.npc = 1.0, 
#            show.legend = FALSE, color = '#F44336', size = 8) +
#   stat_cor(data=pdata_cls  %>%  filter(method == 'GLMM_Binary'), 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.01,
#            label.x.npc = 0.05, label.y.npc = 0.92, 
#            show.legend = FALSE, color = '#74a95f', size = 8) +
#   stat_cor(data=pdata_cls  %>%  filter(method == 'Logistic_V1'), 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.01,
#            label.x.npc = 0.05, label.y.npc = 0.84, 
#            show.legend = FALSE, color = '#dc7668', size = 8) +
#   stat_cor(data=pdata_cls  %>%  filter(method == 'Logistic_V2'), 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.01,
#            label.x.npc = 0.05, label.y.npc = 0.76, 
#            show.legend = FALSE, color = '#6ca2c4', size = 8) +
#   stat_cor(data=pdata_cls  %>%  filter(method == 'Logistic_V3'), 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.01,
#            label.x.npc = 0.05, label.y.npc = 0.68, 
#            show.legend = FALSE, color = '#f5b55a', size = 8) +
#   labs(x = 'Beta Coefficients in THSBC', 
#        y = 'Beta Coefficients in HBC') +
#   theme_classic() +
#   theme(panel.grid = element_blank(),
#         strip.background = element_blank(),
#         strip.text = element_text(size = rel(1.5), hjust = 0, face = 'bold'),
#         axis.title = element_text(size = rel(2)),
#         axis.text = element_text(size = rel(1.5)),
#         legend.position = "top",
#         legend.box = "horizontal") +
#   theme(
#     legend.box = "vertical",
#     legend.box.just = "left",
#     legend.box.spacing = unit(0.15, "cm"),     # 减少两个图例组之间的间距
#     legend.spacing.y = unit(0.05, "cm"),       # 减少图例项之间的垂直间距
#     legend.spacing.x = unit(0.1, "cm"),        # 减少图例项之间的水平间距
#     legend.margin = ggplot2::margin(2, 2, 2, 2, "pt"),  # 减少外边距
#     legend.text = element_text(size = 15),       # 缩小文字
#     legend.title = element_text(size = 16, face = "bold")  # 缩小标题
#   )
# p1
# # ggsave(paste0('../results/VIP/03_Met_THSBC_HBC_corhorts_correlation_', met_cls, '.pdf'), p1, height=5, width=6.5)
# ggsave(paste0('../results/VIP/03_THSBC_HBC_Met(50)_corhorts_correlation.pdf'), p1, height=6, width=7)

# met_cls = 'OAD'
# pdata_cls = pdata_VIP  %>%  filter(Class.I == met_cls) 
# p2 <- ggplot(pdata_cls, aes(x = THSBC_beta, y = HBC_beta, color = method)) +
#   geom_point(alpha = 1, size = 3) +
#   # 添加回归线
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls  %>%  filter(method == 'GLMM_Binary'),
#               method = 'lm', alpha = 0.15, color = '#74a95f', 
#               fill = '#daeed2', se = TRUE) +
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls  %>%  filter(method == 'Logistic_V1'),
#               method = 'lm', alpha = 0.15, color = '#dc7668', 
#               fill = '#f1ccc7', se = TRUE) +
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls  %>%  filter(method == 'Logistic_V2'),
#               method = 'lm', alpha = 0.15, color = '#6ca2c4', 
#               fill = '#abc0ce', se = TRUE) +
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls  %>%  filter(method == 'Logistic_V3'),
#               method = 'lm', alpha = 0.15, color = '#f5b55a', 
#               fill = '#f7d6a7', se = TRUE) +
#   geom_smooth(aes(x = THSBC_beta, y = HBC_beta), data=pdata_cls,
#               method = 'lm', alpha = 0.15, color = '#d33524', 
#               fill = '#FEB29B', se = TRUE) +
#   scale_color_manual(values = colorset_meth, name = "Method") +
#   # 添加相关性统计
#   stat_cor(data=pdata_cls, 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.001,
#            label.x.npc = 0.05, label.y.npc = 1.0, 
#            show.legend = FALSE, color = '#F44336', size = 8) +
#   stat_cor(data=pdata_cls  %>%  filter(method == 'GLMM_Binary'), 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.01,
#            label.x.npc = 0.05, label.y.npc = 0.9, 
#            show.legend = FALSE, color = '#74a95f', size = 8) +
#   stat_cor(data=pdata_cls  %>%  filter(method == 'Logistic_V1'), 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.01,
#            label.x.npc = 0.05, label.y.npc = 0.8, 
#            show.legend = FALSE, color = '#dc7668', size = 8) +
#   stat_cor(data=pdata_cls  %>%  filter(method == 'Logistic_V2'), 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.01,
#            label.x.npc = 0.05, label.y.npc = 0.7, 
#            show.legend = FALSE, color = '#6ca2c4', size = 8) +
#   stat_cor(data=pdata_cls  %>%  filter(method == 'Logistic_V3'), 
#            method = "pearson", r.accuracy = 0.01, p.accuracy = 0.01,
#            label.x.npc = 0.05, label.y.npc = 0.6, 
#            show.legend = FALSE, color = '#f5b55a', size = 8) +
#   labs(x = 'Beta Coefficients in THSBC', 
#        y = 'Beta Coefficients in HBC') +
#   theme_classic() +
#   theme(panel.grid = element_blank(),
#         strip.background = element_blank(),
#         strip.text = element_text(size = rel(1.5), hjust = 0, face = 'bold'),
#         axis.title = element_text(size = rel(2)),
#         axis.text = element_text(size = rel(1.5)),
#         legend.position = "")

# p2

# ggsave(paste0('../results/VIP/03_Met_THSBC_HBC_corhorts_correlation_', met_cls, '.pdf'), p2, height=5, width=6.5)



# # 手动添加图例
# # 1) 颜色与文本对应表
# legend_tbl <- data.frame(
#   label = c("Overall", "GLMM_Binary", "Logistic_V1",
#             "Logistic_V2", "Logistic_V3"),
#   col   = c("#d33524", "#74a95f", "#dc7668",
#             "#6ca2c4", "#f5b55a")
# )

# # 2) 用 lapply 构造 5 行 grob
# legend_rows <- lapply(seq_len(nrow(legend_tbl)), function(i) {
#   y <- 1 - 0.1 * i
#   grobTree(
#     rectGrob(x = 0.02, y = y, width = 0.2, height = 0.01,
#              gp = gpar(fill = legend_tbl$col[i], col = NA)),
#     textGrob(legend_tbl$label[i], x = 0.2, y = y,
#              just = c("left", "center"),
#              gp = gpar(fontsize = 10))
#   )
# })

# # 3) 整体图例 grob
# legend_grob <- grobTree(
#   textGrob("", x = 0, y = 1,
#            just = c("left", "bottom"),
#            gp = gpar(fontface = "bold", fontsize = 10)),
#   do.call(grobTree, legend_rows)   # 把 5 行合并
# )

# # 4) 贴到图上
# p_top3 <- p1 +
#   annotation_custom(
#     legend_grob,
#     xmin = 0.4,
#     xmax = 0.8,
#     ymin = 1.6,
#     ymax = 4.6
#   )
# p_top3

# ggsave(paste0('../results/VIP/03_THSBC_HBC_Met(50)_corhorts_correlation.pdf'), p_top3, height=6, width=7)

# p_AAM <- p1 +
#   annotation_custom(
#     legend_grob,
#     xmin = -0.25,
#     xmax = 0,
#     ymin = 0.5,
#     ymax = 2
#   )
# p_AAM
# ggsave(paste0('../results/VIP/03_Met_THSBC_HBC_corhorts_correlation_', met_cls, '.pdf'), p_AAM, height=5, width=6.5)

# p_OAD <- p1 +
#   annotation_custom(
#     legend_grob,
#     xmin = 0,
#     xmax = 0.3,
#     ymin = 0.1,
#     ymax = 1.32
#   )
# p_OAD
# ggsave(paste0('../results/VIP/03_Met_THSBC_HBC_corhorts_correlation_', met_cls, '.pdf'), p_OAD, height=5, width=6.5)

# p_NTM <- p1 +
#   annotation_custom(
#     legend_grob,
#     xmin = 0,
#     xmax = 0.3,
#     ymin = 1.5,
#     ymax = 4.6
#   )
# p_NTM
# ggsave(paste0('../results/VIP/03_Met_THSBC_HBC_corhorts_correlation_', met_cls, '.pdf'), p_NTM, height=5, width=6.5)

# ################ Plot Bar ################
# library(ggplot2)
# library(patchwork)

# pdata_statics = pdata  %>%  select(meta_name,sugg_cmpd_name,Class.I,Class.II,Compounds)  %>%  unique()
# pdata_VIP_statics = pdata_VIP  %>%  select(meta_name,sugg_cmpd_name,Class.I,Class.II,Compounds)  %>%  unique()

# THSBC = data.frame(table(pdata_statics$Class.I))
# THSBC$Group = 'THSBC'

# THSBC_VIP = data.frame(table(pdata_VIP_statics$Class.I))
# THSBC_VIP$Group = 'THSBC_VIP'
# THSBC_statics = rbind(THSBC, THSBC_VIP)


# ################## 正负相关堆叠绘制 ##################
# custom_order <- c("AAM","OAD","NTM","BSD","HetC","AA","CHM","Others","HHC")
# df2plot_long <- function(df){
#   # 1. 排序
#   plot_df <- df %>% 
#     arrange(desc(total_num)) %>% 
#     mutate(cls = factor(cls, levels = cls))

#   # 2. 转成长表：pos_num 保持正值，neg_num 取负值
#   plot_long <- plot_df %>% 
#     pivot_longer(c(pos_num, neg_num),
#                 names_to = "direction",
#                 values_to = "value") %>% 
#     mutate(value = ifelse(direction == "neg_num", -value, value))

#   plot_long <- plot_long %>% 
#     mutate(cls = factor(cls, levels = rev(custom_order)))
  
#   return(plot_long)
# }

# THSBC_Met_GB = THSBC_HBC_Met_GB  %>%  select('Class.I','sugg_cmpd_name','THSBC_beta')
# THSBC_Met_GB$THSBC_sign = ifelse(THSBC_Met_GB$THSBC_beta>=0, 1, -1)

# df_THSBC = data.frame(table(THSBC_Met_GB$Class.I, THSBC_Met_GB$THSBC_sign))  %>%  pivot_wider(names_from = Var2, values_from = Freq, names_prefix = "sign_")
# df_THSBC = df_THSBC  %>%  rename('cls'='Var1', 'neg_num'='sign_-1', 'pos_num'='sign_1')

# df177 = THSBC  %>%  select('cls'='Var1', 'total_num'='Freq')
# df177 = df177  %>%  left_join(df_THSBC)


# plot_177 = df2plot_long(df177)
# # 水平条形图
# p3 <- ggplot(plot_177, aes(x = cls, y = value, fill = direction)) +  
#   geom_col(width = 0.5) +                                           
#   coord_flip() +                                        # 条形图横过来
#   scale_fill_manual(values = c(pos_num = "#e98d8d",
#                                neg_num = "#77acd1"),
#                     labels = c(pos_num = "Positive",
#                                neg_num = "Negative")) +
#   theme_minimal() +
#   theme(
#     panel.grid.major = element_blank(),
#     panel.grid.minor = element_blank(),
#     axis.text.y = element_text(colour = "black", size = 14),
#     axis.line.y = element_line(colour = "black"),
#     axis.ticks.y = element_line(colour = "black"),   # 注意tick改成y轴
#     axis.line.x = element_blank(),
#     axis.text.x = element_blank(),
#     legend.position = "none"
#   ) +
#   geom_text(aes(label = ifelse(value == 0, NA, abs(value))),
#             # position = position_stack(vjust = 0.5),
#             # nudge_y = ifelse(value>0, 2, -2),
#             color = "black", size = 5) +
#   labs(x = "", y = "", fill = "")

# ggsave(paste0('../results/VIP/03_THSBC_HBC_Met_statics_(177).pdf'), p3, height=6, width=6)

# ##############################################
# # THSBC_Met_GB_VIP = pdata_VIP_GB  %>%  select('Class.I','sugg_cmpd_name','THSBC_beta')
# # THSBC_Met_GB_VIP$THSBC_sign = ifelse(THSBC_Met_GB_VIP$THSBC_beta>=0, 1, -1)
# THSBC_Met_GB258 = read.xlsx('../results/LR_GLMM/THSBC_Depression_LR_GLMM_Met_FDR0.05_(258).xlsx', sheet=8)
# THSBC_Met_GB258 = THSBC_Met_GB258  %>%  select(Class.I, sugg_cmpd_name, beta)  %>%  mutate(THSBC_sign=ifelse(beta<0, -1, 1))
# THSBC_Met_GB_VIP = THSBC_Met_GB258  %>%  filter(sugg_cmpd_name %in% THSBC_Met_VIP$sugg_cmpd_name)

# df_THSBC = data.frame(table(THSBC_Met_GB_VIP$Class.I, THSBC_Met_GB_VIP$THSBC_sign))  %>%  pivot_wider(names_from = Var2, values_from = Freq, names_prefix = "sign_")
# df_THSBC = df_THSBC  %>%  rename('cls'='Var1', 'neg_num'='sign_-1', 'pos_num'='sign_1')

# THSBC_VIP69 = data.frame(table(THSBC_Met_GB_VIP$Class.I))
# df50 = THSBC_VIP69  %>%  select('cls'='Var1', 'total_num'='Freq')
# df50 = df50  %>%  left_join(df_THSBC)
# ##############################################

# plot_50 = df2plot_long(df50)
# plot_50$cls = as.character(plot_50$cls)
# plot_50 = rbind(plot_50, data.frame(cls=c('HHC', 'HHC'), total_num=c(0, 0), direction=c('pos_num', 'neg_num'), value=c(0, 0)))
# plot_50 <- plot_50 %>% 
#     mutate(cls = factor(cls, levels = rev(custom_order)))
# # 水平条形图
# p4 <- ggplot(plot_50, aes(x = cls, y = value, fill = direction)) +  
#   geom_col(width = 0.5) +                                           
#   coord_flip() +                                        # 条形图横过来
#   scale_fill_manual(values = c(pos_num = "#e98d8d",
#                                neg_num = "#77acd1")) +
#   theme_minimal() +
#   theme(
#     panel.grid.major = element_blank(),
#     panel.grid.minor = element_blank(),
#     axis.text.y = element_blank(),
#     axis.line.y = element_blank(),
#     axis.line.x = element_blank(),
#     axis.text.x = element_blank()) +
#   geom_text(aes(label = ifelse(value == 0, NA, abs(value))),
#             # position = position_stack(vjust = 0.5),
#             color = "black", size = 5) +
#   labs(x = "", y = "", fill = "")

# # ggsave(paste0('../results/VIP/03_THSBC_HBC_VIPMet_statics_(50).pdf'), p4, height=6, width=6)

# # p34 <- p3 + p4 + plot_layout(ncol = 2, widths = c(1, 1))
# library(grid)
# # 2. 构造一条竖直虚线（grobs 对象）
# vline <- grid::linesGrob(x = unit(0.5, "npc"),
#                          y = unit(c(0, 1), "npc"),
#                          gp = grid::gpar(lty = 2, col = "black", lwd = 0.8))

# # 3. 拼接：p1 + 虚线 + p2，宽度比例可微调
# p34 <- (p3 + vline + p4) +
#   plot_layout(widths = c(1, 0.02, 1))   # 0.02 控制虚线厚度比例


# ggsave(paste0('../results/VIP/03_THSBC_HBC_Met_statics_(177-69).pdf'), p34, height=6, width=7)




# # 3. 绘图
# # 垂直条形图
# # p3 <- ggplot(plot_long, aes(cls, value, fill = direction)) +
# #   geom_col(width = 0.5) +
# #   scale_fill_manual(values = c(pos_num = "#bc4040",
# #                                neg_num = "#3d89be"),
# #                     labels = c(pos_num = "Positive",
# #                                neg_num = "Negative")) +
# #   # 1. 去掉灰色网格
# #   theme_minimal() +
# #   theme(
# #     panel.grid.major = element_blank(),
# #     panel.grid.minor = element_blank(),
# #     axis.line = element_line(colour = "black"),  # 2. 轴画成黑色
# #     axis.ticks.x = element_line(colour = "black")) +
# #   # 3. 柱顶标注数值
# #   geom_text(aes(label = ifelse(value==0,NA,abs(value))),            # 取绝对值显示
# #             position = position_stack(vjust = 0.5),
# #             color = "black",
# #             size = 3) +
# #   labs(x = "", y = "", fill = "")


# # 2) 绘制堆叠柱状图
# p2 <- ggplot(THSBC_statics, aes(x = Group, y = Freq, fill = Var1)) +
#   geom_col(width = 0.3) +              # 柱子宽度可改
#   labs(fill = "Class.I") +
#   theme_classic() +
#   theme(panel.grid = element_blank(),
#         strip.background = element_blank(),
#         strip.text = element_text(size = rel(1), hjust = 0, face = 'bold'),
#         axis.title = element_text(size = rel(1), color = 'black'),
#         axis.text = element_text(size = rel(1), color = 'black'),
#         axis.title.x = element_blank(),
#         axis.title.y = element_blank(),
#         legend.position = "right",       # bottom
#         legend.box = "vertical") +      # horizontal
#   scale_fill_brewer(palette = "Set3")   # 选一个你喜欢的配色

# ggsave(paste0('../results/VIP/03_Met_THSBC_HBC_corhorts_statics.pdf'), p2, height=6, width=3.5)


# ### THSBC-HBC GB same direction ###     # Met 47 --> 25
# pdata_VIP_samedirect = pdata_VIP  %>% 
#     mutate(HBC_sign=ifelse(HBC_beta>=0, 1, -1),
#            THSBC_sign=ifelse(THSBC_beta>=0, 1, -1))

# pdata_GB_VIP_samedirect = pdata_VIP_samedirect  %>%  filter(method == 'GLMM_Binary')
# pdata_GB_VIP_samedirect = pdata_GB_VIP_samedirect  %>%  filter(THSBC_sign == HBC_sign)

# pdata_GB_VIP_samedirect_woSmallP = pdata_GB_VIP_samedirect  %>%  filter(Class.II != 'Small Peptide')


