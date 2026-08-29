# 通过桑基图查看个体在三个时期中肠型的变化
setwd('/data/TalenWang/Codes/02_myDepression_ITS/plots/')


rm(list=ls())
library(pheatmap)
library(openxlsx)
library(tidyr)
library(RColorBrewer)

library(dplyr)
library(tidyr)
library(vegan)
library(ade4)
library(htmlwidgets)
library(webshot)

source('../src/00_constant_params.R')
source('../src/myUtils.R')
source('../src/data_help_funcs.R')
select=dplyr::select
# 首次使用需安装 phantomjs（无头浏览器）
# webshot::install_phantomjs()


# 0. load data
data_EntType = readData('../results/THSBC/14_Enterotypes/THSBC_ITS_JSD-PAM_Enterotype_k3.xlsx')

THSBC_ITS_DATA =  Read_ITS_genus('THSBC', 'epds_score_bool', trans='no')
data_ITS = THSBC_ITS_DATA$data
micros = THSBC_ITS_DATA$micro_names

n_sample = 7281
data_ITS <- data_ITS  %>%  group_by(period)  %>%  mutate(wt_A=(1/prob)*n_sample/sum((1/prob)))  %>% ungroup()

data = data_ITS  %>%  left_join(data_EntType)
data = data  %>%  arrange(EntType)

df = data  %>%  select(id,period,EntType,epds_score_bool,epds_score)
# 任意一期epds_score_bool为1，则epds_pool为1
df <- df %>%
  group_by(id) %>%
  mutate(epds_pool = as.integer(any(epds_score_bool == 1))) %>%
  ungroup()

data_LCTM = readData('../results/THSBC/13_LCTM/LCTM_class_id_4935.xlsx')
data_LCTM = data_LCTM  %>%  select('id','class','LCTM_prob'='prob')

df = df  %>%  left_join(data_LCTM)

df_T123 <- df %>%
  # 第一步：筛选出三个时间点都有的个体
  group_by(id) %>%
  filter(n() == 3, all(period %in% c('T1','T2','T3'))) %>%
  ungroup() 


# 第一步：创建T1到T2的转变统计
links_t1_t2 <- df_T123 %>%
  pivot_wider(id_cols = id, names_from = period, values_from = EntType) %>%
  # 统计每种转变的数量
  count(`T1`, `T2`, name = "value") %>%
  mutate(
    source = paste0("EntType", `T1`, "(T1)"),
    target = paste0("EntType", `T2`, "(T2)")
  ) %>%
  select(source, target, value)

links_t2_t3 <- df_T123 %>%
  pivot_wider(id_cols = id, names_from = period, values_from = EntType) %>%
  # 统计每种转变的数量
  count(`T2`, `T3`, name = "value") %>%
  mutate(
    source = paste0("EntType", `T2`, "(T2)"),
    target = paste0("EntType", `T3`, "(T3)")
  ) %>%
  select(source, target, value)

# 1. networkD3包
library(networkD3)

# # 创建links,nodes数据框
# # 第一步：创建T1到T2的转变统计
# links_t1_t2 <- df %>%
#   filter(period %in% c('T1', 'T2')) %>%
#   pivot_wider(id_cols = id, names_from = period, values_from = EntType) %>%
#   # 只保留两个时间点都有的个体
#   filter(!is.na(`T1`) & !is.na(`T2`)) %>%
#   # 统计每种转变的数量
#   count(`T1`, `T2`, name = "value") %>%
#   mutate(
#     source = paste0("EntType", `T1`, "(T1)"),
#     target = paste0("EntType", `T2`, "(T2)")
#   ) %>%
#   select(source, target, value)

# # 第二步：创建T2到T3的转变统计
# links_t2_t3 <- df %>%
#   filter(period %in% c('T2', 'T3')) %>%
#   pivot_wider(id_cols = id, names_from = period, values_from = EntType) %>%
#   # 只保留两个时间点都有的个体
#   filter(!is.na(`T2`) & !is.na(`T3`)) %>%
#   # 统计每种转变的数量
#   count(`T2`, `T3`, name = "value") %>%
#   mutate(
#     source = paste0("EntType", `T2`, "(T2)"),
#     target = paste0("EntType", `T3`, "(T3)")
#   ) %>%
#   select(source, target, value)

# 第三步：合并所有连接
links <- rbind(links_t1_t2, links_t2_t3)

# 第四步：创建节点数据框
nodes <- data.frame(
  name = unique(c(links$source, links$target)),
  text = ''
)  %>%  mutate(type = str_remove(name, "\\(.*"))

# 第五步：转换索引（networkD3需要0-based索引）
links$source_idx <- match(links$source, nodes$name) - 1
links$target_idx <- match(links$target, nodes$name) - 1

# 计算每个来源的总数，用于显示百分比
links_summary <- links %>%
  group_by(source) %>%
  mutate(total = sum(value),
         pct = round(value / total * 100, 1),
         type = str_remove(source, "\\(.*"))

# 查看转变详情
# print(links_summary)
# write.xlsx(links_summary, './EnteroType/Enterotype3_change_sankey.xlsx')

# 创建桑基图
my_colors <- 'd3.scaleOrdinal() .domain(["Enterotype1", "Enterotype2", "Enterotype3"]) .range(["#ecca7b","#f93e3e","#1c76e4"])'

my_colors <- c("#ecca7b","#f93e3e","#1c76e4")

p <- sankeyNetwork(
  Links = links_summary,
  Nodes = nodes,
  Source = "source_idx",
  Target = "target_idx",
  Value = "value",
  NodeID = "text",
  fontSize = 12,
  nodeWidth = 30,
  margin = list(left = 50, right = 50, top = 20, bottom = 20),
#   colourScale = JS("d3.scaleOrdinal().range(d3.schemeCategory10)"),
  LinkGroup = "type",  # 按来源分组着色
  NodeGroup = "type",     # 节点着色
  colourScale = JS(my_colors)
)

# 保存为静态 PDF
htmlwidgets::saveWidget(p, "./EnteroType/temp_sankey.html")  # 先保存为临时HTML
webshot::webshot("./EnteroType/temp_sankey.html", 
                 "./EnteroType/sankey.pdf", 
                 delay = 2,      # 等待2秒确保渲染完成
                 vwidth = 600,  # 视图宽度
                 vheight = 480)  # 视图高度
