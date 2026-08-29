setwd('/data/TalenWang/Codes/02_myDepression_ITS/plots/')

rm(list=ls())
library(forestplot)
library(ggplot2)
library(dplyr)

# 准备数据
df <- data.frame(
  comparison = c("Aspergillus vs Others", "Candida vs Others", "Saccharomyces vs Others", "Saccharomyces vs Candida", "Saccharomyces vs Aspergillus", "Candida vs Aspergillus"),
  estimate   = c(0.6977, 0.4968, -0.7791, -1.2758, -1.4767, -0.2009),
  se         = c(0.2094, 0.2890, 0.2564, 0.3469, 0.2871, 0.3290),
  p_value    = c(0.000865, 0.085627, 0.002380, 0.000236, 2.7e-07, 0.541465)
)

# 计算95%置信区间
df$lower <- df$estimate - 1.96 * df$se
df$upper <- df$estimate + 1.96 * df$se

# 创建显著性标签
# df$signif <- ifelse(df$p_value < 0.001, "***",
#                     ifelse(df$p_value < 0.01, "**",
#                            ifelse(df$p_value < 0.05, "*", "ns")))

df$signif <- ifelse(df$p_value < 0.001, "P<0.001", sprintf('%.4f', df$p_value))

# 绘制森林图
# ggplot(df, aes(x = estimate, y = reorder(comparison, -estimate))) +
#   geom_vline(xintercept = 0, linetype = "dashed", color = "red", alpha = 0.5) +
#   geom_point(aes(size = -log10(p_value)), color = "steelblue") +
#   geom_errorbarh(aes(xmin = lower, xmax = upper), height = 0.2) +
#   scale_size_continuous(range = c(2, 6)) +
#   labs(x = "Estimate", y = "Comparison", 
#        title = "Linear Hypotheses Results",
#        size = "-log10(p-value)") +
#   theme_minimal()

# 1. 开启PDF设备，指定文件名和路径
pdf("./EnteroType/EnteroType_forest_plot.pdf", width = 10, height = 6)

p <- forestplot(
  labeltext = cbind(df$comparison, 
                    sprintf("%.3f", df$estimate),
                    df$signif),
  mean  = df$estimate,
  lower = df$lower,
  upper = df$upper,
  boxsize = 0.1,        # 中间方块大小
  xlab = "Estimate",
  # title = "Linear Hypotheses Results",

  # 文本大小
  txt_gp = fpTxtGp(
    label = gpar(cex = 0.9),             # 标签文本大小
    ticks = gpar(cex = 0.8),             # 刻度文本大小
    xlab  = gpar(cex = 1.1),             # X轴标题大小
    title = gpar(cex = 1.3)              # 图形标题大小
  )
)  %>% 
fp_set_style(default = gpar(lineend = "round", linejoin = "round", lwd = 2, col='black'),
               box = list(
                gpar(col = "darkred", fill='darkred'),
                gpar(),
                gpar(col = "darkblue", fill='darkblue'), 
                gpar(col = "darkblue", fill='darkblue'),
                gpar(col = "darkblue", fill='darkblue'), 
                gpar()
                ), # only one parameter
                # ============ 线条样式 ============
               lines = list( # as many parameters as CI
                 gpar(col='red'), 
                 gpar(),
                 gpar(col='blue'), 
                 gpar(col='blue'),
                 gpar(col='blue'), 
                 gpar()
               ),
               zero = gpar(lty='dashed', lwd=2, col='gray70'))

print(p)
dev.off()
