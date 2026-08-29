setwd('/data/TalenWang/Codes/02_myDepression_ITS/plots/')

rm(list=ls())
library(pheatmap)
library(openxlsx)
library(tidyr)
library(RColorBrewer)
library(ggplot2)
library(dplyr)
library(tidyr)
library(vegan)
library(ade4)

source('../src/00_constant_params.R')
source('../src/myUtils.R')
source('../src/data_help_funcs.R')
select=dplyr::select

ITS_Info = readData('../results/Sig4Post/THSBC_ITS_EPDS_sig4post_wt3_abund0.1.xlsx')  %>%  select(expo, name)

df = readData('../results/THSBC/14_Enterotypes/THSBC_ITS_LR_EntTypes3.xlsx')
df = df  %>%  filter(pv_adj_FDR<0.05)  %>%  filter(beta>0.69)       ## e为底数，2倍对应的beta为0.69
df = df  %>%  left_join(ITS_Info, by = c("outcome"="expo"))
df = df  %>%  arrange(beta, decreasing = TRUE)
df = df  %>%  mutate(name = sub('^g__','',name),
                     name = factor(name, levels = c("Saccharomyces", "Aspergillus", "Penicillium", "Wallemia",
                                                    "Cladosporium", "Pichia", "Mucor", "Debaryomyces")))

colors <- c("EntType3" = "#2a93c7", "EntType2" = "#e96b48", "EntType1" = "#c7ad1d")
bg_colors <- c("#eaf3f8", "#fbf5f4", "#fffcf0")

ggplot(df, aes(x = name, y = beta, color = expo)) +  
    annotate("rect", xmin = 0, xmax = 1.5, ymin = 0, ymax = 5.5, fill = bg_colors[1], alpha = 0.8) +  
    annotate("rect", xmin = 1.5, xmax = 8.5, ymin = 0, ymax = 5.5, fill = bg_colors[2], alpha = 0.8) +  
    geom_segment(aes(x = name, xend = name, y = 0, yend = beta), linewidth = 0.8) +  
    geom_point(size = 4, fill = "white", shape = 21, stroke = 1.5) +  
    geom_point(size = 2, shape = 16) +  
    scale_color_manual(values = colors) +  
    scale_y_continuous(limits = c(0, 5.5), expand = c(0, 0), breaks = seq(0, 5.5, 1)) +  
    labs(y = "Log Odds Ratio", x = NULL) +  
    theme_classic() +  
    #coord_flip()+  
    theme(legend.position = "none",
          axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1, face = "plain", color = "black", size = 11),
          axis.text.y = element_text(face = "plain", color = "black", size = 11),
          axis.title.y = element_text(face = "plain", size = 13, margin = margin(r = 1)),
          axis.line = element_line(linewidth = 0.4, color = "black"),
          axis.ticks = element_line(linewidth = 0.4, color = "black"),
          panel.background = element_rect(fill = "transparent", color = NA),
          plot.margin = margin(t = 20, r = 1, b = 1, l = 1)
        )

ggsave("./EnteroType/Enterotypes3_LR_ITS_bubbleplot.pdf",width = 4,height = 3,dpi = 600)
