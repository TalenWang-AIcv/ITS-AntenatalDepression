setwd('D:/Documents/Talen/PostPhD/02_myDepression_ITS/plots')

rm(list=ls())
library(pheatmap)
library(openxlsx)
library(tidyr)
library(RColorBrewer)

source('../src/00_constant_params.R')
source('../src/myUtils.R')


# 构建数据
ReadxlsxData <- function(file){
    GLMM_B_data <- read.xlsx(file, sheet = 1)
    GLMM_B_data <- GLMM_B_data  %>%  select(name,phylum,GLMM_B_beta=beta, GLMM_B_p=pv,GLMM_B_fdr=pv_adj_FDR)

    GLMM_C_data <- read.xlsx(file, sheet = 2)
    GLMM_C_data <- GLMM_C_data  %>%  select(name,phylum,GLMM_C_beta=beta, GLMM_C_p=pv,GLMM_C_fdr=pv_adj_FDR)

    Logistic_T1 <- read.xlsx(file, sheet = 3)
    Logistic_T1 <- Logistic_T1  %>%  select(name,phylum,Logistic_T1_beta=beta, Logistic_T1_p=pv,Logistic_T1_fdr=pv_adj_FDR)
    Logistic_T2 <- read.xlsx(file, sheet = 4)
    Logistic_T2 <- Logistic_T2  %>%  select(name,phylum,Logistic_T2_beta=beta, Logistic_T2_p=pv,Logistic_T2_fdr=pv_adj_FDR)
    Logistic_T3 <- read.xlsx(file, sheet = 5)
    Logistic_T3 <- Logistic_T3  %>%  select(name,phylum,Logistic_T3_beta=beta, Logistic_T3_p=pv,Logistic_T3_fdr=pv_adj_FDR)

    Linear_T1 <- read.xlsx(file, sheet = 6)
    Linear_T1 <- Linear_T1  %>%  select(name,phylum,Linear_T1_beta=beta, Linear_T1_p=pv,Linear_T1_fdr=pv_adj_FDR)
    Linear_T2 <- read.xlsx(file, sheet = 7)
    Linear_T2 <- Linear_T2  %>%  select(name,phylum,Linear_T2_beta=beta, Linear_T2_p=pv,Linear_T2_fdr=pv_adj_FDR)
    Linear_T3 <- read.xlsx(file, sheet = 8)
    Linear_T3 <- Linear_T3  %>%  select(name,phylum,Linear_T3_beta=beta, Linear_T3_p=pv,Linear_T3_fdr=pv_adj_FDR)

    data <- GLMM_B_data  %>%  left_join(GLMM_C_data)  %>%  left_join(Logistic_T1)  %>%  left_join(Logistic_T2)  %>%  left_join(Logistic_T3) %>%  left_join(Linear_T1)  %>%  left_join(Linear_T2)  %>%  left_join(Linear_T3)

    data$sign <- ifelse(data$GLMM_B_beta>0, 1, -1)
    data <- data  %>%  arrange(name, desc(sign), phylum)

    return(data)
}


draw_heatmap <- function(data, save_file, w=7, h=9){
    beta_data = data  %>%  select(GLMM_B_beta,GLMM_C_beta,Logistic_T1_beta,Logistic_T2_beta,Logistic_T3_beta,Linear_T1_beta,Linear_T2_beta,Linear_T3_beta)
    rownames(beta_data) = data$name
    colnames(beta_data) = c('LMM_Binary','LMM_Continous','Logistic_T1','Logistic_T2','Logistic_T3','Linear_T1','Linear_T2','Linear_T3')

    # annotation_row
    row_annotation <- data.frame(phylum = data$phylum)
    rownames(row_annotation) <- rownames(beta_data)

    # annotation_colors
    unique_phylum <- unique(data$phylum)
    phylum_colors = c("Ascomycota"="#bade7d", "Basidiomycota"="#d9a3bf", "Mucoromycota"="#c678c7")
    # phylum_colors <- setNames(colorRampPalette(brewer.pal(length(unique_phylum), "Set3"))(length(unique_phylum)), unique_phylum)
    annotation_colors <- list(phylum = phylum_colors)

    # display_numbers
    pv_data = data  %>%  select(GLMM_B_p,GLMM_C_p,Logistic_T1_p,Logistic_T2_p,Logistic_T3_p,Linear_T1_p,Linear_T2_p,Linear_T3_p)

    # min_beta = min(beta_data)
    # max_beta = max(beta_data)
    min_beta = -0.8
    max_beta = 0.6
    # print(min_beta)
    # print(max_beta)

    fdr_data = data  %>%  select(GLMM_B_fdr,GLMM_C_fdr,Logistic_T1_fdr,Logistic_T2_fdr,Logistic_T3_fdr,Linear_T1_fdr,Linear_T2_fdr,Linear_T3_fdr)

    # beta_data[pv_data >= 0.1] = NA
    # significance_matrix <- ifelse(fdr_data < 0.001, ifelse(beta_data < 0, "--", "++"), ifelse(fdr_data < 0.05, ifelse(beta_data < 0, "-", "+"), ifelse(pv_data < 0.05, "*", "")))
    significance_matrix <- ifelse(fdr_data < 0.001, "**", ifelse(fdr_data < 0.05, "*", ifelse(pv_data < 0.05, "o", "")))
    rownames(significance_matrix) <- rownames(beta_data)

    # gaps breaks
    gaps <- c(2,5)
    breaks <- seq(min_beta, max_beta, length.out = 101)

    pheatmap(beta_data, 
            cluster_rows = FALSE, 
            cluster_cols = FALSE, 
            fontsize = 12,
            annotation_row = row_annotation, 
            annotation_colors = annotation_colors, 
            display_numbers = significance_matrix,  # 添加显著性标注
            number_color = "blue",
            gaps_col = gaps,
            angle_col = "315",
            na_col = "white",
            breaks = breaks,
            filename = save_file,
            width = w, height =h, 
            legend_position = "bottomright",
            legend = T)
}

# ######## arcsinz heatmap ####################################################
# THSBC_ITS_sig = './LR_GLMM/THSBC_ITS_EPDS_sig4post.xlsx'
# ITS_data <- ReadxlsxData(THSBC_ITS_sig)
# ITS_data = ITS_data  %>%  mutate(name=gsub("g__", "", name),
#                                  phylum=gsub("p__", "", phylum))

# save_file = './LR_GLMM/figs/THSBC_ITS_EPDS_heatmap.pdf'
# draw_heatmap(ITS_data, save_file, w=8,h=9)

THSBC_ITS_sig = './LR_GLMM/THSBC_ITS_family_EPDS_sig4post.xlsx'
ITS_data <- ReadxlsxData(THSBC_ITS_sig)
ITS_data = ITS_data  %>%  mutate(name=gsub("f__", "", name),
                                 phylum=gsub("p__", "", phylum))

save_file = './LR_GLMM/figs/THSBC_ITS_family_EPDS_heatmap.pdf'
draw_heatmap(ITS_data, save_file, w=8,h=9)



# ######## clr heatmap ####################################################
# THSBC_ITS_sig = './LR_GLMM/THSBC_ITS_clr_EPDS_sig4post.xlsx'
# ITS_data <- ReadxlsxData(THSBC_ITS_sig)
# ITS_data = ITS_data  %>%  mutate(name=gsub("g__", "", name),
#                                  phylum=gsub("p__", "", phylum))

# save_file = './LR_GLMM/figs/THSBC_ITS_clr_EPDS_heatmap.pdf'
# draw_heatmap(ITS_data, save_file, w=8,h=8)


######## HBC arcsinz heatmap ####################################################
# HBC_ITS_sig = './LR_GLMM/HBC_ITS_asinz_EPDS_sig4post.xlsx'
# ITS_data <- ReadxlsxData(HBC_ITS_sig)
# ITS_data = ITS_data  %>%  mutate(name=gsub("g__", "", name),
#                                  phylum=gsub("p__", "", phylum))

# save_file = './LR_GLMM/figs/HBC_ITS_asinz_EPDS_heatmap.pdf'
draw_heatmap(ITS_data, save_file, w=8,h=5)


# # ######## HBC clr heatmap ####################################################
# HBC_ITS_sig = './LR_GLMM/HBC_ITS_clr_EPDS_sig4post.xlsx'
# ITS_data <- ReadxlsxData(HBC_ITS_sig)
# ITS_data = ITS_data  %>%  mutate(name=gsub("g__", "", name),
#                                  phylum=gsub("p__", "", phylum))

# save_file = './LR_GLMM/figs/HBC_ITS_clr_EPDS_heatmap.pdf'
# draw_heatmap(ITS_data, save_file, w=6,h=4)


