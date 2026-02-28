local({r<-getOption("repos")
r["CRAN"]<-"https://mirrors.ustc.edu.cn/CRAN/"
options(repos=r)})

install.packages("circlize")

extrafont::fonttable()


library(extrafont)
loadfonts(device = "win") 


rm(list=ls())

library("RColorBrewer")
library("circlize")
library("Cairo")

setwd("G:/论文/数据/R语言绘图/热图/TCvsHC/代谢组/")
data<-read.csv("G:/论文/数据/R语言绘图/热图/TCvsHC/代谢组/Metabonomics(TCvsHC).csv",header=TRUE,row.names = 1,check.names = FALSE)





groups <- data.frame(
  Group = rep(c("HC", "TC"), each = 70),
  row.names = colnames(data) 
)


calculate_zscore <- function(x) {
  (x - mean(x)) / sd(x)
}
z_data <- t(apply(data, 1, calculate_zscore))





#采用ComplexHeatmap包
#if (!require("BiocManager", quietly = TRUE))
  #install.packages("BiocManager")
#BiocManager::install("ComplexHeatmap")
library(ComplexHeatmap)

ha <- HeatmapAnnotation(Group = groups$Group, 
                        col = list(Group = c("HC" = "#2171A9", "TC" = "#EF7C20")),
                        gp = gpar(col = NA) , 
                        annotation_name_gp = gpar(fontsize = 24), 
                        annotation_legend_param = list(
                          labels_gp = gpar(fontsize = 24),        
                          title_gp = gpar(fontsize = 24, fontface = "bold")
                        )
                        )

col_fun <- colorRamp2(
  breaks = c(-2, 0, 2),
  colors = c("#008080", "#F7F7F7", "#8B4513") 
)


ht <- Heatmap(z_data,
              name = "Z-score",  
              col = col_fun,
              top_annotation = ha,  
              show_row_names = TRUE, 
              show_column_names = FALSE,
              column_names_gp = gpar(fontface = "italic", fontsize = 10),  
              row_names_gp = gpar(fontsize = 16,fontface = "bold"),  
              cluster_rows = FALSE,
              cluster_columns = FALSE,
              column_title_gp = gpar(fontsize = 14),
              border = TRUE,
              rect_gp = gpar(col = NA,lty = 0, lwd = 0) , 
              use_raster = TRUE,  
              raster_quality = 4, 
              raster_device = "CairoPNG", 
              heatmap_legend_param = list(
                direction = "horizontal",  
                legend_width = unit(6, "cm"),  
                title_position = "topcenter",  
                grid_height = unit(0.5, "cm"),  
                grid_width = unit(1, "cm"),    
                title_gp = gpar(fontsize = 24, fontface = "bold"),  
                labels_gp = gpar(fontsize = 24) 
              )
)



draw(ht)

pdf("heatmap.pdf", width = 12, height = 8)
draw(ht) 
dev.off()

cairo_pdf("heatmap2.pdf",
          width = 16, height = 12,
          family = "Arial",
          fallback_resolution = 1200,
          bg = "transparent") 
draw(ht,
     heatmap_legend_side = "bottom", 
     merge_legend = TRUE,             
     padding = unit(c(2, 2, 8, 2), "mm")  
)
dev.off()



ha <- ha + 
  rowAnnotation(
    void = anno_empty(border = FALSE),
    width = unit(0, "mm"),
    show_annotation_name = FALSE,
    gp = gpar(fill = "transparent", col = NA, lwd = 0)
  )
    



