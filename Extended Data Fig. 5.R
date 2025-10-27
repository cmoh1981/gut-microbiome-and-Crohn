#Extended Data Fig. 5a
Heatmap(fun_mat1,#表达矩阵
               name = "Z-score", #legend标题
               cluster_rows = T, #行聚类
               cluster_columns = T,
               row_dend_reorder = T,
               column_dend_reorder = T,
               col = colorRamp2(c(-2, 0, 2), c("#2166AC", "#F7F7F7", "#B2182B")), #颜色
               show_row_names = F,#展示行名
               show_column_names = F,#显示列名
               column_split = Group,#用group信息将热图分开，以group聚类
               #row_split = Group,#用group信息将热图分开，以group聚类
               column_title = NULL,#不显示列标题
               row_title = NULL,
               row_names_gp = gpar(fontsize = 6),
               column_names_gp = gpar(fontsize = 6),
               right_annotation = mark_fun_mat,
               #heatmap_legend_param = list(at = c(-2, 0, 2),grid_height = unit(8, "mm"), grid_width = unit(8, "mm")),
               bottom_annotation = HeatmapAnnotation(
                 group = as.vector(Group),
                 col = list(group = c("GZ_HC" = brewer.pal(12, "Paired")[2], 
                                      "GZ_CD" = brewer.pal(12, "Paired")[6], 
                                      "KM_HC" = brewer.pal(12, "Paired")[1], 
                                      "KM_CD" = brewer.pal(12, "Paired")[5] ) #分类
                 ),
                 #show_legend = c(group = FALSE),
                 show_annotation_name = c(group = FALSE),
                 annotation_legend_param = list(group = list(at = c('GZ_HC','GZ_CD','KM_HC','KM_CD')
                                                             #,grid_height = unit(8, "mm"), grid_width = unit(8, "mm")
                 ))))
				 
#Extended Data Fig. 5b
ggplot(data=fun.pcoa,aes(x=PC1,y=PC2,color=Disease,fill=Disease,shape=Disease))+
    theme_bw() + geom_point(size=1.8)
	
#Extended Data Fig. 5c
ggplot(plsda.ind, aes(x=p1, y=p2)) +
    geom_point(size=1.8, aes(color=Group,fill=Group),
               pch = 21,stroke=0.1)+
    #xlim(-0.3,0.1)+
    scale_fill_manual(values = ggplot2::alpha(c("#616C77",'#B70F1B') ,0.3))+ 
    scale_color_manual(values = c("black",'#B70F1B'))+
    theme(panel.grid = element_blank(), panel.background = element_rect(color = 'black', fill = 'transparent'), legend.title = element_blank(), legend.key = element_rect(fill = 'transparent')) + 
    labs(x = paste0('Component 1 (', metabolomics.plsda@modelDF[1, "R2X"] * 100, '%)'), 
         y = paste0('Component 2 (', metabolomics.plsda@modelDF[2, "R2X"] * 100, '%)'))

#Extended Data Fig. 5d
ggplot()+
    geom_point(data = LCMS.FC,aes(log2(Foldchange),-log10(p),color=group,fill=group),
               size=3,pch = 21,stroke=0.2)+
    geom_point(data = Lipoic_acid,aes(log2(Foldchange),-log10(p)),
               size=3.4,pch = 21,stroke=1,color='white',fill='#7C4D79',alpha=0.8)+
    geom_point(data = Lipoic_acid,aes(log2(Foldchange),-log10(p)),
               size=3,pch = 21,stroke=1,color='#7C4D79',fill='#7C4D79',alpha=0)+
    geom_point(data = Sphingolipid,aes(log2(Foldchange),-log10(p)),
               size=3.4,pch = 21,stroke=1,color='white',fill='#00501D',alpha=0.8)+
    geom_point(data = Sphingolipid,aes(log2(Foldchange),-log10(p)),
               size=3,pch = 21,stroke=1,color='#00501D',fill='#00501D',alpha=0)+
    geom_text_repel(aes(log2(Foldchange),-log10(p),label=Compounds),data=Lipoic_acid.sig,
                    size = 3,min.segment.length = 0,max.overlaps=100,color='#7C4D79')

#Extended Data Fig. 5e
ggplot(metabolomics_kegg)+
    geom_point(aes(reorder(full_name,log10(FDR)),-log10(FDR),size=Hits,fill=Hit_Ratio),
               pch = 21,stroke=0.1)

#Extended Data Fig. 5f
ggplot(data=LCMS.v.purine)+
    geom_boxplot(aes(Disease,abundance,color=Disease,fill=Disease),
                 width=0.45,position=position_dodge(width=1),size=0.75,outlier.shape = NA) + 
    geom_jitter(aes(Disease,abundance,color=Disease,fill=Disease),
                position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.5),
                pch = 21,stroke=0.1,alpha = 0.5) +
    scale_fill_manual(values = ggplot2::alpha(c("#616C77",'#B70F1B') ,0.3))+ 
    scale_color_manual(values = c("black",'#B70F1B'))+
    facet_nested_wrap(~Compounds,scales = "free",axes = "all",
                      nest_line = element_line(colour = "black"),
                      labeller = "label_value")

#Extended Data Fig. 5g
ggplot(correlation.AMPIMP,aes(x = Compound, y = Taxon, fill=rho))+
    geom_tile(color = "grey") + 
    geom_text(aes(label = Label),size=3)

#Extended Data Fig. 5h
ggplot(AMPIMP[which(AMPIMP$Metabolite=='AMP'),])+
  #stat_summary(aes(x=Group,y=Colon_length,fill=Group,color=Group),fun = "mean", geom = "col",width=0.7)+
  stat_summary(aes(x=Group,y=Concentration,color = Group),
               fun.max = function(x) mean(x) + sd(x) / sqrt(length(x)),
               fun.min = function(x) mean(x) - sd(x) / sqrt(length(x)),
               geom = "errorbar",width = 0.3,linewidth=0.8)

#Extended Data Fig. 5i
ggplot(AMPIMP[which(AMPIMP$Metabolite=='IMP'),])+
  #stat_summary(aes(x=Group,y=Colon_length,fill=Group,color=Group),fun = "mean", geom = "col",width=0.7)+
  stat_summary(aes(x=Group,y=Concentration,color = Group),
               fun.max = function(x) mean(x) + sd(x) / sqrt(length(x)),
               fun.min = function(x) mean(x) - sd(x) / sqrt(length(x)),
               geom = "errorbar",width = 0.3,linewidth=0.8)