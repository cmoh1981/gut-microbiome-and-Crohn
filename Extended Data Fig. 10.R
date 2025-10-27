#Extended Data Fig. 10a
 Heatmap(t(cell_FPKM), 
               name = "Z-score", 
               col = col_fun,
               show_column_dend = FALSE, #隐藏进化树
               column_dend_reorder = FALSE, #重新排序
               column_split = factor(rep(c('Blank','CS','AMP'),each=3),levels=c('Blank','CS','AMP')), #按树状图拆分
               cluster_column_slices = FALSE,
               column_title_gp = gpar(fill = c("#949D9F","#0D6068",'#C65222'),col = c("black", "white", "white")),
               show_column_names = FALSE,
               
               #row_km = 2 ,
               row_title_gp = gpar(col = c("white", "white")),
               show_row_names = F,
               
               #left_annotation = log2fc,
               right_annotation = mark 
)

#Extended Data Fig. 10b
gplot(mean.qpcr.cell)+
  geom_bar(aes(x=Gene,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.7,linewidth=1,)+
  geom_errorbar(aes(x=Gene,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.4,linewidth=1)+
  facet_grid2(facet~.,scales = "free",space="free_x",independent = 'x')+
  labs(y='Relative gene experssion',x='')+
  geom_jitter(data = qpcr.cell,
              aes(x=Gene,y=power,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.1,dodge.width = 0.8),
              pch = 21,stroke=0.1,size=3)