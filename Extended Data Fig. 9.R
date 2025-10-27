#Extended Data Fig. 9a
Heatmap(t(animal_FPKM), 
                     name = "Z-score", 
                     col = col_fun,
                     show_column_dend = FALSE, 
                     column_dend_reorder = FALSE, 
                     column_split = factor(rep(c('PBS','CS'),each = 5),levels=c('PBS','CS')), 
                     cluster_column_slices = FALSE,
                     column_title_gp = gpar(fill = c("#949D9F", "#0D6068"),col = c("black", "white")),
                     show_column_names = FALSE,
                     
                     #row_km = 2 ,
                     row_title_gp = gpar(col = c("white", "white")),
                     show_row_names = F,
                     
                     left_annotation = log2fc,
                     right_annotation = mark 
)


#Extended Data Fig. 9l
ggplot()+
  geom_bar(data=mean.IHC[which(mean.IHC$Antibody=='Muc2'&mean.IHC$Zoom==15),],
           aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.5,
           linewidth=1)+
  geom_errorbar(data=mean.IHC[which(mean.IHC$Antibody=='Muc2'&mean.IHC$Zoom==15),],
                aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.35,linewidth=0.9)+
  geom_jitter(data=IHC[which(IHC$Antibody=='Muc2'&IHC$Zoom==15),],
              aes(x=Group,y=Area,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.15,dodge.width = 0.5),
              pch = 21,stroke=0.1,size=4) 
			  

#Extended Data Fig. 9m
ggplot()+
  geom_bar(data=mean.IHC[which(mean.IHC$Antibody=='Cdh'&mean.IHC$Zoom==15),],
           aes(x=Group,y=mean,color=Group,fill=Group),
           position = position_dodge(0.8),stat = "identity",width=0.5,
           linewidth=1)+
  geom_errorbar(data=mean.IHC[which(mean.IHC$Antibody=='Cdh'&mean.IHC$Zoom==15),],
                aes(x=Group,ymin=mean-se,ymax=mean+se,color=Group),
                position = position_dodge(0.8),stat = "identity",width=0.35,linewidth=0.9)+
  geom_jitter(data=IHC[which(IHC$Antibody=='Cdh'&IHC$Zoom==15),],
              aes(x=Group,y=Area,fill=Group,color=Group),
              position=position_jitterdodge(jitter.width = 0,jitter.height = 0.15,dodge.width = 0.5),
              pch = 21,stroke=0.1,size=4)