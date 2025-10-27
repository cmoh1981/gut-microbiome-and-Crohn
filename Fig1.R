
#Fig. 1b
ggplot(blevel, aes(x=ID, fill=Taxon,y=abundance))+
  geom_bar(stat="identity",position="fill",width = 1) +
  labs(y="Relative abundance", x=paste0("Samples (n=",nrow(level),")"),fill="Family level") +
  scale_y_continuous(labels = c(0,25,50,75,100))+
  facet_wrap( ~ Type,scales="free_x", strip.position = 'bottom',
              labeller = labeller(Type= Type.sum))+
  guides(fill = guide_legend( ncol = 2, byrow = FALSE))
  
#Fig. 1c
 for (h in 1:length(unique(factor.cat.total$Category))){
  partition.var = varpart(level.env, 
                          env.total[factor.cat.total[which(factor.cat.total$Category == unique(factor.cat.total$Category)[h]),'Fac']],
                          env.total[factor.cat.total[which(factor.cat.total$Category != unique(factor.cat.total$Category)[h]),'Fac']], 
                          transfo="hel",chisquare = FALSE)
  rda.vpa[h,2] = partition.var$part$fract$R.squared[1]
  rda.vpa[h,3] = partition.var$part$fract$Adj.R.squared[1]
}

rda.vpa = data.frame(rda.vpa)
rda.vpa$fract.adj.R2 = round(as.numeric(rda.vpa$fract.adj.R2),5)
rda.vpa$fract.R2 = round(as.numeric(rda.vpa$fract.R2),5)
rda.vpa$Category1 = gsub("_", " ", rda.vpa$Category)

ggplot(rda.vpa, aes(y = reorder(Category1,fract.adj.R2,decreasing = F),
                           x = fract.adj.R2,fill=Category,color=Category))+
  geom_col(linewidth=1,width=0.7)+
  scale_fill_manual(values= alpha(factor.color,0.5))+
  scale_color_manual(values= factor.color)+
  scale_y_discrete(labels=rev(c("Sample type","Disease phenotype","Dietary habit","Geography","Medication","Demography",'Lifestyle','Anthropometrics')))+
  scale_x_continuous(expand = expansion(mult = c(0, 0.08)))

#Fig. 1d
 adonis2(vegdist(level.reset[level.pcoa$ID,])~level.pcoa[,2],data=level.pcoa,distance = "bray",permutations = 999)
 
 ggplot(data=level.pcoa,aes(x=PC1,y=PC2,color=Type,fill=Type))+
  theme_bw() + 
  geom_point(size=1.8,pch = 21,stroke=0.1)+
  theme(panel.grid = element_blank())+
  geom_vline(xintercept = 0, color = 'gray', lty="dashed") + 
  geom_hline(yintercept = 0, color = 'gray', lty="dashed") +
  #geom_text(aes(label=samples, y=PC2+0.03,x=PC1+0.03,  vjust=0),size=3.5)+
  guides(color=guide_legend(title=NULL,byrow = TRUE), 
         fill=guide_legend(title=NULL,byrow = TRUE),
         shape=guide_legend(title=NULL,byrow = TRUE))+
  labs(x=paste0("PC1 ",pc[1],"%"),
       y=paste0("PC2 ",pc[2],"%"))
 
#Fig. 1e
ggplot(level_diversity, aes(x=Type, y=chao1, 
                                   color=Type, fill = Type)) +
  geom_boxplot(width=0.45,position=position_dodge(width=1),linewidth=0.5,outlier.shape = NA) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.3)
              ,pch = 21,stroke=0.01,size=1.2)+
  stat_compare_means(comparisons = list(c('M','S')),
                     method = "t.test",label = "p.format",size = 4,  #星号大小
                     tip.length = 0,
                     bracket.size = 0,)
#Fig. 1f				 
ggplot(level_diversity, 
              aes(x=Type, y=shannon, 
                  color=Type, fill = Type)) +
  geom_boxplot(width=0.45,position=position_dodge(width=1),linewidth=0.5,outlier.shape = NA) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.3)
              ,pch = 21,stroke=0.01,size=1.2) +
  scale_y_continuous(expand = expansion(mult = c(0.03, 0.08)))+
  scale_x_discrete(labels=c('Mucosa','Feces'))+
  stat_compare_means(comparisons = list(c('M','S')),
                     method = "t.test",label = paste0('..p.signif..',' (p=','..p.format..',')'),size = 4,  #星号大小
                     tip.length = 0,
                     bracket.size = 0, ) 					 
					 
#Fig. 1g
ggtree(tree.lefse.rooted, 
               aes(color = `Family level`),
               size = 0.2,
               branch.length='none', 
               layout="circular")+
  scale_color_manual(values=taxacolor)+
  guides(color=guide_legend(ncol = 3))+
  new_scale_colour()+
  geom_fruit(data=tree.phylum,
             geom=geom_tile,
             mapping=aes(x=Phylum, y=label, fill=level),
             width=2,
             pwidth=0.15,
             offset=0.04) +
  scale_fill_manual(name="Phylum level",
                    values=phylum_color,
                    na.translate=FALSE) +
  new_scale_fill() +
  geom_fruit(data=tree.enrich,
             geom=geom_tile,
             mapping=aes(x=Type, y=OTUID, fill=EnrichedGroups),
             width=4,
             linewidth=0,
             color="white",
             pwidth=0.15,
             offset=0.07) +
  scale_fill_manual(name="Enrichment",
                    values=c("#FB6467FF","#82491EFF","#E6E6E6"),
                    na.translate=FALSE)+
  new_scale_fill()
  
#Fig. 1h
ggplot() + 
  geom_segment(aes(x = Y1, y = X1, xend = Y2, yend = X2,color = cor),data = edge, size = 1, alpha=0.6) +
  geom_point(aes(X2, X1,fill = family,size = Freq),pch = 21, data = node.label,stroke=NA) +
  geom_text_repel(aes(X2, X1,label = species ),data = node.label1,
                  size = 3.7,min.segment.length = 0,segment.size = 0.8)+
  facet_wrap2(~facet,scales='free')
  
  
#Fig. 1i
ggplot(data=mean.Clado)+
  geom_col(aes(x=type,y=mean,fill=Species),width=0.6)+
  geom_stratum(aes(x=type,y=mean,fill=Species,stratum = Species),width = 0.6, color='white')+
  geom_alluvium(aes(x=type,y=mean,fill=Species, alluvium = Species),alpha = 0.4,width = 0.6,color='white',size = 0.3,curve_type = "quintic")
  
 ggplot(data=mean.col.Cs)+
  geom_col(aes(x=disease,y=mean),fill='white',color='#529985',width=0.6)+
  geom_stratum(aes(x=disease,y=mean,stratum = variable),fill='white',width = 0.6, color='#529985',linewidth=1)+
  geom_alluvium(aes(x=disease,y=mean, alluvium = variable),fill='#529985',alpha = 0.4,width = 0.6,color='white',size = 0.3,curve_type = "quintic")+
  geom_errorbar(aes(x=disease,ymin = mean - se , ymax = mean + se),color='#529985',width = 0.3,linewidth=1)+
  geom_jitter(data = Cs,
              aes(x=disease,y=relative_abundance,fill=type,color=type),
              position=position_jitterdodge(jitter.width = 0.5,jitter.height = 0,dodge.width = 0.5),
              pch = 21,stroke=0.1,size=3) +
  facet_nested(type~.,scales = 'free_y')