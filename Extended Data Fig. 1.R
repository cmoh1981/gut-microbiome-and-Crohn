#Extended Data Fig 1.a
ggplot(env.chr,aes(x=ID,y=name),linewidth = 1)+
  geom_tile(data=env.num%>%filter(!name%in%c("Height","Bodyweight","BMI","Age")),
            color="black",aes(fill=value),linewidth = 0.1)+
  scale_fill_gradientn(colors = rev(paletteer_c("ggthemes::Orange-Blue Diverging", 30)), space = "Lab",
                       limits = c(-2,2))+
  new_scale_fill()+  
  
          geom_tile(data=env.chr%>%filter(!name%in%c("Feces",'Mucosa','Sex','Disease','Cohort')),
                    color="black",aes(fill=value),linewidth = 0.1)+
          scale_fill_manual(values = alpha(c("orange","#D3DDDC"),0.5))+
          new_scale_fill()+
  labs(x=NULL,y=NULL)+

  ggplot(env.chr,aes(x=ID,y=name),linewidth = 1)+
  geom_tile(data=env.num%>%filter(name%in%c("Height","Bodyweight","BMI","Age")),
            color="black",aes(fill=value),linewidth = 0.1)+
  scale_fill_gradientn(colors = rev(paletteer_c("ggthemes::Orange-Blue Diverging", 30)), space = "Lab",
                       limits = c(-2,2))+
  new_scale_fill()+  
          geom_tile(data=env.chr%>%filter(name=="Sex")%>% dplyr::rename("Sex"="value"),
                    color="black",aes(fill=Sex),linewidth = 0.1)+
          scale_fill_manual(values = alpha(c("#E6A0C4","#C6CDF7"),1))+
          new_scale_fill()+ 
  labs(x=NULL,y=NULL)+

  ggplot(env.chr,aes(x=ID,y=name),linewidth = 1)+
    geom_tile(data=env.chr%>%filter(name=="Feces")%>% dplyr::rename("Feces"="value"),
              color="black",aes(fill=Feces),linewidth = 0.1)+
    scale_fill_manual(values = alpha(c("#82491EFF","#D3DDDC"),0.5))+
    new_scale_fill()+
    geom_tile(data=env.chr%>%filter(name=="Mucosa")%>% dplyr::rename("Mucosa"="value"),
              color="black",aes(fill=Mucosa),linewidth = 0.1)+
    scale_fill_manual(values = alpha(c("#FB6467FF","#D3DDDC"),0.5))+
    new_scale_fill()+
          geom_tile(data=env.chr%>%filter(name=="Disease")%>% dplyr::rename("Disease"="value"),
                    color="black",aes(fill=Disease),linewidth = 0.1)+
          scale_fill_manual(values = alpha(c("#616C77",'#B70F1B'),1))+
          new_scale_fill()+
          geom_tile(data=env.chr%>%filter(name=="Cohort")%>% dplyr::rename("Cohort"="value"),
                    color="black",aes(fill=Cohort),linewidth = 0.1)+
          scale_fill_manual(values = alpha(c("#31698F",'#6B6B29'),0.5))+
          guides(color = guide_legend( override.aes = list(order = 1), ncol = 2, byrow = TRUE ))+

 
#Extended Data Fig 1.b
ggplot(rda.pie.adj[-1,], aes(x="", y=Proportion, fill=rownames(rda.pie.adj[-1,]))) +
  geom_bar(stat="identity", width=1,color="white") +
  theme_void()
  
#Extended Data Fig 1.c
for (h in 1:ncol(env.total)){
  factor.vpa[h,2] = RsquareAdj(rda(level.hel,env.total[h], scale = FALSE))$r.squared
  factor.vpa[h,3] = RsquareAdj(rda(level.hel,env.total[h], scale = FALSE))$adj.r.squared
  factor.vpa[h,4] = anova(rda(level.hel,env.total[h], scale = FALSE))[1,4]
}

factor.vpa = data.frame(factor.vpa)
factor.vpa$fract.adj.R2 = round(as.numeric(factor.vpa$fract.adj.R2),5)
factor.vpa$fract.R2 = round(as.numeric(factor.vpa$fract.R2),5)
factor.vpa$fdr = p.adjust(factor.vpa$p, method = 'fdr')
factor.vpa = merge(factor.cat.total,factor.vpa,by='Fac')
factor.vpa$Factor = gsub("_", " ", factor.vpa$Fac)
factor.vpa$Factor[factor.vpa$Factor=='CD HC'] = 'CD versus HC'
factor.vpa$Label =  if_else(factor.vpa$fdr<0.001,"***",
                            if_else(factor.vpa$fdr<0.01,"**",
                                    if_else(factor.vpa$fdr<0.05,"*","")))

ggplot(factor.vpa, aes(reorder(Factor,fract.adj.R2,decreasing = T),fract.adj.R2,fill=Category,color=Category))+
  geom_col()+
  scale_color_manual(values= factor.color)+
  scale_fill_manual(values= alpha(factor.color,0.5))+
  theme_bw()+
  #coord_flip()+
  #scale_y_continuous(expand = c(0, 0.01),breaks=c(0,0.1,0.2,0.3),labels = c(0,0.1,0.2,0.3))+
  geom_text(aes(label = ifelse(fdr<0.05,paste0('p=',round(fdr,3)),''),
                y= ifelse(fract.adj.R2>0.03,fract.adj.R2-0.003,fract.adj.R2+0.004)),size = 3,angle=90, hjust=1,vjust=0.5,color='black')+
  labs(x = NULL,y=expression(paste("Simple effect R"^"2")))

#Extended Data Fig 1.d
stat.test = blevel.box %>%
  group_by(Taxon) %>%
  t_test(abundance ~ Type) %>%
  adjust_pvalue(method='fdr') %>%
  add_significance('p') %>%
  add_xy_position(x = "Taxon") 

ggplot() +
  geom_boxplot(data=blevel.box, aes(x=Taxon, y=abundance,color=Type, fill = Type),
               alpha=0.4,width=0.4,position=position_dodge(width=0.5),size=0.75) + 
  #geom_jitter(alpha=0.5,position=position_jitterdodge(jitter.width = 0.7,jitter.height = 0,dodge.width = 0.7)) +
  scale_color_manual(values = c("#FB6467FF","#82491EFF")) +
  scale_fill_manual(values = alpha(c("#FB6467FF","#82491EFF"),0.5))+
  labs(x="",y="Relative abundance (%)")
  
#Extended Data Fig 1.e
ggplot(level_diversity, 
              aes(x=Type, y=Pielou_evenness, 
                  color=Type, fill = Type)) +
  geom_boxplot(alpha=0.4,width=0.45,position=position_dodge(width=1),size=0.75) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.3)
              ,pch = 21,stroke=0.1,alpha = 0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.03, 0.08)))+
  scale_x_discrete(labels=c('Mucosa','Faeces'))+
  stat_compare_means(comparisons = list(c('M','S')),
                     method = "t.test",label = "p.format",size = 4,  #星号大小
                     tip.length = 0,
                     bracket.size = 0, )

#Extended Data Fig 1.f
ggplot(level_diversity, 
              aes(x=Type, y=simpson, 
                  color=Type, fill = Type)) +
  geom_boxplot(width=0.45,position=position_dodge(width=1),size=0.75,outlier.shape = NA) + 
  geom_jitter(position=position_jitterdodge(jitter.width = 0.3,jitter.height = 0,dodge.width = 0.3)
              ,pch = 21,stroke=0.1,alpha = 0.5) +
  scale_y_continuous(expand = expansion(mult = c(0.03, 0.08)))+
  scale_x_discrete(labels=c('Mucosa','Faeces'))+
  stat_compare_means(comparisons = list(c('M','S')),
                     method = "t.test",label = "p.format",size = 4,  #星号大小
                     tip.length = 0,
                     bracket.size = 0, )
					 
#Extended Data Fig 1.g
anosim(bvss_distance,bvss.grouping,permutations = 999)

ggplot(data=bvss_v2.nmds)+
    geom_segment(aes(x = MDS1_1, y = MDS2_1, xend = MDS1_2, yend = MDS2_2),
                 data = bvss_v2.nmds.link, size = 1, alpha=0.6,color = '#F96B39') +
    geom_point(aes(x=MDS1,y=MDS2,color=group,fill=group,shape=group),size=2.4)
	
#Extended Data Fig 1.h
adonis2(bvss_v2_distance~bvss_v2.grouping,data=bvss_v2.pcoa.PC,distance = "bray",permutations = 999)

ggplot(bvss_v2.pcoa.PC)+
    geom_segment(aes(x = PC1_1, y = PC2_1, xend = PC1_2, yend = PC2_2),
                 data = bvss_v2.pcoa.link, size = 1, alpha=0.6,color = '#F96B39') +
    geom_point(aes(x=PC1,y=PC2,color=group,fill=group,shape=group),size=2.4)

#Extended Data Fig 1.i
ggplot(data=bvss_v2_p)+
    geom_col(aes(x=group,y=relative_abundance,fill=Taxon),width=0.6)+
    geom_stratum(aes(x=group,y=relative_abundance,fill=Taxon,stratum = Taxon),width = 0.6, color='white')+
    geom_alluvium(aes(x=group,y=relative_abundance,fill=Taxon, alluvium = Taxon),alpha = 0.4,width = 0.6,color='white',size = 0.3,curve_type = "quintic")